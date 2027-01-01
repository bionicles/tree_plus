//! tree_plus CLI: a `tree` util enhanced with tokens, lines, and components.
//!
//! Flag-compatible with the legacy Python click CLI for the version-1 scope
//! (local filesystem mode). Web/HN modes are deferred; see
//! docs/rust-port-differences.md.

mod agent;
mod changed;
mod deps;
mod graph;
mod mcp;
use std::io::{self, Write};
use std::path::PathBuf;
use std::time::Instant;

use clap::Parser;

use tree_plus_core::config::Output;
use tree_plus_core::count::TokenizerName;
use tree_plus_core::{from_seeds, render_to, TreePlusConfig};

const VERSION: &str = env!("CARGO_PKG_VERSION");

#[derive(Parser, Debug)]
#[command(
    name = "tree_plus",
    disable_version_flag = true,
    about = "A `tree` util enhanced with tokens, lines, and components.",
    after_help = format!("v({VERSION}) --- https://github.com/bionicles/tree_plus/blob/main/README.md"),
)]
#[command(group(clap::ArgGroup::new("analysis").conflicts_with_all(["stats","concise","find","kind","deps"])))]
struct Cli {
    /// Patterns to ignore, in quotes: -i "*.java"
    #[arg(short = 'i', long = "ignore")]
    ignore: Vec<String>,

    /// Override DEFAULT_IGNORE (includes ignored content): -o -i "*.java"
    #[arg(short = 'o', long = "override")]
    override_ignore: bool,

    /// Patterns to find, in quotes: -g "*.rs"
    #[arg(short = 'g', long = "glob")]
    glob: Vec<String>,

    /// Print the version and exit.
    #[arg(short = 'v', long = "version")]
    version: bool,

    /// Enables debug output.
    #[arg(short = 'd', long = "debug")]
    debug: bool,

    /// Disable syntax highlighting (plain text is already the default).
    #[arg(short = 's', long = "syntax")]
    syntax: bool,

    /// Omit module components. (False)
    #[arg(short = 'c', long = "concise")]
    concise: bool,

    /// Shorten named Lean declarations to their kind and name.
    #[arg(long)]
    lean_names: bool,

    /// Omit C #define entries, including generated register maps.
    #[arg(long)]
    no_macros: bool,

    /// Show only declaration kinds and names.
    #[arg(long, conflicts_with_all=["signatures","concise"])]
    names: bool,

    /// Show complete signatures, including long declarations, without markers.
    #[arg(long, conflicts_with_all=["lean_names","concise"])]
    signatures: bool,

    /// Write structured JSON including source paths and declaration ranges.
    #[arg(long)]
    json: bool,

    /// Summarize declarations by language and kind.
    #[arg(long, conflicts_with = "concise")]
    stats: bool,

    /// Limit outlines to syntactically public declarations.
    #[arg(long, alias = "hide-private")]
    public: bool,

    /// Compact path and signature records without decoration or timing.
    #[arg(long,conflicts_with_all=["json","stats"])]
    agent: bool,

    /// Exact symbol name, repeat for alternatives. Includes enclosing declarations.
    #[arg(long, value_name = "SYMBOL", conflicts_with = "concise")]
    find: Vec<String>,

    /// Declaration kinds (comma-separated or repeated). Includes function and test groups.
    #[arg(
        long,
        value_delimiter = ',',
        value_name = "KIND",
        conflicts_with = "concise"
    )]
    kind: Vec<String>,

    /// Cap output in tokens using the selected counter (default estimate).
    #[arg(long,value_name="TOKENS",conflicts_with_all=["json","stats"])]
    budget: Option<usize>,

    /// Include static imports and local dependency targets where resolvable.
    #[arg(long,alias="imports",conflicts_with_all=["stats","concise"])]
    deps: bool,

    /// Map existing staged, unstaged and untracked Git files.
    #[arg(long)]
    changed: bool,

    /// Reuse content-checked outlines in the user cache directory.
    #[arg(long, conflicts_with = "concise")]
    cache: bool,

    /// Store reusable outlines here. Implies --cache.
    #[arg(long, conflicts_with = "concise")]
    cache_dir: Option<PathBuf>,

    /// Show inclusive declaration line ranges (default).
    #[arg(short = 'n', long, alias = "lines", overrides_with = "no_line_numbers")]
    line_numbers: bool,

    /// Omit source line ranges.
    #[arg(long)]
    no_line_numbers: bool,

    /// Show Lean trust markers and unsafe or foreign Rust declarations.
    #[arg(long, conflicts_with = "concise")]
    trust: bool,

    /// Count tokens using the GPT-4o encoding (o200k_base).
    #[arg(short = 't', long = "tiktoken")]
    tiktoken: bool,

    /// Token counter for files and budgets (wc, gpt-4o, o200k_base, gpt-4, cl100k_base).
    #[arg(short = 'T', long = "tokenizer-name")]
    tokenizer_name: Option<String>,

    /// Regex timeout in seconds (accepted for compatibility; the Rust port
    /// does not need regex timeouts).
    #[arg(long = "timeout")]
    timeout: Option<f64>,

    /// Rank compact declaration records by name, path and local references.
    #[arg(long, group = "analysis")]
    rank: Option<String>,
    /// List candidate reference sites for a symbol.
    #[arg(long, group = "analysis")]
    references: Option<String>,
    /// List possible calls to indexed names.
    #[arg(long, group = "analysis")]
    calls: bool,
    /// Trace direct and indirect users of a symbol.
    #[arg(long, group = "analysis")]
    impact: Option<String>,
    /// Compare declarations under literal paths with Git HEAD.
    #[arg(long,group="analysis",conflicts_with_all=["changed","glob","watch"])]
    diff: bool,
    /// Serve read-only repository tools over MCP stdio.
    #[arg(long,group="analysis",conflicts_with_all=["watch","json","budget","changed","agent"])]
    mcp: bool,
    /// Poll every second with cached outlines. Emit only changed maps.
    #[arg(long,conflicts_with_all=["concise","stats","changed"])]
    watch: bool,

    /// Paths or globs to map.
    paths: Vec<String>,
}

pub fn main() -> io::Result<()> {
    match run() {
        Err(e) if e.kind() == io::ErrorKind::BrokenPipe => Ok(()),
        result => result,
    }
}

fn run() -> io::Result<()> {
    let start = Instant::now();
    let cli = Cli::parse();

    if cli.version {
        return writeln!(io::stdout().lock(), "{VERSION}");
    }

    let tokenizer =
        match cli
            .tokenizer_name
            .as_deref()
            .unwrap_or(if cli.tiktoken { "gpt-4o" } else { "wc" })
        {
            "wc" => TokenizerName::Wc,
            "gpt4o" | "gpt-4o" | "gpt-4o-mini" | "gpt-4.1" | "gpt-5" | "o200k_base" => {
                TokenizerName::Gpt4o
            }
            "cl100k_base" | "gpt-4" | "gpt-3.5-turbo" => TokenizerName::Cl100k,
            other => {
                eprintln!("error: tokenizer {other:?} is not supported");
                std::process::exit(2);
            }
        };

    for seed in &cli.paths {
        if !tree_plus_core::ignore::is_glob(seed) && !std::path::Path::new(seed).try_exists()? {
            return Err(io::Error::new(
                io::ErrorKind::NotFound,
                format!("path does not exist: {seed}"),
            ));
        }
    }
    let query = tree_plus_core::extract::outline::Query {
        find: cli.find.clone(),
        kinds: cli.kind.clone(),
    };
    let agent = (cli.watch && !cli.json)
        || cli.agent
        || cli.budget.is_some()
        || (query.active() || cli.deps) && !cli.json && !cli.stats;
    let cache = if cli.watch || cli.cache || cli.cache_dir.is_some() {
        let dir = cli
            .cache_dir
            .clone()
            .or_else(|| {
                std::env::var_os("XDG_CACHE_HOME")
                    .or_else(|| std::env::var_os("LOCALAPPDATA"))
                    .map(PathBuf::from)
                    .or_else(|| std::env::var_os("HOME").map(|h| PathBuf::from(h).join(".cache")))
                    .map(|p| p.join("tprs"))
            })
            .ok_or_else(|| io::Error::other("specify --cache-dir to select a cache folder"))?;
        Some(std::sync::Arc::new(tree_plus_core::cache::Cache::open(
            dir,
        )?))
    } else {
        None
    };
    let config = TreePlusConfig {
        query,
        cache,
        source_map: true,
        dependencies: cli.deps,
        changed: cli
            .changed
            .then(|| changed::files(&cli.paths))
            .transpose()?,
        ignore: cli.ignore.clone(),
        override_ignore: cli.override_ignore,
        globs: cli.glob.clone(),
        concise: cli.concise,
        lean: tree_plus_core::extract::lean::Options {
            annotate: true,
            names: cli.lean_names,
            public: cli.public,
            line_numbers: cli.line_numbers || !cli.no_line_numbers,
            trust: cli.trust,
        },
        outline: tree_plus_core::extract::outline::Options {
            names: cli.names,
            signatures: cli.signatures,
            public: cli.public,
            line_numbers: !cli.no_line_numbers,
            trust: cli.trust,
        },
        output: if cli.json || agent {
            Output::Json
        } else if cli.stats {
            Output::Stats
        } else {
            Output::Text
        },
        no_macros: cli.no_macros,
        tokenizer,
        syntax: false,
        max_tokens: tree_plus_core::config::MAX_TOKENS,
    };
    if cli.debug {
        eprintln!(
            "tree_plus main received paths={:?} ignore={:?} glob={:?}",
            cli.paths, cli.ignore, cli.glob
        );
    }
    let _ = cli.timeout; // compatibility no-op
    let _ = cli.syntax; // plain-text output; highlighting deferred

    let mut out = io::BufWriter::new(io::stdout().lock());
    if cli.mcp {
        return mcp::serve(&cli.paths, &config, &mut out);
    }
    if cli.diff {
        let records = changed::diff(&cli.paths, &config)?;
        graph::render(records, &config, cli.budget, cli.json, &mut out)?;
        return out.flush();
    }
    let analysis =
        cli.rank.is_some() || cli.references.is_some() || cli.impact.is_some() || cli.calls;
    let mut config = config;
    if analysis {
        config.output = Output::Json;
    }
    if cli.watch {
        let mut last = None;
        loop {
            let mut frame = Vec::new();
            scan(&cli, &config, agent, Instant::now(), &mut frame)?;
            if last.as_ref() != Some(&frame) {
                if !cli.json {
                    writeln!(out, "---")?;
                }
                out.write_all(&frame)?;
                out.flush()?;
                last = Some(frame);
            }
            std::thread::sleep(std::time::Duration::from_secs(1));
        }
    }
    scan(&cli, &config, agent, start, &mut out)
}

fn scan(
    cli: &Cli,
    config: &TreePlusConfig,
    agent: bool,
    start: Instant,
    mut out: impl Write,
) -> io::Result<()> {
    let mut root = from_seeds(&cli.paths, config);
    if cli.deps {
        deps::resolve(&mut root);
    }
    if !cli.json {
        agent::diagnostics(&root, cli.debug);
    }
    if let Some(cache) = &config.cache {
        let (hits, misses, errors) = cache.counts();
        if cli.debug || errors > 0 {
            eprintln!("cache hits={hits} misses={misses} write_errors={errors}");
        }
    }
    if cli.debug {
        eprintln!("scan {:.3}s", start.elapsed().as_secs_f64());
    }

    let width = terminal_width();
    let query = cli
        .rank
        .as_deref()
        .map(graph::Query::Rank)
        .or_else(|| cli.references.as_deref().map(graph::Query::References))
        .or_else(|| cli.impact.as_deref().map(graph::Query::Impact))
        .or_else(|| cli.calls.then_some(graph::Query::Calls));
    if let Some(query) = query {
        graph::render(
            graph::records(&root, query)?,
            config,
            cli.budget,
            cli.json,
            &mut out,
        )?;
        return out.flush();
    }
    if agent {
        agent::render(&root, config, cli.budget, &mut out)?;
        return out.flush();
    }
    let stats = cli.stats.then(|| root.declaration_stats());
    if cli.json {
        #[derive(serde::Serialize)]
        struct Report<'a> {
            schema_version: u32,
            tree: &'a tree_plus_core::TreePlus,
            #[serde(skip_serializing_if = "Option::is_none")]
            stats: Option<tree_plus_core::model::DeclarationStats>,
        }
        serde_json::to_writer(
            &mut out,
            &Report {
                schema_version: 1,
                tree: &root,
                stats,
            },
        )
        .map_err(io::Error::from)?;
        writeln!(out)?;
        return out.flush();
    }
    if let Some(stats) = stats {
        for (language, counts) in stats {
            writeln!(
                out,
                "{language}  {} declarations  {} public  {} flagged  {} max lines  {}",
                counts.total,
                counts.public,
                counts.flagged,
                counts.max_lines,
                counts
                    .by_kind
                    .iter()
                    .map(|(k, n)| format!("{k}={n}"))
                    .collect::<Vec<_>>()
                    .join(" ")
            )?;
        }
        return out.flush();
    }
    render_to(&root, width, &mut out)?;

    let og_ignore = format_tuple(&cli.ignore);
    let globs = format_tuple(&cli.glob);
    let paths = format_tuple(&cli.paths);
    let mut footer = format!("\ntree_plus v({VERSION}) ignore={og_ignore} globs={globs}");
    if cli.concise {
        footer.push_str(&format!(" concise=True paths={paths}"));
    } else {
        footer.push_str(&format!(" syntax={} paths={paths}", py_bool(!cli.syntax)));
    }
    footer.push_str(&format!("\n{}.", root.stats()));
    writeln!(out, "{footer}")?;
    out.flush()
}

/// Python tuple repr for the footer line, e.g. `('a',)` / `()` / `None`.
fn format_tuple(items: &[String]) -> String {
    if items.is_empty() {
        return "()".to_string();
    }
    let inner: Vec<String> = items.iter().map(|s| format!("'{s}'")).collect();
    if items.len() == 1 {
        format!("({},)", inner[0])
    } else {
        format!("({})", inner.join(", "))
    }
}

fn py_bool(b: bool) -> &'static str {
    if b {
        "True"
    } else {
        "False"
    }
}

fn terminal_width() -> usize {
    use std::io::IsTerminal;
    // honor the legacy README-update width override
    if std::env::var("TREE_PLUS_UPDATE_README").as_deref() == Ok("YES") {
        return 128;
    }
    // piped output renders at the legacy capture width
    if !std::io::stdout().is_terminal() {
        return tree_plus_core::DEFAULT_WIDTH;
    }
    // real terminal width, like the legacy rich Console
    if let Some((terminal_size::Width(w), _)) = terminal_size::terminal_size() {
        if w > 0 {
            return w as usize;
        }
    }
    tree_plus_core::DEFAULT_WIDTH
}
