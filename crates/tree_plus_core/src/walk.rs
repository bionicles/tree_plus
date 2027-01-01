//! Tree construction: the Rust analog of `tree_plus_src/engine.py`
//! `from_seeds` / `_map_seeds` / `_from_folder` / `_from_file` / `_from_glob`.

use std::path::{Path, PathBuf};

use rayon::prelude::*;

use crate::config::TreePlusConfig;
use crate::count::skip_counting;
use crate::extract::try_extract_components;
use crate::ignore::{filtered_globs, is_glob, parse_ignore, AmortizedGlobs, IgnorePatterns};
use crate::model::{Category, TreePlus};
use crate::sort::os_sort_key;

/// Dedicated rayon pool with large worker stacks. Work-stealing nests
/// `from_folder` frames on a single worker while it waits in `join`, and
/// tree-sitter's C parser needs headroom below that; rayon's default 2 MiB
/// worker stacks segfault on big trees (e.g. torvalds/linux `drivers/`).
fn pool() -> &'static rayon::ThreadPool {
    static POOL: std::sync::LazyLock<rayon::ThreadPool> = std::sync::LazyLock::new(|| {
        // Each worker can hold an entire syntax tree. Bound the default
        // working set on many-core machines, respecting Rayon's override.
        let workers = if std::env::var_os("RAYON_NUM_THREADS").is_some() {
            0
        } else {
            std::thread::available_parallelism().map_or(1, |n| n.get().min(16))
        };
        rayon::ThreadPoolBuilder::new()
            .num_threads(workers)
            .stack_size(16 * 1024 * 1024)
            .build()
            .expect("build worker pool")
    });
    &POOL
}

/// Build a `TreePlus` from seed path/glob strings (legacy `from_seeds`).
pub fn from_seeds(seeds: &[String], config: &TreePlusConfig) -> TreePlus {
    let mut tree = pool().install(|| from_seeds_inner(seeds, config));
    if config.query.active() || config.changed.is_some() {
        prune(&mut tree, config.query.active());
    }
    tree
}

fn prune(tree: &mut TreePlus, query: bool) -> bool {
    tree.subtrees.retain_mut(|n| prune(n, query));
    tree.diagnostic.is_some()
        || !tree.subtrees.is_empty()
        || (tree.is_file()
            && (!query
                || tree.summary.as_ref().is_some_and(|s| s.1.total > 0)
                || tree
                    .outline
                    .as_ref()
                    .is_some_and(|o| !o.declarations.is_empty())))
}

/// Git for Windows and Rust can spell the same path with different drive
/// casing, separators, short names and verbatim prefixes. Use a single
/// filesystem identity on both sides. Avoid per-entry realpath on Linux.
pub fn changed_key(path: &Path) -> std::io::Result<PathBuf> {
    if cfg!(windows)
        || cfg!(target_os = "macos")
        || path
            .components()
            .any(|p| p == std::path::Component::ParentDir)
    {
        path.canonicalize()
    } else {
        std::path::absolute(path)
    }
}

fn selected(p: &Path, config: &TreePlusConfig) -> bool {
    if let Some(cache) = &config.cache {
        if p.file_name() == cache.directory().file_name()
            && p.canonicalize().is_ok_and(|c| c == cache.directory())
        {
            return false;
        }
    }
    config
        .changed
        .as_ref()
        .is_none_or(|set| !p.is_symlink() && changed_key(p).is_ok_and(|key| set.contains(&key)))
}

fn from_seeds_inner(seeds: &[String], config: &TreePlusConfig) -> TreePlus {
    let mut seeds: Vec<String> = if seeds.is_empty() {
        vec![std::env::current_dir()
            .map(|p| p.to_string_lossy().into_owned())
            .unwrap_or_else(|_| ".".to_string())]
    } else {
        seeds.to_vec()
    };
    // legacy dedupes via set(); order is later fixed by sorting
    seeds.sort();
    seeds.dedup();

    let ignore = IgnorePatterns::new(parse_ignore(&config.ignore, config.override_ignore));

    // categorize seeds (legacy `_map_seeds`)
    let mut folder_paths: Vec<PathBuf> = Vec::new();
    let mut file_paths: Vec<PathBuf> = Vec::new();
    let mut glob_seed_patterns: Vec<String> = Vec::new();
    let mut filter_globs: Vec<String> = config.globs.clone();
    for seed in &seeds {
        let path = Path::new(seed);
        if path.is_file() && selected(path, config) {
            file_paths.push(path.to_path_buf());
        } else if path.is_dir() {
            folder_paths.push(path.to_path_buf());
        } else if is_glob(seed) {
            if seed.starts_with("*.") {
                // legacy: bare `*.ext` seeds become filter globs
                filter_globs.push(seed.clone());
            } else {
                glob_seed_patterns.push(seed.clone());
            }
        }
        // non-existent non-glob seeds are skipped with a warning in legacy
    }

    // amortize filter globs (legacy)
    let globs: Option<AmortizedGlobs> = if !filter_globs.is_empty() {
        let glob_roots: Vec<PathBuf> = if folder_paths.is_empty() {
            vec![std::env::current_dir().unwrap_or_else(|_| PathBuf::from("."))]
        } else {
            folder_paths.clone()
        };
        let mut amortized = filtered_globs(&glob_roots, &filter_globs, &ignore);
        if let Some(a) = amortized.as_mut() {
            // directly-provided files dodge the glob filter
            for f in &file_paths {
                a.matches.insert(f.clone());
            }
        }
        amortized
    } else {
        None
    };
    if !filter_globs.is_empty() && folder_paths.is_empty() && glob_seed_patterns.is_empty() {
        // legacy: globs with no folder seeds scan the cwd
        folder_paths.push(std::env::current_dir().unwrap_or_else(|_| PathBuf::from(".")));
    }

    // sort all seeds together by natural path order
    enum Seed {
        Folder(PathBuf),
        File(PathBuf),
        GlobPattern(String),
    }
    let mut parsed: Vec<(String, Seed)> = Vec::new();
    for p in folder_paths {
        parsed.push((p.to_string_lossy().into_owned(), Seed::Folder(p)));
    }
    for p in file_paths {
        parsed.push((p.to_string_lossy().into_owned(), Seed::File(p)));
    }
    for g in glob_seed_patterns {
        parsed.push((g.clone(), Seed::GlobPattern(g)));
    }
    parsed.sort_by_key(|a| os_sort_key(&a.0));

    let forest: Vec<TreePlus> = parsed
        .into_par_iter()
        .map(|(_, seed)| match seed {
            Seed::Folder(p) => from_folder(&p, &ignore, globs.as_ref(), config),
            Seed::File(p) => from_file(&p, config),
            Seed::GlobPattern(g) => from_glob_pattern(&g, &ignore, config),
        })
        .collect();

    match forest.len() {
        0 => TreePlus::new(Category::Root, "No match"),
        1 => forest.into_iter().next().unwrap(),
        _ => {
            let mut root = TreePlus::new(Category::Root, "Root");
            root.subtrees = forest;
            root
        }
    }
}

/// Build a tree from a folder (legacy `_from_folder`).
pub fn from_folder(
    folder_path: &Path,
    ignore: &IgnorePatterns,
    globs: Option<&AmortizedGlobs>,
    config: &TreePlusConfig,
) -> TreePlus {
    // resolve() fixes the `Path(".").name == ""` case
    let name = folder_path
        .canonicalize()
        .ok()
        .and_then(|p| p.file_name().map(|n| n.to_string_lossy().into_owned()))
        .unwrap_or_else(|| folder_path.to_string_lossy().into_owned());
    let mut node = TreePlus::new(Category::Folder, name);

    let mut entries = Vec::new();
    match std::fs::read_dir(folder_path) {
        Ok(rd) => {
            for e in rd {
                match e {
                    Ok(e) => entries.push(e.path()),
                    Err(e) => {
                        node.diagnostic = Some(e.to_string());
                    }
                }
            }
        }
        Err(e) => node.diagnostic = Some(e.to_string()),
    }
    if node.diagnostic.is_some() {
        node.path = Some(folder_path.to_string_lossy().into_owned());
    }
    entries.sort_by_key(|a| os_sort_key(&a.to_string_lossy()));

    // partition first so files can be processed in parallel deterministically
    let kept: Vec<(PathBuf, bool)> = entries
        .into_iter()
        // The seed itself was requested explicitly. Only test new path
        // components so a project under an ignored ancestor still works.
        .filter(|p| {
            selected(p, config)
                && globs.is_none_or(|g| g.contains(p))
                && p.file_name()
                    .is_some_and(|n| !ignore.matches_path(Path::new(n)))
        })
        .filter_map(|p| {
            let is_dir = p.is_dir() && !p.is_symlink();
            if is_dir || (p.is_file() && !p.is_symlink()) {
                Some((p, is_dir))
            } else {
                None
            }
        })
        .collect();

    let subtrees: Vec<TreePlus> = kept
        .into_par_iter()
        .map(|(p, is_dir)| {
            if is_dir {
                from_folder(&p, ignore, globs, config)
            } else {
                from_file(&p, config)
            }
        })
        .collect();
    node.subtrees = subtrees;
    node
}

/// Build a tree from a file (legacy `_from_file`).
pub fn from_file(file_path: &Path, config: &TreePlusConfig) -> TreePlus {
    let name = file_path
        .file_name()
        .map(|n| n.to_string_lossy().into_owned())
        .unwrap_or_else(|| file_path.to_string_lossy().into_owned());
    let mut node = TreePlus::new(Category::File, name);
    node.path = Some(file_path.to_string_lossy().into_owned());
    let bytes = if skip_counting(file_path) {
        None
    } else {
        match crate::extract::read_source(file_path) {
            Ok(bytes) => Some(bytes),
            Err(err) => {
                node.diagnostic = Some(err.to_string());
                return node;
            }
        }
    };
    let counts = bytes
        .as_deref()
        .map(|bytes| config.tokenizer.count_bytes(bytes))
        .unwrap_or_default();
    node.token_count = counts.n_tokens;
    node.line_count = counts.n_lines;
    if !config.concise {
        if counts.n_tokens > config.max_tokens {
            node.diagnostic = Some("skipped: source exceeds token limit".into());
        } else {
            match try_extract_components(file_path, bytes, config, &mut node.outline) {
                Ok(labels) => node.components = labels,
                Err(e) => node.diagnostic = Some(e.to_string()),
            }
            if let Some(outline) = node.outline.as_ref().filter(|o| o.recovered) {
                let where_ = outline
                    .error_line
                    .map_or(String::new(), |n| format!(" at L{n}"));
                node.diagnostic = Some(format!(
                    "parser recovered from syntax errors{where_}; outline may be incomplete"
                ));
            }
            if config.output == crate::config::Output::Text {
                node.outline = None;
            }
        }
    }
    if config.output == crate::config::Output::Stats {
        if let Some(outline) = node.outline.take() {
            let mut counts = crate::model::DeclarationCounts::default();
            counts.record(&outline);
            node.summary = Some(Box::new((outline.language, counts)));
        }
    }
    node
}

/// Build a tree from a glob-pattern seed like `tree_plus_src/*.py`
/// (legacy `_from_glob`, which uses non-recursive `Path().glob(pattern)`).
pub fn from_glob_pattern(
    pattern: &str,
    ignore: &IgnorePatterns,
    config: &TreePlusConfig,
) -> TreePlus {
    let mut node = TreePlus::new(Category::Glob, pattern);
    let mut matches = glob_relative(Path::new(""), pattern, ignore);
    matches.retain(|p| selected(p, config));
    matches.sort_by_key(|a| os_sort_key(&a.to_string_lossy()));
    node.subtrees = matches
        .into_par_iter()
        .filter_map(|m| {
            if m.is_dir() && !m.is_symlink() {
                Some(from_folder(&m, ignore, None, config))
            } else if m.is_file() {
                Some(from_file(&m, config))
            } else {
                None
            }
        })
        .collect();
    node
}

/// Expand path patterns with a literal prefix. Segments are fnmatch
/// globs, `**` matches any number of directories.
fn glob_relative(base: &Path, pattern: &str, ignore: &IgnorePatterns) -> Vec<PathBuf> {
    use crate::ignore::fnmatch_translate;
    use regex::Regex;

    let path = Path::new(pattern);
    let mut prefix = base.to_path_buf();
    let mut parts = path.components().peekable();
    while parts
        .peek()
        .is_some_and(|c| !is_glob(&c.as_os_str().to_string_lossy()))
    {
        prefix.push(parts.next().unwrap().as_os_str());
    }
    let base = prefix.as_path();
    let segments: Vec<_> = parts.filter_map(|c| c.as_os_str().to_str()).collect();
    let mut current: Vec<PathBuf> = vec![if base.as_os_str().is_empty() {
        PathBuf::from(".")
    } else {
        base.to_path_buf()
    }];
    for (i, segment) in segments.iter().enumerate() {
        let last = i + 1 == segments.len();
        let mut next: Vec<PathBuf> = Vec::new();
        if *segment == "**" {
            for dir in &current {
                next.push(dir.clone());
                collect_dirs_recursive(dir, &mut next, ignore);
            }
        } else {
            let Ok(re) = Regex::new(&fnmatch_translate(segment)) else {
                continue;
            };
            for dir in &current {
                let Ok(entries) = std::fs::read_dir(dir) else {
                    continue;
                };
                for entry in entries.flatten() {
                    let name = entry.file_name();
                    let Some(name) = name.to_str() else { continue };
                    if re.is_match(name) && !ignore.matches_path(Path::new(name)) {
                        let p = entry.path();
                        if last || (p.is_dir() && !p.is_symlink()) {
                            next.push(p);
                        }
                    }
                }
            }
        }
        current = next;
    }
    // strip the leading "./" to mirror Path().glob output
    current
        .into_iter()
        .map(|p| p.strip_prefix("./").map(Path::to_path_buf).unwrap_or(p))
        .collect()
}

fn collect_dirs_recursive(dir: &Path, out: &mut Vec<PathBuf>, ignore: &IgnorePatterns) {
    let Ok(entries) = std::fs::read_dir(dir) else {
        return;
    };
    for entry in entries.flatten() {
        let p = entry.path();
        if entry.file_type().is_ok_and(|ty| ty.is_dir())
            && !ignore.matches_path(Path::new(&entry.file_name()))
        {
            out.push(p.clone());
            collect_dirs_recursive(&p, out, ignore);
        }
    }
}
