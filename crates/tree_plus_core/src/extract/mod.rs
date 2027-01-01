//! Component extraction: dispatch a file to the right extractor.
//!
//! This is the Rust analog of the legacy `parse_file` (renamed: it does not
//! parse files generically, it extracts displayable component labels).
//! Dispatch order and special cases deliberately mirror
//! `tree_plus_src/parse_file.py` because legacy behavior depends on them.

mod blood;
pub mod data;
mod languages;
pub mod lean;
mod located;
pub mod markdown;
pub mod markers;
mod notebook;
pub mod outline;
mod redact;
pub mod simple;
pub mod treesitter;

use std::path::Path;

/// Extraction failures are retained on the file for CLI diagnostics.
#[derive(Debug, thiserror::Error)]
pub enum ExtractError {
    #[error("io: {0}")]
    Io(#[from] std::io::Error),
    #[error("parse: {0}")]
    Parse(String),
}

pub type ExtractResult = Result<Vec<String>, ExtractError>;

/// Bound allocation even if a file grows between metadata and read.
pub fn read_source(path: &Path) -> std::io::Result<Vec<u8>> {
    use std::io::{Error, Read};
    const LIMIT: u64 = 16 * 1024 * 1024;
    let f = std::fs::File::open(path)?;
    if f.metadata()?.len() > LIMIT {
        return Err(Error::other("skipped: source exceeds 16 MiB byte limit"));
    }
    let mut data = Vec::new();
    f.take(LIMIT + 1).read_to_end(&mut data)?;
    if data.len() as u64 > LIMIT {
        return Err(Error::other("skipped: source exceeds 16 MiB byte limit"));
    }
    Ok(data)
}

const BINARY_CHECK_SIZE: usize = 1024;

/// Legacy `is_binary_string`: any byte outside the text set means binary.
/// Text bytes: {7, 8, 9, 10, 12, 13, 27} | [0x20, 0xFF] - {0x7F}.
pub fn is_binary_bytes(data: &[u8]) -> bool {
    data.iter().any(|&b| {
        !(matches!(b, 7 | 8 | 9 | 10 | 12 | 13 | 27) || (0x20..=0xFF).contains(&b) && b != 0x7F)
    })
}

/// Check the first KiB of a file (legacy `is_binary`).
pub fn is_binary(path: &Path) -> bool {
    use std::io::Read;
    let Ok(mut f) = std::fs::File::open(path) else {
        return false;
    };
    let mut buf = [0u8; BINARY_CHECK_SIZE];
    let mut filled = 0;
    while filled < buf.len() {
        match f.read(&mut buf[filled..]) {
            Ok(0) => break,
            Ok(n) => filled += n,
            Err(_) => return false,
        }
    }
    is_binary_bytes(&buf[..filled])
}

/// `os.path.splitext`-compatible split: returns (stem path, lowered ".ext").
fn splitext_lower(path: &str) -> (String, String) {
    let (dir, name) = match path.rfind('/') {
        Some(i) => (&path[..=i], &path[i + 1..]),
        None => ("", path),
    };
    let trimmed = name.trim_start_matches('.');
    let n_leading = name.len() - trimmed.len();
    match trimmed.rfind('.') {
        Some(i) => {
            let split_at = n_leading + i;
            (
                format!("{dir}{}", &name[..split_at]),
                name[split_at..].to_lowercase(),
            )
        }
        None => (path.to_string(), String::new()),
    }
}

/// Read the first `n` lines like the legacy `read_file(n_lines=n)`:
/// lines keep their trailing newline and are joined with an extra `\n`.
/// Returns an empty string when the file has fewer than `n` lines
/// (legacy StopIteration behavior).
fn read_first_lines(content: &str, n: usize) -> String {
    let mut lines = Vec::with_capacity(n);
    let mut rest = content;
    for _ in 0..n {
        match rest.find('\n') {
            Some(i) => {
                lines.push(&rest[..=i]);
                rest = &rest[i + 1..];
            }
            None => {
                if rest.is_empty() {
                    return String::new(); // StopIteration -> ""
                }
                lines.push(rest);
                rest = "";
            }
        }
    }
    lines.join("\n")
}

/// C-family extensions (legacy `C_EXTENSIONS`).
const C_EXTENSIONS: &[&str] = &[".c", ".cpp", ".cc", ".h", ".cu", ".cuh", ".hpp"];
const MARKDOWN_EXTENSIONS: &[&str] = &[".md", ".markdown", ".mdx", ".mdc"];

/// Retained for API compatibility. All legacy language routes are implemented.
pub fn is_deferred_extension(_ext: &str) -> bool {
    false
}

/// Extract displayable component labels from a file.
///
/// The legacy markup switch is retained for source compatibility.
pub fn extract_components(path: &Path, _syntax: bool) -> Vec<String> {
    try_extract_components(path, None, &Default::default(), &mut None).unwrap_or_default()
}

pub(crate) fn try_extract_components(
    path: &Path,
    bytes: Option<Vec<u8>>,
    config: &crate::TreePlusConfig,
    result: &mut Option<outline::Outline>,
) -> ExtractResult {
    use crate::config::Output;
    use treesitter::declarations;
    let path_str = path.to_string_lossy().replace('\\', "/");
    let (base_path, ext) = splitext_lower(&path_str);
    let file_name = base_path
        .rsplit('/')
        .next()
        .unwrap_or(&base_path)
        .to_string();

    let mut opts = config.outline;
    if ext == ".lean" {
        opts.names |= config.lean.names;
        opts.public |= config.lean.public;
        opts.line_numbers |= config.lean.line_numbers;
        opts.trust |= config.lean.trust;
    }
    if opts.trust && !matches!(ext.as_str(), ".rs" | ".lean") {
        return Ok(Vec::new());
    }

    // sqlite databases are handled before reading the file
    if ext == ".db" || ext == ".sqlite" {
        return if config.output == Output::Stats || opts.public {
            Ok(Vec::new())
        } else {
            data::extract_sqlite(path)
        };
    }

    // File walks already read counted files. Reuse those bytes and check
    // the prefix before allocating any additional source buffers.
    let raw = match bytes {
        Some(raw) => raw,
        None if is_binary(path) => return Ok(Vec::new()),
        None => read_source(path)?,
    };
    if is_binary_bytes(&raw[..raw.len().min(BINARY_CHECK_SIZE)]) {
        return Ok(Vec::new());
    }
    let full_content =
        String::from_utf8(raw).map_err(|e| ExtractError::Parse(e.utf8_error().to_string()))?;
    let filename = path.file_name().and_then(|n| n.to_str()).unwrap_or("");
    let lower = filename.to_ascii_lowercase();
    let ext = if lower == "dockerfile" || lower.starts_with("dockerfile.") {
        ".dockerfile".to_string()
    } else if lower.ends_with(".duckdb.sql") {
        ".duckdb.sql".into()
    } else if lower.ends_with(".mysql.sql") {
        ".mysql".into()
    } else if lower.ends_with(".postgres.sql") {
        ".pgsql".into()
    } else {
        ext
    };
    let cache = config
        .cache
        .as_ref()
        .filter(|_| config.source_map)
        .map(|cache| {
            (
                cache,
                cache.key(path, &full_content, config.no_macros, config.dependencies),
            )
        });
    let mut outline = cache.as_ref().and_then(|(c, k)| c.read(k));
    if outline.is_none() {
        outline = if ext == ".lean" {
            let mut o = lean::declarations(&full_content);
            if config.dependencies {
                for d in &o.declarations {
                    if d.kind == "import" {
                        for module in d.name.split_whitespace() {
                            o.imports.push(outline::Import {
                                module: module.into(),
                                start_line: d.start_line,
                                end_line: d.end_line,
                                target: None,
                            });
                        }
                    }
                }
            }
            Some(o)
        } else if matches!(ext.as_str(), ".c" | ".h")
            && !treesitter::c_cpp::looks_like_cpp(&full_content)
        {
            Some(treesitter::c::extract(&full_content, config.no_macros)?)
        } else if matches!(ext.as_str(), ".cu" | ".cuh") && config.source_map {
            let mut o = treesitter::cpp::extract(&full_content, config.no_macros)?;
            o.language = "cuda".into();
            for d in &mut o.declarations {
                if d.kind == "function"
                    && d.signature
                        .split_whitespace()
                        .any(|word| word == "__global__")
                {
                    d.kind = "kernel".into();
                }
            }
            Some(o)
        } else if config.source_map
            && (C_EXTENSIONS.contains(&ext.as_str())
                || matches!(ext.as_str(), ".cxx" | ".hh" | ".hxx" | ".ipp" | ".ixx"))
        {
            Some(treesitter::cpp::extract(&full_content, config.no_macros)?)
        } else if ext == ".ipynb" {
            Some(notebook::extract(&full_content, config.dependencies)?)
        } else if matches!(
            ext.as_str(),
            ".pgsql" | ".psql" | ".plpgsql" | ".mysql" | ".duckdb.sql" | ".gql"
        ) {
            located::extract(&ext, filename, &full_content)
        } else if ext == ".blood" {
            Some(blood::extract(filename, &full_content))
        } else if matches!(ext.as_str(), ".vue" | ".svelte" | ".astro") {
            Some(treesitter::component::extract(
                &ext,
                &full_content,
                config.dependencies,
                config.source_map,
            )?)
        } else if let Some(language) = declarations::detect(&ext, filename, &full_content) {
            Some(declarations::extract_map(
                language,
                &full_content,
                config.dependencies,
                config.source_map,
            )?)
        } else if config.source_map
            && (matches!(ext.as_str(), ".toml" | ".yml" | ".yaml")
                || (ext == ".json" && full_content.trim_start().starts_with('{')))
        {
            Some(treesitter::manifest::extract_file(
                &ext,
                filename,
                &full_content,
            )?)
        } else if config.source_map && matches!(ext.as_str(), ".csv" | ".jsonl") {
            let labels = if ext == ".csv" {
                data::extract_csv(full_content.lines().next().unwrap_or_default())?
            } else {
                data::extract_jsonl(&full_content)?
            };
            let declarations = labels
                .into_iter()
                .map(|label| outline::Declaration {
                    name: label.split(':').next().unwrap_or("").to_owned(),
                    signature: label,
                    kind: "column".into(),
                    start_line: 1,
                    end_line: 1,
                    public: true,
                    ..Default::default()
                })
                .collect();
            Some(outline::Outline {
                language: ext[1..].into(),
                declarations,
                ..Default::default()
            })
        } else if let Some(map) = languages::extract(&ext, &full_content) {
            Some(map)
        } else if config.source_map {
            located::extract(&ext, filename, &full_content)
        } else {
            None
        };
        if let Some(data) = outline.as_mut() {
            if !config.dependencies {
                data.imports.clear();
            }
            redact::outline(data);
            if let Some((cache, key)) = cache {
                cache.store(&key, data);
            }
        }
    }
    if let Some(ref mut data) = outline {
        data.filter(opts);
        config.query.apply(data);
        let mut labels = Vec::new();
        if config.output != Output::Stats
            && !config.query.active()
            && !opts.trust
            && !opts.public
            && !config.outline.names
            && !opts.signatures
        {
            labels = markers::labels(&full_content, opts.line_numbers);
            if data.language == "typescript" && !config.source_map {
                if filename.ends_with(".spec.ts") {
                    labels.extend(simple::angular_spec(&full_content));
                }
                if filename.ends_with("app-routing.module.ts") {
                    labels.extend(simple::angular_routes(&full_content));
                }

                if filename.starts_with("environment.") {
                    labels.extend(simple::environment_ts(&full_content));
                }
            }
        }
        if matches!(config.output, Output::Both | Output::Text) {
            labels.extend(data.labels(opts, config.lean.annotate || ext != ".lean"));
        }
        labels.iter_mut().for_each(redact::clean);
        *result = outline;
        return Ok(labels);
    }
    if config.output == Output::Stats || opts.trust || opts.public || config.query.active() {
        return Ok(Vec::new());
    }

    // big data files only read a few lines
    let content: String = match ext.as_str() {
        ".csv" => read_first_lines(&full_content, 3),
        ".jsonl" => read_first_lines(&full_content, 2),
        _ => full_content,
    };

    let components: Vec<String> = match ext.as_str() {
        e if MARKDOWN_EXTENSIONS.contains(&e) => markdown::extract_md(&content),
        ".rst" => markdown::extract_rst(&content),
        ".json" => {
            if path_str.to_lowercase().contains("package.json") {
                data::extract_package_json(&content)?
            } else if content.contains("$schema") {
                data::extract_json_schema(&content)?
            } else if content.contains("jsonrpc\": \"2") {
                data::extract_json_rpc(&content)?
            } else if content.contains("openrpc\": \"") {
                data::extract_openrpc_json(&content)?
            } else {
                Vec::new()
            }
        }
        ".yml" | ".yaml" => data::extract_yml(&content)?,
        e if C_EXTENSIONS.contains(&e) => treesitter::c_cpp::extract(&content, e)?,
        ".sql" => simple::sql(&content),
        ".graphql" => simple::graphql(&content),
        ".proto" => simple::protobuf(&content),
        ".jsonl" => data::extract_jsonl(&content)?,
        ".env" => simple::dot_env(&content),
        ".txt" => {
            if file_name.contains("requirements") {
                simple::requirements_txt(&content)
            } else {
                markdown::extract_txt(&content)
            }
        }
        ".csv" => data::extract_csv(&content)?,
        "" if file_name == "Makefile" || file_name == "Justfile" => simple::makefile(&content),
        _ if file_name.starts_with(".env") => simple::dot_env(&content),
        _ if path_str.ends_with("Cargo.toml") => data::extract_cargo_toml(&content)?,
        _ if path_str.ends_with("pyproject.toml") => data::extract_pyproject_toml(&content)?,
        _ => Vec::new(),
    };

    // markers skip exactly .txt and .md (legacy quirk: not .markdown/.mdx)
    if ext == ".txt" || ext == ".md" {
        let mut labels = components;
        labels.iter_mut().for_each(redact::clean);
        Ok(labels)
    } else {
        let mut total = markers::labels(&content, opts.line_numbers);
        total.extend(components);
        total.iter_mut().for_each(redact::clean);
        Ok(total)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn binary_detection() {
        assert!(is_binary_bytes(&[0x00, 0x01]));
        assert!(!is_binary_bytes(b"hello world\n"));
        assert!(!is_binary_bytes("héllo".as_bytes())); // UTF-8 high bytes are text
        assert!(is_binary_bytes(&[0x7F]));
    }

    #[test]
    fn splitext_examples() {
        assert_eq!(
            splitext_lower("a/b/file.PY"),
            ("a/b/file".to_string(), ".py".to_string())
        );
        assert_eq!(
            splitext_lower(".env.test"),
            (".env".to_string(), ".test".to_string())
        );
        assert_eq!(
            splitext_lower("dir/.env"),
            ("dir/.env".to_string(), String::new())
        );
        assert_eq!(
            splitext_lower("Makefile"),
            ("Makefile".to_string(), String::new())
        );
    }

    #[test]
    fn first_lines_eof_means_empty() {
        assert_eq!(
            read_first_lines("a,b\nc,d\ne,f\ng\n", 3),
            "a,b\n\nc,d\n\ne,f\n"
        );
        assert_eq!(read_first_lines("a,b\n", 3), "");
        assert_eq!(read_first_lines("", 2), "");
    }
}

#[cfg(test)]
mod coverage {
    use super::*;

    #[test]
    fn gap_manifest() {
        let mut missing = Vec::new();
        for row in include_str!("../../../../docs/language-gaps.tsv")
            .lines()
            .skip(1)
        {
            let cols: Vec<_> = row.split('\t').collect();
            let [_, language, extensions, kind, name, source] = cols[..] else {
                panic!("{row}")
            };
            for ext in extensions.split_whitespace() {
                let path = format!("probe.{ext}");
                let mut result = None;
                let labels = try_extract_components(
                    Path::new(&path),
                    Some(format!("\n{source}\n").into_bytes()),
                    &Default::default(),
                    &mut result,
                )
                .unwrap();
                if labels.is_empty()
                    || !result.is_some_and(|o| {
                        o.language == language
                            && o.declarations
                                .iter()
                                .any(|d| d.name == name && d.kind == kind && d.start_line == 2)
                    })
                {
                    missing.push((path, language));
                }
            }
        }
        assert!(missing.is_empty(), "{missing:?}");
    }
}

#[cfg(test)]
#[test]
fn component_scripts_keep_file_positions() {
    let mut map = None;
    let input = "<!-- <script>function ignored(){}</script> -->\n<script module>\nexport function first() {}\n</script>\n<script lang='ts'>\nimport { x } from './lib';\nfunction second(): void {}\n</script>\n<main>function fake() {}</main>";
    let config = crate::TreePlusConfig {
        source_map: true,
        dependencies: true,
        ..Default::default()
    };
    try_extract_components(
        Path::new("view.svelte"),
        Some(input.as_bytes().to_vec()),
        &config,
        &mut map,
    )
    .unwrap();
    let map = map.unwrap();
    assert_eq!(
        map.declarations
            .iter()
            .map(|d| (d.name.as_str(), d.start_line))
            .collect::<Vec<_>>(),
        [("first", 3), ("second", 7)]
    );
    assert_eq!(map.imports[0].start_line, 6);
}

/// Extract a historical source blob with the same filters as a live map.
pub fn snapshot(
    path: &Path,
    bytes: &[u8],
    config: &crate::TreePlusConfig,
) -> Result<outline::Outline, ExtractError> {
    let mut o = None;
    if bytes.len() > 16 * 1024 * 1024 {
        return Err(ExtractError::Parse("snapshot exceeds 16 MiB".into()));
    }
    if !matches!(
        path.extension()
            .and_then(|s| s.to_str())
            .map(str::to_lowercase)
            .as_deref(),
        Some("db" | "sqlite")
    ) {
        try_extract_components(path, Some(bytes.to_vec()), config, &mut o)?;
    }
    Ok(o.unwrap_or_default())
}
