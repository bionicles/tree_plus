//! Ask Git for existing staged, unstaged and untracked paths. NUL separators
//! preserve spaces and newlines, and disabling rename detection gives both ends.
use std::{
    collections::HashSet,
    io,
    path::{Path, PathBuf},
    process::Command,
};

fn git(dir: &Path, args: &[&str]) -> io::Result<Vec<u8>> {
    let result = Command::new("git")
        .current_dir(dir)
        .args(["--no-optional-locks", "-c", "core.fsmonitor=false"])
        .args(args)
        .output()?;
    if !result.status.success() {
        return Err(io::Error::other(format!(
            "--changed: {}",
            String::from_utf8_lossy(&result.stderr).trim()
        )));
    }
    Ok(result.stdout)
}

#[cfg(unix)]
fn path(raw: &[u8]) -> PathBuf {
    use std::os::unix::ffi::OsStrExt;
    std::ffi::OsStr::from_bytes(raw).into()
}
#[cfg(not(unix))]
fn path(raw: &[u8]) -> PathBuf {
    String::from_utf8_lossy(raw).as_ref().into()
}

pub fn files(seeds: &[String]) -> io::Result<HashSet<PathBuf>> {
    let mut dirs = std::collections::BTreeSet::new();
    for seed in seeds {
        let dir = Path::new(seed)
            .ancestors()
            .find(|p| p.is_dir())
            .unwrap_or(Path::new("."));
        dirs.insert(dir.canonicalize()?);
    }
    if dirs.is_empty() {
        dirs.insert(std::env::current_dir()?);
    }
    let mut roots = HashSet::new();
    let mut changed = HashSet::new();
    for dir in dirs {
        let root = git(&dir, &["rev-parse", "--show-toplevel"])?;
        let bytes = root.strip_suffix(b"\n").unwrap_or(&root);
        let root = path(bytes.strip_suffix(b"\r").unwrap_or(bytes));
        if !roots.insert(root.clone()) {
            continue;
        }
        let entries = git(
            &root,
            &[
                "status",
                "--porcelain=v1",
                "-z",
                "--untracked-files=all",
                "--no-renames",
                "--ignore-submodules=all",
            ],
        )?;
        for record in entries.split(|b| *b == 0).filter(|s| s.len() > 3) {
            let file = root.join(path(&record[3..]));
            if file.is_file() && !file.is_symlink() {
                let key = tree_plus_core::walk::changed_key(&file)?;
                for p in key.ancestors() {
                    if !changed.insert(p.to_owned()) {
                        break;
                    }
                }
            }
        }
    }
    Ok(changed)
}

use crate::{agent::display_path, graph::Record};
use std::collections::BTreeMap;
use tree_plus_core::{
    extract::{is_binary_bytes, read_source, snapshot},
    ignore::{parse_ignore, IgnorePatterns},
    TreePlusConfig,
};

type Symbols<'a> = BTreeMap<(String, String, usize), (usize, &'a [u8])>;
fn symbols<'a>(file: &Path, bytes: &'a [u8], config: &TreePlusConfig) -> io::Result<Symbols<'a>> {
    let outline = snapshot(file, bytes, config).map_err(io::Error::other)?;
    let mut result = BTreeMap::new();
    if outline.declarations.is_empty() {
        return Ok(result);
    }
    let mut names = Vec::<String>::new();
    let mut seen = BTreeMap::new();
    let mut lines = vec![0];
    lines.extend(
        bytes
            .iter()
            .enumerate()
            .filter_map(|(i, &b)| (b == b'\n').then_some(i + 1)),
    );
    for d in outline.declarations {
        let name = match d.parent {
            Some(i) => format!("{}::{}", names[i], d.name),
            None => d.name,
        };
        names.push(name.clone());
        let n = seen.entry((d.kind.clone(), name.clone())).or_insert(0);
        *n += 1;
        let start = lines
            .get(d.start_line.saturating_sub(1))
            .copied()
            .unwrap_or(bytes.len());
        let end = lines.get(d.end_line).copied().unwrap_or(bytes.len());
        result.insert(
            (name, d.kind, *n),
            (d.start_line, &bytes[start..end.max(start)]),
        );
    }
    Ok(result)
}

/// Compare HEAD with the combined index and working tree. Ignore pure line shifts.
pub fn diff(seeds: &[String], config: &TreePlusConfig) -> io::Result<Vec<Record>> {
    let cwd = std::env::current_dir()?.canonicalize()?;
    let ignore = IgnorePatterns::new(parse_ignore(&config.ignore, config.override_ignore));
    let mut results = Vec::new();
    let mut visited = HashSet::new();
    let mut seeds = seeds.to_owned();
    if seeds.is_empty() {
        seeds.push(".".into());
    }
    for seed in seeds {
        let scope = Path::new(&seed).canonicalize()?;
        let dir = if scope.is_dir() {
            &scope
        } else {
            scope.parent().unwrap()
        };
        let raw = git(dir, &["rev-parse", "--show-toplevel"])?;
        let root = path(raw.strip_suffix(b"\n").unwrap_or(&raw)).canonicalize()?;
        let entries = git(
            &root,
            &[
                "status",
                "--porcelain=v1",
                "-z",
                "--untracked-files=all",
                "--no-renames",
                "--ignore-submodules=all",
            ],
        )?;
        for entry in entries.split(|&b| b == 0).filter(|s| s.len() > 3) {
            let rel = path(&entry[3..]);
            let file = root.join(&rel);
            if !file
                .canonicalize()
                .unwrap_or_else(|_| file.clone())
                .starts_with(&scope)
                || ignore.matches_path(&rel)
                || file.is_symlink()
                || file.is_dir()
                || file.metadata().is_ok_and(|m| m.len() > 16 * 1024 * 1024)
                || !visited.insert(file.clone())
            {
                continue;
            }
            let old = if matches!(entry[0], b'A' | b'?') || entry[1] == b'A' {
                Vec::new()
            } else {
                let spec = format!(
                    "HEAD:{}",
                    rel.to_str()
                        .ok_or_else(|| io::Error::other("non-UTF8 git filename"))?
                        .replace(std::path::MAIN_SEPARATOR, "/")
                );
                let size = git(&root, &["cat-file", "-s", &spec])?;
                if String::from_utf8_lossy(&size)
                    .trim()
                    .parse::<usize>()
                    .unwrap_or(usize::MAX)
                    > 16 * 1024 * 1024
                {
                    eprintln!("tprs: skipped oversized git blob");
                    continue;
                }
                git(&root, &["cat-file", "blob", &spec])?
            };
            let new = if file.is_file() {
                read_source(&file)?
            } else {
                Vec::new()
            };
            if [&old, &new].iter().any(|data| {
                is_binary_bytes(&data[..data.len().min(1024)]) || std::str::from_utf8(data).is_err()
            }) {
                continue;
            }
            let (Ok(mut before), Ok(after)) =
                (symbols(&file, &old, config), symbols(&file, &new, config))
            else {
                eprintln!(
                    "tprs: skipped unreadable snapshot for {}",
                    display_path(&file.to_string_lossy(), &cwd)
                );
                continue;
            };
            let mut add = |name: String, line: usize, kind: &str| {
                results.push(Record {
                    path: display_path(&file.to_string_lossy(), &cwd),
                    line,
                    source: String::new(),
                    kind: kind.into(),
                    target: name,
                })
            };
            for (key, (line, body)) in after {
                match before.remove(&key) {
                    None => add(key.0, line, "added"),
                    Some((_, old)) if old != body => add(key.0, line, "modified"),
                    _ => {}
                }
            }
            for ((name, _, _), (line, _)) in before {
                add(name, line, "removed");
            }
        }
    }
    Ok(results)
}
