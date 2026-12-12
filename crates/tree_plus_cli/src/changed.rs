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
