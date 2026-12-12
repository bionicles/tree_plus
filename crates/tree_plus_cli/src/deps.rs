//! Resolve local import edges conservatively. No package managers or source execution.
use std::path::{Path, PathBuf};
use tree_plus_core::TreePlus;

pub fn resolve(root: &mut TreePlus) {
    let mut stack = vec![root];
    while let Some(node) = stack.pop() {
        stack.extend(&mut node.subtrees);
        let (Some(path), Some(outline)) = (&node.path, &mut node.outline) else {
            continue;
        };
        for dep in &mut outline.imports {
            dep.target = local(Path::new(path), &outline.language, &dep.module)
                .map(|p| p.to_string_lossy().into_owned());
        }
    }
}

fn candidate(base: &Path, module: &str, extensions: &[&str]) -> Option<PathBuf> {
    if module.is_empty() || module.contains(['\\', '\0', ':']) || module.starts_with('/') {
        return None;
    }
    let mut p = base.to_owned();
    for part in module.split('/') {
        match part {
            "." | "" => {}
            ".." if p.file_name().is_some() => {
                p.pop();
            }
            v => p.push(v),
        }
    }
    extensions
        .iter()
        .map(|ext| {
            let mut file = p.as_os_str().to_owned();
            file.push(ext);
            PathBuf::from(file)
        })
        .find(|f| f.is_file())
}

fn local(file: &Path, lang: &str, module: &str) -> Option<PathBuf> {
    let base = file.parent()?;
    match lang {
        "typescript" | "javascript" | "tsx" if module.starts_with('.') => {
            let exts = [
                "",
                ".ts",
                ".tsx",
                ".js",
                ".jsx",
                ".mjs",
                ".cjs",
                ".mts",
                ".cts",
                ".d.ts",
                "/index.ts",
                "/index.tsx",
                "/index.js",
                "/index.jsx",
            ];
            candidate(base, module, &exts)
                .or_else(|| candidate(base, module.strip_suffix(".js")?, &[".ts", ".tsx"]))
        }
        "python" => {
            let tail = module.trim_start_matches('.');
            let levels = module.len() - tail.len();
            let name = tail.replace('.', "/");
            let roots = base
                .ancestors()
                .skip(levels.saturating_sub(1))
                .take(if levels > 0 { 1 } else { 8 });
            roots
                .filter_map(|b| candidate(b, &name, &[".py", ".pyi", "/__init__.py"]))
                .next()
        }
        "rust" => {
            let mut dir = base.to_owned();
            let mut parts = module.split(" as ").next()?.split("::").peekable();
            if parts.peek() == Some(&"crate") {
                parts.next();
                dir = base
                    .ancestors()
                    .find(|p| {
                        p.join("lib.rs").is_file()
                            || p.join("main.rs").is_file()
                            || p.ends_with("src")
                    })
                    .unwrap_or(base)
                    .to_owned();
            } else if !matches!(file.file_stem()?.to_str()?, "mod" | "lib" | "main") {
                dir.push(file.file_stem()?);
            }
            let mut last = None;
            for part in parts {
                match part {
                    "self" => continue,
                    "super" => {
                        dir.pop();
                        continue;
                    }
                    _ if !part.chars().all(|c| c == '_' || c.is_alphanumeric()) => break,
                    _ => {}
                }
                if let Some(f) = candidate(&dir, part, &[".rs", "/mod.rs"]) {
                    last = Some(f)
                }
                dir.push(part);
                if !dir.is_dir() {
                    break;
                }
            }
            last
        }
        "java" | "kotlin" | "lean" => {
            let ext = match lang {
                "java" => ".java",
                "lean" => ".lean",
                _ => ".kt",
            };
            let name = module.replace('.', "/");
            base.ancestors()
                .take(10)
                .find_map(|b| candidate(b, &name, &[ext]))
        }
        "c" | "cpp" | "shell" | "protobuf" | "make" => candidate(base, module, &[""]),
        _ => None,
    }
}
