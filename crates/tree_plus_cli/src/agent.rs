use std::{
    io::{self, Write},
    path::Path,
};
use tree_plus_core::{TreePlus, TreePlusConfig};

pub fn diagnostics(root: &TreePlus, debug: bool) {
    let mut hidden = 0;
    let mut count = 0;
    let mut stack = vec![root];
    while let Some(node) = stack.pop() {
        stack.extend(node.subtrees.iter().rev());
        if let Some(problem) = &node.diagnostic {
            count += 1;
            if !debug && count > 5 {
                hidden += 1;
                continue;
            }
            eprintln!(
                "{}: {}",
                clean(node.path.as_deref().unwrap_or(&node.name)),
                clean(problem)
            );
        }
    }
    if hidden > 0 {
        eprintln!("tprs: {hidden} more diagnostics (use --debug or --json for details)");
    }
}

pub(crate) fn clean(s: &str) -> String {
    // Keep one physical line per record, even for control characters in paths.
    let mut out = String::new();
    for c in s.chars() {
        if c.is_control() {
            out.extend(c.escape_default());
        } else {
            out.push(c)
        }
    }
    out
}

pub(crate) fn display_path(p: &str, cwd: &Path) -> String {
    let p = Path::new(p);
    let local = p
        .strip_prefix(cwd)
        .or_else(|_| p.strip_prefix("."))
        .unwrap_or(p);
    clean(&local.to_string_lossy())
}

pub fn render(
    root: &TreePlus,
    config: &TreePlusConfig,
    budget: Option<usize>,
    out: &mut impl Write,
) -> io::Result<()> {
    let cwd = std::env::current_dir()?;
    let exact = config.tokenizer != tree_plus_core::TokenizerName::Wc;
    let mut available = budget
        .unwrap_or(usize::MAX)
        .saturating_mul(if exact { 1 } else { 4 });
    let cost_of = |s: &str| {
        if budget.is_none() {
            0
        } else if exact {
            config.tokenizer.count(&format!("{s}\n"))
        } else {
            s.chars().count() + 1
        }
    };
    let mut stack = vec![root];
    let mut seen = std::collections::HashSet::new();
    while let Some(node) = stack.pop() {
        stack.extend(node.subtrees.iter().rev());
        if !node.is_file() {
            continue;
        }
        let path = display_path(node.path.as_deref().unwrap_or(&node.name), &cwd);
        if !seen.insert(path.clone()) {
            continue;
        }
        let mut header = Some(path);
        let mut emit = |line: &str| -> io::Result<bool> {
            let cost = header.as_ref().map_or(0, |p| cost_of(p))
                + if line.is_empty() { 0 } else { cost_of(line) };
            if cost > available {
                return Ok(false);
            }
            available -= cost;
            if let Some(p) = header.take() {
                writeln!(out, "{p}")?;
            }
            if !line.is_empty() {
                writeln!(out, "{line}")?;
            }
            Ok(true)
        };
        let mut records = false;
        if let Some(o) = &node.outline {
            for dep in &o.imports {
                let mut row = "  ".to_owned();
                if config.outline.line_numbers {
                    row.push_str(&format!("L{}", dep.start_line));
                    if dep.start_line != dep.end_line {
                        row.push_str(&format!("-{}", dep.end_line));
                    }
                    row.push_str("  ");
                }
                row.push_str("import ");
                row.push_str(&clean(&dep.module));
                if let Some(target) = &dep.target {
                    row.push_str(" -> ");
                    row.push_str(&display_path(target, &cwd));
                }
                if !emit(&row)? {
                    return truncated();
                }
                records = true;
            }
            let mut opts = config.outline;
            opts.names |= o.language == "lean" && config.lean.names;
            opts.line_numbers = false;
            let mut depth = Vec::new();
            for d in &o.declarations {
                let indent = d.parent.map_or(0, |p| usize::min(depth[p] + 1, 12));
                depth.push(indent);
                if config.dependencies
                    && matches!(
                        d.kind.as_str(),
                        "import" | "source" | "include" | "dependency"
                    )
                {
                    continue;
                }
                let mut row = "  ".repeat(indent + 1);
                if config.outline.line_numbers {
                    row.push_str(&format!("L{}", d.start_line));
                    if d.start_line != d.end_line {
                        row.push_str(&format!("-{}", d.end_line));
                    }
                    row.push_str("  ");
                }
                let label = o.label(d, opts, true);
                row.push_str(&clean(
                    &label.lines().map(str::trim).collect::<Vec<_>>().join(" "),
                ));
                if !emit(&row)? {
                    return truncated();
                }
                records = true;
            }
        } else if !config.query.active() {
            for label in &node.components {
                let label = label
                    .strip_prefix(":L")
                    .map(|l| format!("L{l}"))
                    .unwrap_or_else(|| label.clone());
                if !emit(&format!("  {}", clean(&label)))? {
                    return truncated();
                }
                records = true;
            }
        }
        if !records
            && !config.query.active()
            && !config.outline.public
            && !config.outline.trust
            && !emit("")?
        {
            return truncated();
        }
    }
    Ok(())
}

fn truncated() -> io::Result<()> {
    eprintln!("tprs: output truncated at --budget");
    Ok(())
}
