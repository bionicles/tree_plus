//! Read dependency names from syntax nodes. No source code is evaluated.
use super::declarations::{child, field, text, Language};
use crate::extract::outline::Import;
use tree_sitter::Node;

fn push(n: Node, name: &str, out: &mut Vec<Import>) {
    let module = name.trim().trim_matches(['"', '\'', '`', '<', '>']);
    if module.is_empty() {
        return;
    }
    let end = n.end_position();
    out.push(Import {
        module: module.into(),
        start_line: n.start_position().row + 1,
        end_line: end.row + usize::from(end.column > 0),
        target: None,
    });
}

pub(super) fn include(n: Node, s: &str, out: &mut Vec<Import>) {
    if let Some(name) = field(n, "path", s) {
        push(n, name, out);
    }
}

pub(super) fn record(lang: Language, n: Node, s: &str, out: &mut Vec<Import>) {
    use Language::*;
    let module = match (lang, n.kind()) {
        (Rust, "use_declaration") => field(n, "argument", s),
        (Rust, "mod_item") if n.child_by_field_name("body").is_none() => field(n, "name", s),
        (Python, "import_from_statement") => {
            let module = field(n, "module_name", s);
            if let Some(dots) = module.filter(|m| m.chars().all(|c| c == '.')) {
                for item in n.children_by_field_name("name", &mut n.walk()) {
                    let name = field(item, "name", s).unwrap_or_else(|| text(item, s));
                    push(n, &format!("{dots}{name}"), out);
                }
                None
            } else {
                module
            }
        }
        (Python, "import_statement") => {
            for item in n.children_by_field_name("name", &mut n.walk()) {
                push(
                    n,
                    field(item, "name", s).unwrap_or_else(|| text(item, s)),
                    out,
                );
            }
            None
        }
        (JavaScript | TypeScript | Tsx, "import_statement" | "export_statement") => {
            field(n, "source", s)
        }
        (JavaScript | TypeScript | Tsx, "call_expression")
            if matches!(field(n, "function", s), Some("require" | "import")) =>
        {
            n.child_by_field_name("arguments")
                .and_then(|a| a.named_child(0))
                .filter(|x| x.kind() == "string")
                .map(|v| text(v, s))
        }
        (Go, "import_spec") => field(n, "path", s),
        (Java, "import_declaration")
        | (Kotlin, "import" | "import_header")
        | (Swift, "import_declaration") => text(n, s)
            .split_whitespace()
            .skip_while(|w| *w != "import")
            .nth(1)
            .and_then(|word| {
                let name = if matches!(
                    word,
                    "static"
                        | "class"
                        | "struct"
                        | "func"
                        | "enum"
                        | "protocol"
                        | "typealias"
                        | "let"
                        | "var"
                ) {
                    text(n, s).split_whitespace().nth(2)?
                } else {
                    word
                };
                Some(name.trim_end_matches(';'))
            }),
        (Shell, "command") if matches!(field(n, "name", s), Some("source" | ".")) => n
            .child_by_field_name("argument")
            .filter(|a| {
                matches!(a.kind(), "word" | "raw_string" | "string")
                    && child(*a, "expansion").is_none()
                    && !text(*a, s).contains('$')
            })
            .map(|a| text(a, s)),
        _ => None,
    };
    if let Some(module) = module {
        push(n, module, out);
    }
}
