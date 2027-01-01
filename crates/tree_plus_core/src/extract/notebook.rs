//! Outline input cells only. Use the JSON source field's range for embedded
//! declarations because escaped code lines may share one physical file line.
use super::{
    outline::{Declaration, Outline},
    treesitter::{declarations, node_text, parse},
    ExtractError,
};
use tree_sitter::Node;

fn member<'a>(object: Node<'a>, key: &str, source: &str) -> Option<Node<'a>> {
    let mut cursor = object.walk();
    let pair = object.named_children(&mut cursor).find(|pair| {
        pair.child_by_field_name("key")
            .is_some_and(|k| node_text(k, source).trim_matches('"') == key)
    })?;
    pair.child_by_field_name("value")
}

pub(super) fn extract(source: &str, deps: bool) -> Result<Outline, ExtractError> {
    let tree = parse(source, &tree_sitter_json::LANGUAGE.into())?;
    let root = tree.root_node();
    let mut out = Outline {
        language: "jupyter".into(),
        recovered: root.has_error(),
        ..Default::default()
    };
    let Some(doc) = root.named_child(0) else {
        return Ok(out);
    };
    let Some(cells) = member(doc, "cells", source) else {
        return Ok(out);
    };
    let language = member(doc, "metadata", source)
        .and_then(|m| member(m, "language_info", source))
        .and_then(|info| member(info, "name", source))
        .map(|name| node_text(name, source).trim_matches('"'))
        .unwrap_or("python");
    let ext = match language {
        "python" | "python3" => ".py",
        "javascript" => ".js",
        "typescript" => ".ts",
        "rust" => ".rs",
        "bash" => ".sh",
        _ => "",
    };
    for (i, cell) in cells.named_children(&mut cells.walk()).enumerate() {
        let Some(src) = member(cell, "source", source) else {
            continue;
        };
        let Some(kind) = member(cell, "cell_type", source) else {
            continue;
        };
        let kind = node_text(kind, source).trim_matches('"');
        if !matches!(kind, "markdown" | "code") {
            continue;
        }
        let Ok(value) = serde_json::from_str::<serde_json::Value>(node_text(src, source)) else {
            continue;
        };
        let content = match value {
            serde_json::Value::Array(lines) => {
                lines.iter().filter_map(|l| l.as_str()).collect::<String>()
            }
            serde_json::Value::String(s) => s,
            _ => continue,
        };
        let name = if kind == "markdown" {
            let Some(title) = content.lines().find_map(|l| l.trim().strip_prefix('#')) else {
                continue;
            };
            title.trim_start_matches('#').trim().to_owned()
        } else {
            format!("cell {}", i + 1)
        };
        let start_line = src.start_position().row + 1;
        let end_line = src.end_position().row + 1;
        let parent = out.declarations.len();
        out.declarations.push(Declaration {
            kind: kind.into(),
            signature: name.clone(),
            name,
            start_line,
            end_line,
            public: true,
            ..Default::default()
        });
        if kind != "code" {
            continue;
        }
        if let Some(lang) = declarations::detect(ext, "", &content) {
            let map = declarations::extract_map(lang, &content, deps, true)?;
            out.recovered |= map.recovered;
            for mut d in map.declarations {
                d.start_line = start_line;
                d.end_line = end_line;
                d.parent = Some(d.parent.map_or(parent, |p| parent + 1 + p));
                out.declarations.push(d);
            }
            for mut import in map.imports {
                import.start_line = start_line;
                import.end_line = end_line;
                out.imports.push(import);
            }
        }
    }
    Ok(out)
}
