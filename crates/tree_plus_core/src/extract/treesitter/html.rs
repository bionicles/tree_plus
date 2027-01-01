use super::declarations::*;
use crate::extract::outline::Declaration;
use tree_sitter::Node;

pub(super) fn declaration(n: Node, source: &str) -> Option<Declaration> {
    if n.kind() != "element" {
        return None;
    }
    let tag = child(n, "start_tag").or_else(|| child(n, "self_closing_tag"))?;
    let name = text(child(tag, "tag_name")?, source).to_ascii_lowercase();
    let (kind, label) = match name.as_str() {
        "title" | "h1" | "h2" | "h3" | "h4" | "h5" | "h6" => {
            let mut parts = Vec::new();
            let mut stack = vec![n];
            while let Some(node) = stack.pop() {
                match node.kind() {
                    "text" | "entity" => parts.push(text(node, source)),
                    "element" => {
                        let base = stack.len();
                        stack.extend(node.named_children(&mut node.walk()));
                        stack[base..].reverse();
                    }
                    _ => {}
                }
            }
            (
                "heading",
                parts
                    .join(" ")
                    .split_whitespace()
                    .collect::<Vec<_>>()
                    .join(" "),
            )
        }
        "form" | "main" | "nav" | "section" | "article" | "header" | "footer" | "aside"
        | "template" => {
            let mut cursor = tag.walk();
            let attr = tag.named_children(&mut cursor).find(|a| {
                child(*a, "attribute_name").is_some_and(|key| {
                    matches!(
                        text(key, source).to_ascii_lowercase().as_str(),
                        "name" | "id"
                    )
                })
            })?;
            let val =
                child(attr, "quoted_attribute_value").or_else(|| child(attr, "attribute_value"))?;
            (
                "landmark",
                text(val, source).trim_matches(['\'', '"']).to_string(),
            )
        }
        _ => return None,
    };
    (!label.is_empty()).then(|| make(n, kind, &label, format!("{kind} {label}"), true))
}
