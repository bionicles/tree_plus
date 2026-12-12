use super::declarations::*;
use crate::extract::outline::Declaration;
use tree_sitter::Node;

pub(super) fn declaration(
    n: Node,
    s: &str,
    parent: Option<&Declaration>,
    siblings: &mut Vec<Declaration>,
) -> Option<Declaration> {
    let named = || field(n, "name", s);
    let (kind, name) = match n.kind() {
        "class_declaration" | "protocol_declaration" => {
            (field(n, "declaration_kind", s)?, named()?)
        }
        "function_declaration" | "protocol_function_declaration" => ("func", named()?),
        "init_declaration" => ("init", "init"),
        "deinit_declaration" => ("deinit", "deinit"),
        "subscript_declaration" => ("subscript", "subscript"),
        "typealias_declaration" => ("typealias", named()?),
        "associatedtype_declaration" => ("associatedtype", named()?),
        "property_declaration" => ("property", ""),
        "protocol_property_declaration" => {
            let pattern = child(n, "pattern")?;
            ("property", text(child(pattern, "simple_identifier")?, s))
        }
        "enum_entry" => {
            for id in n.children_by_field_name("name", &mut n.walk()) {
                let name = text(id, s);
                let end = id
                    .next_named_sibling()
                    .filter(|c| c.kind() == "enum_type_parameters")
                    .unwrap_or(id);
                siblings.push(make(
                    n,
                    "case",
                    name,
                    format!("case {}", &s[id.start_byte()..end.end_byte()]),
                    parent.is_some_and(|p| p.public),
                ));
            }
            return None;
        }
        _ => return None,
    };
    let access = child(n, "modifiers")
        .and_then(|m| {
            m.named_children(&mut m.walk())
                .find(|c| c.kind() == "visibility_modifier" && !text(*c, s).ends_with("(set)"))
        })
        .map(|m| text(m, s));
    let implicit =
        parent.is_some_and(|p| matches!(p.kind.as_str(), "protocol" | "extension") && p.public);
    let public = access.map_or(implicit, |v| matches!(v, "public" | "open"))
        && parent.is_none_or(|p| p.public || p.kind == "extension");
    if n.kind() == "property_declaration" {
        let prefix = &s[n.start_byte()..child(n, "pattern")?.start_byte()];
        for pattern in n
            .named_children(&mut n.walk())
            .filter(|p| p.kind() == "pattern")
        {
            if let Some(id) = child(pattern, "simple_identifier") {
                let end = pattern
                    .next_named_sibling()
                    .filter(|c| c.kind() == "type_annotation")
                    .unwrap_or(pattern);
                let signature = format!("{prefix}{}", &s[pattern.start_byte()..end.end_byte()]);
                siblings.push(make(n, kind, text(id, s), signature, public));
            }
        }
        return None;
    }
    let body = n
        .child_by_field_name("body")
        .or_else(|| child(n, "computed_property"));
    Some(make(n, kind, name, header(n, s, body), public))
}

// Keep the receiver context of explicitly exported extension members.
pub(super) fn retain_extensions(items: &mut [Declaration]) {
    for i in 0..items.len() {
        if let Some(parent) = items[i].parent {
            if items[i].public && items[parent].kind == "extension" {
                items[parent].public = true;
            }
        }
    }
}
