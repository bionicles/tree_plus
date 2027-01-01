use super::declarations::*;
use crate::extract::outline::Declaration;
use tree_sitter::Node;

pub(super) fn declaration(
    n: Node,
    s: &str,
    parent: Option<&Declaration>,
    siblings: &mut Vec<Declaration>,
) -> Option<Declaration> {
    let kind = match n.kind() {
        "namespace_declaration" | "file_scoped_namespace_declaration" => "namespace",
        "class_declaration" => "class",
        "interface_declaration" => "interface",
        "enum_declaration" => "enum",
        "enum_member_declaration" => "case",
        "struct_declaration" => "struct",
        "record_declaration" => "record",
        "delegate_declaration" => "delegate",
        "method_declaration" | "local_function_statement" => "method",
        "constructor_declaration" => "constructor",
        "property_declaration" => "property",
        "event_declaration" | "event_field_declaration" => "event",
        "field_declaration" => "field",
        "operator_declaration" => "operator",
        "indexer_declaration" => "indexer",
        _ => return None,
    };
    let mut visible = kind == "namespace"
        || parent.is_some_and(|p| matches!(p.kind.as_str(), "interface" | "enum"));
    let mut test = false;
    for m in n.named_children(&mut n.walk()) {
        match m.kind() {
            "modifier" => match text(m, s) {
                "public" => visible = true,
                "internal" | "private" | "protected" | "file" => visible = false,
                _ => {}
            },
            "attribute_list" if kind == "method" => {
                test |= text(m, s)
                    .split(|ch: char| !ch.is_alphanumeric())
                    .any(|v| matches!(v, "Test" | "Fact" | "Theory" | "TestMethod" | "TestCase"))
            }
            _ => {}
        }
    }
    let public = visible && parent.is_none_or(|p| p.public);
    if let Some(vars) = child(n, "variable_declaration") {
        let prefix = &s[n.start_byte()..vars.start_byte()];
        let ty = field(vars, "type", s)?;
        for v in vars
            .named_children(&mut vars.walk())
            .filter(|v| v.kind() == "variable_declarator")
        {
            if let Some(name) = field(v, "name", s) {
                siblings.push(make(v, kind, name, format!("{prefix}{ty} {name}"), public));
            }
        }
        return None;
    }
    let name = match kind {
        "operator" => field(n, "operator", s)?,
        "indexer" => "this",
        _ => field(n, "name", s)?,
    };
    let body = n
        .child_by_field_name("body")
        .or_else(|| n.child_by_field_name("accessors"))
        .or_else(|| n.child_by_field_name("value"));
    let sig = if kind == "case" {
        name.into()
    } else {
        header(n, s, body)
    };
    let mut d = make(n, kind, name, sig, public);
    d.test = test;
    Some(d)
}
