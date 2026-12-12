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
        "class_declaration" => "class",
        "record_declaration" => "record",
        "enum_declaration" => "enum",
        "enum_constant" => "case",
        "annotation_type_declaration" => "@interface",
        "interface_declaration" => "interface",
        "method_declaration" | "annotation_type_element_declaration" => "method",
        "constructor_declaration" | "compact_constructor_declaration" => "constructor",
        "field_declaration" | "constant_declaration" => "field",
        _ => return None,
    };
    let modifiers = child(n, "modifiers");
    let has = |key| modifiers.is_some_and(|m| child(m, key).is_some());
    let implicit = parent.is_some_and(|p| matches!(p.kind.as_str(), "interface" | "@interface"))
        || kind == "case";
    let public = parent.is_none_or(|p| p.public)
        && (has("public") || implicit && !has("private") && !has("protected"));
    if kind == "field" {
        let mut cursor = n.walk();
        let mut ids = n
            .children_by_field_name("declarator", &mut cursor)
            .peekable();
        let prefix = &s[n.start_byte()..ids.peek()?.start_byte()];
        for id in ids {
            if let Some(name) = field(id, "name", s) {
                siblings.push(make(
                    n,
                    kind,
                    name,
                    format!("{prefix}{}", before_value(id, s)),
                    public,
                ));
            }
        }
        return None;
    }
    let name = field(n, "name", s)?;
    let sig = if kind == "case" {
        name.into()
    } else {
        header(n, s, n.child_by_field_name("body"))
    };
    Some(make(n, kind, name, sig, public))
}
