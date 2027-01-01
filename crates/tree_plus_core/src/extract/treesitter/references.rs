//! Syntactic reference candidates. Name binding remains a caller concern.
use super::{node_text, parse, walk_tree};
use std::collections::HashSet;
use tree_sitter::Node;

/// Walk from a call through receivers and generic arguments to its final name.
fn called_name(node: Node<'_>) -> Option<Node<'_>> {
    let mut target = match node.kind() {
        "call_expression" | "call" | "invocation_expression" => {
            node.child_by_field_name("function")?
        }
        "method_invocation" => node.child_by_field_name("name")?,
        "new_expression" => node.child_by_field_name("constructor")?,
        "object_creation_expression" => node.child_by_field_name("type")?,
        _ => return None,
    };
    loop {
        let field = match target.kind() {
            "identifier" | "property_identifier" | "field_identifier" | "type_identifier" => {
                return Some(target)
            }
            "member_expression" => "property",
            "field_expression" | "selector_expression" => "field",
            "attribute" => "attribute",
            "generic_function" => "function",
            "qualified_identifier"
            | "scoped_identifier"
            | "member_access_expression"
            | "template_function"
            | "template_method" => "name",
            "parenthesized_expression" | "generic_name" => {
                target = target.named_child(0)?;
                continue;
            }
            _ => return None,
        };
        target = target.child_by_field_name(field)?;
    }
}

/// Return false when there is no suitable grammar. Traverse in source order
/// so callers can attach the innermost declaration without storing a token list.
pub fn identifiers<'a>(
    language: &str,
    source: &'a str,
    mut visit: impl FnMut(usize, &'a str, bool),
) -> bool {
    let grammar = match language {
        "rust" => tree_sitter_rust::LANGUAGE,
        "python" => tree_sitter_python::LANGUAGE,
        "typescript" => tree_sitter_typescript::LANGUAGE_TYPESCRIPT,
        "tsx" => tree_sitter_typescript::LANGUAGE_TSX,
        "javascript" => tree_sitter_javascript::LANGUAGE,
        "go" => tree_sitter_go::LANGUAGE,
        "java" => tree_sitter_java::LANGUAGE,
        "csharp" => tree_sitter_c_sharp::LANGUAGE,
        "c" => tree_sitter_c::LANGUAGE,
        "cpp" | "cuda" => tree_sitter_cpp::LANGUAGE,
        _ => return false,
    };
    let Ok(tree) = parse(source, &grammar.into()) else {
        return false;
    };
    let mut targets = HashSet::new();
    walk_tree(&tree, |n| {
        if let Some(target) = called_name(n) {
            targets.insert(target.id());
        }
        if matches!(
            n.kind(),
            "identifier"
                | "property_identifier"
                | "field_identifier"
                | "type_identifier"
                | "shorthand_property_identifier"
                | "namespace_identifier"
        ) {
            visit(
                n.start_position().row + 1,
                node_text(n, source),
                targets.remove(&n.id()),
            );
        }
    });
    true
}
