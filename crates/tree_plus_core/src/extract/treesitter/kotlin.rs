use super::declarations::*;
use crate::extract::outline::Declaration;
use tree_sitter::Node;

pub(super) fn declaration(n: Node, s: &str, parent: Option<&Declaration>) -> Option<Declaration> {
    let ident = |node| child(node, "identifier").map(|id| text(id, s));
    let named = || field(n, "name", s).or_else(|| ident(n));
    let (kind, name) = match n.kind() {
        "class_declaration" => {
            let kind = if child(n, "interface").is_some() {
                "interface"
            } else if child(n, "enum_class_body").is_some() {
                "enum"
            } else {
                "class"
            };
            (kind, named()?)
        }
        "object_declaration" => ("object", named()?),
        "companion_object" => ("object", named().unwrap_or("Companion")),
        "enum_entry" => ("case", named()?),
        "function_declaration" => ("fun", named()?),
        "secondary_constructor" => ("constructor", "constructor"),
        "type_alias" => ("typealias", named()?),
        "property_declaration" => ("property", ident(child(n, "variable_declaration")?)?),
        "class_parameter" if child(n, "val").is_some() || child(n, "var").is_some() => {
            ("property", named()?)
        }
        _ => return None,
    };
    let private = child(n, "modifiers")
        .and_then(|m| child(m, "visibility_modifier"))
        .is_some_and(|m| matches!(text(m, s), "internal" | "protected" | "private"));
    let body = n.children(&mut n.walk()).find(|c| {
        matches!(
            c.kind(),
            "class_body"
                | "enum_class_body"
                | "function_body"
                | "block"
                | "getter"
                | "setter"
                | "property_delegate"
                | "constructor_delegation_call"
        ) || (c.kind() == "=" && kind == "property")
    });
    Some(make(
        n,
        kind,
        name,
        header(n, s, body),
        !private && parent.is_none_or(|p| p.public),
    ))
}

// On malformed input the Kotlin scanner can abandon the entire suffix
// after a top-level ERROR. Retry once with the offending line blanked,
// preserving byte and line offsets, and keep the recovery flag set.
pub(super) fn recover_tail(
    root: Node,
    s: &str,
) -> Result<Option<tree_sitter::Tree>, super::ExtractError> {
    let Some(last) = root
        .named_child_count()
        .checked_sub(1)
        .and_then(|i| root.named_child(i))
    else {
        return Ok(None);
    };
    if !last.is_error() {
        return Ok(None);
    }
    let end = last.end_byte();
    let Some((_, tail)) = s[end..].split_once('\n') else {
        return Ok(None);
    };
    if tail.trim().is_empty() {
        return Ok(None);
    }
    let start = s[..end].rfind('\n').map_or(0, |i| i + 1);
    let stop = s.len() - tail.len() - 1;
    let mut masked = s.to_owned();
    masked.replace_range(start..stop, &" ".repeat(stop - start));
    let retry = super::parse(&masked, &tree_sitter_kotlin_ng::LANGUAGE.into())?;
    Ok((retry.root_node().named_child_count() > root.named_child_count()).then_some(retry))
}
