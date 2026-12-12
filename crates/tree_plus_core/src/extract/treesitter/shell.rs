//! Bash and POSIX shell outlines. Never execute source or emit assigned values.
use super::declarations::{field, header, make, text};
use crate::extract::outline::Declaration;
use tree_sitter::Node;

pub(super) fn declaration(n: Node, s: &str, owner: Option<&Declaration>) -> Option<Declaration> {
    let (kind, name, signature) = match n.kind() {
        "function_definition" => (
            "function",
            field(n, "name", s)?,
            header(n, s, n.child_by_field_name("body")),
        ),
        "variable_assignment"
            if n.parent()?.kind() == "declaration_command"
                && n.parent()?.child(0)?.kind() == "export" =>
        {
            let name = field(n, "name", s)?;
            ("export", name, format!("export {name}"))
        }
        "variable_name"
            if n.parent()?.kind() == "declaration_command"
                && n.parent()?.child(0)?.kind() == "export" =>
        {
            let name = text(n, s);
            ("export", name, format!("export {name}"))
        }
        "command" if owner.is_none() && matches!(field(n, "name", s), Some("source" | ".")) => {
            let name = field(n, "argument", s)?;
            return Some(make(n, "source", name, format!("source {name}"), false));
        }
        "command" if owner.is_none() && field(n, "name", s) == Some("main") => {
            return Some(make(n, "entry", "main", "main".into(), false));
        }
        "command" if field(n, "name", s) == Some("alias") => {
            let name = field(n, "argument", s)?.split_once('=')?.0;
            ("alias", name, format!("alias {name}"))
        }
        _ => return None,
    };
    Some(make(
        n,
        kind,
        name,
        signature,
        owner.is_none() && !name.starts_with('_'),
    ))
}
