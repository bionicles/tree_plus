//! Python declarations and decorator ranges.
use super::declarations::{before_value, child, field, header, make, text, wrapper, Exports};
use super::{
    declarations::{self, Language},
    ExtractResult,
};
use crate::extract::outline::Declaration;
use tree_sitter::Node;

pub fn extract(content: &str) -> ExtractResult {
    Ok(declarations::extract(Language::Python, content)?.labels(Default::default(), true))
}

pub(super) fn declaration(
    n: Node,
    s: &str,
    owner: Option<&Declaration>,
    exports: &Exports,
) -> Option<Declaration> {
    if owner.is_none() && matches!(n.kind(), "aliased_import" | "dotted_name") {
        let parent = n.parent()?;
        if !matches!(parent.kind(), "import_statement" | "import_from_statement")
            || parent.child_by_field_name("module_name") == Some(n)
        {
            return None;
        }
        let alias = field(n, "alias", s);
        let name = alias.unwrap_or_else(|| text(n, s));
        if exports.names.contains(name)
            || (!exports.explicit_all && alias.is_some() && alias == field(n, "name", s))
        {
            let sig = if let Some(module) = field(parent, "module_name", s) {
                format!("from {module} import {}", text(n, s))
            } else {
                format!("import {}", text(n, s))
            };
            return Some(make(n, "export", name, sig, true));
        }
        return None;
    }
    if !matches!(
        n.kind(),
        "function_definition" | "class_definition" | "type_alias_statement" | "assignment"
    ) {
        return None;
    }
    let outer = wrapper(n, "decorated_definition");
    let (kind, name, signature) = match n.kind() {
        "function_definition" | "class_definition" => {
            let kind = if n.kind() == "function_definition" {
                if outer
                    .named_children(&mut outer.walk())
                    .any(|a| a.kind() == "decorator" && text(a, s).starts_with("@triton.jit"))
                {
                    "kernel"
                } else {
                    "def"
                }
            } else {
                "class"
            };
            (kind, field(n, "name", s)?, header(outer, s, child(n, ":")))
        }
        "type_alias_statement" => {
            let left = field(n, "left", s)?;
            ("type", left.split('[').next()?, text(n, s).into())
        }
        "assignment" if owner.is_none_or(|p| p.kind == "class") => {
            let left = n.child_by_field_name("left")?;
            if left.kind() != "identifier" {
                return None;
            }
            let name = text(left, s);
            let kind = if name == "__version__" || name == "__all__" {
                "metadata"
            } else if n
                .child_by_field_name("right")
                .and_then(|v| field(v, "function", s))
                .is_some_and(|f| {
                    matches!(
                        f.rsplit('.').next(),
                        Some("TypeVar" | "ParamSpec" | "TypeVarTuple" | "NewType")
                    )
                })
                || field(n, "type", s).is_some_and(|t| t.ends_with("TypeAlias"))
            {
                "type"
            } else if n
                .child_by_field_name("right")
                .is_some_and(|v| v.kind() == "lambda")
            {
                "lambda"
            } else if n.child_by_field_name("type").is_some() {
                "field"
            } else if name.chars().any(char::is_uppercase) && !name.chars().any(char::is_lowercase)
            {
                "const"
            } else {
                return None;
            };
            let sig = match kind {
                "type" | "metadata" => text(n, s).into(),
                "lambda" => header(n, s, child(n.child_by_field_name("right")?, ":")),
                _ => before_value(n, s),
            };
            (kind, name, sig)
        }
        _ => return None,
    };
    let public = if owner.is_none() && exports.explicit_all {
        exports.names.contains(name)
    } else {
        owner.is_none_or(|p| p.public && p.kind == "class")
            && (!name.starts_with('_')
                || (owner.is_some() && name.starts_with("__") && name.ends_with("__")))
    };
    let mut d = make(outer, kind, name, signature, public);
    // A Python suite can absorb trailing indented comments. CPython ends
    // the declaration at the last token of the last statement.
    let mut last = n;
    while let Some(next) = (0..last.child_count())
        .rev()
        .filter_map(|i| last.child(i))
        .find(|c| !c.is_extra() && !c.is_missing())
    {
        last = next;
    }
    d.end_line = last.end_position().row + 1;
    Some(d)
}
