//! Rust items and associated declarations.
use super::declarations::{child, field, header, make, text};
use super::{
    declarations::{self, Language},
    ExtractResult,
};
use crate::extract::outline::Declaration;
use regex::Regex;
use std::sync::LazyLock;
use tree_sitter::Node;

pub fn extract(content: &str, _syntax: bool) -> ExtractResult {
    Ok(declarations::extract(Language::Rust, content)?.labels(Default::default(), true))
}

/// Port of legacy `remove_c_comments` (note: `/* */` only on one line).
static C_COMMENT_RE: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"(?m)(\s)*//.*(\s*,\s*|\s*\))?$|\s*/\*.*?\*/").unwrap());

pub fn strip_c_comments(content: &str) -> String {
    C_COMMENT_RE.replace_all(content, "").into_owned()
}

/// Port of rich's `escape` (legacy applied it to enum components containing
/// attribute "decorators" when syntax highlighting was off).
static ESCAPE_RE: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r"(\\*)(\[[a-z#/@][^\[]*?\])").unwrap());

pub fn rich_escape(markup: &str) -> String {
    let escaped = ESCAPE_RE.replace_all(markup, |caps: &regex::Captures<'_>| {
        format!("{0}{0}\\{1}", &caps[1], &caps[2])
    });
    let escaped = escaped.into_owned();
    if escaped.ends_with('\\') && !escaped.ends_with("\\\\") {
        format!("{escaped}\\")
    } else {
        escaped
    }
}

pub(super) fn declaration(n: Node, s: &str, owner: Option<&Declaration>) -> Option<Declaration> {
    let kind = match n.kind() {
        "function_item" | "function_signature_item" => "fn",
        "struct_item" => "struct",
        "enum_item" => "enum",
        "enum_variant" => "variant",
        "union_item" => "union",
        "field_declaration" => "field",
        "trait_item" => "trait",
        "mod_item" => "mod",
        "impl_item" => "impl",
        "associated_type" | "type_item" => "type",
        "const_item" => "const",
        "static_item" => "static",
        "macro_definition" => "macro",
        "use_declaration" if child(n, "visibility_modifier").is_some() => "use",
        "foreign_mod_item" => "extern",
        _ => return None,
    };
    let mut body = n.child_by_field_name("body");
    if matches!(kind, "static" | "const") {
        body = child(n, "=");
    }
    if kind == "macro" {
        body = child(n, "{")
            .or_else(|| child(n, "("))
            .or_else(|| child(n, "["));
    }
    if matches!(kind, "struct" | "variant")
        && body.is_some_and(|b| b.kind() == "ordered_field_declaration_list")
    {
        body = None;
    }
    let signature = header(n, s, body);
    let impl_name;
    let name = match kind {
        "impl" => {
            let ty = field(n, "type", s)?;
            impl_name = if let Some(trait_name) = field(n, "trait", s) {
                format!("{trait_name} for {ty}")
            } else {
                ty.to_owned()
            };
            &impl_name
        }
        "use" => field(n, "argument", s)?,
        "extern" => field(n, "abi", s).unwrap_or("extern"),
        _ => field(n, "name", s)?,
    };
    let exported_macro = kind == "macro"
        && std::iter::successors(n.prev_named_sibling(), |x| x.prev_named_sibling())
            .take_while(|a| {
                matches!(
                    a.kind(),
                    "attribute_item" | "line_comment" | "block_comment"
                )
            })
            .any(|a| a.kind() == "attribute_item" && text(a, s).contains("macro_export"));
    let inherited = owner.is_some_and(|p| {
        matches!(p.kind.as_str(), "trait" | "enum" | "variant")
            || (p.kind == "impl" && p.name.contains(" for "))
    });
    let public = exported_macro
        || (owner.is_none_or(|p| p.public)
            && (matches!(kind, "impl" | "extern")
                || inherited
                || child(n, "visibility_modifier").is_some_and(|v| text(v, s) == "pub")));
    let mut d = make(n, kind, name, signature, public);
    if child(n, "unsafe").is_some()
        || child(n, "function_modifiers").is_some_and(|m| child(m, "unsafe").is_some())
    {
        d.trust.push("unsafe".into());
    }
    if kind == "extern" {
        d.trust.push("extern".into());
    }
    Some(d)
}

/// Resolve only unqualified names in the same lexical scope. Cross-file
/// items and re-exports need compiler name resolution. A second pass also
/// covers types declared below their impls.
pub(super) fn refine_visibility(items: &mut [Declaration]) {
    use std::collections::HashSet;
    let private: HashSet<_> = items
        .iter()
        .filter(|d| {
            !d.public
                && matches!(
                    d.kind.as_str(),
                    "struct" | "enum" | "union" | "trait" | "type"
                )
        })
        .map(|d| (d.parent, d.name.as_str()))
        .collect();
    let mut hidden = vec![false; items.len()];
    let mut has_api = vec![false; items.len()];
    for (i, d) in items.iter().enumerate() {
        let hidden_type = d.kind == "impl"
            && d.name.split(" for ").any(|part| {
                let base = part.split('<').next().unwrap_or_default().trim();
                private.contains(&(d.parent, base))
            });
        hidden[i] = hidden_type || d.parent.is_some_and(|p| hidden[p]);
        if d.public && !hidden[i] {
            if let Some(parent) = d.parent {
                has_api[parent] = true;
            }
        }
    }
    for (i, d) in items.iter_mut().enumerate() {
        d.public &= !hidden[i] && (d.kind != "impl" || has_api[i]);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn visibility_accounts_for_later_types_and_lexical_scope() {
        let src = r#"
            impl<T> Private<T> { pub fn hidden(&self) {} }
            struct Private<T>(T);
            pub struct Visible;
            impl Visible { fn helper() {} }
            trait Internal { fn hidden(&self); }
            impl Internal for Visible { fn hidden(&self) {} }
            pub mod nested {
                pub struct Private;
                impl Private { pub fn shown() {} }
            }
        "#;
        let mut data = declarations::extract(Language::Rust, src).unwrap();
        data.filter(crate::extract::outline::Options {
            public: true,
            ..Default::default()
        });
        assert_eq!(
            data.declarations
                .iter()
                .map(|d| d.name.as_str())
                .collect::<Vec<_>>(),
            ["Visible", "nested", "Private", "Private", "shown"]
        );
    }

    #[test]
    fn basic_fn() {
        let content = "fn add(x1: i64, x2: i64) -> i64 {\n    x1 + x2\n}\n";
        assert_eq!(
            extract(content, false).unwrap(),
            vec!["fn add(x1: i64, x2: i64) -> i64"]
        );
    }

    #[test]
    fn impl_and_method() {
        let content = "struct Point;\nimpl Point {\n    fn get_origin() -> Point {\n        Point\n    }\n}\n";
        assert_eq!(
            extract(content, false).unwrap(),
            vec!["struct Point", "impl Point", "  fn get_origin() -> Point"]
        );
    }

    #[test]
    fn escape_matches_rich() {
        assert_eq!(rich_escape("#[default]"), "#\\[default]");
        assert_eq!(rich_escape("[Topic]"), "[Topic]"); // uppercase: untouched
    }
}
