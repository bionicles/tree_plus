//! TypeScript, TSX, JavaScript and JSX declarations.
use super::declarations::{before_value, child, field, header, make, text, wrapper, Exports};
use super::{
    declarations::{self, Language},
    ExtractResult,
};
use crate::extract::outline::Declaration;
use tree_sitter::Node;

pub fn extract(content: &str, tsx: bool) -> ExtractResult {
    Ok(declarations::extract(
        if tsx {
            Language::Tsx
        } else {
            Language::TypeScript
        },
        content,
    )?
    .labels(Default::default(), true))
}

/// Recognize component wrappers without treating every callback passed to
/// a function (map, filter, tests, timers) as a declaration.
fn wrapped_component<'a>(mut value: Node<'a>, source: &str) -> Option<Node<'a>> {
    while value.kind() == "call_expression" {
        if !matches!(
            field(value, "function", source)?.rsplit('.').next()?,
            "memo" | "forwardRef"
        ) {
            return None;
        }
        value = value.child_by_field_name("arguments")?.named_child(0)?;
    }
    matches!(value.kind(), "arrow_function" | "function_expression").then_some(value)
}

pub(super) fn declaration(
    n: Node,
    s: &str,
    owner: Option<&Declaration>,
    exports: &Exports,
) -> Option<Declaration> {
    if let Some(owner) = owner.filter(|p| p.kind == "enum") {
        if matches!(
            n.kind(),
            "property_identifier" | "enum_assignment" | "string"
        ) && n.parent()?.kind() == "enum_body"
        {
            let name = field(n, "name", s).unwrap_or_else(|| text(n, s));
            return Some(make(n, "variant", name, before_value(n, s), owner.public));
        }
    }
    // Parent lookup in tree-sitter can cost O(depth). Avoid doing it for
    // expression subtrees, particularly large nested arrays and JSX.
    if !matches!(
        n.kind(),
        "function_declaration"
            | "generator_function_declaration"
            | "function_signature"
            | "abstract_class_declaration"
            | "class_declaration"
            | "class"
            | "function_expression"
            | "generator_function"
            | "arrow_function"
            | "interface_declaration"
            | "enum_declaration"
            | "type_alias_declaration"
            | "internal_module"
            | "module"
            | "method_definition"
            | "abstract_method_signature"
            | "method_signature"
            | "property_signature"
            | "call_signature"
            | "construct_signature"
            | "export_statement"
            | "assignment_expression"
            | "variable_declarator"
            | "public_field_definition"
            | "field_definition"
            | "pair"
    ) {
        return None;
    }
    if n.kind() == "export_statement" {
        if let Some(call) = n
            .child_by_field_name("value")
            .filter(|v| v.kind() == "call_expression")
        {
            if let Some(component) = wrapped_component(call, s) {
                let name = field(component, "name", s).unwrap_or("default");
                return Some(make(
                    n,
                    "component",
                    name,
                    header(n, s, component.child_by_field_name("body")),
                    true,
                ));
            }
            return Some(make(n, "export", "default", "export default".into(), true));
        }
    }
    let binding = n.kind() == "variable_declarator";
    let base = if binding { n.parent()? } else { n };
    let ambient = wrapper(base, "ambient_declaration");
    let outer = wrapper(ambient, "export_statement");
    let mut exported = outer.kind() == "export_statement"
        || (!exports.module && ambient.kind() == "ambient_declaration");
    let body = n.child_by_field_name("body");
    let mut name = field(n, "name", s).or_else(|| field(n, "property", s));
    let mut signature = None;
    let mut range = outer;
    let kind = match n.kind() {
        "function_declaration" | "generator_function_declaration" | "function_signature" => {
            "function"
        }
        "abstract_class_declaration" | "class_declaration" => "class",
        "class" | "function_expression" | "generator_function" | "arrow_function" if exported => {
            name = Some("default");
            if n.kind() == "class" {
                "class"
            } else {
                "function"
            }
        }
        "interface_declaration" => "interface",
        "enum_declaration" => "enum",
        "type_alias_declaration" => "type",
        "internal_module" | "module" => "namespace",
        "method_definition" | "abstract_method_signature" | "method_signature" => "method",
        "property_signature" if owner.is_some() => "property",
        "call_signature" | "construct_signature" if owner.is_some() => {
            name = Some(if n.kind() == "call_signature" {
                "call"
            } else {
                "new"
            });
            "signature"
        }
        "export_statement"
            if n.child_by_field_name("value")
                .is_some_and(|v| v.kind() == "object") =>
        {
            name = Some("default");
            signature = Some("export default".into());
            "object"
        }
        "export_statement"
            if n.child_by_field_name("declaration").is_none()
                && n.child_by_field_name("value")
                    .is_none_or(|v| matches!(v.kind(), "identifier" | "member_expression")) =>
        {
            name = Some(
                text(n, s)
                    .trim_start_matches("export ")
                    .trim_end_matches(';'),
            );
            "export"
        }
        "assignment_expression"
        | "variable_declarator"
        | "public_field_definition"
        | "field_definition"
        | "pair" => {
            let assignment = n.kind() == "assignment_expression";
            if assignment {
                let left = field(n, "left", s)?;
                if !(left == "module.exports"
                    || left.starts_with("module.exports.")
                    || left.starts_with("exports."))
                {
                    return None;
                }
                exported = true;
                name = Some(left);
            }
            if n.kind() == "pair" {
                name = field(n, "key", s);
            }
            let value = n.child_by_field_name(if assignment { "right" } else { "value" });
            let start = if binding { n } else { outer };
            let component = value
                .filter(|v| v.kind() == "call_expression")
                .and_then(|v| wrapped_component(v, s));
            let mut sig = if let Some(inner) = component {
                header(start, s, inner.child_by_field_name("body"))
            } else {
                before_value(start, s)
            };
            if binding {
                let prefix = &s[outer.start_byte()..base.named_child(0)?.start_byte()];
                sig = format!("{prefix}{sig}");
                range = n;
            }
            let kind = match value.map(|v| v.kind()) {
                _ if component.is_some() => "component",
                Some("arrow_function" | "function_expression" | "generator_function" | "class") => {
                    let v = value?;
                    sig = header(start, s, v.child_by_field_name("body"));
                    if binding {
                        sig = format!(
                            "{}{sig}",
                            &s[outer.start_byte()..base.named_child(0)?.start_byte()]
                        );
                    }
                    if v.child_by_field_name("body").is_some_and(|b| {
                        matches!(b.kind(), "jsx_element" | "jsx_self_closing_element")
                    }) {
                        "component"
                    } else if v.kind() == "class" {
                        "class"
                    } else {
                        "function"
                    }
                }
                Some("object") if n.kind() != "pair" && (!binding || owner.is_none()) => "object",
                _ if n.kind() == "pair" => return None,
                _ if binding && owner.is_some_and(|p| p.kind != "namespace") => return None,
                _ if binding
                    && owner.is_none()
                    && !matches!(
                        outer.parent()?.kind(),
                        "program" | "module" | "internal_module"
                    ) =>
                {
                    return None
                }
                _ if binding => field(base, "kind", s).unwrap_or("var"),
                _ if assignment => "export",
                _ => "field",
            };
            signature = Some(sig);
            kind
        }
        _ => return None,
    };
    let name = name.unwrap_or("default");
    let private = name.starts_with('#')
        || child(n, "accessibility_modifier")
            .is_some_and(|m| matches!(text(m, s), "private" | "protected"));
    let exported = exported || exports.names.contains(name);
    let public = !private
        && owner.map_or(exported, |p| {
            p.public
                && matches!(
                    p.kind.as_str(),
                    "class" | "interface" | "type" | "object" | "enum" | "namespace"
                )
        });
    let mut sig = signature.unwrap_or_else(|| header(outer, s, body));
    let mut d = make(range, kind, name, String::new(), public);
    if binding && base.named_child(0) == Some(n) {
        d.start_line = outer.start_position().row + 1;
    }
    if kind == "method" {
        let mut first = n;
        while let Some(prev) = first
            .prev_named_sibling()
            .filter(|x| x.kind() == "decorator")
        {
            first = prev;
        }
        d.start_line = first.start_position().row + 1;
        sig.insert_str(0, &s[first.start_byte()..n.start_byte()]);
    }
    d.signature = sig;
    Some(d)
}
#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn class_with_methods() {
        let content = "export class AppComponent {\n  constructor(private http: HttpClient) {}\n  checkSession() {}\n  async goToEvent(event_id: string) {}\n}\n";
        assert_eq!(
            extract(content, false).unwrap(),
            vec![
                "export class AppComponent",
                "  constructor(private http: HttpClient)",
                "  checkSession()",
                "  async goToEvent(event_id: string)",
            ]
        );
    }

    #[test]
    fn arrows_and_functions() {
        let content = "const arrow = (a: String, b: Number) => {\n  return a;\n};\nfunction tsFunction() {\n}\n";
        assert_eq!(
            extract(content, false).unwrap(),
            vec![
                "const arrow = (a: String, b: Number) =>",
                "function tsFunction()"
            ]
        );
    }

    #[test]
    fn object_scope() {
        let content =
            "const myObject = {\n  myMethod: function (stuff) {\n    return stuff;\n  },\n};\n";
        assert_eq!(
            extract(content, false).unwrap(),
            vec!["const myObject", "  myMethod: function (stuff)"]
        );
    }
}
