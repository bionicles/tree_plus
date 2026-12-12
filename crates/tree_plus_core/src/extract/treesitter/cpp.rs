//! C++ declarations and access control for the source map.
use super::{declarations::*, parse, ExtractError};
use crate::extract::outline::{Declaration, Outline};
use tree_sitter::Node;

fn name_of(mut n: Node) -> Option<Node> {
    loop {
        if matches!(
            n.kind(),
            "identifier"
                | "field_identifier"
                | "type_identifier"
                | "qualified_identifier"
                | "operator_name"
                | "destructor_name"
                | "template_function"
        ) {
            return Some(n);
        }
        n = n.child_by_field_name("declarator").or_else(|| {
            if n.kind() == "parenthesized_declarator" {
                n.named_child(0)
            } else {
                None
            }
        })?;
    }
}

pub fn extract(s: &str, no_macros: bool) -> Result<Outline, ExtractError> {
    let tree = parse(s, &tree_sitter_cpp::LANGUAGE.into())?;
    let root = tree.root_node();
    let mut out = Outline {
        language: "cpp".into(),
        recovered: root.has_error(),
        error_line: super::error_line(root),
        ..Default::default()
    };
    let mut stack = vec![(root, None::<usize>, true, None::<Node>)];
    while let Some((n, parent, public, template)) = stack.pop() {
        let outer = template.unwrap_or(n);
        let mut body = n.child_by_field_name("body");
        let mut owner = parent;
        let mut visible = public;
        let mut wrapper = None;
        let kind = match n.kind() {
            "translation_unit"
            | "declaration_list"
            | "field_declaration_list"
            | "enumerator_list"
            | "preproc_if"
            | "preproc_ifdef"
            | "preproc_else"
            | "preproc_elif"
            | "linkage_specification"
            | "ERROR" => "",
            "template_declaration" => {
                wrapper = Some(outer);
                ""
            }
            "namespace_definition" => "namespace",
            "class_specifier" => "class",
            "struct_specifier" => "struct",
            "union_specifier" => "union",
            "enum_specifier" => "enum",
            "enumerator" => "variant",
            "alias_declaration" => "using",
            "type_definition" => {
                body = n
                    .child_by_field_name("type")
                    .and_then(|t| t.child_by_field_name("body"));
                "typedef"
            }
            "preproc_include" => {
                super::imports::include(n, s, &mut out.imports);
                continue;
            }
            "preproc_def" | "preproc_function_def" if !no_macros => "macro",
            "function_definition" | "declaration" | "field_declaration" => {
                if let Some(ty) = n
                    .child_by_field_name("type")
                    .filter(|c| c.child_by_field_name("body").is_some())
                {
                    stack.push((ty, parent, public, template));
                    continue;
                }
                let mut cursor = n.walk();
                let mut ids = n
                    .children_by_field_name("declarator", &mut cursor)
                    .peekable();
                let Some(first) = ids.peek() else { continue };
                let prefix = &s[outer.start_byte()..first.start_byte()];
                for id in ids {
                    let Some(name) = name_of(id) else { continue };
                    let mut part = id;
                    let mut function = n.kind() == "function_definition";
                    while let Some(inner) = part.child_by_field_name("declarator") {
                        function |= part.kind() == "function_declarator"
                            && inner.kind() != "parenthesized_declarator";
                        part = inner;
                    }
                    let member = parent.is_some_and(|p| {
                        matches!(
                            out.declarations[p].kind.as_str(),
                            "class" | "struct" | "union"
                        )
                    });
                    let kind = match (function, member) {
                        (true, true) => "method",
                        (true, false) => "function",
                        (false, true) => "field",
                        _ => "variable",
                    };
                    let sig = if function {
                        header(outer, s, child(n, "field_initializer_list").or(body))
                    } else {
                        format!("{prefix}{}", before_value(id, s))
                    };
                    let mut d = make(
                        outer,
                        kind,
                        text(name, s),
                        sig,
                        public && (member || !prefix.split_whitespace().any(|w| w == "static")),
                    );
                    d.parent = parent;
                    out.declarations.push(d);
                }
                continue;
            }
            _ => continue,
        };
        if !kind.is_empty() {
            let name = field(n, "name", s)
                .or_else(|| name_of(n).map(|v| text(v, s)))
                .unwrap_or("(anonymous)");
            visible &= kind != "namespace" || name != "(anonymous)";
            let sig = if kind == "macro" {
                format!("#define {name}{}", field(n, "parameters", s).unwrap_or(""))
            } else if kind == "typedef" && body.is_some() {
                format!("{} … {name}", header(outer, s, body))
            } else {
                header(outer, s, body)
            };
            let mut d: Declaration = make(outer, kind, name, sig, visible);
            d.parent = parent;
            owner = Some(out.declarations.len());
            out.declarations.push(d);
            if body.is_none() {
                continue;
            }
        } else if n.kind() != "linkage_specification" {
            body = None
        }
        let container = body.unwrap_or(n);
        let mut access = kind != "class";
        let at = stack.len();
        for c in container.named_children(&mut container.walk()) {
            if c.kind() == "access_specifier" {
                access = text(c, s) == "public";
                continue;
            }
            stack.push((c, owner, visible && access, wrapper));
        }
        stack[at..].reverse();
    }
    Ok(out)
}
