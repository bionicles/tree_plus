use super::{declarations::*, ExtractResult};
use crate::extract::outline::Declaration;
use tree_sitter::Node;

pub fn extract(content: &str) -> ExtractResult {
    Ok(super::declarations::extract(Language::Go, content)?.labels(Default::default(), false))
}

fn exported(name: &str) -> bool {
    name.starts_with(char::is_uppercase)
}

pub(super) fn declaration(
    n: Node,
    s: &str,
    parent: Option<&Declaration>,
    siblings: &mut Vec<Declaration>,
) -> Option<Declaration> {
    let visible = parent.is_none_or(|p| p.public);
    match n.kind() {
        "type_spec" | "type_alias" => {
            let name = field(n, "name", s)?;
            let ty = n.child_by_field_name("type")?;
            let body = if matches!(ty.kind(), "struct_type" | "interface_type") {
                child(ty, "field_declaration_list").or_else(|| child(ty, "{"))
            } else {
                None
            };
            Some(make(
                n,
                "type",
                name,
                format!("type {}", header(n, s, body)),
                exported(name),
            ))
        }
        "method_elem" | "function_declaration" | "method_declaration" => {
            let name = field(n, "name", s)?;
            let kind = if n.kind() == "function_declaration" {
                "func"
            } else {
                "method"
            };
            Some(make(
                n,
                kind,
                name,
                header(n, s, n.child_by_field_name("body")),
                visible && exported(name),
            ))
        }
        "const_spec" | "var_spec" | "field_declaration" => {
            let (kind, prefix) = match n.kind() {
                "const_spec" => ("const", "const "),
                "var_spec" => ("var", "var "),
                _ => ("field", ""),
            };
            let ty = field(n, "type", s).unwrap_or("");
            if kind == "field" && n.child_by_field_name("name").is_none() {
                let name = ty.split('[').next()?.rsplit('.').next()?;
                return Some(make(
                    n,
                    kind,
                    name,
                    text(n, s).into(),
                    visible && exported(name),
                ));
            }
            for id in n.children_by_field_name("name", &mut n.walk()) {
                let name = text(id, s);
                if name != "_" && id.is_named() {
                    siblings.push(make(
                        n,
                        kind,
                        name,
                        format!("{prefix}{name} {ty}").trim_end().into(),
                        visible && exported(name),
                    ));
                }
            }
            None
        }
        _ => None,
    }
}
#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn types_and_funcs() {
        let content = "type Greeting struct {\n\tmessage string\n}\n\nfunc (g Greeting) sayHello() {\n\tfmt.Println(g.message)\n}\n\nfunc createGreeting(m string) Greeting {\n\treturn Greeting{message: m}\n}\n";
        assert_eq!(
            extract(content).unwrap(),
            vec![
                "type Greeting struct",
                "  message string",
                "func (g Greeting) sayHello()",
                "func createGreeting(m string) Greeting",
            ]
        );
    }

    #[test]
    fn multiline_signature_keeps_tabs() {
        let content = "func WithAReasonableName(\n\tctx context.Context,\n\tparam1 string,\n) (resultType, error) {\n\treturn resultType{}, nil\n}\n";
        assert_eq!(
            extract(content).unwrap(),
            vec!["func WithAReasonableName(\n\tctx context.Context,\n\tparam1 string,\n) (resultType, error)"]
        );
    }
}
