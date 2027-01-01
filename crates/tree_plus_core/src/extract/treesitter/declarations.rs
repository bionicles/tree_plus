//! Structural extraction. Source slices always end on parser byte boundaries.
//! Never walk recursively: real files can contain arbitrarily deep expressions.
pub(super) use super::node_text as text;
use super::parse;
use crate::extract::{
    outline::{Declaration, Outline},
    ExtractError,
};
use std::collections::HashSet;
use tree_sitter::Node;

#[derive(Clone, Copy, PartialEq)]
pub enum Language {
    CSharp,
    Html,
    Go,
    Java,
    Kotlin,
    Swift,
    Rust,
    Python,
    TypeScript,
    Tsx,
    JavaScript,
    Shell,
}

pub fn detect(ext: &str, file: &str, source: &str) -> Option<Language> {
    use Language::*;
    Some(match ext {
        ".cs" => CSharp,
        ".html" | ".htm" => Html,
        ".go" => Go,
        ".java" => Java,
        ".kt" | ".kts" => Kotlin,
        ".swift" => Swift,
        ".rs" => Rust,
        ".py" | ".pyi" | ".pyw" => Python,
        ".ts" | ".mts" | ".cts" => TypeScript,
        ".tsx" => Tsx,
        ".js" | ".jsx" | ".cjs" | ".mjs" => JavaScript,
        ".sh" | ".bash" | ".bats" => Shell,
        _ if matches!(
            file,
            ".bashrc" | ".bash_profile" | ".bash_aliases" | ".profile"
        ) =>
        {
            Shell
        }
        _ => {
            let mut words = source
                .strip_prefix("#!")?
                .lines()
                .next()?
                .split_whitespace();
            let mut name = words.next()?.rsplit('/').next()?;
            if name == "env" {
                name = words.find(|w| !w.starts_with('-') && !w.contains('='))?;
            }
            match name {
                "bash" | "sh" | "dash" | "ash" => Shell,
                "node" | "nodejs" => JavaScript,
                s if s
                    .strip_prefix("python")
                    .is_some_and(|v| v.chars().all(|c| c.is_ascii_digit() || c == '.')) =>
                {
                    Python
                }
                _ => return None,
            }
        }
    })
}

pub(super) fn field<'a>(n: Node, key: &str, s: &'a str) -> Option<&'a str> {
    n.child_by_field_name(key).map(|x| text(x, s))
}
pub(super) fn child<'a>(n: Node<'a>, kind: &str) -> Option<Node<'a>> {
    let mut c = n.walk();
    let found = n.children(&mut c).find(|x| x.kind() == kind);
    found
}
pub(super) fn header(n: Node, s: &str, body: Option<Node>) -> String {
    s[n.start_byte()..body.map_or(n.end_byte(), |b| b.start_byte())]
        .trim_end()
        .trim_end_matches(';')
        .trim_end()
        .to_owned()
}
pub(super) fn make(
    n: Node,
    kind: &str,
    name: &str,
    signature: String,
    public: bool,
) -> Declaration {
    let end = n.end_position();
    Declaration {
        kind: kind.into(),
        name: name.into(),
        signature,
        public,
        start_line: n.start_position().row + 1,
        end_line: end.row + usize::from(end.column > 0),
        ..Default::default()
    }
}
pub(super) fn wrapper<'a>(n: Node<'a>, kind: &str) -> Node<'a> {
    n.parent().filter(|p| p.kind() == kind).unwrap_or(n)
}
pub(super) fn before_value(n: Node, s: &str) -> String {
    header(n, s, child(n, "="))
}

pub fn extract(lang: Language, source: &str) -> Result<Outline, ExtractError> {
    extract_map(lang, source, false, false)
}
pub(crate) fn extract_map(
    lang: Language,
    source: &str,
    deps: bool,
    map: bool,
) -> Result<Outline, ExtractError> {
    use Language::*;
    let mut imports = Vec::new();
    let (language, grammar) = match lang {
        CSharp => ("csharp", tree_sitter_c_sharp::LANGUAGE),
        Html => ("html", tree_sitter_html::LANGUAGE),
        Go => ("go", tree_sitter_go::LANGUAGE),
        Java => ("java", tree_sitter_java::LANGUAGE),
        Kotlin => ("kotlin", tree_sitter_kotlin_ng::LANGUAGE),
        Swift => ("swift", tree_sitter_swift::LANGUAGE),
        Rust => ("rust", tree_sitter_rust::LANGUAGE),
        Python => ("python", tree_sitter_python::LANGUAGE),
        JavaScript => ("javascript", tree_sitter_javascript::LANGUAGE),
        TypeScript => ("typescript", tree_sitter_typescript::LANGUAGE_TYPESCRIPT),
        Tsx => ("tsx", tree_sitter_typescript::LANGUAGE_TSX),
        Shell => ("shell", tree_sitter_bash::LANGUAGE),
    };
    let mut tree = parse(source, &grammar.into())?;
    let recovered = tree.root_node().has_error();
    let error_line = super::error_line(tree.root_node());
    if lang == Kotlin && recovered {
        if let Some(retry) = super::kotlin::recover_tail(tree.root_node(), source)? {
            tree = retry;
        }
    }
    // A single missing final brace can turn the whole function into ERROR.
    // Accept a retry only if it fixes all syntax errors and retain the diagnostic.
    let mut repaired = None;
    if recovered
        && matches!(lang, JavaScript | TypeScript | Tsx)
        && source.len() <= 1024 * 1024
        && source.contains('{')
    {
        let retry_source = format!("{source}\n}}");
        let retry = parse(&retry_source, &grammar.into())?;
        if !retry.root_node().has_error() {
            repaired = Some((retry_source, source.lines().count().max(1)));
            tree = retry;
        }
    }
    let source = repaired.as_ref().map_or(source, |(s, _)| s.as_str());
    let root = tree.root_node();
    let mut exports = Exports::default();
    if matches!(lang, Python | TypeScript | Tsx | JavaScript) {
        for stmt in root.named_children(&mut root.walk()) {
            exports.record(stmt, source, lang);
        }
    }
    let mut declarations: Vec<Declaration> = Vec::new();
    let mut siblings = Vec::new();
    let mut stack = vec![(root, None::<usize>)];
    while let Some((n, parent)) = stack.pop() {
        if lang == Rust && n.kind() == "unsafe_block" {
            if let Some(i) = parent {
                if !declarations[i].trust.iter().any(|t| t == "unsafe") {
                    declarations[i].trust.push("unsafe".into());
                }
            }
        }
        if deps {
            super::imports::record(lang, n, source, &mut imports)
        }
        let enclosing = parent.map(|i| &declarations[i]);
        let item = match lang {
            CSharp => super::csharp::declaration(n, source, enclosing, &mut siblings),
            Html => super::html::declaration(n, source),
            Go => super::go::declaration(n, source, enclosing, &mut siblings),
            Java => super::java::declaration(n, source, enclosing, &mut siblings),
            Kotlin => super::kotlin::declaration(n, source, enclosing),
            Swift => super::swift::declaration(n, source, enclosing, &mut siblings),
            JavaScript | TypeScript | Tsx
                if map
                    && n.kind() == "call_expression"
                    && matches!(
                        field(n, "function", source),
                        Some(
                            "it" | "describe"
                                | "test"
                                | "it.only"
                                | "test.only"
                                | "test.skip"
                                | "it.skip"
                        )
                    ) =>
            {
                n.child_by_field_name("arguments")
                    .and_then(|a| a.named_child(0))
                    .filter(|x| x.kind() == "string")
                    .map(|arg| {
                        let fun = field(n, "function", source).unwrap();
                        let name = text(arg, source);
                        let mut d = make(
                            n,
                            if fun == "describe" { "suite" } else { "test" },
                            name.trim_matches(['\'', '"']),
                            format!("{fun}({name})"),
                            false,
                        );
                        d.test = fun != "describe";
                        d
                    })
            }
            Rust => super::rust::declaration(n, source, enclosing),
            Python => super::python::declaration(n, source, enclosing, &exports),
            Shell => super::shell::declaration(n, source, enclosing),
            _ => super::typescript::declaration(n, source, enclosing, &exports),
        };
        for mut d in siblings.drain(..) {
            d.parent = parent;
            declarations.push(d);
        }
        let owner = if let Some(mut d) = item {
            d.test |= match (lang, d.kind.as_str()) {
                (Rust, "fn") => {
                    std::iter::successors(n.prev_named_sibling(), |v| v.prev_named_sibling())
                        .take_while(|a| {
                            matches!(
                                a.kind(),
                                "attribute_item" | "line_comment" | "block_comment"
                            )
                        })
                        .any(|a| {
                            a.kind() == "attribute_item"
                                && text(a, source)
                                    .trim_start_matches("#[")
                                    .split(['(', ']'])
                                    .next()
                                    .is_some_and(|k| k.trim().rsplit("::").next() == Some("test"))
                        })
                }
                (Python, "def") => d.name.starts_with("test"),
                (Go, "func") => ["Test", "Benchmark", "Example", "Fuzz"]
                    .iter()
                    .any(|prefix| {
                        d.name
                            .strip_prefix(prefix)
                            .is_some_and(|tail| !tail.starts_with(char::is_lowercase))
                    }),
                (Java, "method") | (Kotlin, "fun") => d
                    .signature
                    .split_whitespace()
                    .any(|w| w.starts_with("@Test") || w.starts_with("@ParameterizedTest")),
                (Swift, "func") => d.name.starts_with("test") || d.signature.contains("@Test"),
                _ => false,
            };
            d.parent = parent;
            let i = declarations.len();
            declarations.push(d);
            Some(i)
        } else {
            parent
        };
        if matches!(
            n.kind(),
            "comment"
                | "line_comment"
                | "block_comment"
                | "string_literal"
                | "raw_string_literal"
                | "heredoc_body"
                | "token_tree"
                | "macro_definition"
        ) {
            continue;
        }
        // Skip executable code and initializers for file/member outlines.
        if match lang {
            CSharp => matches!(
                n.kind(),
                "block" | "arrow_expression_clause" | "field_declaration" | "attribute_list"
            ),
            Html => matches!(
                n.kind(),
                "script_element" | "style_element" | "start_tag" | "end_tag"
            ),
            Go => matches!(
                n.kind(),
                "block"
                    | "expression_list"
                    | "var_spec"
                    | "const_spec"
                    | "type_parameter_list"
                    | "field_declaration"
                    | "method_elem"
                    | "function_declaration"
                    | "method_declaration"
                    | "func_literal"
            ),
            Java => matches!(
                n.kind(),
                "block"
                    | "constructor_body"
                    | "field_declaration"
                    | "constant_declaration"
                    | "enum_constant"
                    | "annotation"
            ),
            Kotlin => matches!(
                n.kind(),
                "function_body"
                    | "block"
                    | "property_declaration"
                    | "class_parameter"
                    | "lambda_literal"
                    | "object_literal"
            ),
            Swift => matches!(
                n.kind(),
                "function_body"
                    | "property_declaration"
                    | "computed_property"
                    | "lambda_literal"
                    | "statements"
            ),
            _ => false,
        } {
            continue;
        }
        let offset = stack.len();
        let mut cursor = n.walk();
        stack.extend(n.named_children(&mut cursor).map(|x| (x, owner)));
        stack[offset..].reverse();
    }
    if lang == Rust {
        super::rust::refine_visibility(&mut declarations);
    }
    if lang == Swift {
        super::swift::retain_extensions(&mut declarations);
    }
    if let Some((_, last)) = &repaired {
        for d in &mut declarations {
            d.end_line = d.end_line.min(*last);
        }
    }
    Ok(Outline {
        language: language.into(),
        imports,
        declarations,
        recovered,
        error_line,
    })
}

/// File-local exports. Do not execute Python or resolve external modules.
#[derive(Default)]
pub(super) struct Exports<'a> {
    pub(super) module: bool,
    pub(super) explicit_all: bool,
    pub(super) names: HashSet<&'a str>,
}
impl<'a> Exports<'a> {
    fn record(&mut self, n: Node, s: &'a str, lang: Language) {
        if lang == Language::Python {
            let Some(assignment) = n
                .named_child(0)
                .filter(|a| a.kind() == "assignment" && field(*a, "left", s) == Some("__all__"))
            else {
                return;
            };
            let Some(list) = assignment
                .child_by_field_name("right")
                .filter(|v| matches!(v.kind(), "tuple" | "list"))
            else {
                return;
            };
            let mut names = HashSet::new();
            for entry in list
                .named_children(&mut list.walk())
                .filter(|x| !x.is_extra())
            {
                if entry.kind() != "string" {
                    return;
                }
                let Some(name) = child(entry, "string_content") else {
                    return;
                };
                names.insert(text(name, s));
            }
            self.names = names;
            self.explicit_all = true;
            return;
        }
        if let Some(assignment) = n
            .named_child(0)
            .filter(|a| a.kind() == "assignment_expression")
        {
            if let Some(lhs) = field(assignment, "left", s).filter(|lhs| {
                *lhs == "module.exports"
                    || lhs.starts_with("exports.")
                    || lhs.starts_with("module.exports.")
            }) {
                if let Some(rhs) = assignment.child_by_field_name("right") {
                    if rhs.kind() == "identifier" {
                        self.names.insert(text(rhs, s));
                    }
                    if lhs == "module.exports" && rhs.kind() == "object" {
                        for pair in rhs.named_children(&mut rhs.walk()) {
                            if pair.kind() == "shorthand_property_identifier" {
                                self.names.insert(text(pair, s));
                            }
                            if let Some(value) = pair
                                .child_by_field_name("value")
                                .filter(|v| v.kind() == "identifier")
                            {
                                self.names.insert(text(value, s));
                            }
                        }
                    }
                }
            }
        }
        self.module |= matches!(n.kind(), "import_statement" | "export_statement");
        if n.kind() != "export_statement" || n.child_by_field_name("source").is_some() {
            return;
        }
        if let Some(value) = n
            .child_by_field_name("value")
            .filter(|v| v.kind() == "identifier")
        {
            self.names.insert(text(value, s));
        }
        if let Some(clause) = child(n, "export_clause") {
            for item in clause.named_children(&mut clause.walk()) {
                if let Some(name) = field(item, "name", s) {
                    self.names.insert(name);
                }
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::extract::outline::Options;

    #[test]
    fn extension_aliases_and_interpreters() {
        for (ext, language) in [
            (".pyw", "python"),
            (".pyi", "python"),
            (".cts", "typescript"),
            (".mts", "typescript"),
            (".tsx", "tsx"),
            (".mjs", "javascript"),
            (".cjs", "javascript"),
            (".jsx", "javascript"),
            (".bash", "shell"),
        ] {
            assert_eq!(
                extract(detect(ext, "", "").unwrap(), "").unwrap().language,
                language
            );
        }
        for (source, language) in [
            ("#!/usr/bin/env python3.12", "python"),
            ("#!/bin/sh", "shell"),
            ("#!/usr/bin/env -S node --no-warnings", "javascript"),
        ] {
            assert_eq!(
                extract(detect("", "run", source).unwrap(), source)
                    .unwrap()
                    .language,
                language
            );
        }
        assert!(detect("", "run", "#!/usr/bin/notbash").is_none());
    }

    #[test]
    fn trust_filter_reparents_and_ignores_literals() {
        let mut data = extract(
            Language::Rust,
            r#"impl Widget {
    pub fn checked() { let _ = "unsafe"; }
    pub fn raw() { unsafe { access() }; }
    unsafe fn internal() {}
}"#,
        )
        .unwrap();
        data.filter(Options {
            trust: true,
            public: true,
            ..Default::default()
        });
        assert_eq!(data.declarations.len(), 1);
        let d = &data.declarations[0];
        assert_eq!((&*d.name, d.start_line, d.parent), ("raw", 3, None));
    }

    #[test]
    fn modern_python_types_and_comments() {
        let src="type Pair[T] = tuple[T, T]\r\n@decorate(42)\r\nasync def café[T](a: T, /) -> Pair[T]:\r\n    return a, a\r\n    # trailing\r\n";
        let data = extract(Language::Python, src).unwrap();
        assert_eq!(data.declarations[0].name, "Pair");
        let d = &data.declarations[1];
        assert_eq!((&*d.name, d.start_line, d.end_line), ("café", 2, 4));
        assert!(d.signature.ends_with("-> Pair[T]"));
    }

    #[test]
    fn incomplete_files_still_surface_recovered_declarations() {
        let data = extract(
            Language::TypeScript,
            "export function ok() {}\nclass Broken {",
        )
        .unwrap();
        assert!(data.recovered);
        assert_eq!(data.declarations[0].name, "ok");
    }
}
