//! C outlines. The grammar only needs the outer braces of a function or
//! initializer. Blank interiors without changing byte positions or rows.
use super::{declarations::make, node_text, parse};
use crate::extract::{
    outline::{Declaration, Outline},
    ExtractError,
};
use std::borrow::Cow;
use tree_sitter::Node;

fn skeleton(src: &str) -> Cow<'_, str> {
    let b = src.as_bytes();
    let mut result = None;
    let mut depth = 0usize;
    let mut last = 0;
    let mut skip = None;
    let mut i = 0;
    while i < b.len() {
        let ch = b[i];
        i += 1;
        match ch {
            b'/' if b.get(i) == Some(&b'*') => {
                i += 1;
                while i + 1 < b.len() && !(b[i] == b'*' && b[i + 1] == b'/') {
                    i += 1;
                }
                i += 2;
            }
            b'#' | b'/' if ch == b'#' || b.get(i) == Some(&b'/') => {
                // A directive can contain unmatched braces and escaped newlines.
                while i < b.len() {
                    i += 1;
                    if b[i - 1] == b'\n'
                        && !b[..i - 1].ends_with(b"\\")
                        && !b[..i - 1].ends_with(b"\\\r")
                    {
                        break;
                    }
                }
            }
            b'"' | b'\'' => {
                while i < b.len() {
                    let c = b[i];
                    i += 1;
                    if c == ch || c == b'\n' {
                        break;
                    }
                    if c == b'\\' {
                        i += 1;
                    }
                }
                last = ch;
            }
            // These file-scope Linux annotations otherwise consume the
            // following declarations during C grammar error recovery.
            b'_' if depth == 0
                && b[i - 1..].starts_with(b"__printf(")
                && (i == 1 || b[i - 2].is_ascii_whitespace()) =>
            {
                let start = i - 1;
                let mut end = start + "__printf(".len();
                while matches!(b.get(end), Some(b'0'..=b'9' | b',' | b' ' | b'\t')) {
                    end += 1;
                }
                if b.get(end) == Some(&b')') {
                    result.get_or_insert_with(|| b.to_vec())[start..=end].fill(b' ');
                    i = end + 1;
                }
            }
            b'B' if depth == 0
                && (i == 1 || b[i - 2] == b'\n')
                && b[i - 1..].starts_with(b"BTF_") =>
            {
                let start = i - 1;
                let line = src[start..]
                    .split('\n')
                    .next()
                    .unwrap_or_default()
                    .trim_end();
                if line.ends_with(')')
                    && line.split_once('(').is_some_and(|(k, _)| {
                        matches!(
                            k,
                            "BTF_ID"
                                | "BTF_ID_FLAGS"
                                | "BTF_ID_LIST"
                                | "BTF_ID_LIST_GLOBAL"
                                | "BTF_ID_LIST_SINGLE"
                                | "BTF_ID_LIST_GLOBAL_SINGLE"
                                | "BTF_SET_START"
                                | "BTF_SET_END"
                                | "BTF_KFUNCS_START"
                                | "BTF_KFUNCS_END"
                                | "BTF_SET8_START"
                                | "BTF_SET8_END"
                        )
                    })
                {
                    i = start + line.len();
                    result.get_or_insert_with(|| b.to_vec())[start..i].fill(b' ');
                }
            }
            b'{' => {
                if depth == 0 && matches!(last, b')' | b'=') {
                    skip = Some(i);
                }
                depth += 1;
                last = ch;
            }
            b'}' => {
                if depth == 0 {
                    return Cow::Borrowed(src);
                }
                depth -= 1;
                if depth == 0 {
                    if let Some(start) = skip.take() {
                        let out = result.get_or_insert_with(|| b.to_vec());
                        for c in &mut out[start..i - 1] {
                            if *c != b'\n' {
                                *c = b' ';
                            }
                        }
                    }
                }
                last = ch;
            }
            _ if !ch.is_ascii_whitespace() => last = ch,
            _ => {}
        }
    }
    // Conditional compilation can pair braces differently in each branch.
    if depth != 0 {
        return Cow::Borrowed(src);
    }
    match result {
        Some(v) => Cow::Owned(String::from_utf8(v).expect("ASCII brace boundaries")),
        None => Cow::Borrowed(src),
    }
}

fn identifier(mut d: Node) -> Option<Node> {
    loop {
        if matches!(
            d.kind(),
            "identifier" | "field_identifier" | "type_identifier"
        ) {
            return Some(d);
        }
        d = d
            .child_by_field_name("declarator")
            .or_else(|| d.named_child(0))?;
    }
}

// Attribute macros can make tree-sitter split the return type off into
// an adjacent declaration. Reattach the prefix on the same source line.
fn signature<'a>(node: Node, end: usize, src: &'a str) -> &'a str {
    let start = node.start_byte();
    // Scan only the adjacent words. Looking for a newline from every
    // field is quadratic on generated one-line records.
    let mut pos = start;
    while pos > 0
        && matches!(src.as_bytes()[pos-1],b'a'..=b'z'|b'A'..=b'Z'|b'0'..=b'9'|b'_'|b' '|b'\t'|b'*')
    {
        pos -= 1;
    }
    if pos > 0 && src.as_bytes()[pos - 1] == b')' {
        let line = src[..pos].rsplit('\n').next().unwrap_or_default();
        if line.trim_start().starts_with("__printf(") {
            pos -= line.len();
        }
    }
    let start = if pos == 0 || src.as_bytes()[pos - 1] == b'\n' {
        pos
    } else {
        start
    };
    src[start..end].trim().trim_end_matches(';').trim_end()
}

/// Register maps often consist entirely of one-line object macros.
/// Accept only that subset. Anything more complex takes the grammar path.
fn register_map(src: &str, skip_macros: bool) -> Option<Outline> {
    let mut out = Outline {
        language: "c".into(),
        ..Default::default()
    };
    let mut comment = false;
    let mut guards = 0usize;
    for (i, raw) in src.lines().enumerate() {
        let line = raw.trim_ascii_start();
        if line.ends_with('\\') {
            return None;
        }
        if comment || line.starts_with("/*") {
            if let Some((_, rest)) = line.split_once("*/") {
                if !rest.trim().is_empty() {
                    return None;
                }
                comment = false;
            } else {
                comment = true;
            }
            continue;
        }
        if line.is_empty() || line.starts_with("//") {
            continue;
        }
        let directive = line.strip_prefix('#')?.trim_ascii_start();
        if directive.contains("/*") {
            return None;
        }
        let (keyword, rest) = directive.split_at(
            directive
                .find(char::is_whitespace)
                .unwrap_or(directive.len()),
        );
        match keyword {
            "if" | "ifndef" | "ifdef" => guards += 1,
            "endif" => guards = guards.checked_sub(1)?,
            "else" | "elif" if guards > 0 => {}
            "define" => {
                let rest = rest.trim_ascii_start();
                let count = rest
                    .bytes()
                    .take_while(|c| c.is_ascii_alphanumeric() || *c == b'_')
                    .count();
                if count == 0
                    || rest.as_bytes()[0].is_ascii_digit()
                    || rest
                        .as_bytes()
                        .get(count)
                        .is_some_and(|c| !c.is_ascii_whitespace())
                {
                    return None;
                }
                if !skip_macros {
                    let name = &rest[..count];
                    let sig = &line[..line.len() - rest.len() + count];
                    out.declarations.push(Declaration {
                        kind: "macro".into(),
                        name: name.into(),
                        signature: sig.into(),
                        public: true,
                        start_line: i + 1,
                        end_line: i + 1,
                        ..Default::default()
                    });
                }
            }
            _ => return None,
        }
    }
    (!comment && guards == 0).then_some(out)
}

fn syscall_macro(name: &str) -> bool {
    ["SYSCALL_DEFINE", "COMPAT_SYSCALL_DEFINE"].iter().any(|p| {
        name.strip_prefix(p)
            .is_some_and(|k| matches!(k, "0" | "1" | "2" | "3" | "4" | "5" | "6"))
    })
}

pub fn extract(src: &str, skip_macros: bool) -> Result<Outline, ExtractError> {
    extract_inner(src, skip_macros, true)
}

fn extract_inner(src: &str, skip_macros: bool, fast: bool) -> Result<Outline, ExtractError> {
    if fast && src.len() > 4096 {
        if let Some(map) = register_map(src, skip_macros) {
            return Ok(map);
        }
    }
    let input = if fast {
        skeleton(src)
    } else {
        Cow::Borrowed(src)
    };
    let tree = parse(&input, &tree_sitter_c::LANGUAGE.into())?;
    let root = tree.root_node();
    let mut out = Outline {
        language: "c".into(),
        recovered: root.has_error(),
        error_line: super::error_line(root),
        ..Default::default()
    };
    let mut stack = vec![(root, None::<usize>)];
    while let Some((n, parent)) = stack.pop() {
        let mut descend = n;
        let mut owner = parent;
        let parent_public = parent.is_none_or(|i| out.declarations[i].public);
        let mut emit = |kind: &str, name: Node, sig: &str, public: bool| {
            if name.is_missing() || name.start_byte() == name.end_byte() {
                return;
            }
            let mut d = make(
                n,
                kind,
                node_text(name, src),
                sig.to_owned(),
                public && parent_public,
            );
            d.parent = parent;
            owner = Some(out.declarations.len());
            out.declarations.push(d);
        };
        match n.kind() {
            "preproc_include" => {
                super::imports::include(n, src, &mut out.imports);
                continue;
            }
            "function_definition" => {
                if let (Some(body), Some(name)) = (
                    n.child_by_field_name("body"),
                    n.child_by_field_name("declarator").and_then(identifier),
                ) {
                    let sig = signature(n, body.start_byte(), src);
                    emit(
                        if sig
                            .split_once('(')
                            .is_some_and(|(head, _)| syscall_macro(head.trim()))
                        {
                            "syscall"
                        } else {
                            "function"
                        },
                        name,
                        sig,
                        !sig.split_whitespace().any(|w| w == "static"),
                    );
                }
                continue;
            }
            "expression_statement" => {
                // Linux generates syscall definitions using these macros.
                // The C grammar sees a call followed by a separate block.
                if let Some(call) = n.named_child(0).filter(|x| x.kind() == "call_expression") {
                    let func = call
                        .child_by_field_name("function")
                        .map(|x| node_text(x, src))
                        .unwrap_or_default();
                    if syscall_macro(func) {
                        if let (Some(name), Some(block)) = (
                            call.child_by_field_name("arguments")
                                .and_then(|a| a.named_child(0)),
                            n.next_named_sibling()
                                .filter(|x| x.kind() == "compound_statement"),
                        ) {
                            if name.kind() == "identifier" && !name.is_missing() {
                                let mut d = make(
                                    n,
                                    "syscall",
                                    node_text(name, src),
                                    node_text(call, src).into(),
                                    true,
                                );
                                d.end_line = block.end_position().row + 1;
                                out.declarations.push(d);
                            }
                        }
                    }
                }
                continue;
            }
            "preproc_def" | "preproc_function_def" => {
                if skip_macros {
                    continue;
                }
                if let Some(name) = n.child_by_field_name("name") {
                    let end = n
                        .child_by_field_name("parameters")
                        .unwrap_or(name)
                        .end_byte();
                    emit("macro", name, &src[n.start_byte()..end], true);
                }
                continue;
            }
            "struct_specifier" | "union_specifier" | "enum_specifier" => {
                let Some(body) = n.child_by_field_name("body") else {
                    continue;
                };
                let kind = n.kind().split('_').next().unwrap();
                if let Some(name) = n.child_by_field_name("name") {
                    emit(kind, name, signature(n, body.start_byte(), src), true);
                }
                descend = body;
            }
            "type_definition" | "declaration" | "field_declaration" => {
                if let Some(ty) = n
                    .child_by_field_name("type")
                    .filter(|t| t.child_by_field_name("body").is_some())
                {
                    let body = ty.child_by_field_name("body").unwrap();
                    let alias = n.child_by_field_name("declarator").and_then(identifier);
                    if let Some(name) = alias.or_else(|| ty.child_by_field_name("name")) {
                        let mut sig = signature(n, body.start_byte(), src).to_owned();
                        if let Some(alias) = alias {
                            sig.push_str(" … ");
                            sig.push_str(node_text(alias, src));
                        }
                        emit(
                            if n.kind() == "type_definition" {
                                "typedef"
                            } else {
                                ty.kind().split('_').next().unwrap()
                            },
                            name,
                            &sig,
                            !sig.starts_with("static "),
                        );
                    }
                    descend = body;
                } else {
                    for decl in n.children_by_field_name("declarator", &mut n.walk()) {
                        let Some(name) = identifier(decl) else {
                            continue;
                        };
                        let mut inner = decl;
                        while inner.kind() == "pointer_declarator" {
                            let Some(next) = inner.child_by_field_name("declarator") else {
                                break;
                            };
                            inner = next;
                        }
                        let kind = match n.kind() {
                            "field_declaration" => "field",
                            "type_definition" => "typedef",
                            _ if inner.kind() == "function_declarator"
                                && inner
                                    .child_by_field_name("declarator")
                                    .is_some_and(|d| d.kind() == "identifier") =>
                            {
                                "prototype"
                            }
                            _ if decl.kind() == "init_declarator" => "variable",
                            _ => continue,
                        };
                        let end = if kind == "variable" {
                            decl.child_by_field_name("declarator")
                                .unwrap_or(name)
                                .end_byte()
                        } else {
                            decl.end_byte()
                        };
                        // Never copy earlier initializers into a later declarator.
                        let sig = if n.child_by_field_name("declarator") == Some(decl) {
                            signature(n, end, src)
                        } else {
                            &src[decl.start_byte()..end]
                        };
                        emit(
                            kind,
                            name,
                            sig,
                            !sig.split_whitespace().any(|w| w == "static"),
                        );
                    }
                    continue;
                }
            }
            "enumerator" => {
                if let Some(name) = n.child_by_field_name("name") {
                    emit("variant", name, node_text(n, src), true);
                }
                continue;
            }
            "translation_unit" | "preproc_if" | "preproc_ifdef" | "preproc_else"
            | "preproc_elif" | "ERROR" => {}
            _ => continue,
        }
        let at = stack.len();
        stack.extend(
            descend
                .named_children(&mut descend.walk())
                .map(|c| (c, owner)),
        );
        stack[at..].reverse();
    }
    Ok(out)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn compare(src: &str) {
        let fast = extract(src, false).unwrap();
        let full = extract_inner(src, false, false).unwrap();
        assert_eq!(
            serde_json::to_value(fast.declarations).unwrap(),
            serde_json::to_value(full.declarations).unwrap()
        );
    }

    #[test]
    fn balanced_elision_preserves_offsets_and_declarations() {
        let src = r#"#define WRAP(x) do { \
    x; } while (0)
static __always_inline int *read_value(int n)
{
    const char *s = "猫 } \" {";
    /* } */ if (n) { return 0; }
    // {
    return 0;
}
static const int values[] = {1, 2, 3};
extern int lookup(const char *name);
void final(void) {}"#;
        for text in [src.to_owned(), src.replace('\n', "\r\n")] {
            compare(&text);
            let data = extract(&text, false).unwrap();
            let rows: Vec<_> = data
                .declarations
                .iter()
                .map(|d| (d.name.as_str(), d.start_line, d.end_line))
                .collect();
            assert_eq!(
                rows,
                [
                    ("WRAP", 1, 2),
                    ("read_value", 3, 9),
                    ("values", 10, 10),
                    ("lookup", 11, 11),
                    ("final", 12, 12)
                ]
            );
            assert!(data
                .declarations
                .iter()
                .all(|d| !d.signature.contains("return")));
            assert_eq!(extract(&text, true).unwrap().declarations.len(), 4);
        }
    }

    #[test]
    fn register_maps_match_the_grammar_or_fall_back() {
        let mut src = String::from("/* header */\n#ifndef REGS_H\n#define REGS_H\n");
        for i in 0..400 {
            src.push_str(&format!("#define REG_{i}    0x00\n"));
        }
        src.push_str("#endif\n");
        assert!(register_map(&src, false).is_some());
        compare(&src);
        assert!(extract(&src, true).unwrap().declarations.is_empty());
        src.push_str("#define GET(n) (n)\nint lookup(int);\n");
        assert!(register_map(&src, false).is_none());
        compare(&src);
    }

    #[test]
    fn linux_syscalls_include_the_body_range() {
        let src="SYSCALL_DEFINE0(getid) { return 1; }\nCOMPAT_SYSCALL_DEFINE1(query, int, id)\n{\n return id;\n}\n";
        let data = extract(src, true).unwrap();
        let rows: Vec<_> = data
            .declarations
            .iter()
            .map(|d| (d.kind.as_str(), d.name.as_str(), d.end_line))
            .collect();
        assert_eq!(rows, [("syscall", "getid", 1), ("syscall", "query", 5)]);
    }

    #[test]
    fn kernel_metadata_does_not_consume_neighboring_declarations() {
        let src="static __printf(2, 3) void log_event(int level, const char *fmt, ...);\nBTF_SET_START(group)\nBTF_ID(func, log_event)\nBTF_SET_END(group)\nstatic unsigned int next_id(void) { return 4; }";
        let data = extract(src, false).unwrap();
        assert_eq!(
            data.declarations
                .iter()
                .map(|d| d.name.as_str())
                .collect::<Vec<_>>(),
            ["log_event", "next_id"]
        );
        assert!(data.declarations[0].signature.contains("__printf(2, 3)"));
    }

    #[test]
    fn uncertain_braces_keep_the_original_input() {
        for src in [
            "int f() {",
            "int g() {}\n}",
            "int f() {\n#if X\n{\n#endif\n}\n",
        ] {
            assert!(matches!(skeleton(src), Cow::Borrowed(_)));
        }
    }
}

#[cfg(test)]
#[test]
#[ignore = "set TREE_PLUS_KERNEL to a Linux source checkout"]
fn kernel_comparison() {
    use std::{collections::BTreeSet, path::PathBuf};
    let kernel =
        PathBuf::from(std::env::var_os("TREE_PLUS_KERNEL").expect("Linux source checkout"))
            .join("kernel");
    let mut stack = vec![kernel];
    let mut totals = [0; 4];
    while let Some(path) = stack.pop() {
        if path.is_dir() {
            stack.extend(
                std::fs::read_dir(&path)
                    .unwrap()
                    .flatten()
                    .filter(|e| !e.path().is_symlink())
                    .map(|e| e.path()),
            );
        } else if matches!(path.extension().and_then(|s| s.to_str()), Some("c" | "h")) {
            let Ok(src) = std::fs::read_to_string(&path) else {
                continue;
            };
            let keys = |fast| {
                let outline = extract_inner(&src, false, fast).unwrap();
                let result = outline
                    .declarations
                    .into_iter()
                    .filter(|d| matches!(d.kind.as_str(), "function" | "syscall"))
                    .map(|d| (d.name, d.start_line, d.end_line))
                    .collect::<BTreeSet<_>>();
                (outline.recovered, result)
            };
            let (recovered, full) = keys(false);
            let (_, fast) = keys(true);
            if !recovered {
                assert_eq!(full, fast, "{}", path.display());
            }
            totals[0] += 1;
            totals[1] += full.len();
            totals[2] += full.difference(&fast).count();
            totals[3] += fast.difference(&full).count();
            if full != fast {
                eprintln!(
                    "diff {} {:?} {:?}",
                    path.display(),
                    full.difference(&fast).take(3).collect::<Vec<_>>(),
                    fast.difference(&full).take(3).collect::<Vec<_>>()
                );
            }
        }
    }
    assert!(totals[1] > 0);
    eprintln!("files, reference, missing, additional: {totals:?}");
}
