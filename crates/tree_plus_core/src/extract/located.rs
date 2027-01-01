//! Keep source positions while scanning line-oriented formats.
use super::{
    markdown,
    outline::{Declaration, Import, Outline},
};
use regex::Regex;
use std::sync::LazyLock;

fn item(kind: &str, name: &str, sig: &str, line: usize, parent: Option<usize>) -> Declaration {
    Declaration {
        kind: kind.into(),
        name: name.into(),
        signature: sig.into(),
        start_line: line,
        end_line: line,
        parent,
        public: true,
        ..Default::default()
    }
}

pub(super) fn extract(ext: &str, file: &str, s: &str) -> Option<Outline> {
    let language = match ext {
        ".md" | ".markdown" | ".mdx" | ".mdc" => "markdown",
        ".rst" => "rst",
        ".sql" => "sql",
        ".pgsql" | ".psql" | ".plpgsql" => "postgresql",
        ".mysql" => "mysql",
        ".duckdb.sql" => "duckdb",
        ".graphql" | ".gql" => "graphql",
        ".proto" => "protobuf",
        ".txt" if file.contains("requirements") => "requirements",
        ".txt" => "text",
        ".env" => "env",
        _ if file.starts_with(".env") => "env",
        _ if matches!(file, "Makefile" | "Justfile") => "make",
        _ => return None,
    };
    let mut out = Outline {
        language: language.into(),
        ..Default::default()
    };
    let items = &mut out.declarations;
    if language == "markdown" {
        let mut scopes = Vec::<(usize, usize)>::new();
        let mut entries = markdown::located_md(s);
        entries.sort_by_key(|e| e.0);
        entries.dedup_by_key(|e| e.0);
        for (line, label) in entries {
            let name = label.trim_start_matches('#');
            let depth = label.len() - name.len();
            let heading = depth > 0;
            if heading {
                while scopes.last().is_some_and(|&(lvl, _)| lvl >= depth) {
                    scopes.pop();
                }
            }
            let parent = scopes.last().map(|x| x.1);
            if heading {
                scopes.push((depth, items.len()));
            }
            items.push(item(
                if heading { "heading" } else { "task" },
                name.trim(),
                &label,
                line,
                parent,
            ));
        }
        return Some(out);
    }
    let mut stack: Vec<usize> = Vec::new();
    let mut lines = s.lines().enumerate().peekable();
    while let Some((i, raw)) = lines.next() {
        let line = i + 1;
        let t = raw.trim();
        if t.is_empty() {
            continue;
        }
        match language {
            "rst" => {
                if let Some((_, underline)) = lines.peek() {
                    if !underline.is_empty()
                        && (underline.chars().all(|c| c == '=')
                            || underline.chars().all(|c| c == '-'))
                    {
                        let mut d = item("heading", t, t, line, None);
                        d.end_line = line + 1;
                        items.push(d);
                        lines.next();
                    }
                }
            }
            "env" if !t.starts_with('#') => {
                if let Some((k, _)) = t.split_once('=') {
                    let key = k.trim_start_matches("export ").trim();
                    if !key.is_empty() && key.chars().all(|c| c.is_alphanumeric() || c == '_') {
                        items.push(item("key", key, key, line, None));
                    }
                }
            }
            "requirements" if !t.starts_with('#') => {
                let name = t.split(['=', '<', '>', '~', '!', ' ', '[']).next()?;
                items.push(item("dependency", name, t, line, None));
                out.imports.push(Import {
                    module: name.into(),
                    start_line: line,
                    end_line: line,
                    target: None,
                });
            }
            "make" if !raw.starts_with('\t') && !t.starts_with('#') => {
                if let Some(name) = t.strip_prefix("include ") {
                    out.imports.push(Import {
                        module: name.into(),
                        start_line: line,
                        end_line: line,
                        target: None,
                    });
                    items.push(item("include", name, t, line, None));
                } else if let Some((name, rest)) = t.split_once(':') {
                    if !rest.starts_with('=') && !name.contains('=') {
                        let mut d = item("target", name.trim(), t, line, None);
                        while let Some((j, _)) = lines.next_if(|(_, r)| r.starts_with('\t')) {
                            d.end_line = j + 1;
                        }
                        items.push(d);
                    }
                }
            }
            "text" => {
                for task in markdown::extract_txt(t) {
                    items.push(item("task", &task, &task, line, None))
                }
            }
            "sql" | "mysql" | "postgresql" | "duckdb" => {
                static CREATE: LazyLock<Regex> = LazyLock::new(|| {
                    Regex::new(r#"(?i)^create\s+(?:or\s+replace\s+)?(?:(?:unique|temp|temporary|unlogged|materialized)\s+)*(table|view|function|procedure|index|type|trigger|database|schema|sequence|macro|extension|policy|domain)\s+(?:if\s+not\s+exists\s+)?([^\s(;]+)"#).unwrap()
                });
                if let Some(c) = CREATE.captures(t) {
                    let mut d = item(
                        &c[1].to_ascii_lowercase(),
                        c[2].trim_matches(['"', '`']),
                        &c[0],
                        line,
                        None,
                    );
                    let table = d.kind == "table";
                    if table && !t.contains(';') {
                        stack.push(items.len());
                    }
                    if !table {
                        d.signature = t.split(';').next().unwrap().into();
                    }
                    items.push(d);
                } else if let Some(&p) = stack.last() {
                    items[p].end_line = line;
                    if t.contains(';') {
                        stack.pop();
                    } else if !t.starts_with(['-', ')', '('])
                        && !matches!(
                            t.split_whitespace().next()?.to_ascii_uppercase().as_str(),
                            "PRIMARY"
                                | "FOREIGN"
                                | "UNIQUE"
                                | "CHECK"
                                | "CONSTRAINT"
                                | "KEY"
                                | "INDEX"
                                | "EXCLUDE"
                        )
                    {
                        items.push(item(
                            "column",
                            t.split_whitespace().next()?,
                            t.trim_end_matches(','),
                            line,
                            Some(p),
                        ));
                    }
                }
            }
            "graphql" | "protobuf" if !t.starts_with('#') && !t.starts_with("//") => {
                if t.starts_with('}') {
                    if let Some(p) = stack.pop() {
                        items[p].end_line = line;
                    }
                    continue;
                }
                let sig = t.split('{').next()?.trim_end_matches([' ', ';']);
                let mut words = sig.split_whitespace();
                let Some(first) = words.next() else { continue };
                let (kind, name) = match first {
                    "extend" if language == "graphql" => {
                        words.next();
                        ("extend", words.next().unwrap_or_default())
                    }
                    "fragment" | "subscription" | "directive" if language == "graphql" => {
                        (first, words.next().unwrap_or(first).split('(').next()?)
                    }
                    "service" | "message" | "rpc" | "type" | "enum" | "interface" | "input"
                    | "scalar" | "union" | "query" | "mutation" | "package" | "syntax"
                    | "extend" | "oneof" => {
                        (first, words.next().unwrap_or(first).split('(').next()?)
                    }
                    "import" => {
                        let m = words.next().unwrap_or("").trim_matches('"');
                        out.imports.push(Import {
                            module: m.into(),
                            start_line: line,
                            end_line: line,
                            target: None,
                        });
                        ("import", m)
                    }
                    _ if language == "graphql" => ("field", first.split([':', '(']).next()?),
                    _ => (
                        "field",
                        sig.split('=')
                            .next()?
                            .split_whitespace()
                            .next_back()
                            .unwrap_or(first),
                    ),
                };
                let p = stack.last().copied();
                if t.contains('{') && !t.contains('}') {
                    stack.push(items.len())
                }
                items.push(item(kind, name, sig, line, p));
            }
            _ => {}
        }
    }
    out.recovered = !stack.is_empty();
    Some(out)
}
