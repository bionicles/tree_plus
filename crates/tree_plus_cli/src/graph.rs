//! Static candidates only. Edges retain call sites so agents can check resolution.
use crate::agent::{clean, display_path};
use std::{
    collections::{BTreeMap, HashMap, HashSet, VecDeque},
    io::{self, Write},
    path::Path,
};
use tree_plus_core::{
    extract::{outline::Outline, read_source},
    TokenizerName, TreePlus, TreePlusConfig,
};

pub enum Query<'a> {
    Rank(&'a str),
    References(&'a str),
    Calls,
    Impact(&'a str),
}

#[derive(serde::Serialize, Debug, PartialEq, Eq)]
pub struct Record {
    pub path: String,
    pub line: usize,
    #[serde(skip_serializing_if = "String::is_empty")]
    pub source: String,
    pub kind: String,
    pub target: String,
}

pub fn render(
    records: Vec<Record>,
    config: &TreePlusConfig,
    budget: Option<usize>,
    json: bool,
    out: &mut impl Write,
) -> io::Result<()> {
    if json {
        #[derive(serde::Serialize)]
        struct Report {
            schema_version: u32,
            records: Vec<Record>,
        }
        serde_json::to_writer(
            &mut *out,
            &Report {
                schema_version: 1,
                records,
            },
        )?;
        return writeln!(out);
    }
    let estimate = config.tokenizer == TokenizerName::Wc;
    let mut left = budget
        .unwrap_or(usize::MAX)
        .saturating_mul(if estimate { 4 } else { 1 });
    for r in records {
        let mut s = format!("{}:{}\t", r.path, r.line);
        if !r.source.is_empty() {
            s.push_str(&clean(&r.source));
            s.push('\t');
        }
        s.push_str(&format!("{}\t{}\n", clean(&r.kind), clean(&r.target)));
        if budget.is_some() {
            let cost = if estimate {
                s.chars().count()
            } else {
                config.tokenizer.count(&s)
            };
            if cost > left {
                eprintln!("tprs: budget reached");
                break;
            }
            left -= cost;
        }
        out.write_all(s.as_bytes())?;
    }
    Ok(())
}

// Streaming lexer for common identifier, string, and comment forms.
fn words(text: &str, language: &str, mut visit: impl FnMut(usize, &str, bool)) {
    let hash = matches!(
        language,
        "python" | "ruby" | "shell" | "perl" | "r" | "julia" | "php" | "powershell" | "nim"
    );
    let mut quoted: Option<&str> = None;
    let mut block = false;
    for (index, line) in text.lines().enumerate() {
        let mut rest = line;
        while let Some(ch) = rest.chars().next() {
            if block {
                if let Some((_, after)) = rest.split_once("*/") {
                    block = false;
                    rest = after;
                    continue;
                }
                break;
            }
            if let Some(q) = quoted {
                if rest.starts_with(q) {
                    quoted = None;
                    rest = &rest[q.len()..];
                } else {
                    rest = &rest[ch.len_utf8()..];
                    if ch == '\\' {
                        rest = &rest[rest.chars().next().map_or(0, char::len_utf8)..];
                    }
                }
                continue;
            }
            if (hash && ch == '#')
                || (rest.starts_with("//") && !matches!(language, "python" | "julia"))
                || (rest.starts_with("--")
                    && matches!(language, "sql" | "lua" | "haskell" | "lean"))
            {
                break;
            }
            if rest.starts_with("/*") {
                block = true;
                rest = &rest[2..];
                continue;
            }
            if matches!(ch, '\'' | '"' | '`') {
                let n = if language == "python"
                    && (rest.starts_with("\"\"\"") || rest.starts_with("'''"))
                {
                    3
                } else {
                    1
                };
                quoted = Some(&rest[..n]);
                rest = &rest[n..];
                continue;
            }
            if ch == '_' || ch.is_alphabetic() {
                let end = rest
                    .find(|c: char| c != '_' && !c.is_alphanumeric())
                    .unwrap_or(rest.len());
                let (word, after) = rest.split_at(end);
                visit(index + 1, word, after.trim_start().starts_with('('));
                rest = after;
            } else {
                rest = &rest[ch.len_utf8()..];
            }
        }
        if matches!(quoted, Some("'" | "\"")) {
            quoted = None;
        }
    }
}

fn edges<'a>(
    path: &str,
    o: &Outline,
    known: &HashSet<&'a str>,
    out: &mut Vec<Record>,
    mut counts: Option<&mut HashMap<&'a str, usize>>,
    calls_only: bool,
) -> io::Result<()> {
    let bytes = read_source(Path::new(path))?;
    let Ok(src) = std::str::from_utf8(&bytes) else {
        return Ok(());
    };
    let display = display_path(path, &std::env::current_dir()?);
    let mut decls = o.declarations.iter().peekable();
    let mut owners = Vec::new();
    let mut declaration_names = HashSet::new();
    let mut current = 0;
    let mut exceeded = false;
    let mut visit = |line: usize, word: &str, call: bool| {
        if exceeded {
            return;
        }
        let Some(&symbol) = known.get(word) else {
            return;
        };
        if current != line {
            current = line;
            declaration_names.clear();
            while let Some(d) = decls.next_if(|d| d.start_line <= line) {
                if d.start_line == line {
                    declaration_names.insert(d.name.as_str());
                }
                owners.push(d);
            }
            while owners.last().is_some_and(|d| d.end_line < line) {
                owners.pop();
            }
        }
        if declaration_names.remove(word) || (calls_only && !call) {
            return;
        }
        if let Some(uses) = counts.as_deref_mut() {
            *uses.entry(symbol).or_default() += 1;
            return;
        }
        if out.len() >= 500_000 {
            exceeded = true;
            return;
        }
        let row = Record {
            path: display.clone(),
            line,
            source: owners
                .last()
                .map_or_else(|| "<module>".into(), |d| d.name.clone()),
            kind: if call { "call" } else { "ref" }.into(),
            target: word.into(),
        };
        if out.last() != Some(&row) {
            out.push(row);
        }
    };
    if !tree_plus_core::extract::treesitter::references::identifiers(&o.language, src, &mut visit) {
        words(src, &o.language, visit);
    }
    if exceeded {
        return Err(io::Error::other("too many references, narrow the paths"));
    }
    Ok(())
}

pub fn records(root: &TreePlus, query: Query<'_>) -> io::Result<Vec<Record>> {
    let mut files = BTreeMap::new();
    let mut stack = vec![root];
    let mut known = HashSet::new();
    while let Some(node) = stack.pop() {
        stack.extend(&node.subtrees);
        if let (Some(path), Some(o)) = (&node.path, &node.outline) {
            files.insert(path.as_str(), o);
            known.extend(
                o.declarations
                    .iter()
                    .map(|d| d.name.as_str())
                    .filter(|n| !n.is_empty()),
            );
        }
    }
    if let Query::References(name) = query {
        known = HashSet::from([name]);
    }
    if let Query::Impact(name) = query {
        known.insert(name);
    }
    let mut rows = Vec::new();
    // Ranking needs only an aggregate per symbol. Avoid retaining an entire graph.
    let mut uses = HashMap::new();
    for (&path, &outline) in &files {
        edges(
            path,
            outline,
            &known,
            &mut rows,
            matches!(query, Query::Rank(_)).then_some(&mut uses),
            matches!(query, Query::Calls),
        )?;
    }
    match query {
        Query::References(_) => Ok(rows),
        Query::Calls => Ok(rows),
        Query::Impact(name) => {
            let mut by_target: HashMap<String, Vec<Record>> = HashMap::new();
            for r in rows {
                by_target.entry(r.target.clone()).or_default().push(r);
            }
            let mut queue = VecDeque::from([name.to_string()]);
            let mut hits = Vec::new();
            while let Some(symbol) = queue.pop_front() {
                for r in by_target.remove(&symbol).unwrap_or_default() {
                    if r.source != "<module>" {
                        queue.push_back(r.source.clone());
                    }
                    hits.push(r);
                }
            }
            Ok(hits)
        }
        Query::Rank(q) => {
            let q = q.to_lowercase();
            let terms: Vec<_> = q.split_whitespace().take(16).collect();
            let mut scored = Vec::new();
            let cwd = std::env::current_dir()?;
            for (path, o) in files {
                let path = display_path(path, &cwd);
                let lower = path.to_lowercase();
                for d in &o.declarations {
                    if d.name.is_empty() {
                        continue;
                    }
                    let name = d.name.to_lowercase();
                    let mut score = uses.get(d.name.as_str()).copied().unwrap_or(0).min(20)
                        + usize::from(d.public);
                    for term in &terms {
                        score += if name == *term {
                            200
                        } else if name.contains(term) {
                            80
                        } else if lower.contains(term) {
                            30
                        } else {
                            0
                        };
                    }
                    scored.push((
                        std::cmp::Reverse(score),
                        Record {
                            path: path.clone(),
                            line: d.start_line,
                            source: String::new(),
                            kind: d.kind.clone(),
                            target: d.name.clone(),
                        },
                    ));
                }
            }
            scored.sort_by_key(|(score, _)| *score);
            Ok(scored.into_iter().map(|(_, r)| r).collect())
        }
    }
}
