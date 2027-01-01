//! Parse inline Vue and Svelte script blocks independently. Preserve the
//! enclosing file's line coordinates and rebase each block's parent indices.
use super::declarations::{extract_map, Language};
use crate::extract::{outline::Outline, ExtractError};
use regex::Regex;
use std::sync::LazyLock;

pub(crate) fn extract(
    ext: &str,
    source: &str,
    deps: bool,
    map: bool,
) -> Result<Outline, ExtractError> {
    static BLOCK: LazyLock<Regex> = LazyLock::new(|| {
        Regex::new(r"(?is)<!--.*?-->|<script\b([^>]*)>(.*?)</script\s*>").unwrap()
    });
    static LANG: LazyLock<Regex> =
        LazyLock::new(|| Regex::new(r#"(?i)(?:^|\s)lang\s*=\s*["']?([\w-]+)"#).unwrap());
    let mut out = Outline {
        language: ext[1..].into(),
        ..Default::default()
    };
    let mut markup = 0;
    if ext == ".astro" {
        static FRONT: LazyLock<Regex> =
            LazyLock::new(|| Regex::new(r"(?ms)\A---[ \t]*\r?\n(.*?)^---[ \t]*\r?$").unwrap());
        if let Some(front) = FRONT.captures(source) {
            markup = front.get(0).unwrap().end();
            let mut script = extract_map(Language::TypeScript, &front[1], deps, map)?;
            for d in &mut script.declarations {
                d.start_line += 1;
                d.end_line += 1;
            }
            for i in &mut script.imports {
                i.start_line += 1;
                i.end_line += 1;
            }
            script.error_line = script.error_line.map(|n| n + 1);
            script.language = "astro".into();
            out = script;
        }
    }
    let (mut previous, mut offset) = (markup, source[..markup].matches('\n').count());
    let markup_offset = offset;
    for captures in BLOCK.captures_iter(&source[markup..]) {
        let Some(body) = captures.get(2) else {
            continue;
        };
        let language = match LANG
            .captures(&captures[1])
            .map(|c| c[1].to_ascii_lowercase())
            .as_deref()
        {
            Some("ts" | "typescript") => Language::TypeScript,
            Some("tsx") => Language::Tsx,
            Some("js" | "jsx" | "javascript") | None => Language::JavaScript,
            _ => continue,
        };
        offset += source[previous..markup + body.start()]
            .matches('\n')
            .count();
        previous = markup + body.start();
        let block = extract_map(language, body.as_str(), deps, map)?;
        out.recovered |= block.recovered;
        if out.error_line.is_none() {
            out.error_line = block.error_line.map(|n| n + offset);
        }
        let base = out.declarations.len();
        for mut d in block.declarations {
            d.start_line += offset;
            d.end_line += offset;
            d.parent = d.parent.map(|p| p + base);
            out.declarations.push(d);
        }
        for mut import in block.imports {
            import.start_line += offset;
            import.end_line += offset;
            out.imports.push(import);
        }
    }
    if ext == ".astro" {
        // Keep heading and script coordinates in the original component.
        let html = extract_map(Language::Html, &source[markup..], false, map)?;
        let base = out.declarations.len();
        for mut d in html.declarations {
            d.start_line += markup_offset;
            d.end_line += markup_offset;
            d.parent = d.parent.map(|p| p + base);
            out.declarations.push(d);
        }
        let mut entries: Vec<_> = std::mem::take(&mut out.declarations)
            .into_iter()
            .enumerate()
            .collect();
        entries.sort_by_key(|(_, d)| d.start_line);
        let mut indices = vec![0; entries.len()];
        for (index, (old, mut d)) in entries.into_iter().enumerate() {
            indices[old] = index;
            d.parent = d.parent.map(|p| indices[p]);
            out.declarations.push(d);
        }
    }
    Ok(out)
}
