//! Minimize inadvertent inclusion of credentials in output and cached outlines.
//! Keep symbol names where possible. Drop the remainder of a sensitive
//! assignment rather than trying to identify the end of an arbitrary literal.
use super::outline::Outline;
use regex::Regex;
use std::sync::LazyLock;

static ASSIGNMENT: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(
    r#"(?i)(?:password|passwd|secret|token|api[_-]?key|access[_-]?key|private[_-]?key|authorization)["']?\s*(?::\s*[\w.<>\[\]?]+\s*)?(?:[:=]\s*|=>\s*)"#).unwrap()
});
static LITERAL: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(
    r"(?i)bearer\s+[a-z0-9_.-]{8,}|(?:gh[pousr]_|github_pat_|sk-|AKIA)[a-z0-9_-]{16,}|-----BEGIN [A-Z ]*PRIVATE KEY-----|://[^/\s:@]+:[^/\s@]+@"
).unwrap()
});

pub(super) fn clean(s: &mut String) {
    if let Some(m) = ASSIGNMENT.find(s).filter(|m| {
        !(m.as_str().trim_end().ends_with(':')
            && matches!(s[m.end()..].trim(), "string" | "str" | "String" | "&str"))
    }) {
        s.truncate(m.end());
        s.push_str("[redacted]");
    }
    if LITERAL.is_match(s) {
        *s = "[redacted]".into();
    }
}

pub(super) fn outline(o: &mut Outline) {
    for d in &mut o.declarations {
        clean(&mut d.name);
        clean(&mut d.signature);
        if let Some(p) = &mut d.preview {
            clean(p)
        }
    }
    for import in &mut o.imports {
        clean(&mut import.module);
    }
}
