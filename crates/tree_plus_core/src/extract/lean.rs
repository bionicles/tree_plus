//! Lean 4 source outlines. Raw signatures match tree_plus_src/lean.py.
//! The CLI also requests source ranges, badges and type summaries here,
//! before discarding the proof text. No compiler or Lake project required.
use super::outline::{Declaration, Outline};
use regex::Regex;
use std::sync::LazyLock;

const LITERAL: &str = r#""(?:[^"\\]|\\[\s\S])*"|'(?:[^'\\\n]|\\.)'|«[^»]*»"#;
static SPECIAL: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(&format!(r"{LITERAL}|--[^\n]*|/-")).unwrap());
static BLOCK: LazyLock<Regex> = LazyLock::new(|| Regex::new(r"/-|-/").unwrap());
static HEADING: LazyLock<Regex> = LazyLock::new(|| Regex::new(r"^#{1,6}\s+\S").unwrap());
static COMMAND: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(concat!(
        r"^(?:@\[[^\]]*\]\s*)*",
        r"(?:(?:public|private|protected|noncomputable|partial|unsafe|",
        r"local|scoped|meta|nonrec)\s+)*",
        r"(def|theorem|lemma|axiom|abbrev|opaque|instance|example|structure|class|",
        r"inductive|coinductive|constant|variable|universe|import|namespace|section|",
        r"mutual|end)(?:\s|:|$)"
    ))
    .unwrap()
});
static PREFIX: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(
        r"^(?:(?:@\[[^\]]*\]|private|unsafe|noncomputable|protected|public|partial)(?:\s+|$))+$",
    )
    .unwrap()
});
static INLINE_MATCH: LazyLock<Regex> = LazyLock::new(|| Regex::new(r"\bwith\s*\|").unwrap());
static BOUNDARY: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(&format!(
        r"{LITERAL}|[()\[\]{{}}⦃⦄⟨⟩]|:=|\b(?:match|where|let|have|deriving)\b"
    ))
    .unwrap()
});

/// Source locations are 1-based and inclusive. Keep newlines even inside
/// nested comments. A string spanning lines stays a single opaque token.
fn code(source: &str) -> String {
    let mut out = String::with_capacity(source.len());
    let mut pos = 0;
    while let Some(token) = SPECIAL.find_at(source, pos) {
        out.push_str(&source[pos..token.start()]);
        pos = token.end();
        match token.as_str() {
            "/-" => {
                let start = pos;
                let mut depth = 1;
                while depth > 0 {
                    let Some(delimiter) = BLOCK.find_at(source, pos) else {
                        return out;
                    };
                    if delimiter.as_str() == "/-" {
                        depth += 1;
                    } else {
                        depth -= 1;
                    }
                    pos = delimiter.end();
                }
                let block = &source[start..pos - 2];
                let doc = block.starts_with('!');
                for (i, part) in block.trim_start_matches('!').split('\n').enumerate() {
                    if i > 0 {
                        out.push('\n');
                    }
                    if doc && HEADING.is_match(part.trim()) {
                        out.push_str("/-! ");
                        out.push_str(part.trim());
                    }
                }
                out.push(' ');
            }
            s if s.starts_with("--") => {}
            s if s.contains('\n') => {
                out.push_str(&s.replace('\n', " "));
                out.extend(s.matches('\n').map(|_| '\n'));
            }
            s => out.push_str(s),
        }
    }
    out.push_str(&source[pos..]);
    out
}

#[derive(Default)]
struct Header {
    text: String,
    depth: usize,
    bindings: usize,
    match_indent: Option<usize>,
}

impl Header {
    // Only outer assignments start bodies. Defaults, named arguments and
    // let bindings are part of the mathematical statement.
    fn append(&mut self, line: &str) -> Option<usize> {
        let mut end = None;
        for token in BOUNDARY.find_iter(line) {
            match token.as_str() {
                "(" | "[" | "{" | "⦃" | "⟨" => self.depth += 1,
                ")" | "]" | "}" | "⦄" | "⟩" => self.depth = self.depth.saturating_sub(1),
                _ if self.depth > 0 => {}
                "match" if !INLINE_MATCH.is_match(&line[token.end()..]) => {
                    let indent = line.len() - line.trim_start().len();
                    self.match_indent.get_or_insert(indent);
                }
                "let" | "have" => self.bindings += 1,
                ":=" if self.bindings > 0 => self.bindings -= 1,
                ":=" | "where" | "deriving" => {
                    end = Some((token.start(), token.end()));
                    break;
                }
                _ => {}
            }
        }
        let prefix = end.map_or(line, |(start, _)| line[..start].trim_end());
        if !prefix.is_empty() {
            if !self.text.is_empty() {
                self.text.push('\n');
            }
            self.text.push_str(prefix);
        }
        end.map(|(_, offset)| offset)
    }
}

static HOLE: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(&format!(r"{LITERAL}|\b(sorry|admit|sorryAx)\b")).unwrap());
static FIELD: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(
        r"^(?:@\[[^\]]*\]\s*)*(?:(?:private|protected)\s+)?(?:«[^»]+»|[\w']+)\s*(?:[:(\[{⦃]|$)",
    )
    .unwrap()
});
static CONTINUATION: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(r"^(?:\||:=|(?:where|deriving|termination_by|decreasing_by)\b)").unwrap()
});

fn has_hole(line: &str) -> bool {
    (line.contains("sorry") || line.contains("admit"))
        && HOLE.captures_iter(line).any(|c| {
            c.get(1).is_some_and(|m| {
                !line[..m.start()].ends_with(['.', '\'', '`'])
                    && !line[m.end()..].starts_with(['\'', '!', '?'])
            })
        })
}

#[derive(Default)]
struct Members {
    indent: Option<usize>,
    count: usize,
}

impl Members {
    fn record(&mut self, raw: &str, inductive: bool) {
        let line = raw.trim();
        if inductive {
            // Alternatives in nested matches are not constructors.
            if line.starts_with('|') && !line.contains("=>") {
                self.count += line.matches('|').count();
            }
        } else if !line.starts_with("deriving ")
            && !line
                .split_once(':')
                .is_some_and(|(_, tail)| tail.starts_with(':'))
        {
            let indent = raw.len() - raw.trim_start().len();
            if self.indent.is_some_and(|i| i != indent) {
                return;
            }
            if FIELD.is_match(line) {
                self.indent = Some(indent);
                self.count += 1;
            }
        }
    }
}

#[derive(Clone, Copy, Debug, Default)]
pub struct Options {
    /// Add trust badges and member counts to the raw signature labels.
    pub annotate: bool,
    pub names: bool,
    pub public: bool,
    pub line_numbers: bool,
    pub trust: bool,
}

pub fn extract(source: &str) -> Vec<String> {
    outline(source, Options::default())
}

pub fn outline(source: &str, options: Options) -> Vec<String> {
    let mut outline = declarations(source);
    let opts = super::outline::Options {
        public: options.public,
        names: options.names,
        trust: options.trust,
        line_numbers: options.line_numbers,
        ..Default::default()
    };
    outline.filter(opts);
    outline.labels(opts, options.annotate)
}

pub fn declarations(source: &str) -> Outline {
    let source = code(source.trim_start_matches('\u{feff}'));
    let mut lines = source.lines().enumerate().peekable();
    let mut result = Vec::new();
    let mut scopes = Vec::new();
    let mut attributes = String::new();
    while let Some((index, raw)) = lines.next() {
        let line = raw.trim();
        if line.is_empty() {
            continue;
        }
        if PREFIX.is_match(line) {
            attributes.push_str(line);
            attributes.push(' ');
            continue;
        }
        let start = index + 1;
        let Some(cmd) = COMMAND.captures(line) else {
            attributes.clear();
            if let Some(title) = line.strip_prefix("/-! ") {
                result.push(context("heading", title, start));
            }
            continue;
        };
        let kind = &cmd[1];
        let mut modifiers = attributes
            .split_whitespace()
            .chain(line[..cmd.get(1).unwrap().start()].split_whitespace());
        let private = modifiers.clone().any(|m| m == "private");
        let unsafe_decl = modifiers.any(|m| m == "unsafe");
        attributes.push_str(line);
        if matches!(kind, "import" | "namespace" | "section" | "mutual" | "end") {
            if kind == "end" {
                scopes.pop();
            }
            let mut entry = context(kind, &attributes, start);
            entry.parent = scopes.last().copied();
            if matches!(kind, "namespace" | "section" | "mutual") {
                scopes.push(result.len());
            }
            result.push(entry);
            attributes.clear();
            continue;
        }

        let indent = raw.len() - raw.trim_start().len();
        let inductive =
            matches!(kind, "inductive" | "coinductive") || line.starts_with("class inductive ");
        let preview = inductive || matches!(kind, "class" | "structure");
        let mut members = Members::default();
        let mut header = Header::default();
        let mut body = header.append(&attributes);
        if let Some(offset) = body {
            if preview {
                members.record(&attributes[offset..], inductive);
            }
        }
        attributes.clear();
        let mut end = start;

        let mut hole = has_hole(line);
        while let Some(&(n, next)) = lines.peek() {
            let part = next.trim();
            if part.is_empty() {
                lines.next();
                continue;
            }
            let column = next.len() - next.trim_start().len();
            if (column <= indent && !CONTINUATION.is_match(part))
                || COMMAND.is_match(part)
                || part.starts_with("/-! ")
                || PREFIX.is_match(part)
            {
                break;
            }
            lines.next();
            end = n + 1;
            hole |= has_hole(part);
            if body.is_none() {
                // A match in the proposition has alternatives too. Only
                // equation-style definitions start their body at a pipe.
                if part.starts_with('|')
                    && (inductive
                        || (header.depth == 0
                            && header.match_indent.is_none_or(|i| column < i)
                            && part.contains("=>")))
                {
                    body = Some(0);
                } else {
                    body = header.append(next.trim_end());
                    if let Some(offset) = body {
                        if preview {
                            members.record(&next[offset..], inductive);
                        }
                    }
                    continue;
                }
            }
            if preview {
                members.record(next, inductive);
            }
        }

        let mut trust = Vec::new();
        if matches!(kind, "axiom" | "constant") {
            trust.push("axiom");
        }
        if kind == "opaque" {
            trust.push("opaque");
        }
        if unsafe_decl {
            trust.push("unsafe");
        }
        if hole {
            trust.push("sorry");
        }
        let preview = preview.then(|| {
            let what = if inductive { "ctor" } else { "field" };
            let plural = if members.count == 1 { "" } else { "s" };
            format!(" ({} {what}{plural})", members.count)
        });
        result.push(Declaration {
            kind: kind.into(),
            parent: scopes.last().copied(),
            name: name_range(&header.text)
                .map(|r| header.text[r].to_owned())
                .unwrap_or_default(),
            signature: header.text,
            start_line: start,
            end_line: end,
            public: !private,
            trust: trust.into_iter().map(String::from).collect(),
            preview,
            ..Default::default()
        });
    }
    Outline {
        language: "lean".into(),
        imports: Vec::new(),
        declarations: result,
        recovered: false,
        error_line: None,
    }
}

fn context(kind: &str, text: &str, start: usize) -> Declaration {
    Declaration {
        kind: kind.into(),
        signature: text.into(),
        name: text.split_once(' ').map_or("", |(_, n)| n).into(),
        start_line: start,
        end_line: start,
        public: true,
        context: true,
        ..Default::default()
    }
}

/// Preserve anonymous statements and context, shorten named declarations.
pub fn compact(label: &mut String) {
    if let Some(name) = name_range(label) {
        label.truncate(name.end);
    }
}

fn name_range(label: &str) -> Option<std::ops::Range<usize>> {
    static NAME: LazyLock<Regex> =
        LazyLock::new(|| Regex::new(r"^(?:«[^»]+»|[^\s:({\[⦃«])+").unwrap());
    let cmd = COMMAND.captures(label)?;
    if matches!(&cmd[1], "example" | "variable" | "universe" | "import") {
        return None;
    }
    let mut rest = &label[cmd.get(1).unwrap().end()..];
    if &cmd[1] == "class" && rest.starts_with(" inductive ") {
        rest = &rest[" inductive".len()..];
    }
    rest = rest.trim_start();
    let name = NAME.find(rest)?;
    let offset = label.len() - rest.len();
    Some(offset + name.start()..offset + name.end())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn large_proof() {
        let proof = "  have localFact : True := by trivial\n".repeat(20000);
        let source = format!(
            "theorem first : True := by\n{proof}  trivial\ntheorem last : True := by trivial"
        );
        assert_eq!(
            extract(&source),
            ["theorem first : True", "theorem last : True"]
        );
    }

    #[test]
    fn trust_is_local_to_each_declaration() {
        let source = r#"/-!
# Audit
/- theorem skipped : False := by sorry -/
-/
axiom assumed : True
opaque hidden : Nat := 0
unsafe def compute : Nat := 0
@[simp] private theorem helper : True := by
  /- nested /- sorry -/ -/
  sorry
theorem honest : True := by trivial -- sorry
def noise := "unsafe sorry admit"
def «sorry» := 0
theorem incomplete : True := by admit
#check sorry
"#;
        let options = Options {
            line_numbers: true,
            trust: true,
            names: true,
            ..Options::default()
        };
        let expected = [
            ":L5 [axiom] axiom assumed",
            ":L6 [opaque] opaque hidden",
            ":L7 [unsafe] unsafe def compute",
            ":L8-10 [sorry] @[simp] private theorem helper",
            ":L14 [sorry] theorem incomplete",
        ];
        assert_eq!(outline(&source.replace('\n', "\r\n"), options), expected);
        let mut public = expected.to_vec();
        public.remove(3);
        assert_eq!(
            outline(
                source,
                Options {
                    public: true,
                    ..options
                }
            ),
            public
        );
    }

    #[test]
    fn member_previews_only_count_declarations() {
        let source = "structure State where\n  value : Nat\n  valid : ∀ x, x :: [] ≠ []\n  deriving Repr\n\ninductive Step where\n| done\n| next (s : Step)\n";
        let options = Options {
            annotate: true,
            line_numbers: true,
            ..Options::default()
        };
        assert_eq!(
            outline(source, options),
            [
                ":L1-4 structure State (2 fields)",
                ":L6-8 inductive Step (2 ctors)",
            ]
        );
    }
}
