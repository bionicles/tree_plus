//! Blood declaration headers. See anomalyco/blood's docs/guide/language.md.
use super::outline::{Declaration, Outline};
use regex::Regex;
use std::sync::LazyLock;

static ITEM: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(concat!(
        r"^(?:@[\w.]+(?:\([^)]*\))?\s+)*(?:(pub|priv)\s+)?",
        r"(?:(?:linear|extern)\s+)?",
        r"(?:(namespace|fn|struct|enum|type|trait|service|layer|const)\s+([\w.]+)",
        r#"|(test|bench)\s+"((?:\\.|[^"\\])+)"#,
        r"|(impl)(?:<[^{}]*?>)?\s+([^{};]+))"
    ))
    .unwrap()
});

// Match strings before looking for comments and braces. The opening raw
// string can occur after a statement and its contents can span many lines.
static TOKEN: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r##"r#"|"(?:\\.|[^"\\])*"|//|[{}()]"##).unwrap());

#[derive(Default)]
struct Header {
    raw: bool,
    parens: usize,
    effects: usize,
    body: bool,
    depth: usize,
}

impl Header {
    fn scan<'a>(&mut self, mut line: &'a str) -> &'a str {
        if self.raw {
            let Some((_, rest)) = line.split_once("\"#") else {
                return "";
            };
            self.raw = false;
            line = rest;
        }
        let mut pos = 0;
        let mut header = line;
        while let Some(token) = TOKEN.find_at(line, pos) {
            pos = token.end();
            let before = &line[..token.start()];
            match token.as_str() {
                "r#\"" => {
                    let Some(end) = line[pos..].find("\"#") else {
                        self.raw = true;
                        return if self.body { header } else { before };
                    };
                    pos += end + 2;
                }
                "//" => return if self.body { header } else { before },
                "{" if self.body => self.depth += 1,
                "}" if self.body || self.effects == 0 => self.depth = self.depth.saturating_sub(1),
                _ if self.body => continue,
                "(" => self.parens += 1,
                ")" => self.parens = self.parens.saturating_sub(1),
                "{" => {
                    // Effect sets and postconditions belong to the signature.
                    if self.effects == 0
                        && self.parens == 0
                        && !matches!(
                            before.split_whitespace().next_back(),
                            Some("needs" | "fails" | "ensures" | "from")
                        )
                    {
                        header = before;
                        self.body = true;
                        self.depth += 1;
                        continue;
                    }
                    self.effects += 1;
                }
                "}" => self.effects = self.effects.saturating_sub(1),
                _ => {}
            }
        }
        header
    }
}

pub(super) fn extract(filename: &str, source: &str) -> Outline {
    let mut out = Outline {
        language: "blood".into(),
        ..Default::default()
    };
    let mut state = Header::default();
    let mut owners = Vec::<(usize, usize)>::new();
    let mut lines = source.lines().enumerate().peekable();
    while let Some((i, line)) = lines.next() {
        let depth = state.depth;
        while owners.last().is_some_and(|(level, _)| *level > depth) {
            owners.pop();
        }
        state.body = false;
        state.parens = 0;
        state.effects = 0;
        let header = state.scan(line.trim()).trim_end_matches([';', ' ']);
        let Some(c) = ITEM.captures(header) else {
            if filename == "package.blood" {
                if let Some(name) = header
                    .strip_prefix("name:")
                    .and_then(|v| v.trim().strip_prefix('"'))
                    .and_then(|v| v.split_once('"').map(|(name, _)| name))
                {
                    out.declarations.push(Declaration {
                        kind: "package".into(),
                        name: name.into(),
                        signature: header.into(),
                        start_line: i + 1,
                        end_line: i + 1,
                        public: true,
                        ..Default::default()
                    });
                }
            }
            continue;
        };
        // Each alternative captures a (kind, name) pair after visibility.
        let kind_index = if c.get(2).is_some() {
            2
        } else if c.get(4).is_some() {
            4
        } else {
            6
        };
        let kind = &c[kind_index];
        let mut signature = header.to_owned();
        let mut end_line = i + 1;
        while !state.body {
            let Some(&(n, next)) = lines.peek() else {
                break;
            };
            let clause = kind == "fn"
                && matches!(
                    next.split_whitespace().next(),
                    Some("needs" | "fails" | "requires" | "ensures" | "->")
                );
            if state.parens == 0 && state.effects == 0 && !clause {
                break;
            }
            if n - i > 32 || signature.len() + next.len() > 8192 || ITEM.is_match(next.trim_start())
            {
                break;
            }
            lines.next();
            signature.push('\n');
            signature.push_str(state.scan(next).trim_end_matches([';', ' ']));
            end_line = n + 1;
        }
        let parent = owners.last().map(|(_, index)| *index);
        if state.depth > depth && matches!(kind, "trait" | "service" | "layer" | "impl") {
            owners.push((state.depth, out.declarations.len()));
        }
        out.declarations.push(Declaration {
            parent,
            kind: if kind == "fn" { "function" } else { kind }.into(),
            name: c[kind_index + 1].trim().into(),
            signature,
            start_line: i + 1,
            end_line,
            public: parent.is_none_or(|p| out.declarations[p].public)
                && c.get(1).is_none_or(|m| m.as_str() != "priv"),
            test: kind == "test",
            ..Default::default()
        });
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn contracts_and_effects_continue_the_signature() {
        let map = extract("data.blood", "priv fn read(n: u64) -> u64\n    needs { Clock }\n    requires n > 0\n    ensures { result => result > 0 }\n{ n }\n");
        let d = &map.declarations[0];
        assert_eq!(d.end_line, 4);
        assert!(d.signature.ends_with("ensures { result => result > 0 }"));
        assert!(!d.public);
    }

    #[test]
    fn declarations_and_package_metadata() {
        let map = extract("storage.blood", "namespace db;\nextern service Clock {\n    fn now() -> u64;\n}\nlayer Clock.Fixed: Clock {}\n@derive(Copy) pub enum Mode { Read, Write }\nimpl std.Show for Mode {}\ntype Size = u64");
        assert_eq!(
            map.declarations
                .iter()
                .map(|d| (d.kind.as_str(), d.name.as_str()))
                .collect::<Vec<_>>(),
            [
                ("namespace", "db"),
                ("service", "Clock"),
                ("function", "now"),
                ("layer", "Clock.Fixed"),
                ("enum", "Mode"),
                ("impl", "std.Show for Mode"),
                ("type", "Size")
            ]
        );
        let package = extract("package.blood", "Package {\n name: \"store\"\n}");
        assert_eq!(package.declarations[0].name, "store");
    }
}
