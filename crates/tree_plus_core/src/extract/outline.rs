//! Source-ordered declarations. A flat arena keeps deep input safe to serialize
//! and makes a parent index sufficient to recover the lexical tree.
use serde::{Deserialize, Serialize};

#[derive(Debug, Clone, Default, Serialize, Deserialize)]
pub struct Declaration {
    pub kind: String,
    pub name: String,
    pub signature: String,
    pub start_line: usize,
    pub end_line: usize,
    pub parent: Option<usize>,
    pub public: bool,
    pub trust: Vec<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub preview: Option<String>,
    pub context: bool,
    #[serde(default, skip_serializing_if = "std::ops::Not::not")]
    pub test: bool,
}

#[derive(Debug, Clone, Copy, Default)]
pub struct Options {
    pub names: bool,
    pub line_numbers: bool,
    pub public: bool,
    pub trust: bool,
    pub signatures: bool,
}

#[derive(Default, Debug, Clone, Serialize, Deserialize)]
pub struct Outline {
    pub language: String,
    pub declarations: Vec<Declaration>,
    /// Tree-sitter recovered from syntax errors. Declarations may be incomplete.
    pub recovered: bool,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub error_line: Option<usize>,
    #[serde(default, skip_serializing_if = "Vec::is_empty")]
    pub imports: Vec<Import>,
}

impl Outline {
    pub fn filter(&mut self, opts: Options) {
        if !opts.public && !opts.trust {
            return;
        }
        let mut indices = Vec::with_capacity(self.declarations.len());
        let mut next = 0;
        self.declarations.retain_mut(|d| {
            d.parent = d.parent.and_then(|i| indices[i]);
            let keep = (!opts.public || d.public) && (!opts.trust || !d.trust.is_empty());
            indices.push(if keep { Some(next) } else { d.parent });
            next += usize::from(keep);
            keep
        });
    }

    pub fn labels(&self, opts: Options, annotate: bool) -> Vec<String> {
        let mut depth = Vec::with_capacity(self.declarations.len());
        self.declarations
            .iter()
            .map(|d| {
                let indent = if self.language == "lean" {
                    0
                } else {
                    d.parent.map_or(0, |i| usize::min(depth[i] + 1, 12))
                };
                depth.push(indent);
                let mut label = "  ".repeat(indent);
                label.push_str(&self.label(d, opts, annotate));
                label
            })
            .collect()
    }

    pub fn label(&self, d: &Declaration, opts: Options, annotate: bool) -> String {
        let mut label = String::new();
        if opts.line_numbers {
            label.push_str(&format!(":L{}", d.start_line));
            if d.end_line != d.start_line {
                label.push_str(&format!("-{}", d.end_line));
            }
            label.push(' ');
        }
        if annotate || opts.trust {
            for badge in &d.trust {
                label.push_str(&format!("[{badge}] "));
            }
        }
        if opts.names && self.language == "lean" {
            let mut short = d.signature.clone();
            super::lean::compact(&mut short);
            label.push_str(&short);
        } else if opts.names && !d.name.is_empty() {
            if d.kind == d.name
                && matches!(
                    d.kind.as_str(),
                    "init" | "deinit" | "subscript" | "constructor"
                )
            {
                label.push_str(&d.name);
            } else {
                label.push_str(&format!("{} {}", d.kind, d.name));
            }
        } else if self.language != "lean"
            && !opts.signatures
            && (d.signature.len() > 512 || d.signature.lines().count() > 8)
        {
            // Avoid flooding a repository map with decorator payloads,
            // generated types or hundreds of parameters.
            label.push_str(&format!("{} {} …", d.kind, d.name));
        } else {
            label.push_str(&d.signature);
        }
        if annotate {
            if let Some(preview) = &d.preview {
                label.push_str(preview);
            }
        }
        label
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct Import {
    pub module: String,
    pub start_line: usize,
    pub end_line: usize,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub target: Option<String>,
}

#[derive(Debug, Clone, Default)]
pub struct Query {
    pub find: Vec<String>,
    pub kinds: Vec<String>,
}

impl Query {
    pub fn active(&self) -> bool {
        !(self.find.is_empty() && self.kinds.is_empty())
    }

    fn matches(&self, items: &[Declaration], index: usize) -> bool {
        let d = &items[index];
        let named = self.find.is_empty()
            || self.find.iter().any(|q| {
                if d.name == *q {
                    return true;
                }
                let (qualifier, name) = q
                    .rsplit_once("::")
                    .or_else(|| q.rsplit_once('.'))
                    .unwrap_or(("", q));
                if d.name.rsplit("::").next() != Some(name)
                    && d.name.rsplit('.').next() != Some(name)
                {
                    return false;
                }
                let mut parent = d.parent;
                let mut rest = qualifier;
                while !rest.is_empty() {
                    let Some(i) = parent else { return false };
                    let (before, owner) = rest
                        .rsplit_once("::")
                        .or_else(|| rest.rsplit_once('.'))
                        .unwrap_or(("", rest));
                    let actual = &items[i].name;
                    if actual != owner && actual.split('<').next() != Some(owner) {
                        return false;
                    }
                    rest = before;
                    parent = items[i].parent;
                }
                true
            });
        named
            && (self.kinds.is_empty()
                || self.kinds.iter().any(|k| {
                    let kind = d.kind.as_str();
                    k == kind
                        || match k.as_str() {
                            "function" | "fn" | "func" | "fun" | "def" => matches!(
                                kind,
                                "fn" | "function"
                                    | "func"
                                    | "fun"
                                    | "def"
                                    | "method"
                                    | "prototype"
                                    | "kernel"
                                    | "component"
                            ),
                            "test" => d.test,
                            _ => false,
                        }
                }))
    }

    /// Mark enclosing declarations as navigation context. Stats count hits only.
    pub fn apply(&self, outline: &mut Outline) {
        if !self.active() {
            return;
        }
        let items = &mut outline.declarations;
        let mut keep = vec![false; items.len()];
        for i in (0..items.len()).rev() {
            if self.matches(items, i) {
                keep[i] = true;
            } else {
                items[i].context = true;
            }
            if keep[i] {
                if let Some(p) = items[i].parent {
                    keep[p] = true
                }
            }
        }
        if !keep.iter().any(|&v| v) {
            outline.imports.clear();
        }
        let mut remap = Vec::with_capacity(items.len());
        let mut next = 0;
        items.retain_mut(|d| {
            let hit = keep[remap.len()];
            remap.push(next);
            if hit {
                d.parent = d.parent.map(|p| remap[p]);
                next += 1;
            }
            hit
        });
    }
}
