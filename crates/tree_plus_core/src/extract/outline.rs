//! Source-ordered declarations. A flat arena keeps deep input safe to serialize
//! and makes a parent index sufficient to recover the lexical tree.
use serde::Serialize;

#[derive(Debug, Clone, Default, Serialize)]
pub struct Declaration {
    pub kind: String,
    pub name: String,
    pub signature: String,
    pub start_line: usize,
    pub end_line: usize,
    pub parent: Option<usize>,
    pub public: bool,
    pub trust: Vec<&'static str>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub preview: Option<String>,
    pub context: bool,
}

#[derive(Debug, Clone, Copy, Default)]
pub struct Options {
    pub names: bool,
    pub line_numbers: bool,
    pub public: bool,
    pub trust: bool,
    pub signatures: bool,
}

#[derive(Default, Debug, Clone, Serialize)]
pub struct Outline {
    pub language: &'static str,
    pub declarations: Vec<Declaration>,
    /// Tree-sitter recovered from syntax errors. Declarations may be incomplete.
    pub recovered: bool,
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
            })
            .collect()
    }
}
