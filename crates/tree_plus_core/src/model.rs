//! Core data model: `TreePlus` and `Category`.
//!
//! Mirrors the Python `tree_plus_src.engine.TreePlus` dataclass for the
//! version-1 scope (local filesystem mode: ROOT, GLOB, FOLDER, FILE,
//! COMPONENT categories; URL/TAG are deferred web-mode categories).

/// Category of a `TreePlus` node.
#[derive(serde::Serialize, Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum Category {
    Root,
    Glob,
    Folder,
    File,
    Component,
}

/// A node in the tree_plus tree.
///
/// `components` holds the extracted display labels for FILE nodes
/// (the legacy Python stored these in `subtrees` as `List[str]`).
#[derive(serde::Serialize, Debug, Clone)]
pub struct TreePlus {
    pub category: Category,
    pub name: String,
    pub line_count: u64,
    pub token_count: u64,
    /// Child trees (folders/files/globs under folders or root).
    pub subtrees: Vec<TreePlus>,
    /// Extracted component labels (only for FILE nodes).
    pub components: Vec<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub outline: Option<crate::extract::outline::Outline>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub path: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub diagnostic: Option<String>,
    #[serde(skip)]
    pub(crate) summary: Option<Box<(String, DeclarationCounts)>>,
}

impl TreePlus {
    pub fn new(category: Category, name: impl Into<String>) -> Self {
        TreePlus {
            category,
            name: name.into(),
            line_count: 0,
            token_count: 0,
            subtrees: Vec::new(),
            components: Vec::new(),
            outline: None,
            path: None,
            diagnostic: None,
            summary: None,
        }
    }

    pub fn is_folder(&self) -> bool {
        self.category == Category::Folder
    }

    pub fn is_file(&self) -> bool {
        self.category == Category::File
    }

    /// Total folder count including self (legacy `n_folders`).
    pub fn n_folders(&self) -> u64 {
        let own = u64::from(self.is_folder());
        self.subtrees.iter().map(TreePlus::n_folders).sum::<u64>() + own
    }

    /// Total file count (legacy `n_files`).
    pub fn n_files(&self) -> u64 {
        let own = u64::from(self.is_file());
        self.subtrees.iter().map(TreePlus::n_files).sum::<u64>() + own
    }

    /// Total line count (legacy `n_lines`).
    pub fn n_lines(&self) -> u64 {
        self.line_count + self.subtrees.iter().map(TreePlus::n_lines).sum::<u64>()
    }

    /// Total token count (legacy `n_tokens`).
    pub fn n_tokens(&self) -> u64 {
        self.token_count + self.subtrees.iter().map(TreePlus::n_tokens).sum::<u64>()
    }

    /// Legacy `stats()` string, e.g. `1 folder(s), 6 file(s), 1,234 line(s), 5,678 token(s)`.
    pub fn stats(&self) -> String {
        format!(
            "{} folder(s), {} file(s), {} line(s), {} token(s)",
            commafy(self.n_folders()),
            commafy(self.n_files()),
            commafy(self.n_lines()),
            commafy(self.n_tokens()),
        )
    }
}

/// Format an integer with thousands separators like Python's `{:,}`.
pub fn commafy(n: u64) -> String {
    let digits = n.to_string();
    let mut out = String::with_capacity(digits.len() + digits.len() / 3);
    let offset = digits.len() % 3;
    for (i, ch) in digits.chars().enumerate() {
        if i != 0 && (i + 3 - offset).is_multiple_of(3) {
            out.push(',');
        }
        out.push(ch);
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn commafy_matches_python_format() {
        assert_eq!(commafy(0), "0");
        assert_eq!(commafy(999), "999");
        assert_eq!(commafy(1000), "1,000");
        assert_eq!(commafy(1234567), "1,234,567");
    }

    #[test]
    fn counts_roll_up() {
        let mut folder = TreePlus::new(Category::Folder, "f");
        let mut file = TreePlus::new(Category::File, "a.py");
        file.line_count = 10;
        file.token_count = 100;
        folder.subtrees.push(file);
        assert_eq!(folder.n_folders(), 1);
        assert_eq!(folder.n_files(), 1);
        assert_eq!(folder.n_lines(), 10);
        assert_eq!(folder.n_tokens(), 100);
    }
}

pub type DeclarationStats = std::collections::BTreeMap<String, DeclarationCounts>;

#[derive(Clone, Debug, Default, serde::Serialize)]
pub struct DeclarationCounts {
    pub total: usize,
    pub public: usize,
    pub flagged: usize,
    pub max_lines: usize,
    pub by_kind: std::collections::BTreeMap<String, usize>,
}

impl TreePlus {
    pub fn declaration_stats(&self) -> DeclarationStats {
        let mut stats = DeclarationStats::new();
        let mut stack = vec![self];
        while let Some(node) = stack.pop() {
            stack.extend(&node.subtrees);
            if let Some(outline) = &node.outline {
                let counts = stats.entry(outline.language.clone()).or_default();
                counts.record(outline);
            }
            if let Some((language, summary)) = node.summary.as_deref() {
                let counts = stats.entry(language.clone()).or_default();
                counts.total += summary.total;
                counts.public += summary.public;
                counts.flagged += summary.flagged;
                counts.max_lines = counts.max_lines.max(summary.max_lines);
                for (kind, n) in &summary.by_kind {
                    *counts.by_kind.entry(kind.clone()).or_default() += n;
                }
            }
        }
        stats
    }
}

impl DeclarationCounts {
    pub(crate) fn record(&mut self, outline: &crate::extract::outline::Outline) {
        for d in outline.declarations.iter().filter(|d| !d.context) {
            self.total += 1;
            self.public += usize::from(d.public);
            self.flagged += usize::from(!d.trust.is_empty());
            self.max_lines = self
                .max_lines
                .max(d.end_line.saturating_sub(d.start_line) + 1);
            if let Some(n) = self.by_kind.get_mut(&d.kind) {
                *n += 1;
            } else {
                self.by_kind.insert(d.kind.clone(), 1);
            }
        }
    }
}
