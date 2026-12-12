//! Deterministic tree rendering byte-compatible with the legacy renderer
//! (rich.tree.Tree printed via a no-color Console at a fixed width).
//!
//! Reimplements the relevant parts of rich:
//! - tree guides: `"    "`, `"│   "`, `"├── "`, `"└── "`;
//! - word wrapping (`rich._wrap.divide_line` with fold=True) measured in
//!   terminal cells (emoji are 2 cells wide);
//! - trailing-space removal (legacy `remove_trailing_space`).

use std::io::{self, Write};
use unicode_width::{UnicodeWidthChar, UnicodeWidthStr};

use crate::model::{commafy, Category, TreePlus};

pub const DEFAULT_WIDTH: usize = 80;

const FILE_CHAR: &str = "📄";
const FOLDER_CHAR: &str = "📁";
const ROOT_CHAR: &str = "🌵";
const GLOB_CHAR: &str = "🌀";

fn plural(n: u64) -> &'static str {
    if n == 1 {
        ""
    } else {
        "s"
    }
}

/// Build the display label for a node (legacy `_into_rich_tree`).
pub fn node_label(node: &TreePlus) -> String {
    match node.category {
        Category::File => {
            let tokens = node.n_tokens();
            let lines = node.n_lines();
            format!(
                "{FILE_CHAR} {} ({} token{}, {} line{})",
                node.name,
                commafy(tokens),
                plural(tokens),
                commafy(lines),
                plural(lines),
            )
        }
        Category::Folder => {
            let folders = node.n_folders();
            let files = node.n_files();
            format!(
                "{FOLDER_CHAR} {} ({} folder{}, {} file{})",
                node.name,
                commafy(folders),
                plural(folders),
                commafy(files),
                plural(files),
            )
        }
        Category::Root => {
            let mut label = format!("{ROOT_CHAR} {}", node.name);
            if node.n_tokens() > 0 && node.n_lines() > 0 {
                let folders = node.n_folders();
                let files = node.n_files();
                label.push_str(&format!(
                    " ({} folder{}, {} file{})",
                    commafy(folders),
                    plural(folders),
                    commafy(files),
                    plural(files),
                ));
            }
            label
        }
        Category::Glob => {
            let n = node.subtrees.len() as u64;
            format!(
                "{GLOB_CHAR} {} ({} match{})",
                node.name,
                commafy(n),
                if n == 1 { "" } else { "es" },
            )
        }
        Category::Component => node.name.clone(),
    }
}

/// Borrow words from the input, keeping the original character offsets.
fn words(mut text: &str) -> impl Iterator<Item = (usize, &str)> {
    let mut offset = 0;
    std::iter::from_fn(move || {
        let word = text.trim_start();
        if word.is_empty() {
            return None;
        }
        let rest = word
            .trim_start_matches(|c: char| !c.is_whitespace())
            .trim_start();
        let part = &text[..text.len() - rest.len()];
        let start = offset;
        offset += part.chars().count();
        text = rest;
        Some((start, part))
    })
}

fn cell_len(s: &str) -> usize {
    if s.is_ascii() && !s.as_bytes().contains(&b'\r') {
        s.len()
    } else {
        UnicodeWidthStr::width(s)
    }
}

/// Split text into chunks of at most `width` cells (rich `chop_cells`).
fn chop_cells(text: &str, width: usize) -> Vec<String> {
    let mut lines: Vec<String> = vec![String::new()];
    let mut total_width = 0;
    for ch in text.chars() {
        let w = UnicodeWidthChar::width(ch).unwrap_or(0);
        if total_width + w > width {
            lines.push(ch.to_string());
            total_width = w;
        } else {
            lines.last_mut().unwrap().push(ch);
            total_width += w;
        }
    }
    lines
}

/// Port of `rich._wrap.divide_line` (fold=True). Returns char offsets.
fn divide_line(text: &str, width: usize) -> Vec<usize> {
    let mut break_positions: Vec<usize> = Vec::new();
    let mut cell_offset = 0usize;
    for (start, word) in words(text) {
        let word_length = cell_len(word.trim_end());
        let remaining_space = width.saturating_sub(cell_offset);
        if remaining_space >= word_length {
            cell_offset += cell_len(word);
        } else if word_length > width {
            // fold the word across multiple lines
            if word.is_ascii() {
                break_positions.extend(
                    (start..start + word.len())
                        .step_by(width)
                        .filter(|&i| i > 0),
                );
                cell_offset = (word.len() - 1) % width + 1;
                continue;
            }
            let folded = chop_cells(word, width);
            let mut start = start;
            let n = folded.len();
            for (i, line) in folded.iter().enumerate() {
                if start > 0 {
                    break_positions.push(start);
                }
                if i + 1 == n {
                    cell_offset = cell_len(line);
                } else {
                    start += line.chars().count();
                }
            }
        } else if cell_offset > 0 && start > 0 {
            break_positions.push(start);
            cell_offset = cell_len(word);
        }
    }
    break_positions
}

/// Wrap one logical line into physical lines at `width` cells.
fn wrap_line(line: &str, width: usize) -> Vec<String> {
    let width = width.max(1);
    if line.len() <= width && line.is_ascii() {
        return vec![line.to_owned()];
    }
    let breaks = divide_line(line, width);
    if breaks.is_empty() {
        return vec![line.to_string()];
    }
    let chars: Vec<char> = line.chars().collect();
    let mut out = Vec::new();
    let mut prev = 0;
    for &b in &breaks {
        out.push(chars[prev..b].iter().collect());
        prev = b;
    }
    out.push(chars[prev..].iter().collect());
    out
}

/// Expand tabs to 8-cell stops like rich's `Text.expand_tabs`.
fn expand_tabs(line: &str, tab_size: usize) -> String {
    if !line.contains('\t') {
        return line.to_string();
    }
    let mut out = String::with_capacity(line.len());
    let mut col = 0;
    for ch in line.chars() {
        if ch == '\t' {
            let pad = tab_size - (col % tab_size);
            out.extend(std::iter::repeat_n(' ', pad));
            col += pad;
        } else {
            out.push(ch);
            col += UnicodeWidthChar::width(ch).unwrap_or(0);
        }
    }
    out
}

/// Wrap a (possibly multiline) label into physical lines.
fn wrap_label(label: &str, width: usize) -> Vec<String> {
    let mut out = Vec::new();
    for logical in label.split('\n') {
        out.extend(wrap_line(&expand_tabs(logical, 8), width));
    }
    out
}

struct Renderer<W> {
    width: usize,
    out: W,
}

impl<W: Write> Renderer<W> {
    fn emit(&mut self, first: &str, rest: &str, label: &str) -> io::Result<()> {
        let avail = self.width.saturating_sub(cell_len(first)).max(1);
        if label.len() <= avail
            && !label.contains(['\n', '\t'])
            && (label.is_ascii() || cell_len(label) <= avail)
        {
            return self.line(first, label);
        }
        if label.is_ascii() && !label.contains(['\n', '\t', '\r']) {
            let mut prev = 0;
            for pos in divide_line(label, avail)
                .into_iter()
                .chain(std::iter::once(label.len()))
            {
                self.line(if prev == 0 { first } else { rest }, &label[prev..pos])?;
                prev = pos;
            }
            return Ok(());
        }
        for (i, line) in wrap_label(label, avail).into_iter().enumerate() {
            self.line(if i == 0 { first } else { rest }, &line)?;
        }
        Ok(())
    }

    fn line(&mut self, prefix: &str, label: &str) -> io::Result<()> {
        let label = label.trim_end_matches(' ');
        let prefix = if label.is_empty() {
            prefix.trim_end_matches(' ')
        } else {
            prefix
        };
        self.out.write_all(prefix.as_bytes())?;
        self.out.write_all(label.as_bytes())?;
        self.out.write_all(b"\n")
    }

    fn render_node(
        &mut self,
        node: &TreePlus,
        ancestors: &str,
        is_root: bool,
        is_last: bool,
    ) -> io::Result<()> {
        let (first, rest) = if is_root {
            (String::new(), String::new())
        } else {
            let fork = if is_last { "└── " } else { "├── " };
            let cont = if is_last { "    " } else { "│   " };
            (format!("{ancestors}{fork}"), format!("{ancestors}{cont}"))
        };
        self.emit(&first, &rest, &node_label(node))?;

        let child_ancestors = if is_root {
            String::new()
        } else if is_last {
            format!("{ancestors}    ")
        } else {
            format!("{ancestors}│   ")
        };

        if node.category == Category::File {
            let n = node.components.len();
            if let Some((last, others)) = node.components.split_last() {
                if n > 1 {
                    let fork = format!("{child_ancestors}├── ");
                    let cont = format!("{child_ancestors}│   ");
                    for component in others {
                        self.emit(&fork, &cont, component)?;
                    }
                }
                self.emit(
                    &format!("{child_ancestors}└── "),
                    &format!("{child_ancestors}    "),
                    last,
                )?;
            }
        } else {
            let n = node.subtrees.len();
            for (i, sub) in node.subtrees.iter().enumerate() {
                self.render_node(sub, &child_ancestors, false, i + 1 == n)?;
            }
        }
        Ok(())
    }
}

/// Write rows directly to a buffered sink, propagating early pipe closure.
pub fn render_to(root: &TreePlus, width: usize, out: impl Write) -> io::Result<()> {
    Renderer { width, out }.render_node(root, "", true, true)
}

pub fn render_to_string(root: &TreePlus, width: usize) -> String {
    let mut out = Vec::new();
    render_to(root, width, &mut out).expect("write to Vec");
    String::from_utf8(out).expect("rendered UTF-8")
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::model::{Category, TreePlus};

    #[test]
    fn stream_propagates_errors_and_matches_unicode_wrapping() {
        let mut file = TreePlus::new(Category::File, "demo.c");
        file.components.extend([
            "多字节\tcolumn".into(),
            "#define VERY_LONG_REGISTER_NAME".into(),
        ]);
        let mut bytes = vec![];
        render_to(&file, 16, &mut bytes).unwrap();
        assert_eq!(bytes, render_to_string(&file, 16).as_bytes());
        let err = render_to(&file, 16, &mut [0u8; 3][..]).unwrap_err();
        assert_eq!(err.kind(), io::ErrorKind::WriteZero);
    }

    #[test]
    fn single_file_render() {
        let mut file = TreePlus::new(Category::File, "file.py");
        file.token_count = 19;
        file.line_count = 3;
        file.components.push("def hello_world()".to_string());
        let s = render_to_string(&file, DEFAULT_WIDTH);
        assert_eq!(
            s,
            "📄 file.py (19 tokens, 3 lines)\n└── def hello_world()\n"
        );
    }

    #[test]
    fn wrap_matches_rich_probe() {
        // mirrors a probe of the legacy renderer
        let mut root = TreePlus::new(Category::Component, "root");
        root.category = Category::Folder; // unused; emit manually below
        let long = "function julia_is_awesome(prob::DiffEqBase.AbstractDAEProblem{uType, duType, tType, isinplace};";
        let mut r = Renderer {
            width: 80,
            out: Vec::new(),
        };
        r.emit("├── ", "│   ", long).unwrap();
        assert_eq!(
            String::from_utf8(r.out).unwrap(),
            "├── function julia_is_awesome(prob::DiffEqBase.AbstractDAEProblem{uType, duType,\n│   tType, isinplace};\n"
        );
    }

    #[test]
    fn fold_long_word() {
        let mut r = Renderer {
            width: 80,
            out: Vec::new(),
        };
        let label = format!("word {} tail", "x".repeat(100));
        r.emit("├── ", "│   ", &label).unwrap();
        let expected = format!(
            "├── word\n│   {}\n│   {} tail\n",
            "x".repeat(76),
            "x".repeat(24)
        );
        assert_eq!(String::from_utf8(r.out).unwrap(), expected);
    }

    #[test]
    fn multiline_label_continuation() {
        let mut folder = TreePlus::new(Category::Folder, "f");
        let mut file = TreePlus::new(Category::File, "a.py");
        file.components
            .push("    @staticmethod\n    def m()".to_string());
        file.components.push("class X".to_string());
        folder.subtrees.push(file);
        let s = render_to_string(&folder, DEFAULT_WIDTH);
        let expected = "\
📁 f (1 folder, 1 file)
└── 📄 a.py (0 tokens, 0 lines)
    ├──     @staticmethod
    │       def m()
    └── class X
";
        assert_eq!(s, expected);
    }
}
