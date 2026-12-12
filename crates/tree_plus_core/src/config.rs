//! Configuration for tree building (CLI flags map onto this).

use crate::count::TokenizerName;

/// Maximum token count before a file's components are skipped
/// (legacy `MAX_TOKENS`).
pub const MAX_TOKENS: u64 = 1_000_000;

/// Keep only the representation required by the caller during a large walk.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub enum Output {
    #[default]
    Both,
    Text,
    Json,
    Stats,
}

#[derive(Debug, Clone)]
pub struct TreePlusConfig {
    /// User ignore patterns (unioned with defaults unless `override_ignore`).
    pub ignore: Vec<String>,
    /// Use only user ignore patterns.
    pub override_ignore: bool,
    /// Glob patterns to keep (e.g. `*.rs`).
    pub globs: Vec<String>,
    /// Skip component extraction entirely.
    pub concise: bool,
    /// Lean source outline options.
    pub lean: crate::extract::lean::Options,
    pub output: Output,
    /// Omit C preprocessor definitions from outlines.
    pub no_macros: bool,
    pub query: crate::extract::outline::Query,
    pub dependencies: bool,
    pub source_map: bool,
    pub changed: Option<std::collections::HashSet<std::path::PathBuf>>,
    pub cache: Option<std::sync::Arc<crate::cache::Cache>>,
    pub outline: crate::extract::outline::Options,
    /// Tokenizer (only `Wc` is supported in the Rust port).
    pub tokenizer: TokenizerName,
    /// Compatibility switch for callers of the original plain-text renderer.
    pub syntax: bool,
    /// Maximum tokens before skipping component extraction.
    pub max_tokens: u64,
}

impl Default for TreePlusConfig {
    fn default() -> Self {
        TreePlusConfig {
            ignore: Vec::new(),
            override_ignore: false,
            globs: Vec::new(),
            concise: false,
            lean: Default::default(),
            output: Output::Both,
            no_macros: false,
            query: Default::default(),
            dependencies: false,
            source_map: false,
            changed: None,
            cache: None,
            outline: Default::default(),
            tokenizer: TokenizerName::Wc,
            syntax: false,
            max_tokens: MAX_TOKENS,
        }
    }
}
