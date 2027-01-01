//! Lightweight declaration scanners for languages without a bundled grammar.
//! Each rule captures a name, optionally preceded by a source-defined kind.
//! Compile only the rules needed by files encountered during the walk.
use super::outline::{Declaration, Outline};
use regex::Regex;
use std::sync::LazyLock;

type Rules = &'static [(&'static str, Regex)];

macro_rules! rules {
    ($($kind:literal => $pattern:literal),+ $(,)?) => {{
        static RULES: LazyLock<Vec<(&str, Regex)>> = LazyLock::new(|| vec![
            $(($kind, Regex::new(concat!("^", $pattern)).unwrap())),+
        ]);
        RULES.as_slice()
    }};
}

fn detect(ext: &str, source: &str) -> Option<(&'static str, Rules)> {
    Some(match ext {
        ".mlir" => (
            "mlir",
            rules! {
                "function" => r"(?:func\.func|llvm\.func|gpu\.func|tt\.func|func)\s+(?:(?:private|public|internal)\s+)?@([\w.$-]+)",
                "module" => r"(?:gpu\.)?module\s+@([\w.$-]+)"
            },
        ),
        ".agda" | ".lagda" => (
            "agda",
            rules! {
                "" => r"(module|record|data|field|pattern)\s+([^\s:]+)",
                "function" => r"([^\s:]+)\s+:\s+"
            },
        ),
        ".v" | ".rocq" | ".coq"
            if ext != ".v"
                || source.lines().any(|l| {
                    l.trim_start().starts_with("From ")
                        || matches!(
                            l.split_whitespace().next(),
                            Some(
                                "Lemma"
                                    | "Theorem"
                                    | "Proof."
                                    | "Require"
                                    | "Definition"
                                    | "Inductive"
                                    | "Fixpoint"
                                    | "Module"
                                    | "Section"
                                    | "Record"
                                    | "Example"
                                    | "Goal"
                            )
                        )
                }) =>
        {
            (
                "rocq",
                rules! {
                    "" => r"(?:(?:Local|Global|Program|Polymorphic|Export)\s+)*(Lemma|Theorem|Corollary|Proposition|Fact|Example|Definition|Axiom|Inductive|CoInductive|Fixpoint|CoFixpoint|Module|Section|Record|Class|Instance|Ltac)\s+([\w']+)"
                },
            )
        }
        ".fst" | ".fsti" => (
            "fstar",
            rules! {
                "" => r"(?:(?:private|assume|unfold|inline_for_extraction|noeq)\s+)*(module|let|val|type|class|effect|exception)\s+(?:rec\s+)?([\w.']+)"
            },
        ),
        ".dfy" => (
            "dafny",
            rules! {
                "" => r"(?:(?:ghost|static|opaque|abstract|least|greatest)\s+)*(method|function|lemma|class|module|predicate|datatype|type|trait|newtype|iterator|const)\s+(?:method\s+)?(?:\{:[^}]*\}\s*)?([\w.']+)"
            },
        ),
        ".tla" => (
            "tla",
            rules! {
                "module" => r"-+\s*MODULE\s+(\w+)",
                "" => r"(THEOREM|LEMMA|CONSTANTS?|VARIABLES?)\s+(\w+)",
                "operator" => r"(?:LOCAL\s+)?(\w+)(?:\([^)]*\))?\s*=="
            },
        ),
        ".idr" | ".lidr" => (
            "idris",
            rules! {
                "" => r"(?:>\s*)?(?:public export\s+|export\s+)?(module|record|data|interface|namespace|implementation)\s+([\w.']+)",
                "function" => r"(?:>\s*)?(?:public export\s+|export\s+)?([\w']+)\s*:\s+"
            },
        ),
        ".odin" => (
            "odin",
            rules! {
                "function" => r"(\w+)\s*::\s*proc\b",
                "type" => r"(\w+)\s*::\s*(?:struct|union|enum|distinct|bit_field)\b",
                "package" => r"package\s+(\w+)"
            },
        ),
        ".nim" | ".nims" => (
            "nim",
            rules! {
                "function" => r"(?:proc|func|method|iterator|converter)\s+([\w.]+|`[^`]+`)",
                "" => r"(template|macro|type|const)\s+(\w+)",
                "type" => r"(\w+)\*?\s*=\s*(?:ref\s+)?(?:object|enum|distinct)\b"
            },
        ),
        ".ha" => (
            "hare",
            rules! {
                "function" => r"(?:export\s+)?fn\s+(\w+)",
                "" => r"(?:export\s+)?(type|def|let|const)\s+(\w+)"
            },
        ),
        ".v" => (
            "v",
            rules! {
                "function" => r"(?:pub\s+)?fn\s+(?:\([^)]*\)\s*)?([\w.]+)",
                "" => r"(?:pub\s+)?(module|struct|interface|type|enum|const)\s+(\w+)"
            },
        ),
        ".carbon" => (
            "carbon",
            rules! {
                "function" => r"(?:(?:private|protected|virtual|abstract|impl)\s+)*fn\s+([\w.]+)",
                "" => r"(package|class|interface|namespace|choice|alias)\s+(\w+)"
            },
        ),
        ".scss" => (
            "scss",
            rules! {
                "" => r"@(mixin|function|keyframes|layer)\s+([\w-]+)",
                "variable" => r"\$([\w-]+)\s*:",
                "selector" => r"([.#&:\[\w*][^{};]*)\{"
            },
        ),
        ".dockerfile" => (
            "dockerfile",
            rules! {
                "stage"=>r"(?i)FROM\s+(?:--platform=\S+\s+)?\S+\s+AS\s+([\w.-]+)",
                "image"=>r"(?i)FROM\s+(?:--platform=\S+\s+)?(\S+)",
                ""=>r"(?i)(ARG|ENV|EXPOSE|WORKDIR|USER)\s+([^\s=]+)"
            },
        ),
        ".cue" => (
            "cue",
            rules! {
                "package"=>r"package\s+(\w+)",
                "definition"=>r"(_?#[\w-]+)\s*:",
                "field"=>r"([\w-]+)[!?]?\s*:"
            },
        ),
        ".groovy" | ".gradle" | ".gvy" => (
            "groovy",
            rules! {
                ""=>r"(?:(?:public|private|abstract|final|static)\s+)*(class|interface|trait|enum|package|task)\s+([\w.]+)",
                "function"=>r"(?:(?:static|public|private|protected|final)\s+)*(?:def|void|[A-Z]\w*(?:<[^>]+>)?)\s+(\w+)\s*\(",
                "task"=>r#"tasks\.(?:register|create)\(\s*['"]([^'"]+)"#
            },
        ),
        ".pas" | ".dpr" | ".dpk" => (
            "delphi",
            rules! {
                ""=>r"(?i)(?:class\s+)?(unit|program|library|package|procedure|function|constructor|destructor|property)\s+([\w.]+)",
                "type"=>r"(?i)(\w+)\s*=\s*(?:class|record|interface)\b"
            },
        ),
        ".abap" => (
            "abap",
            rules! {
                ""=>r"(?i)(CLASS|INTERFACE|METHOD|METHODS|CLASS-METHODS|REPORT|FUNCTION|FORM|MODULE)\s+([\w/~]+)"
            },
        ),
        ".cls" | ".trigger" => (
            "apex",
            rules! {
                ""=>r"(?i)(?:(?:public|private|global|with|without|inherited|sharing|virtual|abstract)\s+)*(class|interface|enum|trigger)\s+(\w+)",
                "method"=>r"(?i)(?:@\w+\s+)*(?:public|global|private|protected|static|testmethod)\s+(?:(?:virtual|override|static|testmethod)\s+)*[\w.<>,]+\s+(\w+)\s*\("
            },
        ),
        ".prisma" => (
            "prisma",
            rules! {
                ""=>r"(model|enum|type|generator|datasource|view)\s+(\w+)"
            },
        ),
        ".roc" => (
            "roc",
            rules! {
                "function"=>r"(\w+)\s*=\s*(?:\||\\)",
                "type"=>r"([A-Z]\w*)\b[^:=]*(?::=|:)",
                "binding"=>r"([a-z]\w*)\s*[:=]"
            },
        ),
        ".tpl" => (
            "helm",
            rules! {
                "template"=>r#"\{\{-?\s*(?:define|block)\s+"([^"]+)""#
            },
        ),
        ".php" => (
            "php",
            rules! {
                "" => r"(?i)(?:<\?php\s+)?(?:(?:abstract|final|public|private|protected|static|readonly)\s+)*(class|enum|interface|trait|namespace|function|const)\s+&?([\w\\]+)"
            },
        ),
        ".ps1" | ".psm1" => (
            "powershell",
            rules! {
                "" => r"(?i)(function|filter|class|enum|workflow|configuration)\s+([\w:.-]+)",
                "parameter" => r"(?i)(param)\s*\(",
                "method" => r"(\w+)\s*\([^)]*\)\s*\{",
                "method" => r"(?i)(?:static\s+)?\[[\w.\[\]]+\]\s*(\w+)\s*\("
            },
        ),
        ".zig" => (
            "zig",
            rules! {
                "function" => r#"(?:(?:pub|export|extern|inline|noinline)\s+)*fn\s+(@\"[^"]+\"|\w+)"#,
                "test" => r#"test\s+"([^"]+)""#,
                "type" => r"(?:pub\s+)?const\s+(\w+)\s*=\s*(?:packed\s+|extern\s+)?(?:struct|union|enum|opaque|error)\b",
                "const" => r"pub\s+const\s+(\w+)"
            },
        ),
        ".rb" | ".cr" => (
            if ext == ".rb" { "ruby" } else { "crystal" },
            rules! {
                "" => r"(?:abstract\s+)?(class|module|struct|enum|lib|macro)\s+([\w:]+)",
                "function" => r"(?:(?:public|private|protected|abstract)\s+)?def\s+([\w.:?!+=\[\]-]+)"
            },
        ),
        ".jl" => (
            "julia",
            rules! {
                "" => r"(?:(?:\w+\.)?@\w+\s+)*(?:mutable\s+|abstract\s+)?(module|baremodule|struct|type|function|macro|const)\s+([\w.!\p{Sm}]+)",
                "function" => r"([\w.!\p{Sm}]+)(?:\{[^}]*\})?\([^)]*\)\s*(?:where\s+[^=]+)?=\s*[^=]"
            },
        ),
        ".scala" | ".sc" => (
            "scala",
            rules! {
                "" => r"(?:(?:case|sealed|private|protected|final|abstract|override|implicit|open|inline|lazy)\s+)*(class|trait|object|enum|type|given|package|def|val|var)\s+([\w.]+)"
            },
        ),
        ".pl" | ".pm" => (
            "perl",
            rules! {
                "package" => r"package\s+([\w:]+)",
                "function" => r"sub\s+([\w:]+)"
            },
        ),
        ".hs" => (
            "haskell",
            rules! {
                "" => r"(module|data|type|newtype|class|instance|pattern)\s+([\w.']+)",
                "function" => r"([\w']+)\s*::"
            },
        ),
        ".fs" | ".fsi" | ".fsx" | ".ml" | ".mli" => (
            if ext.starts_with(".f") {
                "fsharp"
            } else {
                "ocaml"
            },
            rules! {
                "" => r"(module|namespace|type|class|exception|let|val|member|method|and|external)\s+(?:(?:rec|mutable|inline|private|internal|public|virtual|type)\s+)*(?:'[\w]+\s+)?([\w.']+)"
            },
        ),
        ".lisp" | ".el" | ".cl" | ".clj" | ".cljs" | ".cljc" | ".scm" | ".rkt" => (
            match ext {
                ".scm" => "scheme",
                ".rkt" => "racket",
                ".clj" | ".cljs" | ".cljc" => "clojure",
                _ => "lisp",
            },
            rules! {
                "function" => r"(?i)\((?:(?:defun|defn-?|defmethod|defmacro|defsubst|defgeneric)\s+|define\s+\(\s*)([^\s()\[\]]+)",
                "struct" => r"(?i)\((?:defstruct|struct)\s+\(?([^\s()]+)",
                "" => r"(?i)\((ns|define|define-syntax|provide|def|defvar|defparameter|defconstant|defclass|defrecord|defprotocol|deftype|defonce|defcustom|defmulti|defpackage|in-package)\s+([^\s()]+)"
            },
        ),
        ".erl" | ".hrl" => (
            "erlang",
            rules! {
                "" => r"-(module|record|define|type|opaque|spec|callback|behaviour)\s*\(?\s*([\w:']+)",
                "function" => r"([a-z][\w@]*)\s*\(.*\).*->"
            },
        ),
        ".capnp" => (
            "capnp",
            rules! {
                "" => r"(struct|enum|interface|using|const|annotation)\s+(\w+)",
                "method" => r"(\w+)\s*@\d+\s*\(",
                "field" => r"(\w+)\s*@\d+"
            },
        ),
        ".tex" => (
            "latex",
            rules! {
                "" => r"\\(title|author|date|part|chapter|section|subsection|subsubsection|paragraph|label|input|include|begin|newcommand|newenvironment)\*?(?:\[[^]]*\])?\{([^}]+)\}"
            },
        ),
        ".f" | ".for" | ".f77" | ".f90" | ".f95" | ".f03" | ".f08" | ".f18" => (
            "fortran",
            rules! {
                "" => r"(?i)(?:(?:pure|elemental|recursive|impure|real|double precision|integer|logical|character|complex)(?:\([^)]*\))?\s+)*(program|module|submodule|subroutine|function|interface|type)\s+(?:::\s*)?(\w+)"
            },
        ),
        ".tf" => (
            "terraform",
            rules! {
                "" => r#"(resource|data|module|variable|output|provider|backend|check|provisioner)\s+"([^"]+)"(?:\s+"([^"]+)")?"#,
                "block" => r"(terraform|locals|moved|import)\s*\{"
            },
        ),
        ".hcl" => (
            "hcl",
            rules! {
                "block" => r#"([\w-]+)(?:\s+"([^"]+)")?(?:\s+"([^"]+)")?\s*\{"#,
                "attribute" => r"([\w-]+)\s*="
            },
        ),
        ".thy" => (
            "isabelle",
            rules! {
                "" => r"(theory|imports|class|locale|context|definition|fun|function|primrec|datatype|type_synonym|lemma|theorem|corollary|proposition|abbreviation|inductive|instance|interpretation|axiomatization)\s+([\w.']+)",
                "" => r"(section|subsection|subsubsection|chapter)\s+(?:\\<open>|‹)(.+?)(?:\\<close>|›)"
            },
        ),
        ".lua" => (
            "lua",
            rules! {
                "function" => r"(?:local\s+)?function\s+([\w.:]+)",
                "function" => r"(?:local\s+)?([\w.]+)\s*=\s*function\b"
            },
        ),
        ".tcl" => (
            "tcl",
            rules! {
                "function" => r"proc\s+([\w:-]+)",
                "namespace" => r"namespace\s+eval\s+([\w:]+)"
            },
        ),
        ".mm" | ".m"
            if ext == ".mm"
                || source.lines().any(|l| {
                    ["@interface", "@implementation", "@protocol", "#import"]
                        .iter()
                        .any(|p| l.trim_start().starts_with(p))
                }) =>
        {
            (
                "objective-c",
                rules! {
                    "" => r"@(interface|implementation|protocol|class)\s+(\w+)",
                    "method" => r"[-+]\s*\([^)]+\)\s*(\w+)",
                    "function" => r"(?:static\s+)?\w+\s+\*?(\w+)\s*\(",
                    "property" => r"@property\b.*?(\w+)\s*;"
                },
            )
        }
        ".m" | ".matlab" => (
            "matlab",
            rules! {
                "class" => r"classdef\s+(?:\([^)]+\)\s*)?(\w+)",
                "function" => r"function\s+(?:(?:\[[^]]+\]|\w+)\s*=\s*)?(\w+)"
            },
        ),
        ".r" => (
            "r",
            rules! {
                "function" => r"([\w.]+)\s*(?:<-|=)\s*(?:function|\\)\s*\(",
                "class" => r#"class\(([\w.]+)\)\s*<-"#,
                "" => r#"(setClass|setMethod|setGeneric)\s*\(\s*["']([^"']+)"#
            },
        ),
        ".nb" | ".wl" => (
            "wolfram",
            rules! {
                "function" => r"([\w$]+)\[.*\]\s*:?=",
                "package" => r#"BeginPackage\["([^"]+)""#
            },
        ),
        ".cbl" | ".cobol" | ".cob" => (
            "cobol",
            rules! {
                "program" => r"(?i)(?:\d{6}\s+)?PROGRAM-ID\.\s+([\w-]+)",
                "division" => r"(?i)(?:\d{6}\s+)?([\w-]+)\s+DIVISION\.",
                "section" => r"(?i)(?:\d{6}\s+)?([\w-]+)\s+SECTION\.",
                "field" => r"(?i)(?:\d{6}\s+)?\d\d\s+([\w-]+)"
            },
        ),
        ".apl" => (
            "apl",
            rules! {
                "" => r"(?i):(namespace|class|interface)\s+(\w+)",
                "function" => r"∇\s*(?:\w+←)?(\w+)",
                "binding" => r"(\w+)\s*←"
            },
        ),
        ".metal" | ".glsl" | ".vert" | ".frag" | ".comp" => (
            if ext == ".metal" { "metal" } else { "glsl" },
            rules! {
                "" => r"(struct|enum|class|namespace)\s+(\w+)",
                "function" => r"(?:(?:kernel|vertex|fragment|static|inline|constexpr|highp|lowp|mediump)\s+)*[\w:<>]+\s+(\w+)\s*\(",
                "uniform" => r"(?:layout\s*\([^)]*\)\s*)?uniform\s+(?:(?:highp|lowp|mediump)\s+)?\w+\s+(\w+)"
            },
        ),
        ".wgsl" => (
            "wgsl",
            rules! {
                "function" => r"(?:@\w+(?:\([^)]*\))?\s*)*fn\s+(\w+)",
                "" => r"(?:@\w+(?:\([^)]*\))?\s*)*(struct|alias|override|const|var)(?:<[^>]+>)?\s+(\w+)"
            },
        ),
        ".dart" => (
            "dart",
            rules! {
                "" => r"(?:(?:abstract|base|final|interface|sealed)\s+)*(class|enum|mixin|extension|typedef|library)\s+(\w+)",
                "function" => r"(?:static\s+)?(?:[\w<>?,.]+\s+)?([\w.]+)\s*\([^;]*\)\s*(?:async\*?\s*)?(?:=>|\{)"
            },
        ),
        ".ex" | ".exs" => (
            "elixir",
            rules! {
                "module" => r"defmodule\s+([\w.]+)",
                "function" => r"def(?:p|macro|macrop|delegate)?\s+([\w!?]+)",
                "" => r"(defprotocol|defimpl)\s+([\w.]+)"
            },
        ),
        ".bas" => (
            "vba",
            rules! {
                "" => r"(?i)(?:(?:public|private|friend|static)\s+)*(class|sub|function|enum|type|property)\s+(?:(?:Get|Let|Set)\s+)?(\w+)"
            },
        ),
        ".sas" => (
            "sas",
            rules! {
                "" => r"(?i)%?(macro|data|proc|create table)\s+([\w.]+)"
            },
        ),
        ".css" => (
            "css",
            rules! {
                "" => r"@(layer|keyframes|property|container)\s+([\w-]+)",
                "property" => r"(--[\w-]+)\s*:",
                "selector" => r"([.#&:\[\w*][^{};]*)\{"
            },
        ),
        ".gd" => (
            "gdscript",
            rules! {
                "function" => r"(?:static\s+)?func\s+(\w+)",
                "" => r"(?:@export\s+)?(class_name|class|signal|enum|var|const)\s+(\w+)"
            },
        ),
        ".mojo" | ".🔥" => (
            "mojo",
            rules! {
                "function" => r"(?:@\w+(?:\([^)]*\))?\s+)*(?:fn|def)\s+(\w+)",
                "" => r"(struct|trait|alias)\s+(\w+)"
            },
        ),
        ".gleam" => (
            "gleam",
            rules! {
                "function" => r"(?:pub\s+)?fn\s+(\w+)",
                "" => r"(?:pub\s+)?(?:opaque\s+)?(type|const)\s+(\w+)"
            },
        ),
        ".nix" => ("nix", rules! {"binding" => r"([\w.'-]+)\s*="}),
        ".sol" => (
            "solidity",
            rules! {
                "" => r"(?:abstract\s+)?(contract|interface|library|function|modifier|event|error|struct|enum|type)\s+(\w+)"
            },
        ),
        ".typ" => (
            "typst",
            rules! {
                "heading" => r"=+\s+(.+)",
                "let" => r"#let\s+([\w-]+)"
            },
        ),
        _ => return None,
    })
}

// Locate the end of a parameter list without including the function body.
fn closing(text: &str, left: char, right: char) -> Option<usize> {
    let mut depth = 0;
    for (index, c) in text.char_indices() {
        if c == left {
            depth += 1;
        } else if c == right && depth > 0 {
            depth -= 1;
            if depth == 0 {
                return Some(index + c.len_utf8());
            }
        }
    }
    None
}

pub(super) fn extract(ext: &str, source: &str) -> Option<Outline> {
    let (language, rules) = detect(ext, source)?;
    let mut out = Outline {
        language: language.into(),
        ..Default::default()
    };
    let comment = match language {
        "ocaml" | "fsharp" | "isabelle" | "wolfram" => Some(("(*", "*)")),
        "julia" => Some(("#=", "=#")),
        "lua" => Some(("--[[", "]]")),
        "groovy" | "apex" | "carbon" | "v" | "odin" | "scss" | "prisma" | "dafny" | "cue"
        | "php" | "dart" | "scala" | "metal" | "glsl" | "wgsl" | "css" | "solidity"
        | "objective-c" | "terraform" | "hcl" | "sas" | "nix" => Some(("/*", "*/")),
        _ => None,
    };
    let mut in_comment = false;
    let mut depth = 0i32;
    let mut local_after = None;
    let mut skip_header_until = 0;
    let mut continuation = false;
    let mut lines = source.lines().enumerate().peekable();
    while let Some((i, raw)) = lines.next() {
        let mut line = raw.trim();
        if let Some((start, end)) = comment {
            while in_comment || line.starts_with(start) {
                let Some((_, rest)) = line.split_once(end) else {
                    in_comment = true;
                    line = "";
                    break;
                };
                in_comment = false;
                line = rest.trim_start();
            }
        }
        if line.is_empty() || line.starts_with("//") {
            continue;
        }
        let indent = raw.len() - raw.trim_start().len();
        if local_after.is_some_and(|start| indent <= start) {
            local_after = None;
        }
        let clause = continuation;
        continuation =
            language == "erlang" && line.split('%').next().unwrap().trim_end().ends_with(';');
        if matches!(language, "wgsl" | "glsl" | "metal" | "hare") {
            let nested = depth > 0;
            for b in line.split("//").next().unwrap().bytes() {
                match b {
                    b'{' => depth += 1,
                    b'}' => depth = (depth - 1).max(0),
                    _ => {}
                }
            }
            if nested || i < skip_header_until {
                continue;
            }
        }
        if matches!(
            language,
            "dart" | "metal" | "glsl" | "objective-c" | "powershell"
        ) && matches!(
            line.split([' ', '\t', '(']).next(),
            Some(
                "return"
                    | "throw"
                    | "new"
                    | "if"
                    | "while"
                    | "switch"
                    | "for"
                    | "else"
                    | "await"
                    | "catch"
                    | "foreach"
                    | "using"
            )
        ) {
            continue;
        }
        let mut end_line = i + 1;
        let joined;
        if language == "cobol" && line.eq_ignore_ascii_case("PROGRAM-ID.") {
            if let Some((n, next)) = lines.next() {
                end_line = n + 1;
                joined = format!("{line} {}", next.trim());
                line = &joined;
            }
        }
        for &(fixed, ref re) in rules {
            let Some(c) = re.captures(line) else { continue };
            let (kind, index) = if fixed.is_empty() {
                (&c[1], 2)
            } else {
                (fixed, 1)
            };
            let mut name = c[index].trim().to_owned();
            for label in c.iter().skip(index + 1).flatten() {
                name.push('.');
                name.push_str(label.as_str());
            }
            if name.is_empty() {
                continue;
            }
            if local_after.is_some()
                && matches!(
                    (language, kind),
                    ("ocaml", "let") | ("gdscript", "var" | "const")
                )
            {
                continue;
            }
            if matches!(
                (language, kind),
                ("ocaml", "let") | ("gdscript", "function")
            ) {
                local_after = Some(indent);
            }
            if clause
                && kind == "function"
                && out
                    .declarations
                    .last()
                    .is_some_and(|d| d.name == name && d.kind == kind)
            {
                continue;
            }
            // Bound lookahead on malformed signatures and leave subsequent
            // declarations untouched when no closing parenthesis is found.
            let (left, right) = if language == "tcl" {
                ('{', '}')
            } else {
                ('(', ')')
            };
            let mut header = std::borrow::Cow::Borrowed(line);
            if matches!(
                kind,
                "function"
                    | "method"
                    | "constructor"
                    | "subroutine"
                    | "def"
                    | "parameter"
                    | "SUBROUTINE"
            ) && !line.starts_with('(')
                && line.contains(left)
                && closing(line, left, right).is_none()
                && line.len() < 8192
            {
                let mut pending = line.to_owned();
                for (n, next) in lines.clone().take(32) {
                    if pending.len() + next.len() > 8192 {
                        break;
                    }
                    pending.push('\n');
                    pending.push_str(next.trim_end());
                    if closing(&pending, left, right).is_some() {
                        header = std::borrow::Cow::Owned(pending);
                        end_line = n + 1;
                        break;
                    }
                }
            }
            if matches!(language, "metal" | "glsl" | "wgsl") {
                skip_header_until = end_line;
            }
            let line = header.as_ref();
            let signature = match language {
                "hcl" if kind == "attribute" => name.clone(),
                "tcl" if kind == "function" => {
                    line[..closing(line, left, right).unwrap_or(line.len())].to_owned()
                }
                "dart" if line.contains('(') => {
                    let end = closing(line, left, right).unwrap_or(line.len());
                    let suffix = line[end..]
                        .split("=>")
                        .next()
                        .unwrap()
                        .split('{')
                        .next()
                        .unwrap();
                    line[..end + suffix.len()]
                        .trim_end()
                        .trim_end_matches(';')
                        .to_owned()
                }
                "dockerfile" if matches!(kind.to_ascii_lowercase().as_str(), "arg" | "env") => {
                    format!("{kind} {name}")
                }
                "nix" => name.clone(),
                "groovy" | "apex" | "carbon" | "v" | "odin" | "scss" | "prisma" | "dafny"
                | "cue" | "hare" | "mlir" => line.split('{').next().unwrap().trim_end().to_owned(),
                "terraform" | "hcl" | "css" | "zig" | "wgsl" | "metal" | "glsl" | "php"
                | "scala" | "powershell" | "solidity" | "dart" | "gleam" | "perl" | "capnp"
                | "r" => line
                    .split('{')
                    .next()
                    .unwrap()
                    .trim_end()
                    .trim_end_matches(';')
                    .to_owned(),
                _ => line.to_owned(),
            };
            let public = !line.split_whitespace().take(4).any(|w| {
                matches!(
                    w,
                    "private" | "protected" | "internal" | "Private" | "defp" | "defmacrop"
                )
            }) && match language {
                "zig" | "gleam" => line.starts_with("pub ") || line.starts_with("export "),
                "v" => line.starts_with("pub "),
                "hare" => line.starts_with("export "),
                "nim" => line.contains(&format!("{name}*")),
                "lua" => !line.starts_with("local "),
                "dart" => !name.starts_with('_'),
                _ => true,
            };
            out.declarations.push(Declaration {
                kind: kind.to_ascii_lowercase(),
                name,
                signature,
                start_line: i + 1,
                end_line,
                public,
                test: kind == "test",
                ..Default::default()
            });
            break;
        }
    }
    Some(out)
}

#[cfg(test)]
fn probe(ext: &str, source: &str) -> Outline {
    if let Some(lang) = super::treesitter::declarations::detect(ext, "", source) {
        super::treesitter::declarations::extract(lang, source).unwrap()
    } else {
        extract(ext, source).unwrap()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn declarations_only() {
        for (ext, source, want) in [
            (".dart", "switch(x) {\nvoid main() {", vec!["main"]),
            (
                ".cs",
                "/*\npublic void Fake() {}\n*/\npublic void Run() {}",
                vec!["Run"],
            ),
            (
                ".wgsl",
                "@vertex\nfn go() {\n var tmp: u32;\n}\nconst WIDTH = 4;",
                vec!["go", "WIDTH"],
            ),
            (
                ".jl",
                "Base.@kwdef mutable struct Param\n∑(x,y) = x+y",
                vec!["Param", "∑"],
            ),
            (
                ".m",
                "@implementation App\nvoid sayHelloWorld() {}",
                vec!["App", "sayHelloWorld"],
            ),
            (".cbl", "PROGRAM-ID.\n ADDAMT.", vec!["ADDAMT"]),
            (
                ".ps1",
                "class Person {\n Person([string]$name) {\n }\n}",
                vec!["Person", "Person"],
            ),
            (
                ".html",
                "<!-- <h1>Fake</h1> -->\n<title>Site</title>",
                vec!["Site"],
            ),
            (
                ".lisp",
                "(defunknown ignored)\n(defun ok () nil)",
                vec!["ok"],
            ),
        ] {
            let map = probe(ext, source);
            assert_eq!(
                map.declarations
                    .iter()
                    .map(|d| d.name.as_str())
                    .collect::<Vec<_>>(),
                want,
                "{ext}"
            );
        }
    }

    #[test]
    fn multiline_and_visibility() {
        let mut map = extract(".metal", "// start\nkernel void shade(\n uint id) {\n}").unwrap();
        let d = &map.declarations[0];
        assert_eq!((d.start_line, d.end_line), (2, 3));
        assert_eq!(d.signature, "kernel void shade(\n uint id)");
        map = extract(".zig", "fn hidden() void {}\npub fn visible() void {}").unwrap();
        map.filter(super::super::outline::Options {
            public: true,
            ..Default::default()
        });
        assert_eq!(map.declarations.len(), 1);
        assert_eq!(map.declarations[0].name, "visible");
    }
}

#[cfg(test)]
#[test]
fn separate_arguments_from_bodies() {
    for (ext, source, want) in [
        (
            ".cs",
            r#"public string Hello() => $"{name}";"#,
            "public string Hello()",
        ),
        (".dart", "void go({int n = 0}) {}", "void go({int n = 0})"),
        (
            ".tcl",
            "proc run {\n x\n} { return 0 }",
            "proc run {\n x\n}",
        ),
    ] {
        assert_eq!(probe(ext, source).declarations[0].signature, want);
    }
}
