//! End-to-end tests for agent workflows. All fixtures are local and isolated.
use serde_json::Value;
use std::{
    fs,
    path::PathBuf,
    process::Command,
    sync::atomic::{AtomicUsize, Ordering},
};

struct Repo(PathBuf);
impl Repo {
    fn new() -> Self {
        static NEXT: AtomicUsize = AtomicUsize::new(0);
        let dir = std::env::temp_dir().join(format!(
            "tprs-agent-{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        fs::create_dir(&dir).unwrap();
        Self(dir)
    }
    fn put(&self, name: &str, data: impl AsRef<[u8]>) {
        let path = self.0.join(name);
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(path, data).unwrap();
    }
    fn run(&self, args: &[&str]) -> (String, String) {
        let out = Command::new(env!("CARGO_BIN_EXE_tprs"))
            .args(args)
            .current_dir(&self.0)
            .output()
            .unwrap();
        let err = String::from_utf8(out.stderr).unwrap();
        assert!(out.status.success(), "{args:?}: {err}");
        let s = String::from_utf8(out.stdout).unwrap();
        (
            if args.contains(&"--json") {
                s
            } else {
                s.replace('\\', "/")
            },
            err,
        )
    }
    fn json(&self, args: &[&str]) -> Value {
        let (s, _) = self.run(args);
        serde_json::from_str(&s).unwrap()
    }
    fn git(&self, args: &[&str]) {
        let status = Command::new("git")
            .current_dir(&self.0)
            .args([
                "-c",
                "user.name=Local",
                "-c",
                "user.email=local@example.invalid",
                "-c",
                "commit.gpgsign=false",
            ])
            .args(args)
            .output()
            .unwrap();
        assert!(status.status.success(), "{:?}", status.stderr);
    }
}
impl Drop for Repo {
    fn drop(&mut self) {
        fs::remove_dir_all(&self.0).unwrap();
    }
}

const AUTH:&str="pub struct Session;\nimpl Session {\n    pub async fn refresh(&mut self) -> bool {\n        true\n    }\n    fn validate(&self) {}\n}\n#[test]\nfn refresh_test() {}\n";

#[test]
fn agent_map_and_symbol_context() {
    let r = Repo::new();
    r.put("src/auth.rs", AUTH);
    r.put("src/other.rs", "// fn refresh() {}\nfn refresh_more() {}");
    let expected =
        "src/auth.rs\n  L2-7  impl Session\n    L3-5  pub async fn refresh(&mut self) -> bool\n";
    assert_eq!(r.run(&["--find", "refresh"]).0, expected);
    assert_eq!(r.run(&["--find", "Session::refresh"]).0, expected);
    assert!(r
        .run(&["--find", "Missing.refresh", "--deps", "src/auth.rs"])
        .0
        .is_empty());
    assert_eq!(
        r.run(&["--agent", "--find", "refresh", "--kind", "fn", "src"])
            .0,
        expected
    );
    assert!(r.run(&["--find", "validate", "--public"]).0.is_empty());
    assert!(r
        .run(&["--kind", "test"])
        .0
        .ends_with("  L9  fn refresh_test()\n"));
    let result = r.json(&["--json", "--stats", "--find", "refresh", "src"]);
    let items = &result["tree"]["subtrees"][0]["outline"]["declarations"];
    assert_eq!(items[0]["context"], true);
    assert_eq!(items[1]["parent"], 0);
    assert_eq!(result["stats"]["rust"]["total"], 1);
    assert!(r.run(&["--stats", "--find", "refresh"]).0.contains("fn=1"));
    let normal = r.run(&["src"]).0;
    assert_eq!(normal, r.run(&["-n", "src"]).0);
    assert!(normal.contains(":L3-5 pub async fn refresh"));
    assert!(!r.run(&["--no-line-numbers", "src"]).0.contains(":L"));
    assert_eq!(normal, r.run(&["src"]).0);
}

#[test]
fn budgets_are_whole_records_and_stable() {
    let r = Repo::new();
    r.put("utils.rs", "fn café() {}\nfn more() {}\n");
    let (full, _) = r.run(&["--agent", "utils.rs"]);
    assert_eq!(full, "utils.rs\n  L1  fn café()\n  L2  fn more()\n");
    for limit in [0, 1, 4, 7, 10, 11, 4000] {
        let (s, err) = r.run(&["--budget", &limit.to_string(), "utils.rs"]);
        assert!(s.chars().count() <= 4 * limit && full.starts_with(&s));
        assert!(s.is_empty() || s.ends_with("()\n"));
        assert_eq!(err.contains("truncated"), s != full);
    }
    assert_eq!(
        r.run(&["--agent", "--no-line-numbers", "--names", "utils.rs"])
            .0,
        "utils.rs\n  fn café\n  fn more\n"
    );
}

#[test]
fn diagnostic_survives_filters_and_cache() {
    let r = Repo::new();
    r.put("broken.rs", "fn good() {}\nfn bad( {\n");
    r.put("invalid.py", [0xff, b'\n']);
    let (s, e) = r.run(&["--find", "good", "--cache-dir", "cache", "."]);
    assert!(s.contains("fn good()"));
    assert!(
        e.contains("broken.rs: parser recovered") && e.contains("at L2"),
        "{e}"
    );
    assert!(e.contains("invalid.py: parse:") && e.contains("utf-8"));
    let result = r.json(&["--json", "--cache-dir", "cache", "broken.rs"]);
    assert_eq!(result["tree"]["outline"]["recovered"], true);
    assert!(result["tree"]["diagnostic"].is_string());
    assert!(!Command::new(env!("CARGO_BIN_EXE_tprs"))
        .current_dir(&r.0)
        .arg("absent.rs")
        .output()
        .unwrap()
        .status
        .success());
}

#[test]
fn cache_reuses_unfiltered_outlines_and_detects_same_length_edits() {
    let r = Repo::new();
    r.put("a.rs", "fn cats() {}");
    r.put("b.rs", "fn frog() {}");
    let args = ["--cache-dir", "cache", "--debug", "--agent", "."];
    let (first, log) = r.run(&args);
    assert!(log.contains("misses=2"), "{log}");
    assert_eq!(first, r.run(&args).0);
    let (hit, log) = r.run(&["--cache-dir", "cache", "--debug", "--find", "frog", "."]);
    assert!(log.contains("hits=2") && !hit.contains("cats"));
    r.put("a.rs", "fn dogs() {}");
    let (updated, log) = r.run(&args);
    assert!(log.contains("hits=1 misses=1"));
    assert!(updated.contains("dogs") && !updated.contains("cats"));
    for f in fs::read_dir(r.0.join("cache")).unwrap().flatten() {
        fs::write(f.path(), b"corrupt").unwrap();
    }
    assert_eq!(r.run(&args).0, updated);
    assert!(r.run(&args).1.contains("hits=2"));
}

#[test]
fn git_status_includes_staged_unstaged_renamed_and_new() {
    let r = Repo::new();
    r.git(&["init"]);
    for f in ["gone.rs", "old.rs", "same.rs", "src/a.rs", "src/b.rs"] {
        r.put(f, "fn original() {}");
    }
    r.put(".gitignore", "ignored.rs\n");
    r.git(&["add", "."]);
    r.git(&["commit", "-m", "base"]);
    assert!(r.run(&["--changed", "--agent"]).0.is_empty());
    r.git(&["mv", "old.rs", "moved.rs"]);
    fs::remove_file(r.0.join("gone.rs")).unwrap();
    r.put("src/a.rs", "fn staged() {}");
    r.git(&["add", "src/a.rs"]);
    r.put("src/b.rs", "fn dirty() {}");
    r.put("src/new name.py", "def fresh(): pass");
    r.put("ignored.rs", "fn skipped() {}");
    let s = r.run(&["--changed", "--agent", "-c", "."]).0;
    assert_eq!(s, "moved.rs\nsrc/a.rs\nsrc/b.rs\nsrc/new name.py\n");
    assert_eq!(
        r.run(&["--changed", "--agent", "-g", "*.rs", "src", "-c"])
            .0,
        "src/a.rs\nsrc/b.rs\n"
    );
    assert_eq!(
        r.run(&["--changed", "--find", "dirty"]).0,
        "src/b.rs\n  L1  fn dirty()\n"
    );
}

#[test]
fn import_edges_are_static_and_locally_resolved() {
    let r = Repo::new();
    for (file, src, target) in [
        ("lib.rs", "mod auth;\nuse std::io;", "auth.rs"),
        (
            "ui.ts",
            "import {f} from './widget';\n// import './fake';",
            "widget.ts",
        ),
        (
            "mod.py",
            "from .helpers import run\n# import fake",
            "helpers.py",
        ),
        ("main.c", "#include \"shared.h\"\n", "shared.h"),
        ("run.sh", "source ./tools.sh\n", "tools.sh"),
        ("index.js", "const data = require('./values');", "values.js"),
        ("demo.lean", "import My.Module\n", "My/Module.lean"),
    ] {
        r.put(file, src);
        r.put(target, "");
        let s = r.run(&["--deps", file]).0;
        assert!(
            s.contains(&format!(" -> {target}")) && !s.contains("fake"),
            "{s}"
        );
        let j = r.json(&["--json", "--deps", file]);
        let edge = &j["tree"]["outline"]["imports"][0];
        assert_eq!(edge["start_line"], 1);
        assert_eq!(edge["target"].as_str().unwrap().replace('\\', "/"), target);
    }
}

#[test]
fn other_source_maps_have_ranges() {
    let r = Repo::new();
    for (file,src,expected) in [
        ("api.hpp","namespace demo {\ntemplate<class T>\nclass Cache {\npublic:\n T get() const {return {}; }\n};\n}","L5  T get() const"),
        ("api.sql","CREATE TABLE person (\n name text\n);","L1-3  CREATE TABLE person"),
        ("api.proto","message Person {\n string name = 1;\n}","L1-3  message Person"),
        ("api.graphql","type Person {\n name: String\n}","L1-3  type Person"),
        ("tasks.md","# Notes\n## Details\n- [ ] todo","L2  ## Details"),
        ("doc.rst","Notes\n=====\n","L1-2  Notes"),
        ("Makefile","build:\n\techo yes","L1-2  build:"),
        (".env","KEY=secret","L1  KEY"),
        ("Cargo.toml","[dependencies]\nserde = \"1\"","L2  serde"),
        ("package.json","{\n\"scripts\":{\"test\":\"run\"}\n}","L2  test"),
        ("actions.yml","name: ci\njobs:\n  build:\n    name: compile","L3-4  build"),
        ("data.csv","key,value\n1,2","L1  key"),
        ("data.jsonl","{\"key\":123}\n","L1  key: int"),
    ]{
        r.put(file,src);
        let s=r.run(&["--agent",file]).0;
        assert!(s.contains(expected)&&!s.contains("secret"),"{file}: {s}");
        assert!(r.run(&[file]).0.contains(":L"),"{file}");
    }
}

#[test]
fn test_kind_recognizes_language_conventions_and_omits_calls() {
    let r = Repo::new();
    for (file, src) in [
        (
            "demo.rs",
            "#[tokio::test]\nasync fn checks() {}\nfn noise() {}",
        ),
        ("demo.py", "def test_checks(): pass\ndef noise(): pass"),
        (
            "demo_test.go",
            "package demo\nfunc TestChecks(t *testing.T) {}\nfunc noise() {}",
        ),
        (
            "demo.test.ts",
            "describe('suite', () => { it('checks', () => noise()); });",
        ),
        (
            "Demo.java",
            "class Demo { @Test void checks() {} void noise() {} }",
        ),
        (
            "Demo.kt",
            "class Demo {\n @Test fun checks() {}\n fun noise() {}\n}",
        ),
        (
            "Demo.swift",
            "class Demo {\n func testChecks() {}\n func noise() {}\n}",
        ),
    ] {
        r.put(file, src);
        let s = r.run(&["--kind", "test", file]).0;
        assert!(
            s.to_lowercase().contains("checks") && !s.contains("noise"),
            "{file}: {s}"
        );
    }
}

#[test]
fn cpp_template_members_obey_access_and_range_boundaries() {
    let r = Repo::new();
    r.put("demo.hpp","namespace demo {\ntemplate<class T>\nclass Box {\n T hidden;\npublic:\n T get() const { return hidden; }\n};\n}\n");
    let (s, err) = r.run(&["--public", "--agent", "demo.hpp"]);
    assert!(err.is_empty(), "{err}");
    assert_eq!(s,"demo.hpp\n  L1-8  namespace demo\n    L2-7  template<class T> class Box\n      L6  T get() const\n");
}

#[test]
fn dependency_cache_resolves_again_after_a_target_moves() {
    let r = Repo::new();
    r.put("src/view.ts", "import { render } from './render';");
    r.put("src/render.ts", "");
    let args = ["--deps", "--cache-dir", "cache", "src/view.ts"];
    assert!(r.run(&args).0.contains("-> src/render.ts\n"));
    fs::rename(r.0.join("src/render.ts"), r.0.join("src/render.tsx")).unwrap();
    assert!(r.run(&args).0.contains("-> src/render.tsx\n"));
    r.put(
        "package.json",
        r#"{"dependencies":{"react":"^18"},"devDependencies":{"typescript":"^5"}}"#,
    );
    let j = r.json(&["--json", "--deps", "package.json"]);
    let edges = &j["tree"]["outline"]["imports"];
    assert_eq!(edges[0]["module"], "react");
    assert_eq!(edges[1]["module"], "typescript");
}

#[test]
fn blood_effects_visibility_and_tests() {
    let repo = Repo::new();
    repo.put(
        "cart.blood",
        r##"namespace shop.cart
@derive(Copy) pub struct Cart { count: u64 }
priv fn hidden() {}
fn Cart.total(
    cart: Cart
) -> u64 needs { Clock } fails { Error } { cart.count }
test "reads {total}" (seed: u64) { assert seed == seed }
// pub fn pretend() {}
priv fn message() -> str {
    r#"
    fn fake() {}
    "#
}
"##,
    );
    let all = repo.json(&["--json", "cart.blood"]);
    let outline = &all["tree"]["outline"];
    assert_eq!(outline["language"], "blood");
    let items = outline["declarations"].as_array().unwrap();
    assert_eq!(
        items
            .iter()
            .map(|d| d["name"].as_str().unwrap())
            .collect::<Vec<_>>(),
        [
            "shop.cart",
            "Cart",
            "hidden",
            "Cart.total",
            "reads {total}",
            "message"
        ]
    );
    assert_eq!(items[3]["start_line"], 4);
    assert_eq!(items[3]["end_line"], 6);
    assert_eq!(
        items[3]["signature"],
        "fn Cart.total(\n    cart: Cart\n) -> u64 needs { Clock } fails { Error }"
    );
    let (public, _) = repo.run(&["--agent", "--public", "--kind", "function", "cart.blood"]);
    assert!(
        public.contains("Cart.total") && !public.contains("hidden") && !public.contains("message"),
        "{public}"
    );
    let (tests, _) = repo.run(&["--agent", "--kind", "test", "cart.blood"]);
    assert!(
        tests.contains("reads {total}") && !tests.contains("Cart.total"),
        "{tests}"
    );
}

#[test]
fn csharp_public_respects_containing_types_and_implicit_access() {
    let repo = Repo::new();
    repo.put(
        "Api.cs",
        r#"namespace Demo;
public class Vault {
    void Hidden() {}
    public void Shown() {}
    class Inner { public void HiddenToo() {} }
}
class Internal { public void AlsoHidden() {} }
public interface IApi { void Fetch(); private void Local() {} }
"#,
    );
    let public = repo.json(&["--json", "--public", "Api.cs"]);
    let items = public["tree"]["outline"]["declarations"]
        .as_array()
        .unwrap();
    assert_eq!(
        items
            .iter()
            .map(|d| d["name"].as_str().unwrap())
            .collect::<Vec<_>>(),
        ["Demo", "Vault", "Shown", "IApi", "Fetch"]
    );
    assert_eq!(items[2]["parent"], 1);
}

#[test]
fn html_handles_inline_nested_markup_comments_and_raw_text() {
    let repo = Repo::new();
    repo.put(
        "page.html",
        r#"<h1>One</h1><h2>Two <em>words</em></h2>
<!-- <h2>Fake</h2> --><script>let fake="<h3>Phantom</h3>";</script>
<style>/* <h1>Skip</h1> */</style><main id="app"><h4>Last</h4></main>"#,
    );
    let result = repo.json(&["--json", "page.html"]);
    let items = result["tree"]["outline"]["declarations"]
        .as_array()
        .unwrap();
    assert_eq!(
        items
            .iter()
            .map(|d| d["name"].as_str().unwrap())
            .collect::<Vec<_>>(),
        ["One", "Two words", "app", "Last"]
    );
    assert_eq!(items[3]["start_line"], 3);
}

#[test]
fn exact_token_counts_and_versioned_json() {
    let repo = Repo::new();
    repo.put("sample.txt", "お誕生日おめでとう");
    for (model, expected) in [("gpt-4o", 8), ("cl100k_base", 9)] {
        let result = repo.json(&["--json", "-T", model, "sample.txt"]);
        assert_eq!(result["schema_version"], 1);
        assert_eq!(result["tree"]["token_count"], expected);
    }
}

#[test]
fn sensitive_defaults_and_markers_stay_out_of_maps_and_cache() {
    let repo = Repo::new();
    repo.put("entry.py", "def connect(api_key='test-canary-secret'):\n    pass\n# TODO: password=test-canary-secret\n");
    for flag in ["--json", "--agent", "--signatures", "--names"] {
        let (out, err) = repo.run(&[flag, "--cache-dir", "cache", "entry.py"]);
        assert!(out.contains("connect"));
        assert!(!out.contains("test-canary-secret") && !err.contains("test-canary-secret"));
    }
    for entry in fs::read_dir(repo.0.join("cache")).unwrap().flatten() {
        if entry.path().is_file() {
            assert!(!String::from_utf8_lossy(&fs::read(entry.path()).unwrap())
                .contains("test-canary-secret"));
        }
    }
}

#[test]
fn skips_oversized_sources_before_allocating() {
    let repo = Repo::new();
    let f = fs::File::create(repo.0.join("huge.rs")).unwrap();
    f.set_len(20 * 1024 * 1024).unwrap();
    let report = repo.json(&["--json", "huge.rs"]);
    assert!(report["tree"]["diagnostic"]
        .as_str()
        .unwrap()
        .contains("byte limit"));
}

#[test]
fn ecosystem_declarations() {
    let r = Repo::new();
    for (path, source, kind, name) in [
        (
            "compute.py",
            "import triton\n@triton.jit\ndef add(x):\n    pass",
            "kernel",
            "add",
        ),
        (
            "kernel.cu",
            "__global__ void add(float* xs) {}",
            "kernel",
            "add",
        ),
        (
            "api.graphql",
            "extend type Account {\n balance: Int\n}",
            "extend",
            "Account",
        ),
        (
            "api.gql",
            "subscription Watch { news }",
            "subscription",
            "Watch",
        ),
        (
            "Card.jsx",
            "export const Card = () => <aside />;",
            "component",
            "Card",
        ),
        (
            "card.astro",
            "---\nexport function title() { return 1 }\n---\n<h1>Page</h1>",
            "function",
            "title",
        ),
        (
            "Dockerfile",
            "FROM rust:latest AS builder\nRUN true",
            "stage",
            "builder",
        ),
        (
            "manifest.yaml",
            "apiVersion: v1\nkind: Service\nmetadata:\n  name: gateway",
            "Service",
            "gateway",
        ),
        (
            "Chart.yaml",
            "apiVersion: v2\nname: my-chart\nversion: 0.2.0",
            "chart",
            "my-chart",
        ),
        (
            "Pulumi.yaml",
            "name: demo\nruntime: yaml\nresources:\n  bucket:\n    type: aws:s3:Bucket",
            "resource",
            "bucket",
        ),
        (
            "analysis.ipynb",
            r##"{"cells":[{"cell_type":"markdown","source":["# Report"]},{"cell_type":"code","source":["def run():\n","    pass"],"outputs":[{"text":["def fake(): pass"]}]}],"metadata":{"language_info":{"name":"python"}}}"##,
            "def",
            "run",
        ),
        (
            "data.blood",
            "pub service Store {\n  fn get() -> u64\n}",
            "function",
            "get",
        ),
        (
            "gpu.mojo",
            "@always_inline fn update(x: Int) -> Int:",
            "function",
            "update",
        ),
        (
            "module.gleam",
            "pub const greeting = \"Hi\"",
            "const",
            "greeting",
        ),
    ] {
        r.put(path, source);
        let json = r.json(&["--json", path]);
        let ds = &json["tree"]["outline"]["declarations"];
        assert!(
            ds.as_array()
                .is_some_and(|v| v.iter().any(|d| d["kind"] == kind && d["name"] == name)),
            "{path}: {ds}"
        );
        assert!(!json.to_string().contains("fake"));
    }
}

#[test]
fn language_specific_visibility_and_recovery() {
    let r = Repo::new();
    r.put(
        "store.blood",
        "priv service Local {\n fn secret() -> u64\n}\nservice Shared {\n fn visible() -> u64\n}\n",
    );
    let (s, _) = r.run(&["--agent", "--public", "store.blood"]);
    assert!(s.contains("visible") && !s.contains("secret"), "{s}");
    r.put(
        "lib.gleam",
        "pub type Message { Hello }\npub fn go(x: Int) { x }\nfn hidden() { 42 }",
    );
    let (s, _) = r.run(&["--agent", "--public", "lib.gleam"]);
    assert!(s.contains("Message") && s.contains("go(") && !s.contains("hidden"));
    r.put("broken.ipynb", "{\"cells\": [");
    assert_eq!(
        r.json(&["--json", "broken.ipynb"])["tree"]["outline"]["recovered"],
        true
    );
}

#[test]
fn relationships_ranking_and_impact() {
    let r = Repo::new();
    r.put("api.rs", "pub fn entry() { middle(); }\n");
    r.put(
        "logic.rs",
        "fn middle() {\n // leaf()\n let note = \"leaf()\";\n leaf();\n}\n",
    );
    r.put("util.rs", "fn leaf() {}\n");
    assert_eq!(
        r.run(&["--references", "leaf"]).0,
        "logic.rs:4\tmiddle\tcall\tleaf\n"
    );
    assert_eq!(
        r.run(&["--calls"]).0,
        "api.rs:1\tentry\tcall\tmiddle\nlogic.rs:4\tmiddle\tcall\tleaf\n"
    );
    assert_eq!(
        r.run(&["--impact", "leaf"]).0,
        "logic.rs:4\tmiddle\tcall\tleaf\napi.rs:1\tentry\tcall\tmiddle\n"
    );
    assert!(r
        .run(&["--rank", "leaf"])
        .0
        .starts_with("util.rs:1\tfn\tleaf"));
    assert_eq!(
        r.json(&["--json", "--calls"])["records"][1]["target"],
        "leaf"
    );
    assert!(r.run(&["--rank", "leaf", "--budget", "1"]).0.is_empty());
}
#[test]
fn diff_accounts_for_body_edits_removed_files_and_untracked_files() {
    let r = Repo::new();
    r.git(&["init"]);
    r.put("one.rs", "fn same() {}\nfn edit() { old(); }\n");
    r.put("two.rs", "fn gone() {}");
    r.git(&["add", "."]);
    r.git(&["commit", "-m", "before"]);
    r.put("one.rs", "fn same() {}\nfn edit() { new(); }\n");
    fs::remove_file(r.0.join("two.rs")).unwrap();
    r.put("three.rs", "fn fresh() {}");
    let out = r.run(&["--diff"]).0;
    for s in ["modified\tedit", "removed\tgone", "added\tfresh"] {
        assert!(out.contains(s), "{out}");
    }
    assert!(!out.contains("same"));
}

#[test]
fn mcp_stdio_handles_requests_and_limits_scope() {
    use std::{io::Write, process::Stdio};
    let r = Repo::new();
    r.put("src/main.rs", "fn inside() {}");
    r.put("other.rs", "fn outside() {}");
    let mut p = Command::new(env!("CARGO_BIN_EXE_tprs"))
        .current_dir(&r.0)
        .args(["--mcp", "src"])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    p.stdin.take().unwrap().write_all(br#"{"jsonrpc":"2.0","id":1,"method":"initialize","params":{"protocolVersion":"2025-06-18"}}
{"jsonrpc":"2.0","method":"notifications/initialized"}
{"jsonrpc":"2.0","id":2,"method":"tools/list"}
{"jsonrpc":"2.0","id":3,"method":"tools/call","params":{"name":"repository_map","arguments":{}}}
{"jsonrpc":"2.0","id":4,"method":"tools/call","params":{"name":"repository_map","arguments":{"path":".."}}}
"#).unwrap();
    let out = p.wait_with_output().unwrap();
    assert!(out.status.success());
    let responses: Vec<Value> = String::from_utf8(out.stdout)
        .unwrap()
        .lines()
        .map(|s| serde_json::from_str(s).unwrap())
        .collect();
    assert_eq!(responses.len(), 4);
    assert_eq!(responses[0]["result"]["protocolVersion"], "2025-06-18");
    assert_eq!(responses[1]["result"]["tools"][0]["name"], "repository_map");
    let text = responses[2]["result"]["content"][0]["text"]
        .as_str()
        .unwrap();
    assert!(text.contains("inside") && !text.contains("outside"));
    assert_eq!(responses[3]["error"]["code"], -32602);
}

#[test]
fn watch_refreshes_on_edit() {
    use std::{
        io::{BufRead, BufReader},
        process::Stdio,
        sync::mpsc,
        time::Duration,
    };
    let r = Repo::new();
    r.put("item.rs", "fn before() {}");
    let mut p = Command::new(env!("CARGO_BIN_EXE_tprs"))
        .current_dir(&r.0)
        .args(["--watch", "--json", "--cache-dir", "cache"])
        .stdout(Stdio::piped())
        .spawn()
        .unwrap();
    let stdout = p.stdout.take().unwrap();
    let (tx, rx) = mpsc::channel();
    std::thread::spawn(move || {
        for line in BufReader::new(stdout).lines().map_while(Result::ok) {
            if tx.send(line).is_err() {
                break;
            }
        }
    });
    let first = rx.recv_timeout(Duration::from_secs(10));
    r.put("item.rs", "fn update() {}");
    let second = rx.recv_timeout(Duration::from_secs(10));
    let _ = p.kill();
    p.wait().unwrap();
    assert!(first.unwrap().contains("before"));
    assert!(second.unwrap().contains("update"));
}

#[test]
fn real_source_regressions() {
    let r = Repo::new();
    for (file,src,names) in [
        ("a.metal","kernel void render(\n const PARAM(float) *data,\n uint index) {}",vec!["render"]),
        ("b.mysql","CREATE TABLE users (\n id int,\n PRIMARY KEY (id)\n);",vec!["users","id"]),
        ("c.astro","---\nconst label = '<h1>skip</h1>';\n---\n<h1>Try <em>this</em></h1>\n<script>function go(){}</script>",vec!["label","Try this","go"]),
        ("d.ha","export fn test() void = {\n const local = 1;\n};",vec!["test"]),
        ("e.js","function run(argv) {\n  var app = getApp()\n  app.start()\n",vec!["run"]),
        ("f.gd","func test():\n    var local = 2\nvar field = 1",vec!["test","field"]),
    ]{
        r.put(file,src);
        let json=r.json(&["--json",file]);
        let ds=json["tree"]["outline"]["declarations"].as_array().unwrap();
        assert_eq!(ds.iter().map(|d|d["name"].as_str().unwrap()).collect::<Vec<_>>(),names,"{file}");
        if file=="e.js" { assert_eq!(json["tree"]["outline"]["recovered"],true); }
    }
}

#[test]
fn call_sites_respect_syntax_in_source_maps() {
    let r = Repo::new();
    r.put(
        "api.rs",
        r##"fn leaf<T>() {}
fn run<'a>(_: &'a str) {
    let _message = r#"
leaf();
"#;
    leaf::<u8>();
}
"##,
    );
    r.put(
        "client.py",
        "def caller():\n    api.leaf(\n    )\n    f'computed {leaf()}'\n",
    );
    r.put(
        "web.ts",
        "function send(){\n  obj.leaf<number>();\n  const example = /leaf()/;\n}\n",
    );
    let rows = r.json(&["--json", "--calls"]);
    let sites: Vec<_> = rows["records"]
        .as_array()
        .unwrap()
        .iter()
        .map(|x| {
            (
                x["source"].as_str().unwrap(),
                x["line"].as_u64().unwrap(),
                x["target"].as_str().unwrap(),
            )
        })
        .collect();
    assert_eq!(
        sites,
        [
            ("run", 6, "leaf"),
            ("caller", 2, "leaf"),
            ("caller", 4, "leaf"),
            ("send", 2, "leaf")
        ]
    );
}

#[test]
fn member_calls_and_recursion_have_one_site_each() {
    let r = Repo::new();
    r.put("lib.rs", "fn leaf() { leaf(); }");
    r.put("a.go", "package test\nfunc check() { api.leaf() }");
    r.put("b.java", "class B {\n void check() { obj.leaf(); }\n}");
    r.put("c.cs", "class C {\n void Check() { obj.leaf(); }\n}");
    r.put("d.c", "void check(void) { leaf(); }");
    r.put("e.cpp", "void check() { obj.leaf(); }");
    r.put("f.js", "function check() { obj.leaf(); }");
    r.put("g.tsx", "const View = () => <i>{leaf()}</i>;");
    let rows = r.json(&["--json", "--calls"]);
    let sites: Vec<_> = rows["records"]
        .as_array()
        .unwrap()
        .iter()
        .filter(|x| x["target"] == "leaf")
        .map(|x| x["path"].as_str().unwrap())
        .collect();
    assert_eq!(
        sites,
        ["a.go", "b.java", "c.cs", "d.c", "e.cpp", "f.js", "g.tsx", "lib.rs"]
    );
}

#[test]
fn diff_skips_binary_assets_and_detects_delete_then_recreate() {
    let r = Repo::new();
    r.git(&["init"]);
    r.put("api.rs", "fn old() {}\n");
    r.git(&["add", "."]);
    r.git(&["commit", "-m", "before"]);
    r.git(&["rm", "api.rs"]);
    r.put("api.rs", "fn fresh() {}\n");
    r.put("image.png", [0x89, b'P', b'N', b'G', 13, 10, 26, 10]);
    r.put("untitled.binfile", [0xff, 0xfe, 0xf1]);
    let out = r.run(&["--diff"]).0;
    assert!(
        out.contains("removed\told") && out.contains("added\tfresh"),
        "{out}"
    );
}
