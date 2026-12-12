//! Exercise the binary a user installs, including seed and folder dispatch.
use serde_json::Value;
use std::process::Command;

fn run(args: &[&str]) -> String {
    let result = Command::new(env!("CARGO_BIN_EXE_tprs"))
        .current_dir(concat!(env!("CARGO_MANIFEST_DIR"), "/../.."))
        .args(args)
        .output()
        .unwrap();
    assert!(
        result.status.success(),
        "{args:?}: {}",
        String::from_utf8_lossy(&result.stderr)
    );
    String::from_utf8(result.stdout).unwrap()
}

#[test]
fn tier1_tree_with_inclusive_ranges() {
    let full = run(&["--names", "-n", "tests/tier1"]);
    let (tree, _) = full.split_once("\ntree_plus v(").unwrap();
    assert_eq!(tree, include_str!("../../../tests/golden/tier1.txt"));
    let plain = run(&["--no-line-numbers", "tests/tier1", "tests/lean"]);
    for signature in [
        "pub async fn fetch(&self) -> T",
        "Ready(T)",
        "async def read(cls, key: str, /, *, n: int = 1) -> Entries",
        "export declare function parse(input: number)",
        "export const View = ({title}: Props) =>",
        "exports.load = async (name) =>",
        "function build",
        "theorem step_spec",
        "func (s *Store[T]) Get() T",
        "public record Entry<T>(T value)",
        "suspend fun load(): T",
        "func read() async throws -> Item",
        "case failed(Int)",
    ] {
        assert!(plain.contains(signature), "missing {signature}");
    }
    for noise in [
        ":L",
        "phantom",
        "function fake",
        "REGION=sample",
        "self.value.clone",
        "return normalize",
        "return s.Value",
        "throw new IllegalArgumentException",
        "= trim()",
        "size = 0",
        "<h1>",
    ] {
        assert!(!plain.contains(noise), "leaked {noise}");
    }
}

#[test]
fn public_api_and_filtered_parents() {
    let public = run(&["--public", "--names", "tests/tier1"]);
    for hidden in [
        "internal",
        "hidden",
        "unlisted",
        "normalize",
        "def clean",
        "#id",
        "helper",
        "type Props",
    ] {
        assert!(!public.contains(hidden), "leaked {hidden}");
    }
    for visible in [
        "def _listed",
        "def __init__",
        "fn read",
        "method display",
        "function send",
        "function isolated",
        "macro café",
        "field Key",
        "method Get",
        "constructor Entry",
        "method read",
        "property LIMIT",
        "fun trimKey",
        "func clear",
        "case failed",
    ] {
        assert!(public.contains(visible), "missing {visible}");
    }
    let report: Value = serde_json::from_str(&run(&[
        "--public",
        "--json",
        "--stats",
        "tests/tier1",
        "tests/lean",
    ]))
    .unwrap();
    let stats = &report["stats"];
    assert_eq!(stats["go"]["by_kind"]["method"], 2);
    assert_eq!(stats["java"]["by_kind"]["field"], 2);
    assert_eq!(stats["kotlin"]["by_kind"]["property"], 3);
    assert_eq!(stats["swift"]["by_kind"]["property"], 4);
    assert_eq!(stats["rust"]["by_kind"]["fn"], 3);
    assert_eq!(stats["typescript"]["by_kind"]["function"], 2);
    assert_eq!(stats["shell"]["by_kind"]["function"], 4);
    assert_eq!(stats["lean"]["flagged"], 1);
    assert_eq!(stats["tsx"]["max_lines"], 7);
    for folder in report["tree"]["subtrees"].as_array().unwrap() {
        for file in folder["subtrees"].as_array().unwrap() {
            let outline = &file["outline"];
            if file["name"].as_str().unwrap().ends_with(".json") {
                assert!(outline.is_null());
                continue;
            }
            assert_eq!(outline["recovered"], false, "{}", file["name"]);
            assert!(file["path"]
                .as_str()
                .unwrap()
                .ends_with(file["name"].as_str().unwrap()));
            let decls = outline["declarations"].as_array().unwrap();
            for (i, d) in decls.iter().enumerate() {
                assert_eq!(d["public"], true);
                if let Some(p) = d["parent"].as_u64() {
                    assert!((p as usize) < i);
                    if d["name"] == "display" {
                        assert_eq!(decls[p as usize]["name"], "User");
                    }
                }
            }
        }
    }
}

#[test]
fn glob_concise_and_stats() {
    let stats = run(&["--stats", "-g", "*.py", "tests/tier1"]);
    assert!(stats.starts_with("python  9 declarations"));
    assert!(!stats.contains("typescript"));
    let glob = run(&["-n", "tests/tier1/*.sh"]);
    assert!(glob.contains(":L14-16 isolated()"));
    let compact = run(&["-c", "--json", "tests/tier1"]);
    assert!(compact.contains("api.d.ts"));
    assert!(!compact.contains("declarations"));
    let expanded = run(&["--signatures", "tests/more_languages/group5/app.module.ts"]);
    assert_eq!(expanded.matches("@NgModule").count(), 1);
    assert!(expanded.contains("export class AppModule"));
    let trust = run(&["--trust", "-n", "tests/tier1", "tests/lean"]);
    assert!(trust.contains(":L16 [unsafe] pub unsafe fn raw()"));
    assert!(trust.contains("[axiom] axiom identical"));
    assert_eq!(trust.matches(":L").count(), 2);
}

#[test]
fn no_matches_stays_empty_and_globs_keep_entry_points() {
    let no_matches = run(&["-g", "*.lean", "tests/tier1"]);
    assert!(no_matches.contains("0 files"));
    assert!(!no_matches.contains("api.py"));
    let files = run(&["--public", "tests/tier1/**/*.py"]);
    assert!(files.contains("__init__.py"));
    assert!(files.contains("from .api import Reader"));
    let web = run(&["--signatures", "tests/tier1/view.tsx"]);
    assert!(web.contains("export const Card = memo((props: Props) =>"));
    assert!(!web.contains("<View"));
}

#[cfg(unix)]
#[test]
fn recursive_walks_skip_directory_symlinks() {
    let root = std::env::temp_dir().join(format!("tprs-loop-{}", std::process::id()));
    std::fs::create_dir(&root).unwrap();
    std::fs::write(root.join("module.py"), "def example(): pass").unwrap();
    std::os::unix::fs::symlink(&root, root.join("loop")).unwrap();
    let path = root.to_str().unwrap();
    for args in [
        vec![path],
        vec!["-g", "*.py", path],
        vec![&format!("{path}/**/*.py")],
    ] {
        assert_eq!(run(&args).matches("def example").count(), 1);
    }
    std::fs::remove_file(root.join("loop")).unwrap();
    std::fs::remove_file(root.join("module.py")).unwrap();
    std::fs::remove_dir(root).unwrap();
}

#[test]
fn c_api_filters_and_stats_agree_with_json() {
    let file = "tests/more_languages/group2/c_test.c";
    let compact = run(&["--names", "--public", "-n", file]);
    assert!(compact.contains(":L10-14 function getOrigin"));
    assert!(compact.contains(":L52-55 typedef Person"));
    assert!(!compact.contains("ACLCheckChannelAgainstList"));
    assert!(!compact.contains("hostsocket"));
    assert!(!compact.contains("while("));
    let report: Value = serde_json::from_str(&run(&["--json", "--stats", file])).unwrap();
    let stats = run(&["--stats", file]);
    assert!(stats.contains(&format!("{} declarations", report["stats"]["c"]["total"])));
    assert_eq!(report["stats"]["c"]["by_kind"]["function"], 12);
}

#[test]
fn kernel_style_header_can_skip_macros_without_losing_prototypes() {
    let path = std::env::temp_dir().join(format!("tprs-api-{}.h", std::process::id()));
    std::fs::write(
        &path,
        "#define MASK(v) ((v) & 7)\nextern int lookup(int key);\n",
    )
    .unwrap();
    let file = path.to_str().unwrap();
    let tree = run(&["--names", "-n", file]);
    assert!(tree.contains(":L1 macro MASK"));
    assert!(tree.contains(":L2 prototype lookup"));
    let report: Value =
        serde_json::from_str(&run(&["--no-macros", "--json", "--stats", file])).unwrap();
    assert_eq!(report["stats"]["c"]["total"], 1);
    assert_eq!(
        report["tree"]["outline"]["declarations"][0]["name"],
        "lookup"
    );
    std::fs::remove_file(path).unwrap();
}

#[test]
fn kotlin_recovers_after_invalid_parameter() {
    let report: Value = serde_json::from_str(&run(&[
        "--json",
        "tests/more_languages/group1/KotlinTest.kt",
    ]))
    .unwrap();
    let outline = &report["tree"]["outline"];
    assert_eq!(outline["recovered"], true);
    let last = outline["declarations"].as_array().unwrap().last().unwrap();
    assert_eq!(last["name"], "draw");
    assert_eq!(last["start_line"], 171);
}

#[test]
fn member_languages_seed_glob_and_counts_only() {
    for (file, language) in [
        ("store.go", "go"),
        ("Entry.java", "java"),
        ("Store.kt", "kotlin"),
        ("report.kts", "kotlin"),
        ("Cache.swift", "swift"),
    ] {
        let seed = format!("tests/tier1/{file}");
        let glob = format!("tests/tier1/*.{}", file.split_once('.').unwrap().1);
        let direct: Value = serde_json::from_str(&run(&["--json", &seed])).unwrap();
        assert_eq!(direct["tree"]["outline"]["language"], language);
        assert_eq!(
            direct["tree"]["outline"],
            serde_json::from_str::<Value>(&run(&["--json", &glob])).unwrap()["tree"]["subtrees"][0]
                ["outline"]
        );
        let compact: Value = serde_json::from_str(&run(&["--json", "-c", &seed])).unwrap();
        assert!(compact["tree"]["outline"].is_null());
    }
}
