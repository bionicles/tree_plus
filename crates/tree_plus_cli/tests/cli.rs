//! CLI integration tests mirroring the README examples (local fs mode).

use std::path::Path;
use std::process::Command;

fn repo_root() -> std::path::PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("../..")
        .canonicalize()
        .unwrap()
}

fn tree_plus(args: &[&str]) -> std::process::Output {
    Command::new(env!("CARGO_BIN_EXE_tree_plus"))
        .args(args)
        .current_dir(repo_root())
        .output()
        .expect("run tree_plus")
}

#[test]
fn version_flag() {
    let out = tree_plus(&["-v"]);
    assert!(out.status.success());
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(stdout.trim().starts_with("2."), "version: {stdout}");
}

#[test]
fn renders_a_directory_with_stats_footer() {
    let out = tree_plus(&["tests/path_to_test"]);
    assert!(out.status.success());
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(stdout.contains("📁 path_to_test (1 folder, 6 files)"));
    assert!(stdout.contains("└── :L2-3 def hello_world()"));
    assert!(stdout.contains("folder(s), 6 file(s),"));
    assert!(!stdout.contains("second(s)."));
}

#[test]
fn ignore_flag_excludes_extension() {
    let out = tree_plus(&["-i", "*.py", "tests/path_to_test"]);
    assert!(out.status.success());
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(!stdout.contains(".py ("));
    assert!(stdout.contains("file.md"));
}

#[test]
fn glob_flag_filters() {
    let out = tree_plus(&["-g", "*.rs", "tests/more_languages"]);
    assert!(out.status.success());
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(stdout.contains(".rs ("));
    assert!(!stdout.contains(".java"));
}

#[test]
fn concise_mode_omits_components() {
    let out = tree_plus(&["-c", "tests/path_to_test"]);
    assert!(out.status.success());
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(stdout.contains("📁 path_to_test"));
    assert!(!stdout.contains("def hello_world()"));
    assert!(stdout.contains("concise=True"));
}

#[test]
fn glob_seed_pattern() {
    let out = tree_plus(&["tree_plus_src/*.py"]);
    assert!(out.status.success());
    let stdout = String::from_utf8_lossy(&out.stdout);
    assert!(stdout.contains("🌀 tree_plus_src/*.py ("));
    assert!(stdout.contains("engine.py"));
}

#[test]
fn unsupported_tokenizer_errors_explicitly() {
    let out = tree_plus(&["-T", "unknown", "tests/path_to_test"]);
    assert!(!out.status.success());
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(stderr.contains("not supported"));
}

#[test]
fn renders_this_repository() {
    let out = tree_plus(&["-c", "."]);
    assert!(out.status.success());
    let stdout = String::from_utf8_lossy(&out.stdout);
    let root = repo_root();
    let folder = root.file_name().unwrap().to_string_lossy();
    assert!(stdout.contains(&format!("📁 {folder} (")));
    assert!(stdout.contains("README.md"));
}

#[test]
fn lean_project() {
    let out = tree_plus(&["-g", "*.lean", "tests/lean"]);
    assert!(out.status.success());
    let full = String::from_utf8(out.stdout).unwrap();
    assert!(full.contains(":L21-22 @[simp] theorem Tree.left_cons"));
    assert!(full.contains("([v] : List Nat).length = 1"));
    assert!(full.contains("xorVec x (xorVec y z)"));
    assert!(!full.contains("funext"));

    let out = Command::new(env!("CARGO_BIN_EXE_tprs"))
        .args(["--lean-names", "-g", "*.lean", "tests/lean"])
        .current_dir(repo_root())
        .output()
        .unwrap();
    assert!(out.status.success());
    let compact = String::from_utf8(out.stdout).unwrap();
    assert!(compact.contains("theorem xorVec_assoc"));
    assert!(!compact.contains("theorem xorVec_assoc {"));
    assert!(compact.contains("def «quoted := name»"));
    assert!(compact.contains("example (x : α) : x = x"));
    assert!(compact.contains("instance : Pointed Nat"));
    assert!(compact.contains("TODO: check bounds"));
}

#[test]
fn lean_public_ranges_and_trust() {
    let args = [
        "--public",
        "--line-numbers",
        "--lean-names",
        "tests/lean/Outline.lean",
    ];
    let out = tree_plus(&args);
    assert!(out.status.success());
    let labels = String::from_utf8(out.stdout).unwrap();
    assert!(labels.contains(":L12-14 inductive Choice (2 ctors)"));
    assert!(labels.contains(":L36-37 class Pointed (1 field)"));
    assert!(labels.contains(":L54-60 theorem step_spec"));
    assert!(labels.contains(":L43 [axiom] axiom identical"));
    assert!(!labels.contains("agrees"));
    assert!(!labels.contains("message"));

    let out = tree_plus(&["--no-line-numbers", "tests/lean/Outline.lean"]);
    assert!(out.status.success());
    let plain = String::from_utf8(out.stdout).unwrap();
    assert!(!plain.contains(":L"));
    assert!(plain.contains("theorem step_spec"));

    let out = tree_plus(&["-n", "--trust", "tests/lean"]);
    assert!(out.status.success());
    let trust = String::from_utf8(out.stdout).unwrap();
    assert_eq!(trust.matches(":L").count(), 1);
    assert!(trust.contains(":L43 [axiom] axiom identical (x : α) : x = x"));
    assert!(!trust.contains("TODO"));
}
