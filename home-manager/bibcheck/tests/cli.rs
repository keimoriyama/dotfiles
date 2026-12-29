use std::io::Write;
use std::path::Path;
use std::process::{Command, Output, Stdio};

const BIB: &str = "@article{broken,\n year = 2024\n}\n@article{fine, title={A Paper Never Looked Up}, url={https://example.com/}}\n@article{uncited, year=2024}\n";

fn project() -> tempfile::TempDir {
    let dir = tempfile::tempdir().unwrap();
    let write = |name: &str, text: &str| std::fs::write(dir.path().join(name), text).unwrap();
    std::fs::create_dir_all(dir.path().join("src")).unwrap();
    std::fs::create_dir_all(dir.path().join(".git")).unwrap();
    write(
        "main.tex",
        "\\documentclass{a}\n\\input{src/intro}\n\\bibliography{refs}\n",
    );
    write("other.tex", "\\documentclass{a}\\bibliography{wrong}\n");
    write("wrong.bib", "");
    write(
        "src/intro.tex",
        "既存研究 \\cite{fine,broken}。\n\\cite{nothing}\n",
    );
    write("refs.bib", BIB);
    dir
}

fn bibcheck(dir: &Path, args: &[&str], stdin: &str) -> Output {
    let mut child = Command::new(env!("CARGO_BIN_EXE_bibcheck"))
        .args(args)
        .current_dir(dir)
        .env("XDG_CACHE_HOME", dir.join("cache"))
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    let _ = child.stdin.take().unwrap().write_all(stdin.as_bytes());
    child.wait_with_output().unwrap()
}

#[test]
fn reports_only_cited_keys_at_their_positions() {
    let dir = project();
    let out = bibcheck(dir.path(), &["--offline", "main.tex"], "");
    let stdout = String::from_utf8(out.stdout).unwrap();
    let lines: Vec<&str> = stdout.lines().collect();
    assert_eq!(lines.len(), 2, "{stdout}");
    assert!(lines[0].starts_with("src/intro.tex:1:17: error[syntax] broken: "));
    assert!(lines[0].ends_with("(refs.bib:1)"));
    assert!(lines[1].starts_with("src/intro.tex:2:7: error[undefined-key] nothing: "));
    assert!(String::from_utf8(out.stderr)
        .unwrap()
        .contains("引用文献 3 件中"));
    assert_eq!(out.status.code(), Some(1));
}

#[test]
fn editor_input_uses_the_parent_document_bibliography() {
    let dir = project();
    let args = [
        "--offline",
        "--stdin",
        "--stdin-filename",
        "src/intro.tex",
        "--format",
        "json",
    ];
    let out = bibcheck(dir.path(), &args, "\n\\cite{fine, broken}");
    let json: serde_json::Value = serde_json::from_slice(&out.stdout).unwrap();
    assert_eq!(json.as_array().unwrap().len(), 1);
    assert_eq!(json[0]["key"], "broken");
    assert_eq!(json[0]["line"], 2);
    assert_eq!(json[0]["column"], 13);
    assert_eq!(json[0]["endColumn"], 19);
    assert_eq!(json[0]["bibLine"], 1);
}

#[test]
fn no_follow_checks_only_the_given_file() {
    let dir = project();
    let out = bibcheck(dir.path(), &["--offline", "--no-follow", "main.tex"], "");
    assert!(out.stdout.is_empty());
    assert_eq!(out.status.code(), Some(0));
}

#[test]
fn usage_errors_exit_with_two() {
    let dir = project();
    std::fs::write(dir.path().join("alone.tex"), "\\cite{a}").unwrap();
    for args in [&["refs.bib"][..], &["missing.tex"], &["alone.tex"], &[]] {
        assert_eq!(
            bibcheck(dir.path(), args, "").status.code(),
            Some(2),
            "{args:?}"
        );
    }
}
