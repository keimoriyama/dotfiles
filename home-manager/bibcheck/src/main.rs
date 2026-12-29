mod bib;
mod check;
mod fetch;
mod project;
mod tex;
mod title;

use bib::Entry;
use check::{Finding, Outcome, Severity};
use clap::{Parser, ValueEnum};
use fetch::Web;
use serde::Serialize;
use std::collections::BTreeMap;
use std::io::{Read, Write};
use std::path::PathBuf;
use std::process::ExitCode;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::Mutex;

const WORKERS: usize = 8;

/// LaTeX 原稿で引用している文献が実在するかを調べる linter
#[derive(Parser)]
#[command(version)]
struct Args {
    /// 検査する .tex ファイル。\input の先も検査する
    #[arg(required_unless_present = "stdin", conflicts_with = "stdin")]
    files: Vec<PathBuf>,
    /// 使う .bib ファイル。省略時は \bibliography から探す
    #[arg(long, value_name = "FILE")]
    bib: Vec<PathBuf>,
    /// \input の先を検査しない
    #[arg(long)]
    no_follow: bool,
    /// 標準入力を検査する (\input の先は検査しない)
    #[arg(long, requires = "stdin_filename")]
    stdin: bool,
    /// 標準入力の内容が保存されているファイル名
    #[arg(long, value_name = "NAME", requires = "stdin")]
    stdin_filename: Option<PathBuf>,
    /// 出力形式
    #[arg(long, value_enum, default_value = "text")]
    format: Format,
    /// 通信せず、キャッシュだけで判定する
    #[arg(long, conflicts_with = "refresh")]
    offline: bool,
    /// キャッシュを無視して取り直す
    #[arg(long)]
    refresh: bool,
    /// warning でも終了コードを 1 にする
    #[arg(long)]
    strict: bool,
}

#[derive(Clone, Copy, PartialEq, ValueEnum)]
enum Format {
    Text,
    Json,
}

#[derive(Serialize)]
#[serde(rename_all = "camelCase")]
struct Diagnostic {
    file: String,
    line: usize,
    column: usize,
    end_line: usize,
    end_column: usize,
    severity: Severity,
    rule: &'static str,
    key: String,
    message: String,
    bib_title: Option<String>,
    found_title: Option<String>,
    url: Option<String>,
    bib_file: Option<String>,
    bib_line: Option<usize>,
}

struct Citation {
    file: String,
    cite: tex::Cite,
    /// `entries` の添字。`.bib` にないキーでは `None`。
    entry: Option<usize>,
}

fn main() -> ExitCode {
    match run(&Args::parse()) {
        Ok(code) => code,
        Err(message) => {
            eprintln!("bibcheck: {message}");
            ExitCode::from(2)
        }
    }
}

fn run(args: &Args) -> Result<ExitCode, String> {
    let (citations, entries) = collect(args)?;
    let outcomes = check_all(&entries, args)?;
    let diagnostics = diagnose(&citations, &entries, &outcomes);
    print(&diagnostics, args.format).map_err(|e| format!("出力できません: {e}"))?;
    eprintln!("{}", summary(&citations, &outcomes));

    let failing = if args.strict {
        Severity::Warning
    } else {
        Severity::Error
    };
    let failed = diagnostics.iter().any(|d| d.severity >= failing);
    Ok(ExitCode::from(u8::from(failed)))
}

/// 引用箇所と、引用されている文献だけを集める。
fn collect(args: &Args) -> Result<(Vec<Citation>, Vec<Entry>), String> {
    let mut inputs = Vec::new();
    if let Some(name) = &args.stdin_filename {
        let mut bytes = Vec::new();
        std::io::stdin()
            .read_to_end(&mut bytes)
            .map_err(|e| format!("標準入力を読めません: {e}"))?;
        inputs.push((name.clone(), String::from_utf8_lossy(&bytes).into_owned()));
    }
    for path in &args.files {
        if path.extension().is_some_and(|e| e == "bib") {
            return Err(format!(
                "{}: .bib ではなく .tex を指定してください",
                path.display()
            ));
        }
        let text = project::read(path).map_err(|e| format!("{}: {e}", path.display()))?;
        inputs.push((path.clone(), text));
    }

    let mut citations: Vec<Citation> = Vec::new();
    let mut entries: Vec<Entry> = Vec::new();
    let mut seen = std::collections::HashSet::new();
    for (path, text) in inputs {
        let mut sources = project::reachable(&path, &text);
        let follow = !args.no_follow && !args.stdin;
        let count = if follow { sources.len() } else { 1 };
        if sources[..count].iter().all(|s| s.doc.cites.is_empty()) {
            continue;
        }
        let bibs = if args.bib.is_empty() {
            project::bibliographies(&path, &sources)
        } else {
            args.bib.clone()
        };
        if bibs.is_empty() {
            return Err(format!(
                "{}: .bib が見つかりません。--bib で指定してください",
                path.display()
            ));
        }
        let mut library = Vec::new();
        for bib in &bibs {
            let text = project::read(bib).map_err(|e| format!("{}: {e}", bib.display()))?;
            library.extend(bib::parse(&text, &bib.display().to_string()));
        }
        sources.truncate(count);
        for source in sources {
            let file = source.path.display().to_string();
            if !seen.insert(file.clone()) {
                continue;
            }
            for cite in source.doc.cites {
                let entry = library
                    .iter()
                    .find(|e| e.key == cite.key)
                    .or_else(|| {
                        library
                            .iter()
                            .find(|e| e.key.eq_ignore_ascii_case(&cite.key))
                    })
                    .map(|e| intern(&mut entries, e));
                citations.push(Citation {
                    file: file.clone(),
                    cite,
                    entry,
                });
            }
        }
    }
    Ok((citations, entries))
}

fn intern(entries: &mut Vec<Entry>, entry: &Entry) -> usize {
    let same = |e: &Entry| e.file == entry.file && e.line == entry.line && e.key == entry.key;
    entries.iter().position(same).unwrap_or_else(|| {
        entries.push(entry.clone());
        entries.len() - 1
    })
}

fn check_all(entries: &[Entry], args: &Args) -> Result<Vec<Outcome>, String> {
    let web = Web::new(cache_dir()?, args.offline, args.refresh)?;
    let next = AtomicUsize::new(0);
    let results = Mutex::new(BTreeMap::new());
    std::thread::scope(|scope| {
        for _ in 0..WORKERS.min(entries.len()) {
            scope.spawn(|| loop {
                let i = next.fetch_add(1, Ordering::Relaxed);
                let Some(entry) = entries.get(i) else {
                    break;
                };
                let outcome = check::check(entry, &web);
                results.lock().unwrap().insert(i, outcome);
            });
        }
    });
    Ok(results.into_inner().unwrap().into_values().collect())
}

fn cache_dir() -> Result<PathBuf, String> {
    let base = match std::env::var_os("XDG_CACHE_HOME").filter(|v| !v.is_empty()) {
        Some(dir) => PathBuf::from(dir),
        None => PathBuf::from(std::env::var_os("HOME").ok_or("HOME がありません")?).join(".cache"),
    };
    Ok(base.join("bibcheck"))
}

fn diagnose(citations: &[Citation], entries: &[Entry], outcomes: &[Outcome]) -> Vec<Diagnostic> {
    let mut diagnostics = Vec::new();
    for citation in citations {
        let entry = citation.entry.map(|i| &entries[i]);
        let undefined;
        let findings: &[Finding] = match citation.entry {
            Some(i) => &outcomes[i].findings,
            None => {
                undefined = [Finding {
                    rule: "undefined-key",
                    severity: Severity::Error,
                    message: ".bib にこのキーがありません".into(),
                    found_title: None,
                    url: None,
                }];
                &undefined
            }
        };
        for finding in findings {
            diagnostics.push(Diagnostic {
                file: citation.file.clone(),
                line: citation.cite.start.line,
                column: citation.cite.start.column,
                end_line: citation.cite.end.line,
                end_column: citation.cite.end.column,
                severity: finding.severity,
                rule: finding.rule,
                key: citation.cite.key.clone(),
                message: finding.message.clone(),
                bib_title: entry.and_then(|e| e.get("title")).map(title::plain),
                found_title: finding.found_title.clone(),
                url: finding.url.clone(),
                bib_file: entry.map(|e| e.file.clone()),
                bib_line: entry.map(|e| e.line),
            });
        }
    }
    diagnostics
}

fn label(severity: Severity) -> &'static str {
    match severity {
        Severity::Error => "error",
        Severity::Warning => "warning",
        Severity::Info => "info",
    }
}

fn print(diagnostics: &[Diagnostic], format: Format) -> std::io::Result<()> {
    let mut out = std::io::stdout().lock();
    if format == Format::Json {
        serde_json::to_writer(&mut out, diagnostics)?;
        return writeln!(out);
    }
    for d in diagnostics {
        write!(
            out,
            "{}:{}:{}: {}[{}] {}: {}",
            d.file,
            d.line,
            d.column,
            label(d.severity),
            d.rule,
            d.key,
            d.message
        )?;
        match (&d.bib_file, d.bib_line) {
            (Some(file), Some(line)) => writeln!(out, " ({file}:{line})")?,
            _ => writeln!(out)?,
        }
        if let (true, Some(bib), Some(found)) =
            (d.rule.ends_with("-mismatch"), &d.bib_title, &d.found_title)
        {
            writeln!(out, "    bib: {bib}\n    web: {found}")?;
        }
    }
    Ok(())
}

/// 文献ごとに最も重い結果で数える。
fn summary(citations: &[Citation], outcomes: &[Outcome]) -> String {
    let mut keys: BTreeMap<String, &'static str> = BTreeMap::new();
    for citation in citations {
        let (id, state) = match citation.entry {
            None => (format!("?{}", citation.cite.key), "error"),
            Some(i) => {
                let worst = outcomes[i].findings.iter().map(|f| f.severity).max();
                let state = match worst {
                    Some(severity) => label(severity),
                    None if outcomes[i].unchecked => "未検査",
                    None => "確認済み",
                };
                (i.to_string(), state)
            }
        };
        keys.insert(id, state);
    }
    let counts: Vec<String> = ["確認済み", "error", "warning", "info", "未検査"]
        .iter()
        .map(|state| (state, keys.values().filter(|s| *s == state).count()))
        .filter(|(state, count)| *count > 0 || **state == "確認済み")
        .map(|(state, count)| format!("{state} {count}"))
        .collect();
    format!("引用文献 {} 件中: {}", keys.len(), counts.join("、"))
}
