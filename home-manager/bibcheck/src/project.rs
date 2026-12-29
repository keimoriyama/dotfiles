//! 検査する `.tex` と、その原稿が使う `.bib` を探す。

use crate::tex::{self, TexDoc};
use std::collections::{HashSet, VecDeque};
use std::path::{Path, PathBuf};

pub struct Source {
    pub path: PathBuf,
    pub doc: TexDoc,
}

/// `path` から `\input` をたどって読めるすべての `.tex` を返す。
pub fn reachable(path: &Path, text: &str) -> Vec<Source> {
    let base = parent(path);
    let mut seen = HashSet::from([canonical(path)]);
    let mut queue = VecDeque::from([(path.to_path_buf(), tex::parse(text))]);
    let mut sources = Vec::new();
    while let Some((path, doc)) = queue.pop_front() {
        for name in &doc.inputs {
            // LaTeX は親ファイルの場所を基準にする。無ければ読み込み元の場所も見る。
            let found = [base.as_path(), &parent(&path)]
                .iter()
                .find_map(|dir| existing(dir, name, "tex"));
            let Some(child) = found.filter(|p| seen.insert(canonical(p))) else {
                continue;
            };
            if let Ok(text) = read(&child) {
                queue.push_back((child, tex::parse(&text)));
            }
        }
        sources.push(Source { path, doc });
    }
    sources
}

/// `sources` 自身、なければ親の原稿が指定する `.bib` を返す。
pub fn bibliographies(path: &Path, sources: &[Source]) -> Vec<PathBuf> {
    let own = declared(&parent(path), sources);
    if !own.is_empty() {
        return own;
    }
    let target = canonical(path);
    let Some(start) = target.parent() else {
        return Vec::new();
    };
    // Git 管理外では、無関係な場所まで読まないよう 1 つ上までに留める。
    let root = start.ancestors().find(|d| d.join(".git").exists());
    let limit = root.map_or(2, |r| start.ancestors().take_while(|d| *d != r).count() + 1);
    for dir in start.ancestors().take(limit) {
        let mut found = Vec::new();
        for candidate in tex_files(dir) {
            let Ok(text) = read(&candidate) else {
                continue;
            };
            if canonical(&candidate) == target || !tex::parse(&text).is_root {
                continue;
            }
            let sources = reachable(&candidate, &text);
            if sources.iter().any(|s| canonical(&s.path) == target) {
                found.extend(declared(dir, &sources));
            }
        }
        if !found.is_empty() {
            return unique(found);
        }
    }
    Vec::new()
}

fn declared(base: &Path, sources: &[Source]) -> Vec<PathBuf> {
    let mut found = Vec::new();
    for source in sources {
        for name in &source.doc.bibs {
            let dirs = [base.to_path_buf(), parent(&source.path)];
            found.extend(dirs.iter().find_map(|dir| existing(dir, name, "bib")));
        }
    }
    unique(found)
}

fn unique(paths: Vec<PathBuf>) -> Vec<PathBuf> {
    let mut seen = HashSet::new();
    paths
        .into_iter()
        .filter(|p| seen.insert(canonical(p)))
        .collect()
}

fn tex_files(dir: &Path) -> Vec<PathBuf> {
    let mut files: Vec<PathBuf> = std::fs::read_dir(dir)
        .into_iter()
        .flatten()
        .filter_map(|e| Some(e.ok()?.path()))
        .filter(|p| p.extension().is_some_and(|e| e == "tex"))
        .collect();
    files.sort();
    files
}

fn existing(dir: &Path, name: &str, extension: &str) -> Option<PathBuf> {
    [format!("{name}.{extension}"), name.to_string()]
        .iter()
        .map(|n| dir.join(n))
        .find(|p| p.is_file())
}

fn parent(path: &Path) -> PathBuf {
    path.parent().unwrap_or(Path::new("")).to_path_buf()
}

fn canonical(path: &Path) -> PathBuf {
    path.canonicalize()
        .or_else(|_| std::path::absolute(path))
        .unwrap_or_else(|_| path.to_path_buf())
}

/// UTF-8 でない原稿も、キーは ASCII なので読める範囲で読む。
pub fn read(path: &Path) -> std::io::Result<String> {
    Ok(String::from_utf8_lossy(&std::fs::read(path)?).into_owned())
}
