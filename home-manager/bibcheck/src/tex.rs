//! `.tex` から引用キーと位置、`\input`、`.bib` の指定を読む。

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Pos {
    pub line: usize,
    pub column: usize,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Cite {
    pub key: String,
    pub start: Pos,
    pub end: Pos,
}

#[derive(Debug, Default)]
pub struct TexDoc {
    pub cites: Vec<Cite>,
    pub inputs: Vec<String>,
    pub bibs: Vec<String>,
    pub is_root: bool,
}

const CITE_COMMANDS: &[&str] = &[
    "cite",
    "citep",
    "citet",
    "citealp",
    "citealt",
    "citeauthor",
    "citeyear",
    "citeyearpar",
    "parencite",
    "textcite",
    "autocite",
    "footcite",
    "fullcite",
    "supercite",
    "smartcite",
    "nocite",
];

const VERBATIM_ENVS: &[&str] = &["verbatim", "Verbatim", "lstlisting", "minted", "comment"];

struct Scanner {
    chars: Vec<char>,
    positions: Vec<Pos>,
    at: usize,
}

impl Scanner {
    fn new(src: &str) -> Self {
        let chars: Vec<char> = src.chars().collect();
        let mut positions = Vec::with_capacity(chars.len() + 1);
        let mut pos = Pos { line: 1, column: 1 };
        for c in &chars {
            positions.push(pos);
            if *c == '\n' {
                pos = Pos {
                    line: pos.line + 1,
                    column: 1,
                };
            } else {
                pos.column += 1;
            }
        }
        positions.push(pos);
        Scanner {
            chars,
            positions,
            at: 0,
        }
    }

    fn peek(&self) -> Option<char> {
        self.chars.get(self.at).copied()
    }

    fn skip_line(&mut self) {
        while self.peek().is_some_and(|c| c != '\n') {
            self.at += 1;
        }
    }

    fn skip_blank(&mut self) {
        while let Some(c) = self.peek() {
            if c == '%' {
                self.skip_line();
            } else if c.is_whitespace() {
                self.at += 1;
            } else {
                break;
            }
        }
    }

    /// 現在位置が `open` なら、対応する `close` の次まで進み、中身の範囲を返す。
    fn group(&mut self, open: char, close: char) -> Option<(usize, usize)> {
        if self.peek() != Some(open) {
            return None;
        }
        let begin = self.at;
        self.at += 1;
        let start = self.at;
        let mut depth = 0usize;
        while let Some(c) = self.peek() {
            match c {
                '\\' => self.at += 1,
                '%' => {
                    self.skip_line();
                    continue;
                }
                _ if c == close && depth == 0 => {
                    let end = self.at;
                    self.at += 1;
                    return Some((start, end));
                }
                '{' => depth += 1,
                '}' => depth = depth.saturating_sub(1),
                _ => {}
            }
            self.at += 1;
        }
        self.at = begin + 1;
        None
    }

    /// 省略可能引数を飛ばし、最初の必須引数の範囲を返す。
    fn argument(&mut self) -> Option<(usize, usize)> {
        let origin = self.at;
        loop {
            self.skip_blank();
            match self.peek() {
                Some('[') => {
                    if self.group('[', ']').is_none() {
                        break;
                    }
                }
                Some('{') => return self.group('{', '}'),
                _ => break,
            }
        }
        self.at = origin;
        None
    }

    /// 範囲をコンマで区切り、コメントと空白を除いた項目の範囲を返す。
    fn items(&self, (start, end): (usize, usize)) -> Vec<(usize, usize)> {
        let mut items = Vec::new();
        let mut current: Option<(usize, usize)> = None;
        let mut i = start;
        while i < end {
            let c = self.chars[i];
            if c == '%' {
                while i < end && self.chars[i] != '\n' {
                    i += 1;
                }
                continue;
            }
            if c == ',' {
                items.extend(current.take());
            } else if !c.is_whitespace() {
                current = Some((current.map_or(i, |(s, _)| s), i + 1));
            }
            i += 1;
        }
        items.extend(current);
        items
    }

    fn text(&self, (start, end): (usize, usize)) -> String {
        self.chars[start..end].iter().collect()
    }

    fn skip_past(&mut self, needle: &str) {
        let needle: Vec<char> = needle.chars().collect();
        self.at = self.chars[self.at..]
            .windows(needle.len())
            .position(|w| w == needle)
            .map_or(self.chars.len(), |i| self.at + i + needle.len());
    }
}

pub fn parse(src: &str) -> TexDoc {
    let mut s = Scanner::new(src);
    let mut doc = TexDoc::default();
    while let Some(c) = s.peek() {
        if c == '%' {
            s.skip_line();
            continue;
        }
        s.at += 1;
        if c != '\\' {
            continue;
        }
        let start = s.at;
        while s.peek().is_some_and(|c| c.is_ascii_alphabetic()) {
            s.at += 1;
        }
        if s.at == start {
            s.at += 1;
            continue;
        }
        let name = s.text((start, s.at));
        if s.peek() == Some('*') {
            s.at += 1;
        }
        match name.as_str() {
            "verb" | "lstinline" => {
                if let Some(delimiter) = s.peek() {
                    s.at += 1;
                    let close = if delimiter == '{' { '}' } else { delimiter };
                    while s.peek().is_some_and(|c| c != close && c != '\n') {
                        s.at += 1;
                    }
                    s.at += 1;
                }
            }
            "begin" => {
                if let Some(range) = s.argument() {
                    let env = s.text(range);
                    if VERBATIM_ENVS.contains(&env.trim_end_matches('*')) {
                        s.skip_past(&format!("\\end{{{env}}}"));
                    }
                }
            }
            "end" => {
                if s.argument().is_some_and(|r| s.text(r) == "document") {
                    break;
                }
            }
            "documentclass" => doc.is_root = true,
            "input" | "include" | "subfile" => {
                if let Some(range) = s.argument() {
                    doc.inputs.push(s.text(range).trim().to_string());
                } else {
                    s.skip_blank();
                    let start = s.at;
                    while s
                        .peek()
                        .is_some_and(|c| !c.is_whitespace() && !"\\{}%".contains(c))
                    {
                        s.at += 1;
                    }
                    if s.at > start {
                        doc.inputs.push(s.text((start, s.at)));
                    }
                }
            }
            "bibliography" | "addbibresource" => {
                if let Some(range) = s.argument() {
                    let names = s.items(range).into_iter().map(|r| s.text(r));
                    doc.bibs.extend(names);
                }
            }
            _ if CITE_COMMANDS.contains(&name.to_ascii_lowercase().as_str()) => {
                if let Some(range) = s.argument() {
                    for (start, end) in s.items(range) {
                        let key = s.text((start, end));
                        // `\newcommand` の中の `#1` などは引用キーではない。
                        if key == "*" || key.contains(['#', '\\', '{', '}']) {
                            continue;
                        }
                        doc.cites.push(Cite {
                            key,
                            start: s.positions[start],
                            end: s.positions[end],
                        });
                    }
                }
            }
            _ => {}
        }
    }
    doc
}

#[cfg(test)]
mod tests {
    use super::*;

    fn cites(src: &str) -> Vec<(String, usize, usize, usize)> {
        parse(src)
            .cites
            .into_iter()
            .map(|c| (c.key, c.start.line, c.start.column, c.end.column))
            .collect()
    }

    #[test]
    fn each_key_has_its_own_range() {
        assert_eq!(
            cites("既存研究 \\cite{aaa,bbb}。"),
            vec![("aaa".into(), 1, 12, 15), ("bbb".into(), 1, 16, 19)]
        );
    }

    #[test]
    fn reads_options_newlines_and_comments_in_arguments() {
        assert_eq!(
            cites("\\citep[see][p.~3]{ aaa, % ccc\n  bbb }"),
            vec![("aaa".into(), 1, 20, 23), ("bbb".into(), 2, 3, 6)]
        );
    }

    #[test]
    fn ignores_comments_verbatim_and_definitions() {
        let src = "% \\cite{a}\n100\\% \\cite{ok}\n\\verb|\\cite{b}|\n\\begin{verbatim}\n\\cite{c}\n\\end{verbatim}\n\\nocite{*}\\newcommand{\\x}[1]{\\cite{#1}}\\Citet*{last}\\end{document}\\cite{z}";
        let keys: Vec<_> = cites(src).into_iter().map(|c| c.0).collect();
        assert_eq!(keys, ["ok", "last"]);
    }

    #[test]
    fn unclosed_citation_does_not_hide_later_ones() {
        let keys: Vec<_> = cites("\\cite{aaa \n\n \\cite{bbb}")
            .into_iter()
            .map(|c| c.0)
            .collect();
        assert_eq!(keys, ["bbb"]);
    }

    #[test]
    fn reads_project_structure() {
        let doc = parse("\\documentclass{x}\\input{src/a}\\input src/b\n\\bibliography{r1, r2}\\addbibresource[x=y]{r3.bib}");
        assert!(doc.is_root);
        assert_eq!(doc.inputs, ["src/a", "src/b"]);
        assert_eq!(doc.bibs, ["r1", "r2", "r3.bib"]);
    }
}
