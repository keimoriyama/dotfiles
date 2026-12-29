//! 行番号つきの BibTeX 構文解析。壊れたエントリがあっても次のエントリから読み続ける。

use std::collections::HashMap;

#[derive(Debug, Clone, Default)]
pub struct Entry {
    pub kind: String,
    pub key: String,
    pub file: String,
    pub line: usize,
    pub fields: HashMap<String, String>,
    pub error: Option<String>,
    pub disabled: Vec<String>,
}

impl Entry {
    pub fn get(&self, name: &str) -> Option<&str> {
        self.fields
            .get(name)
            .map(|v| v.trim())
            .filter(|v| !v.is_empty())
    }
}

const DISABLE: &str = "bibcheck-disable-next-entry";

struct Parser<'a> {
    src: &'a str,
    at: usize,
    strings: HashMap<String, String>,
}

pub fn parse(src: &str, file: &str) -> Vec<Entry> {
    let mut p = Parser {
        src,
        at: 0,
        strings: HashMap::new(),
    };
    let mut entries = Vec::new();
    let mut gap = 0;
    while let Some(offset) = src[p.at..].find('@') {
        let start = p.at + offset;
        p.at = start + 1;
        let kind = p.word().to_ascii_lowercase();
        p.space();
        let close = match p.peek() {
            Some('{') if !kind.is_empty() => '}',
            Some('(') if !kind.is_empty() => ')',
            _ => continue,
        };
        p.at += 1;
        match kind.as_str() {
            "comment" => {
                p.at -= 1;
                if close == '}' && p.braced().is_err() {
                    p.recover();
                }
            }
            "preamble" => {
                if p.value().is_err() {
                    p.recover();
                }
            }
            "string" => match p.field() {
                Ok((name, value)) => {
                    p.strings.insert(name, value);
                }
                Err(_) => p.recover(),
            },
            _ => {
                let mut entry = Entry {
                    kind,
                    file: file.to_string(),
                    line: src[..start].matches('\n').count() + 1,
                    disabled: disabled_rules(&src[gap..start]),
                    ..Entry::default()
                };
                if let Err(message) = p.body(&mut entry, close) {
                    entry.error = Some(message);
                    p.recover();
                }
                if !entry.key.is_empty() {
                    entries.push(entry);
                }
            }
        }
        gap = p.at;
    }
    entries
}

fn disabled_rules(gap: &str) -> Vec<String> {
    gap.lines()
        .filter_map(|line| {
            line.trim()
                .strip_prefix('%')?
                .trim_start()
                .strip_prefix(DISABLE)
        })
        .flat_map(|rest| {
            let rules = rest.split("--").next().unwrap_or("");
            rules
                .split(|c: char| c.is_whitespace() || c == ',')
                .filter(|r| !r.is_empty())
                .map(str::to_string)
                .collect::<Vec<_>>()
        })
        .collect()
}

impl Parser<'_> {
    fn peek(&self) -> Option<char> {
        self.src[self.at..].chars().next()
    }

    fn take_while(&mut self, keep: impl Fn(char) -> bool) -> &str {
        let start = self.at;
        while let Some(c) = self.peek().filter(|c| keep(*c)) {
            self.at += c.len_utf8();
        }
        &self.src[start..self.at]
    }

    fn space(&mut self) {
        self.take_while(char::is_whitespace);
    }

    fn word(&mut self) -> String {
        self.take_while(|c| c.is_alphanumeric() || "_-:.+/'".contains(c))
            .to_string()
    }

    /// 行頭の `@` まで進む。
    fn recover(&mut self) {
        while !self.at_entry_line() && self.peek().is_some() {
            self.take_while(|c| c != '\n');
            if self.peek().is_some() {
                self.at += 1;
            }
        }
    }

    /// 現在位置が行頭で、`@article{` の形の行が始まるか。
    fn at_entry_line(&self) -> bool {
        if self.at > 0 && !self.src[..self.at].ends_with('\n') {
            return false;
        }
        let Some(rest) = self.src[self.at..]
            .trim_start_matches([' ', '\t'])
            .strip_prefix('@')
        else {
            return false;
        };
        let tail = rest.trim_start_matches(|c: char| c.is_ascii_alphabetic());
        tail.len() < rest.len() && tail.trim_start().starts_with(['{', '('])
    }

    fn body(&mut self, entry: &mut Entry, close: char) -> Result<(), String> {
        self.space();
        entry.key = self
            .take_while(|c| !c.is_whitespace() && !",{}()=".contains(c))
            .to_string();
        loop {
            self.space();
            match self.peek() {
                Some(',') => self.at += 1,
                Some(c) if c == close => {
                    self.at += 1;
                    return Ok(());
                }
                _ => return Err("コンマか閉じ括弧がありません".into()),
            }
            self.space();
            if self.peek() == Some(close) || self.peek() == Some(',') {
                continue;
            }
            let (name, value) = self.field()?;
            entry.fields.entry(name).or_insert(value);
        }
    }

    fn field(&mut self) -> Result<(String, String), String> {
        self.space();
        let name = self.word().to_ascii_lowercase();
        self.space();
        if name.is_empty() || self.peek() != Some('=') {
            return Err("「項目名 = 値」の形になっていません".into());
        }
        self.at += 1;
        Ok((name, self.value()?))
    }

    fn value(&mut self) -> Result<String, String> {
        let mut value = String::new();
        loop {
            self.space();
            match self.peek() {
                Some('{') => value.push_str(&self.braced()?),
                Some('"') => value.push_str(&self.quoted()?),
                _ => {
                    let word = self.word();
                    if word.is_empty() {
                        return Err("値がありません".into());
                    }
                    let known = self.strings.get(&word.to_ascii_lowercase());
                    value.push_str(known.unwrap_or(&word));
                }
            }
            self.space();
            if self.peek() != Some('#') {
                return Ok(value);
            }
            self.at += 1;
        }
    }

    fn braced(&mut self) -> Result<String, String> {
        self.delimited('}')
    }

    fn quoted(&mut self) -> Result<String, String> {
        self.delimited('"')
    }

    fn delimited(&mut self, close: char) -> Result<String, String> {
        self.at += 1;
        let start = self.at;
        let mut depth = 0usize;
        while let Some(c) = self.peek() {
            if c == close && depth == 0 {
                let value = self.src[start..self.at].to_string();
                self.at += 1;
                return Ok(value);
            }
            match c {
                '{' => depth += 1,
                '}' if depth == 0 => return Err("括弧の対応が取れていません".into()),
                '}' => depth -= 1,
                _ => {}
            }
            self.at += c.len_utf8();
            if c == '\n' && self.at_entry_line() {
                break;
            }
        }
        Err("値が閉じられていません".into())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn reads_values_strings_and_lines() {
        let src = "% メモ foo@example.com\n@string{acl = \"ACL\"}\n\n@InProceedings{a,\n\ttitle\t=\t\"A {\"}Quoted{\"} Title\",\n  booktitle = acl # { 2025},\n  year = 2025,\n}\n@misc(b, title={日本語（題）})";
        let entries = parse(src, "r.bib");
        assert_eq!(entries.len(), 2);
        assert_eq!(
            (entries[0].kind.as_str(), entries[0].line),
            ("inproceedings", 4)
        );
        assert_eq!(entries[0].get("title"), Some("A {\"}Quoted{\"} Title"));
        assert_eq!(entries[0].get("booktitle"), Some("ACL 2025"));
        assert_eq!(entries[1].get("title"), Some("日本語（題）"));
        assert!(entries.iter().all(|e| e.error.is_none()));
    }

    #[test]
    fn continues_after_a_broken_entry() {
        let entries = parse(
            "@article{bad,\n title = {Open\n}\n@article{good,\n title = {Fine}\n}",
            "r.bib",
        );
        assert_eq!(entries.len(), 2);
        assert!(entries[0].error.is_some());
        assert_eq!(entries[1].get("title"), Some("Fine"));
    }

    #[test]
    fn disable_comment_applies_only_to_the_next_entry() {
        let entries = parse(
            "% bibcheck-disable-next-entry not-found unverified -- 国内の技報\n@techreport{a, title={A}}\n@article{b, title={B}}",
            "r.bib",
        );
        assert_eq!(entries[0].disabled, ["not-found", "unverified"]);
        assert!(entries[1].disabled.is_empty());
    }
}
