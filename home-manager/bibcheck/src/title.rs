//! タイトルと著者名の正規化と比較。

use regex::{Captures, Regex};
use std::sync::LazyLock;
use unicode_normalization::UnicodeNormalization;

static COMMAND: LazyLock<Regex> = LazyLock::new(|| Regex::new(r"\\([A-Za-z]+)\s*").unwrap());
static ACCENT: LazyLock<Regex> = LazyLock::new(|| Regex::new(r#"\\["'`^~=.]"#).unwrap());
static TAG: LazyLock<Regex> = LazyLock::new(|| Regex::new(r"</?[A-Za-z][^<>]*>").unwrap());

const NEAR: f64 = 0.9;
/// これより短いタイトルは、偶然の部分一致を避けるため完全一致だけを認める。
const MIN_CONTAINED: usize = 10;

const GREEK: &[(char, &str)] = &[
    ('α', "alpha"),
    ('β', "beta"),
    ('γ', "gamma"),
    ('δ', "delta"),
    ('ε', "epsilon"),
    ('θ', "theta"),
    ('λ', "lambda"),
    ('μ', "mu"),
    ('π', "pi"),
    ('σ', "sigma"),
    ('τ', "tau"),
    ('φ', "phi"),
    ('χ', "chi"),
    ('ψ', "psi"),
    ('ω', "omega"),
];

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Match {
    Same,
    Near,
    Different,
}

/// LaTeX 記法を外した、検索と表示に使うタイトル。
pub fn plain(title: &str) -> String {
    let title = title.replace("\\&", "&");
    let title = ACCENT.replace_all(&title, "");
    let title = COMMAND.replace_all(&title, |c: &Captures| {
        let name = &c[1];
        let letters = [
            "ss", "ae", "oe", "aa", "o", "l", "i", "j", "AE", "OE", "AA", "O", "L",
        ];
        if letters.contains(&name) {
            name.to_string()
        } else if GREEK.iter().any(|(_, g)| name.eq_ignore_ascii_case(g)) {
            format!("{name} ")
        } else {
            String::new()
        }
    });
    title
        .replace(['{', '}', '$', '\\'], "")
        .replace('~', " ")
        .split_whitespace()
        .collect::<Vec<_>>()
        .join(" ")
}

/// Web 上のタイトルから HTML の実体参照とタグを外す。
pub fn from_html(title: &str) -> String {
    let once = html_escape::decode_html_entities(title).into_owned();
    let twice = html_escape::decode_html_entities(&once).into_owned();
    TAG.replace_all(&twice, "")
        .split_whitespace()
        .collect::<Vec<_>>()
        .join(" ")
}

pub fn normalize(title: &str) -> String {
    let mut out = String::new();
    for c in plain(title).nfkd().flat_map(char::to_lowercase) {
        match c {
            '&' => out.push_str("and"),
            'ø' => out.push('o'),
            'ł' => out.push('l'),
            'ı' => out.push('i'),
            'ß' => out.push_str("ss"),
            'æ' => out.push_str("ae"),
            'œ' => out.push_str("oe"),
            // 濁点と半濁点は文字の区別に要るので残す。
            '\u{3099}' | '\u{309a}' => out.push(c),
            _ => match GREEK.iter().find(|(g, _)| *g == c) {
                Some((_, name)) => out.push_str(name),
                None if c.is_alphanumeric() => out.push(c),
                None => {}
            },
        }
    }
    out
}

pub fn compare(bib: &str, found: &str) -> Match {
    let (bib, found) = (normalize(bib), normalize(found));
    if bib.is_empty() || found.is_empty() {
        Match::Different
    } else if bib == found {
        Match::Same
    } else if strsim::normalized_levenshtein(&bib, &found) >= NEAR {
        Match::Near
    } else {
        Match::Different
    }
}

/// `text` に `bib` が含まれるか。タイトルが短すぎて判断できなければ `None`。
pub fn contained(bib: &str, text: &str) -> Option<bool> {
    let (bib, text) = (normalize(bib), normalize(text));
    if bib == text {
        Some(true)
    } else if bib.chars().count() < MIN_CONTAINED {
        None
    } else {
        Some(text.contains(&bib))
    }
}

/// BibTeX の `author` の筆頭著者の姓が、候補の著者名に含まれるか。
pub fn same_first_author(bib_authors: &str, candidate: &str) -> bool {
    let authors = bib_authors.split_whitespace().collect::<Vec<_>>().join(" ");
    let first = authors.split(" and ").next().unwrap_or("").trim();
    let corporate = first.starts_with('{') && first.ends_with('}');
    let first = plain(first);
    let surname = match first.split_once(',') {
        Some((last, _)) => normalize(last),
        None if corporate => normalize(&first),
        None => normalize(first.split_whitespace().last().unwrap_or("")),
    };
    if surname.is_empty() {
        return false;
    }
    if !first.is_ascii() {
        let whole = normalize(&first);
        let candidate = normalize(candidate);
        if candidate == whole || (!surname.is_ascii() && candidate.contains(&surname)) {
            return true;
        }
    }
    let tokens: Vec<String> = candidate.split_whitespace().map(normalize).collect();
    (0..tokens.len()).any(|i| (i + 1..=tokens.len()).any(|j| tokens[i..j].concat() == surname))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn ignores_notation_differences() {
        for (bib, web) in [
            (
                "{{TOUCAN: Synthesizing 1.5M {T}ool-Data}}",
                "TOUCAN: synthesizing 1.5M tool–data",
            ),
            (r#"Schr{\"o}dinger \& G\"{o}del"#, "Schrödinger and Gödel"),
            (r"$\alpha$-Synuclein \emph{in Vivo}", "α-Synuclein in vivo"),
            (
                "{日本語組版の要件（日本語版）}",
                "日本語組版の要件(日本語版)",
            ),
        ] {
            assert_eq!(compare(bib, web), Match::Same, "{bib}");
        }
    }

    #[test]
    fn grades_differences() {
        assert_eq!(
            compare("Attention Is All You Needs", "Attention Is All You Need"),
            Match::Near
        );
        assert_eq!(
            compare("Tool Learning for Agents", "Tool Use in Robotics"),
            Match::Different
        );
        assert_eq!(compare("", ""), Match::Different);
        assert_ne!(normalize("バス"), normalize("パス"));
    }

    #[test]
    fn short_titles_are_not_matched_by_containment() {
        assert_eq!(contained("Title", "Some Title Page"), None);
        assert_eq!(contained("Title", "title"), Some(true));
        assert_eq!(
            contained("A Long Enough Title", "A Long Enough Title - Site"),
            Some(true)
        );
    }

    #[test]
    fn cleans_html_titles() {
        assert_eq!(from_html("A &amp;amp; <i>B</i>\n  C"), "A & B C");
    }

    #[test]
    fn compares_first_authors() {
        assert!(same_first_author("Qin, Yujia and\n Liang, S", "Yujia Qin"));
        assert!(same_first_author("Yujia Qin and S Liang", "Yujia Qin"));
        assert!(same_first_author("van den Berg, A", "Anna van den Berg"));
        assert!(same_first_author("{OpenAI}", "OpenAI"));
        assert!(same_first_author("山田 太郎 and 鈴木 花子", "山田太郎"));
        assert!(!same_first_author("Li, Wei", "Mark Oliver"));
        assert!(!same_first_author("", "Mark Oliver"));
    }
}
