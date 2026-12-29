//! 文献 1 件の実在確認。通信は `Http` を通して行う。

use crate::bib::Entry;
use crate::fetch::{Failure, Http, Kind, Page};
use crate::title::{self, Match};
use regex::Regex;
use reqwest::Url;
use serde::Serialize;
use serde_json::Value;
use std::sync::LazyLock;

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Serialize)]
#[serde(rename_all = "lowercase")]
pub enum Severity {
    Info,
    Warning,
    Error,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Finding {
    pub rule: &'static str,
    pub severity: Severity,
    pub message: String,
    pub found_title: Option<String>,
    pub url: Option<String>,
}

#[derive(Debug, Default)]
pub struct Outcome {
    pub findings: Vec<Finding>,
    /// 通信しない設定のため、判定に必要な結果がそろわなかった。
    pub unchecked: bool,
}

#[derive(Debug, Clone, PartialEq, Eq)]
enum Verdict {
    Same,
    /// `sure` は、書誌用のメタ情報から得たタイトルであること。
    Mismatch {
        found: String,
        near: bool,
        sure: bool,
    },
    Gone(u16),
    Unknown(String),
    Offline,
}

#[derive(Debug, Clone)]
struct Candidate {
    title: String,
    authors: Vec<String>,
    year: Option<i64>,
    url: String,
}

enum Search {
    Found(Candidate),
    Near(Candidate),
    Nothing,
    Unknown(String),
    Offline,
}

type ReadCandidates = fn(&Page) -> Vec<Candidate>;

const CSL: &str = "application/vnd.citationstyles.csl+json";

macro_rules! regex {
    ($name:ident, $pattern:expr) => {
        static $name: LazyLock<Regex> = LazyLock::new(|| Regex::new($pattern).unwrap());
    };
}
regex!(
    META_CONTENT,
    r#"(?is)\bcontent\s*=\s*(?:"([^"]*)"|'([^']*)'|([^\s>]+))"#
);
regex!(HTML_TITLE, r"(?is)<title\b[^>]*>(.*?)</title>");
regex!(
    BOT_TITLE,
    r"(?i)not a bot|just a moment|verifying your browser|attention required|access denied|are you a robot|captcha|security check|client challenge"
);
regex!(NOTE_URL, r#"https?://[^\s{}\\"<>]+"#);
regex!(
    ARXIV_ID,
    r"(?i)^(?:arxiv:)?((?:\d{4}\.\d{4,5}|[a-z.-]+/\d{7})(?:v\d+)?)$"
);
regex!(NEURIPS_PDF, r"^(.*)/file/([0-9a-f]+)-Paper(.*)\.pdf$");
regex!(
    PMLR_PDF,
    r"^(https?://proceedings\.mlr\.press/v\d+)/([^/]+)/[^/]+\.pdf$"
);
regex!(
    ACL_PDF,
    r"^(https?://(?:www\.)?aclanthology\.org/[^/]+)\.pdf$"
);
regex!(
    ARXIV_PDF,
    r"^https?://(?:www\.)?arxiv\.org/pdf/(.+?)(?:\.pdf)?$"
);
regex!(ATOM_ENTRY, r"(?s)<entry>(.*?)</entry>");
regex!(ATOM_TITLE, r"(?s)<title[^>]*>(.*?)</title>");
regex!(ATOM_ID, r"(?s)<id>(.*?)</id>");
regex!(ATOM_NAME, r"(?s)<name>(.*?)</name>");
regex!(ATOM_YEAR, r"<published>(\d{4})");
regex!(YEAR, r"\b(1[89]|20)\d{2}\b");

pub fn check(entry: &Entry, http: &dyn Http) -> Outcome {
    let mut outcome = Checker { entry, http }.run();
    outcome
        .findings
        .retain(|f| !entry.disabled.iter().any(|rule| rule == f.rule));
    outcome
}

struct Checker<'a> {
    entry: &'a Entry,
    http: &'a dyn Http,
}

impl Checker<'_> {
    fn run(&self) -> Outcome {
        let mut out = Outcome::default();
        if let Some(error) = &self.entry.error {
            out.add(
                "syntax",
                Severity::Error,
                format!("BibTeX として読めません: {error}"),
            );
            return out;
        }
        if title::normalize(self.title()).is_empty() {
            out.add("syntax", Severity::Error, "title がありません".into());
            return out;
        }

        let url = self.entry.get("url").and_then(clean_url);
        let mut doi = self.entry.get("doi").and_then(doi_of);
        let mut link = None;
        if let Some(url) = url {
            match doi_of(&url) {
                Some(id) if doi.as_deref().is_none_or(|d| d.eq_ignore_ascii_case(&id)) => {
                    doi = Some(id)
                }
                _ => link = Some(url),
            }
        }
        if link.is_none() && doi.is_none() {
            link = self.eprint().or_else(|| self.note_url());
            if let Some(id) = link.as_deref().and_then(doi_of) {
                doi = Some(id);
                link = None;
            }
        }

        let doi_verdict = doi.as_deref().map(|d| self.doi(d));
        if let (Some(id), Some(verdict)) = (&doi, &doi_verdict) {
            self.report_doi(&mut out, id, verdict, link.is_some());
        }
        if let Some(link) = &link {
            let verdict = self.link(link);
            // DOI の書誌だけ引けなくても、URL 先で照合できていれば実在は確かめられている。
            if verdict == Verdict::Same {
                for f in out.findings.iter_mut().filter(|f| f.rule == "unverified") {
                    f.severity = Severity::Info;
                }
            }
            self.report_link(&mut out, link, verdict, doi_verdict == Some(Verdict::Same));
        }
        if link.is_none() && doi.is_none() {
            self.report_search(&mut out);
        }
        out
    }

    fn title(&self) -> &str {
        self.entry.get("title").unwrap_or("")
    }

    /// 論文ではなく Web ページなどを指すエントリか。
    fn is_web(&self) -> bool {
        matches!(
            self.entry.kind.as_str(),
            "misc" | "online" | "electronic" | "www"
        )
    }

    fn eprint(&self) -> Option<String> {
        let id = ARXIV_ID.captures(self.entry.get("eprint")?)?;
        Some(format!("https://arxiv.org/abs/{}", &id[1]))
    }

    fn note_url(&self) -> Option<String> {
        ["howpublished", "note"].iter().find_map(|name| {
            let found = NOTE_URL.find(self.entry.get(name)?)?;
            clean_url(found.as_str().trim_end_matches(['.', ',', ')', ';']))
        })
    }

    fn compare(&self, found: &str, sure: bool) -> Verdict {
        match title::compare(self.title(), found) {
            Match::Same => Verdict::Same,
            m => Verdict::Mismatch {
                found: found.to_string(),
                near: m == Match::Near,
                sure,
            },
        }
    }

    // --- URL 先の照合 ---

    fn link(&self, url: &str) -> Verdict {
        if let Some(id) = openreview_id(url) {
            return self.openreview(&id);
        }
        if let Some(id) = doi_of(url) {
            return self.doi(&id);
        }
        let landing = landing_page(url);
        let verdict = self.page(landing.as_deref().unwrap_or(url));
        match verdict {
            // 概要ページの推測が外れたときは、書かれていた URL をそのまま見る。
            Verdict::Gone(_) | Verdict::Unknown(_) if landing.is_some() => self.page(url),
            _ => verdict,
        }
    }

    fn page(&self, url: &str) -> Verdict {
        let page = match self.http.get(url, None) {
            Ok(page) => page,
            Err(failure) => return failure.into(),
        };
        let html_title = HTML_TITLE
            .captures(&page.body)
            .map(|c| title::from_html(&c[1]))
            .filter(|t| !t.is_empty());
        let bot = html_title.as_deref().is_some_and(|t| BOT_TITLE.is_match(t));
        if page.url.contains("/challenge") || (page.kind == Kind::Html && bot) {
            return Verdict::Unknown("ブラウザ認証を求められた".into());
        }
        if page.status >= 400 {
            return Verdict::Gone(page.status);
        }
        match page.kind {
            Kind::Pdf => match title::contained(self.title(), &page.body) {
                Some(true) => Verdict::Same,
                _ => Verdict::Unknown("PDF からタイトルを確認できない".into()),
            },
            Kind::Data => Verdict::Unknown("HTML でも PDF でもない".into()),
            Kind::Html => {
                if let Some(found) = citation_title(&page.body) {
                    return self.compare(&found, true);
                }
                let Some(found) = html_title else {
                    return Verdict::Unknown("ページにタイトルがない".into());
                };
                match title::contained(self.title(), &found) {
                    Some(true) => Verdict::Same,
                    Some(false) => self.compare(&found, false),
                    None => Verdict::Unknown("タイトルが短く照合できない".into()),
                }
            }
        }
    }

    fn doi(&self, doi: &str) -> Verdict {
        let crossref = with_path("https://api.crossref.org/works/", doi);
        let (titles, failure) = match self.http.get(&crossref, None) {
            Ok(page) if page.status < 400 => (crossref_titles(&json(&page)["message"]), None),
            Ok(_) => (Vec::new(), None),
            Err(failure) => (Vec::new(), Some(failure)),
        };
        let titles = if titles.is_empty() {
            match self
                .http
                .get(&with_path("https://doi.org/", doi), Some(CSL))
            {
                Ok(page) if page.status >= 400 => return Verdict::Gone(page.status),
                Ok(page) => crossref_titles(&json(&page)),
                Err(second) => return failure.unwrap_or(second).into(),
            }
        } else {
            titles
        };
        let verdicts: Vec<Verdict> = titles.iter().map(|t| self.compare(t, true)).collect();
        best(verdicts).unwrap_or_else(|| Verdict::Unknown("DOI の書誌にタイトルがない".into()))
    }

    /// 論文ページは認証を求めるので、検索 API の結果から URL と同じ ID を探す。
    fn openreview(&self, id: &str) -> Verdict {
        let mut failure = None;
        for host in ["api2", "api"] {
            let url = self.openreview_query(host);
            let page = match self.http.get(&url, None) {
                Ok(page) => page,
                Err(f) => {
                    failure.get_or_insert(f);
                    continue;
                }
            };
            for note in array(&json(&page)["notes"]) {
                let title = &note["content"]["title"];
                let title = title["value"].as_str().or(title.as_str());
                if note["id"] == id && note["forum"] == id {
                    if let Some(title) = title {
                        self.http.keep(&url, None);
                        return self.compare(&title::from_html(title), true);
                    }
                }
            }
        }
        failure.map_or_else(
            || Verdict::Unknown("OpenReview の検索結果にこの URL の論文がない".into()),
            Verdict::from,
        )
    }

    // --- 検索 ---

    fn search(&self) -> Search {
        let mut near = None;
        let mut failures = Vec::new();
        let mut offline = false;
        let services: [(&str, String, ReadCandidates); 4] = [
            ("Crossref", self.crossref_query(), crossref_candidates),
            ("arXiv", self.arxiv_query(), arxiv_candidates),
            (
                "OpenReview",
                self.openreview_query("api2"),
                openreview_candidates,
            ),
            ("Semantic Scholar", self.scholar_query(), scholar_candidates),
        ];
        for (name, url, read) in services {
            let page = match self.http.get(&url, None) {
                Ok(page) => page,
                Err(Failure::Offline) => {
                    offline = true;
                    continue;
                }
                Err(Failure::Unavailable(reason)) => {
                    failures.push(format!("{name}: {reason}"));
                    continue;
                }
            };
            for candidate in read(&page).into_iter().filter(|c| self.corroborated(c)) {
                match title::compare(self.title(), &candidate.title) {
                    Match::Same => {
                        self.http.keep(&url, None);
                        return Search::Found(candidate);
                    }
                    Match::Near => {
                        near.get_or_insert(candidate);
                    }
                    Match::Different => {}
                }
            }
        }
        if let Some(candidate) = near {
            Search::Near(candidate)
        } else if offline {
            Search::Offline
        } else if failures.is_empty() {
            Search::Nothing
        } else {
            Search::Unknown(failures.join("、"))
        }
    }

    /// タイトル以外の書誌も合うか。
    fn corroborated(&self, candidate: &Candidate) -> bool {
        match (self.entry.get("author"), candidate.authors.first()) {
            (Some(authors), Some(first)) => title::same_first_author(authors, first),
            _ => {
                let year = self.entry.get("year").or(self.entry.get("date"));
                let year = year
                    .and_then(|y| YEAR.find(y))
                    .and_then(|y| y.as_str().parse::<i64>().ok());
                matches!((year, candidate.year), (Some(a), Some(b)) if (a - b).abs() <= 1)
            }
        }
    }

    fn crossref_query(&self) -> String {
        with_query(
            "https://api.crossref.org/works",
            &[
                ("rows", "5"),
                ("select", "title,subtitle,author,issued,DOI"),
                ("query.bibliographic", &title::plain(self.title())),
            ],
        )
    }

    fn arxiv_query(&self) -> String {
        let title = title::plain(self.title());
        let words: Vec<&str> = title
            .split(|c: char| !c.is_alphanumeric())
            .filter(|w| !w.is_empty())
            .collect();
        with_query(
            "https://export.arxiv.org/api/query",
            &[
                ("search_query", &format!("ti:\"{}\"", words.join(" "))),
                ("max_results", "5"),
            ],
        )
    }

    fn openreview_query(&self, host: &str) -> String {
        with_query(
            &format!("https://{host}.openreview.net/notes/search"),
            &[("term", &title::plain(self.title())), ("limit", "25")],
        )
    }

    fn scholar_query(&self) -> String {
        with_query(
            "https://api.semanticscholar.org/graph/v1/paper/search/match",
            &[
                ("query", &title::plain(self.title())),
                ("fields", "title,year,authors,externalIds,url"),
            ],
        )
    }

    // --- 指摘 ---

    fn report_doi(&self, out: &mut Outcome, doi: &str, verdict: &Verdict, has_link: bool) {
        let url = format!("https://doi.org/{doi}");
        match verdict {
            Verdict::Same => {}
            Verdict::Offline => out.unchecked = true,
            Verdict::Gone(_) => {
                out.add(
                    "doi-mismatch",
                    Severity::Error,
                    format!("DOI {doi} は登録されていません"),
                );
            }
            Verdict::Mismatch { found, near, .. } => {
                let severity = if *near {
                    Severity::Warning
                } else {
                    Severity::Error
                };
                out.add(
                    "doi-mismatch",
                    severity,
                    format!("DOI {doi} の論文とタイトルが違います"),
                );
                out.detail(Some(found), &url);
            }
            Verdict::Unknown(reason) if has_link => {
                out.add(
                    "unverified",
                    Severity::Warning,
                    format!("DOI を確認できません ({reason})"),
                );
                out.detail(None, &url);
            }
            Verdict::Unknown(reason) => self.report_unknown(out, &url, reason, false),
        }
    }

    fn report_link(&self, out: &mut Outcome, url: &str, verdict: Verdict, confirmed: bool) {
        match verdict {
            Verdict::Same => {}
            Verdict::Offline => out.unchecked = true,
            Verdict::Gone(status) => {
                out.add(
                    "dead-url",
                    Severity::Error,
                    format!("URL 先がありません (HTTP {status})"),
                );
                out.detail(None, url);
            }
            Verdict::Mismatch { found, near, sure } => {
                let severity = if near || !sure || self.is_web() {
                    Severity::Warning
                } else {
                    Severity::Error
                };
                out.add(
                    "title-mismatch",
                    severity,
                    "URL 先のタイトルが違います".into(),
                );
                out.detail(Some(&found), url);
            }
            Verdict::Unknown(reason) => self.report_unknown(out, url, &reason, confirmed),
        }
    }

    /// URL を確認できなくても、論文の実在だけは検索で確かめる。
    fn report_unknown(&self, out: &mut Outcome, url: &str, reason: &str, confirmed: bool) {
        if confirmed || matches!(self.search(), Search::Found(_)) {
            out.add(
                "unverified",
                Severity::Info,
                format!("論文は実在しますが、URL 先は確認できません ({reason})"),
            );
        } else {
            out.add(
                "unverified",
                Severity::Warning,
                format!("確認できません ({reason})"),
            );
        }
        out.detail(None, url);
    }

    fn report_search(&self, out: &mut Outcome) {
        match self.search() {
            Search::Offline => out.unchecked = true,
            Search::Unknown(reasons) => {
                out.add(
                    "unverified",
                    Severity::Warning,
                    format!("URL がなく、検索でも確認できません ({reasons})"),
                );
            }
            Search::Nothing => {
                let paper = matches!(
                    self.entry.kind.as_str(),
                    "article" | "inproceedings" | "conference"
                );
                out.add(
                    "not-found",
                    if paper { Severity::Error } else { Severity::Warning },
                    "URL がなく、Crossref、arXiv、OpenReview、Semantic Scholar の検索でも見つかりません (不在の証明ではありません)".into(),
                );
            }
            Search::Near(c) => {
                out.add(
                    "title-mismatch",
                    Severity::Warning,
                    "URL がなく、タイトルが少し違う論文が見つかりました".into(),
                );
                out.detail(Some(&c.title), &c.url);
            }
            Search::Found(c) => match self.link(&c.url) {
                verdict @ Verdict::Mismatch { .. } => self.report_link(out, &c.url, verdict, false),
                verdict => {
                    let note = match verdict {
                        Verdict::Same => "",
                        _ => " (候補の URL 先は未確認)",
                    };
                    out.add(
                        "missing-url",
                        Severity::Info,
                        format!("URL がありません。候補: {}{note}", c.url),
                    );
                    out.detail(Some(&c.title), &c.url);
                }
            },
        }
    }
}

impl Outcome {
    fn add(&mut self, rule: &'static str, severity: Severity, message: String) {
        self.findings.push(Finding {
            rule,
            severity,
            message,
            found_title: None,
            url: None,
        });
    }

    /// 直前の指摘に根拠を付ける。
    fn detail(&mut self, found: Option<&str>, url: &str) {
        if let Some(finding) = self.findings.last_mut() {
            finding.found_title = found.map(Into::into);
            finding.url = Some(url.into());
        }
    }
}

impl From<Failure> for Verdict {
    fn from(failure: Failure) -> Self {
        match failure {
            Failure::Offline => Verdict::Offline,
            Failure::Unavailable(reason) => Verdict::Unknown(reason),
        }
    }
}

/// 一致、軽い差、不一致の順に選ぶ。
fn best(verdicts: Vec<Verdict>) -> Option<Verdict> {
    verdicts.into_iter().min_by_key(|v| match v {
        Verdict::Same => 0,
        Verdict::Mismatch { near: true, .. } => 1,
        _ => 2,
    })
}

fn clean_url(raw: &str) -> Option<String> {
    let raw = raw.trim();
    let raw = raw.strip_prefix("\\url").unwrap_or(raw);
    let raw = raw
        .trim_matches(['{', '}', '<', '>', ' '])
        .replace('\\', "");
    (raw.starts_with("http://") || raw.starts_with("https://")).then_some(raw)
}

fn doi_of(raw: &str) -> Option<String> {
    let raw = raw.trim().replace('\\', "");
    let lower = raw.to_ascii_lowercase();
    let prefixes = [
        "https://doi.org/",
        "http://doi.org/",
        "https://dx.doi.org/",
        "http://dx.doi.org/",
        "doi:",
    ];
    let skip = prefixes
        .iter()
        .find(|p| lower.starts_with(**p))
        .map_or(0, |p| p.len());
    let doi = raw[skip..].trim();
    (doi.starts_with("10.") && doi.contains('/')).then(|| doi.to_string())
}

fn openreview_id(url: &str) -> Option<String> {
    let url = Url::parse(url).ok()?;
    if !matches!(
        url.host_str(),
        Some("openreview.net" | "www.openreview.net")
    ) {
        return None;
    }
    let id = url.query_pairs().find(|(name, _)| name == "id")?.1;
    Some(id.into_owned())
}

/// PDF の URL から、タイトルのメタ情報を持つ概要ページの URL を作る。
fn landing_page(url: &str) -> Option<String> {
    if let Some(c) = NEURIPS_PDF.captures(url) {
        return Some(format!("{}/hash/{}-Abstract{}.html", &c[1], &c[2], &c[3]));
    }
    if let Some(c) = PMLR_PDF.captures(url) {
        return Some(format!("{}/{}.html", &c[1], &c[2]));
    }
    if let Some(c) = ACL_PDF.captures(url) {
        return Some(format!("{}/", &c[1]));
    }
    let c = ARXIV_PDF.captures(url)?;
    Some(format!("https://arxiv.org/abs/{}", &c[1]))
}

fn citation_title(html: &str) -> Option<String> {
    let tag = html
        .split_inclusive('>')
        .find(|t| t.contains("<meta") && t.contains("citation_title"))?;
    let c = META_CONTENT.captures(tag)?;
    let raw = c.get(1).or(c.get(2)).or(c.get(3))?.as_str();
    Some(title::from_html(raw)).filter(|t| !t.is_empty())
}

fn with_query(base: &str, pairs: &[(&str, &str)]) -> String {
    Url::parse_with_params(base, pairs).map_or_else(|_| base.to_string(), String::from)
}

fn with_path(base: &str, doi: &str) -> String {
    let mut url = Url::parse(base).expect("固定の URL");
    let path = format!("{}{}", url.path(), doi.replace('%', "%25"));
    url.set_path(&path);
    url.into()
}

fn json(page: &Page) -> Value {
    serde_json::from_str(&page.body).unwrap_or(Value::Null)
}

fn array(value: &Value) -> &[Value] {
    value.as_array().map_or(&[], Vec::as_slice)
}

/// 副題を付けた形と付けない形の両方を返す。Crossref は配列、CSL は文字列で持つ。
fn crossref_titles(work: &Value) -> Vec<String> {
    let first = |v: &Value| v[0].as_str().or(v.as_str()).map(title::from_html);
    let Some(title) = first(&work["title"]).filter(|t| !t.is_empty()) else {
        return Vec::new();
    };
    let full = first(&work["subtitle"]).map(|sub| format!("{title}: {sub}"));
    std::iter::once(title).chain(full).collect()
}

fn crossref_candidates(page: &Page) -> Vec<Candidate> {
    let mut candidates = Vec::new();
    for work in array(&json(page)["message"]["items"]) {
        let Some(doi) = work["DOI"].as_str() else {
            continue;
        };
        let authors: Vec<String> = array(&work["author"])
            .iter()
            .filter_map(|a| {
                let family = a["family"].as_str().or(a["name"].as_str())?;
                Some(format!("{} {family}", a["given"].as_str().unwrap_or("")))
            })
            .collect();
        for title in crossref_titles(work) {
            candidates.push(Candidate {
                title,
                authors: authors.clone(),
                year: work["issued"]["date-parts"][0][0].as_i64(),
                url: format!("https://doi.org/{doi}"),
            });
        }
    }
    candidates
}

fn arxiv_candidates(page: &Page) -> Vec<Candidate> {
    let text = |re: &Regex, entry: &str| re.captures(entry).map(|c| title::from_html(&c[1]));
    ATOM_ENTRY
        .captures_iter(&page.body)
        .filter_map(|c| {
            let entry = &c[1];
            Some(Candidate {
                title: text(&ATOM_TITLE, entry)?,
                authors: ATOM_NAME
                    .captures_iter(entry)
                    .map(|c| title::from_html(&c[1]))
                    .collect(),
                year: ATOM_YEAR.captures(entry).and_then(|c| c[1].parse().ok()),
                url: text(&ATOM_ID, entry)?.replacen("http://", "https://", 1),
            })
        })
        .collect()
}

fn openreview_candidates(page: &Page) -> Vec<Candidate> {
    array(&json(page)["notes"])
        .iter()
        .filter(|note| note["id"] == note["forum"])
        .filter_map(|note| {
            let content = &note["content"];
            Some(Candidate {
                title: title::from_html(content["title"]["value"].as_str()?),
                authors: array(&content["authors"]["value"])
                    .iter()
                    .filter_map(|a| a.as_str().or(a["fullname"].as_str()).map(Into::into))
                    .collect(),
                year: None,
                url: format!("https://openreview.net/forum?id={}", note["id"].as_str()?),
            })
        })
        .collect()
}

fn scholar_candidates(page: &Page) -> Vec<Candidate> {
    array(&json(page)["data"])
        .iter()
        .filter_map(|paper| {
            let ids = &paper["externalIds"];
            let url = if let Some(id) = ids["ArXiv"].as_str() {
                format!("https://arxiv.org/abs/{id}")
            } else if let Some(doi) = ids["DOI"].as_str() {
                format!("https://doi.org/{doi}")
            } else {
                paper["url"].as_str()?.to_string()
            };
            Some(Candidate {
                title: title::from_html(paper["title"].as_str()?),
                authors: array(&paper["authors"])
                    .iter()
                    .filter_map(|a| a["name"].as_str().map(Into::into))
                    .collect(),
                year: paper["year"].as_i64(),
                url,
            })
        })
        .collect()
}

#[cfg(test)]
#[path = "check_tests.rs"]
mod tests;
