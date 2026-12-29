use super::*;
use crate::bib;

/// URL の前方一致で、用意した応答を返す。ない URL は 404 とする。
struct Fake(Vec<(&'static str, Result<Page, Failure>)>);

impl Http for Fake {
    fn get(&self, url: &str, _accept: Option<&str>) -> Result<Page, Failure> {
        self.0
            .iter()
            .find(|(prefix, _)| url.starts_with(prefix))
            .map_or_else(|| page(404, Kind::Data, ""), |(_, r)| r.clone())
            .map(|p| Page {
                url: if p.url.is_empty() { url.into() } else { p.url },
                ..p
            })
    }
}

fn page(status: u16, kind: Kind, body: &str) -> Result<Page, Failure> {
    Ok(Page {
        status,
        url: String::new(),
        kind,
        body: body.into(),
    })
}

fn html(body: &str) -> Result<Page, Failure> {
    page(200, Kind::Html, body)
}

fn data(body: &str) -> Result<Page, Failure> {
    page(200, Kind::Data, body)
}

fn down(reason: &str) -> Result<Page, Failure> {
    Err(Failure::Unavailable(reason.into()))
}

fn run(
    src: &str,
    responses: Vec<(&'static str, Result<Page, Failure>)>,
) -> Vec<(&'static str, Severity)> {
    let entries = bib::parse(src, "r.bib");
    let outcome = check(&entries[0], &Fake(responses));
    outcome
        .findings
        .iter()
        .map(|f| (f.rule, f.severity))
        .collect()
}

const CROSSREF: &str = "https://api.crossref.org/works?";
const CROSSREF_DOI: &str = "https://api.crossref.org/works/";
const ARXIV: &str = "https://export.arxiv.org/";
const SCHOLAR: &str = "https://api.semanticscholar.org/";
const WORK: &str = r#"{"message":{"items":[{"title":["Tool Learning for Agents"],"author":[{"given":"Yujia","family":"Qin"}],"issued":{"date-parts":[[2024]]},"DOI":"10.1/x"}]}}"#;
const NO_URL: &str =
    "@article{a, title={Tool Learning for Agents}, author={Qin, Yujia}, year=2024}";

#[test]
fn matching_page_has_no_findings() {
    let src = "@inproceedings{a, title={{Tool Learning for {A}gents}}, url={https://aclanthology.org/x/}}";
    let meta =
        html("<title>x</title><meta content=\"Tool Learning for Agents\" name=citation_title>");
    assert_eq!(run(src, vec![("https://aclanthology.org/x/", meta)]), []);
}

#[test]
fn different_page_is_an_error_but_weak_evidence_is_a_warning() {
    let src = "@article{a, title={Tool Learning for Agents}, url={https://e.org/x}}";
    let meta = html("<meta name='citation_title' content='Tool Use in Robotics'>");
    assert_eq!(
        run(src, vec![("https://e.org/", meta.clone())]),
        [("title-mismatch", Severity::Error)]
    );
    let only_title = html("<title>Tool Use in Robotics | Site</title>");
    assert_eq!(
        run(src, vec![("https://e.org/", only_title)]),
        [("title-mismatch", Severity::Warning)]
    );
    let web = src.replace("@article", "@misc");
    assert_eq!(
        run(&web, vec![("https://e.org/", meta)]),
        [("title-mismatch", Severity::Warning)]
    );
}

#[test]
fn neurips_pdf_is_checked_on_its_abstract_page() {
    let src = "@inproceedings{a, title={Tool Learning for Agents}, url={https://proceedings.iclr.cc/paper_files/paper/2024/file/28e5-Paper-Conference.pdf}}";
    let meta = html("<meta name=\"citation_title\" content=\"Tool Learning for Agents\">");
    let url =
        "https://proceedings.iclr.cc/paper_files/paper/2024/hash/28e5-Abstract-Conference.html";
    assert_eq!(run(src, vec![(url, meta)]), []);
}

#[test]
fn pdf_text_confirms_but_never_contradicts() {
    let src = "@article{a, title={Tool Learning for Agents}, author={Qin, Yujia}, url={https://e.org/x.pdf}}";
    let same = page(200, Kind::Pdf, "Tool Learning\nfor Agents\nYujia Qin");
    assert_eq!(run(src, vec![("https://e.org/", same)]), []);
    let other = page(200, Kind::Pdf, "???");
    assert_eq!(
        run(src, vec![("https://e.org/", other)]),
        [("unverified", Severity::Warning)]
    );
}

#[test]
fn dead_and_blocked_urls_are_distinguished() {
    let src =
        "@article{a, title={Tool Learning for Agents}, author={Qin, Yujia}, url={https://e.org/x}}";
    assert_eq!(run(src, vec![]), [("dead-url", Severity::Error)]);
    assert_eq!(
        run(src, vec![("https://e.org/", down("HTTP 403"))]),
        [("unverified", Severity::Warning)]
    );
    let bot = html("<title>Making sure you&#39;re not a bot!</title>");
    assert_eq!(
        run(src, vec![("https://e.org/", bot), (CROSSREF, data(WORK))]),
        [("unverified", Severity::Info)]
    );
}

#[test]
fn doi_is_checked_independently_of_the_url() {
    let src = "@article{a, title={Tool Learning for Agents}, doi={https://doi.org/10.1/x}, url={https://e.org/x}}";
    let good = html("<meta name=\"citation_title\" content=\"Tool Learning for Agents\">");
    let work = |t: &str| data(&format!(r#"{{"message":{{"title":["{t}"]}}}}"#));
    let with = |doi| {
        run(
            src,
            vec![("https://e.org/", good.clone()), (CROSSREF_DOI, doi)],
        )
    };
    assert_eq!(with(work("Tool Learning for Agents")), []);
    assert_eq!(
        with(work("Something Else Entirely")),
        [("doi-mismatch", Severity::Error)]
    );
    assert_eq!(
        run(src, vec![("https://e.org/", good.clone())]),
        [("doi-mismatch", Severity::Error)]
    );
    let csl = data(r#"{"title":"Tool Learning for Agents"}"#);
    assert_eq!(
        run(
            src,
            vec![("https://e.org/", good.clone()), ("https://doi.org/", csl)]
        ),
        []
    );
    let down_all = vec![
        ("https://e.org/", good.clone()),
        (CROSSREF_DOI, down("HTTP 503")),
        ("https://doi.org/", down("HTTP 503")),
    ];
    assert_eq!(run(src, down_all), [("unverified", Severity::Info)]);
}

#[test]
fn missing_url_is_searched_then_verified() {
    let work = data(r#"{"message":{"title":["Tool Learning for Agents"]}}"#);
    let entries = bib::parse(NO_URL, "r.bib");
    let out = check(
        &entries[0],
        &Fake(vec![(CROSSREF, data(WORK)), (CROSSREF_DOI, work)]),
    );
    assert_eq!(out.findings.len(), 1);
    assert_eq!(out.findings[0].rule, "missing-url");
    assert_eq!(
        out.findings[0].url.as_deref(),
        Some("https://doi.org/10.1/x")
    );
    assert!(!out.findings[0].message.contains("未確認"));
}

#[test]
fn arxiv_and_semantic_scholar_results_are_read() {
    let atom = data("<feed><title>q</title><entry><id>http://arxiv.org/abs/2401.00001v1</id><published>2024-01-01</published><title>Tool Learning\n  for Agents</title><author><name>Yujia Qin</name></author></entry></feed>");
    assert_eq!(
        run(NO_URL, vec![(ARXIV, atom)]),
        [("missing-url", Severity::Info)]
    );
    let scholar = data(
        r#"{"data":[{"title":"Tool Learning for Agents","year":2024,"authors":[{"name":"Yujia Qin"}],"externalIds":{"ArXiv":"2401.00001"},"url":"https://s2/x"}]}"#,
    );
    assert_eq!(
        run(NO_URL, vec![(SCHOLAR, scholar)]),
        [("missing-url", Severity::Info)]
    );
}

#[test]
fn openreview_search_finds_papers_without_a_url() {
    let notes = data(
        r#"{"notes":[{"id":"c1","forum":"AAA","content":{}},{"id":"AAA","forum":"AAA","content":{"title":{"value":"Tool Learning for Agents"},"authors":{"value":["Yujia Qin"]}}}]}"#,
    );
    let entries = bib::parse(NO_URL, "r.bib");
    let out = check(
        &entries[0],
        &Fake(vec![("https://api2.openreview.net/", notes)]),
    );
    assert_eq!(out.findings[0].rule, "missing-url");
    assert_eq!(
        out.findings[0].url.as_deref(),
        Some("https://openreview.net/forum?id=AAA")
    );
}

#[test]
fn not_found_requires_every_service_to_answer() {
    assert_eq!(run(NO_URL, vec![]), [("not-found", Severity::Error)]);
    assert_eq!(
        run(&NO_URL.replace("@article", "@book"), vec![]),
        [("not-found", Severity::Warning)]
    );
    assert_eq!(
        run(NO_URL, vec![(ARXIV, down("HTTP 429"))]),
        [("unverified", Severity::Warning)]
    );
}

#[test]
fn search_requires_a_matching_author() {
    let other = NO_URL.replace("Qin, Yujia", "Smith, John");
    assert_eq!(
        run(&other, vec![(CROSSREF, data(WORK))]),
        [("not-found", Severity::Error)]
    );
    let typo = NO_URL.replace("Agents", "Agent");
    assert_eq!(
        run(&typo, vec![(CROSSREF, data(WORK))]),
        [("title-mismatch", Severity::Warning)]
    );
}

#[test]
fn openreview_compares_only_the_same_id() {
    let src = "@inproceedings{a, title={Tool Learning for Agents}, author={Qin, Yujia}, url={https://openreview.net/forum?id=AAA}}";
    let api2 = "https://api2.openreview.net/notes/search";
    let api1 = "https://api.openreview.net/notes/search";
    let v2 = |id: &str, t: &str| {
        data(&format!(
            r#"{{"notes":[{{"id":"{id}","forum":"{id}","content":{{"title":{{"value":"{t}"}}}}}}]}}"#
        ))
    };
    let v1 = data(
        r#"{"notes":[{"id":"AAA","forum":"AAA","content":{"title":"Tool Learning for Agents"}}]}"#,
    );
    assert_eq!(
        run(src, vec![(api2, v2("AAA", "Tool Learning for Agents"))]),
        []
    );
    assert_eq!(run(src, vec![(api1, v1)]), []);
    assert_eq!(
        run(src, vec![(api2, v2("AAA", "Another Paper"))]),
        [("title-mismatch", Severity::Error)]
    );
    assert_eq!(
        run(src, vec![(api2, v2("BBB", "Tool Learning for Agents"))]),
        [("unverified", Severity::Warning)]
    );
    assert_eq!(
        run(
            src,
            vec![
                (api2, down("HTTP 403")),
                (api1, down("HTTP 403")),
                (CROSSREF, data(WORK))
            ]
        ),
        [("unverified", Severity::Info)]
    );
}

#[test]
fn note_and_eprint_urls_are_used() {
    let meta = html("<title>Requirements for Japanese Text Layout</title>");
    let src = "@misc{J, title={日本語組版の要件（日本語版）}, note=\"\\url{https://www.w3.org/TR/jlreq/}\"}";
    assert_eq!(
        run(src, vec![("https://www.w3.org/TR/jlreq/", meta)]),
        [("title-mismatch", Severity::Warning)]
    );
    let src =
        "@misc{a, title={Tool Learning for Agents}, eprint={2401.00001}, archivePrefix={arXiv}}";
    let abs = html("<meta name=\"citation_title\" content=\"Tool Learning for Agents\"/>");
    assert_eq!(
        run(src, vec![("https://arxiv.org/abs/2401.00001", abs)]),
        []
    );
}

#[test]
fn syntax_and_suppression() {
    assert_eq!(
        run("@article{a, year=2024}", vec![]),
        [("syntax", Severity::Error)]
    );
    assert_eq!(
        run("@article{a, title={Open", vec![]),
        [("syntax", Severity::Error)]
    );
    let src = format!("% bibcheck-disable-next-entry not-found -- 理由\n{NO_URL}");
    assert_eq!(run(&src, vec![]), []);
}

#[test]
fn offline_without_cache_is_unchecked() {
    struct Offline;
    impl Http for Offline {
        fn get(&self, _: &str, _: Option<&str>) -> Result<Page, Failure> {
            Err(Failure::Offline)
        }
    }
    for src in [
        NO_URL,
        "@article{a, title={T for Two}, url={https://e.org/x}, doi={10.1/x}}",
    ] {
        let out = check(&bib::parse(src, "r.bib")[0], &Offline);
        assert!(out.unchecked && out.findings.is_empty());
    }
}
