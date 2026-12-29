//! 通信、再試行、キャッシュ。

use regex::Regex;
use reqwest::blocking::{Client, Response};
use reqwest::dns::{Addrs, Name, Resolve, Resolving};
use reqwest::header::{ACCEPT, CONTENT_TYPE, RETRY_AFTER};
use reqwest::{redirect, Url};
use serde::{Deserialize, Serialize};
use std::collections::hash_map::DefaultHasher;
use std::collections::HashMap;
use std::hash::{Hash, Hasher};
use std::io::{Read, Write};
use std::net::{IpAddr, ToSocketAddrs};
use std::path::PathBuf;
use std::process::{Command, Stdio};
use std::sync::{Arc, LazyLock, Mutex};
use std::time::{Duration, Instant, SystemTime, UNIX_EPOCH};

const TIMEOUT: Duration = Duration::from_secs(20);
const MAX_BODY: u64 = 20 * 1024 * 1024;
const MAX_WAIT: Duration = Duration::from_secs(10);
const DAY: u64 = 24 * 60 * 60;

static TITLE_TAGS: LazyLock<Regex> = LazyLock::new(|| {
    Regex::new(r#"(?is)<meta\b[^>]*\bcitation_title\b[^>]*>|<title\b[^>]*>.*?</title>"#).unwrap()
});
static CHARSET: LazyLock<Regex> =
    LazyLock::new(|| Regex::new(r#"(?i)charset\s*=\s*["']?([\w-]+)"#).unwrap());

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
pub enum Kind {
    Html,
    Pdf,
    Data,
}

/// HTML はタイトルのタグだけ、PDF は 1 ページ目の文字だけを `body` に持つ。
#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct Page {
    pub status: u16,
    pub url: String,
    pub kind: Kind,
    pub body: String,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub enum Failure {
    /// 通信しない設定で、取得済みの結果もない。
    Offline,
    /// 今回は確認できなかった理由。
    Unavailable(String),
}

pub trait Http: Sync {
    /// 200 番台、404、410 を `Ok` で返し、それ以外は `Failure` とする。
    fn get(&self, url: &str, accept: Option<&str>) -> Result<Page, Failure>;

    /// 検索結果を採用したとき、その応答を長く残す。
    fn keep(&self, _url: &str, _accept: Option<&str>) {}
}

#[derive(Serialize, Deserialize)]
struct Cached {
    url: String,
    accept: Option<String>,
    saved: u64,
    days: u64,
    result: Result<Page, Failure>,
}

pub struct Web {
    client: Client,
    cache: PathBuf,
    offline: bool,
    refresh: bool,
    hosts: Mutex<HashMap<String, Arc<Mutex<Option<Instant>>>>>,
}

impl Web {
    pub fn new(cache: PathBuf, offline: bool, refresh: bool) -> Result<Self, String> {
        let mut builder = Client::builder()
            .user_agent(concat!("bibcheck/", env!("CARGO_PKG_VERSION")))
            .timeout(TIMEOUT)
            .redirect(redirect::Policy::custom(|attempt| {
                if attempt.previous().len() > 10 {
                    attempt.error("転送が多すぎます")
                } else if allowed(attempt.url()) {
                    attempt.follow()
                } else {
                    attempt.error("許可していない転送先です")
                }
            }));
        // proxy を使う環境では、名前解決と接続先の制限は proxy が担う。
        if !behind_proxy() {
            builder = builder.dns_resolver(Arc::new(PublicOnly));
        }
        Ok(Web {
            client: builder.build().map_err(|e| e.to_string())?,
            cache,
            offline,
            refresh,
            hosts: Mutex::default(),
        })
    }

    fn path(&self, url: &str, accept: Option<&str>) -> PathBuf {
        let mut hasher = DefaultHasher::new();
        (url, accept).hash(&mut hasher);
        self.cache.join(format!("{:016x}.json", hasher.finish()))
    }

    fn load(&self, url: &str, accept: Option<&str>) -> Option<Cached> {
        let bytes = std::fs::read(self.path(url, accept)).ok()?;
        let cached: Cached = serde_json::from_slice(&bytes).ok()?;
        (cached.url == url && cached.accept.as_deref() == accept).then_some(cached)
    }

    /// キャッシュは補助なので、書けなくても判定は続ける。
    fn save(&self, cached: &Cached) {
        let _ = (|| -> std::io::Result<()> {
            std::fs::create_dir_all(&self.cache)?;
            let mut file = tempfile::NamedTempFile::new_in(&self.cache)?;
            file.write_all(&serde_json::to_vec(cached)?)?;
            file.persist(self.path(&cached.url, cached.accept.as_deref()))?;
            Ok(())
        })();
    }

    fn fetch(&self, url: &str, accept: Option<&str>) -> Result<Page, Failure> {
        let unavailable = |m: String| Failure::Unavailable(m);
        let parsed = Url::parse(url).map_err(|_| unavailable("URL の形式が不正".into()))?;
        if !allowed(&parsed) {
            return Err(unavailable("許可していない接続先".into()));
        }
        let host = parsed.host_str().unwrap_or_default().to_string();
        let slot = self
            .hosts
            .lock()
            .unwrap()
            .entry(host.clone())
            .or_default()
            .clone();
        let mut last = slot.lock().unwrap();
        // Semantic Scholar は認証なしの利用枠を共有していて、429 を返しやすい。
        let (interval, retries) = match host.as_str() {
            "arxiv.org" | "export.arxiv.org" => (3, 2),
            "api.semanticscholar.org" => (3, 4),
            _ => (1, 2),
        };
        let interval = Duration::from_secs(interval);

        let mut attempt = 0;
        loop {
            if let Some(previous) = *last {
                std::thread::sleep(interval.saturating_sub(previous.elapsed()));
            }
            let mut request = self.client.get(parsed.clone());
            if let Some(accept) = accept {
                request = request.header(ACCEPT, accept);
            }
            let result = request.send();
            *last = Some(Instant::now());
            let (reason, wait) = match result {
                Ok(response) => {
                    let status = response.status().as_u16();
                    match status {
                        200..=299 | 404 | 410 => return read(response).map_err(unavailable),
                        429 | 500..=599 => (format!("HTTP {status}"), retry_after(&response)),
                        _ => return Err(unavailable(format!("HTTP {status}"))),
                    }
                }
                Err(e) if e.is_timeout() => ("時間切れ".to_string(), None),
                Err(e) if e.is_redirect() => return Err(unavailable("転送の失敗".into())),
                Err(_) => ("接続エラー".to_string(), None),
            };
            let wait = wait.unwrap_or(Duration::from_secs(2 << attempt).min(MAX_WAIT));
            if attempt == retries || wait > MAX_WAIT {
                return Err(unavailable(reason));
            }
            std::thread::sleep(wait);
            attempt += 1;
        }
    }
}

impl Http for Web {
    fn get(&self, url: &str, accept: Option<&str>) -> Result<Page, Failure> {
        let cached = self.load(url, accept);
        if self.offline {
            return cached.map_or(Err(Failure::Offline), |c| c.result);
        }
        if let Some(c) = cached.filter(|_| !self.refresh) {
            if c.result.is_ok() && now().saturating_sub(c.saved) < c.days * DAY {
                return c.result;
            }
        }
        let result = self.fetch(url, accept);
        let days = match &result {
            Ok(page) if page.status < 300 && page.kind != Kind::Data => 30,
            Ok(_) => 1,
            // 失敗は `--offline` の表示にだけ使い、次の通信では取り直す。
            Err(_) => 0,
        };
        self.save(&Cached {
            url: url.into(),
            accept: accept.map(Into::into),
            saved: now(),
            days,
            result: result.clone(),
        });
        result
    }

    fn keep(&self, url: &str, accept: Option<&str>) {
        if let Some(mut cached) = self.load(url, accept).filter(|c| c.days == 1) {
            cached.days = 30;
            self.save(&cached);
        }
    }
}

fn now() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map_or(0, |d| d.as_secs())
}

fn retry_after(response: &Response) -> Option<Duration> {
    let value = response.headers().get(RETRY_AFTER)?.to_str().ok()?;
    value.trim().parse().ok().map(Duration::from_secs)
}

fn read(response: Response) -> Result<Page, String> {
    let status = response.status().as_u16();
    let url = response.url().to_string();
    let mime = response
        .headers()
        .get(CONTENT_TYPE)
        .and_then(|v| v.to_str().ok())
        .unwrap_or_default()
        .to_ascii_lowercase();
    let mut bytes = Vec::new();
    response
        .take(MAX_BODY + 1)
        .read_to_end(&mut bytes)
        .map_err(|_| "本文の読み取りに失敗".to_string())?;
    if bytes.len() as u64 > MAX_BODY {
        return Err("本文が大きすぎます".into());
    }
    let (kind, body) = if bytes.starts_with(b"%PDF") {
        (Kind::Pdf, pdf_text(&bytes)?)
    } else if mime.contains("html") {
        let html = decode(&bytes, &mime);
        let tags: Vec<&str> = TITLE_TAGS.find_iter(&html).map(|m| m.as_str()).collect();
        (Kind::Html, tags.join("\n"))
    } else {
        (Kind::Data, decode(&bytes, &mime))
    };
    Ok(Page {
        status,
        url,
        kind,
        body,
    })
}

fn decode(bytes: &[u8], mime: &str) -> String {
    let head = String::from_utf8_lossy(&bytes[..bytes.len().min(2048)]);
    let label = CHARSET.captures(mime).or_else(|| CHARSET.captures(&head));
    let encoding = label
        .and_then(|c| encoding_rs::Encoding::for_label(c[1].as_bytes()))
        .unwrap_or(encoding_rs::UTF_8);
    encoding.decode(bytes).0.into_owned()
}

fn pdf_text(bytes: &[u8]) -> Result<String, String> {
    let failed = |_| "PDF の読み取りに失敗".to_string();
    let mut file = tempfile::NamedTempFile::new().map_err(failed)?;
    file.write_all(bytes).map_err(failed)?;
    let output = Command::new("pdftotext")
        .args(["-l", "1", "-enc", "UTF-8"])
        .arg(file.path())
        .arg("-")
        .stderr(Stdio::null())
        .output()
        .map_err(|_| "pdftotext を実行できません".to_string())?;
    if output.status.success() {
        Ok(String::from_utf8_lossy(&output.stdout).into_owned())
    } else {
        Err("PDF の読み取りに失敗".into())
    }
}

fn behind_proxy() -> bool {
    [
        "HTTPS_PROXY",
        "https_proxy",
        "ALL_PROXY",
        "all_proxy",
        "HTTP_PROXY",
        "http_proxy",
    ]
    .iter()
    .any(|name| std::env::var_os(name).is_some_and(|v| !v.is_empty()))
}

/// `http(s)` で、IP アドレスの直書きなら公開アドレスであること。
fn allowed(url: &Url) -> bool {
    if !matches!(url.scheme(), "http" | "https") {
        return false;
    }
    let Some(host) = url.host_str() else {
        return false;
    };
    match host.trim_matches(['[', ']']).parse::<IpAddr>() {
        Ok(ip) => public(ip),
        Err(_) => host != "localhost" && !host.ends_with(".localhost"),
    }
}

fn public(ip: IpAddr) -> bool {
    match ip {
        IpAddr::V4(v4) => {
            let [a, b, ..] = v4.octets();
            !(v4.is_private()
                || v4.is_loopback()
                || v4.is_link_local()
                || v4.is_multicast()
                || v4.is_broadcast()
                || a == 0
                || (a == 100 && (64..128).contains(&b)))
        }
        IpAddr::V6(v6) => match v6.to_ipv4_mapped() {
            Some(v4) => public(IpAddr::V4(v4)),
            None => {
                let first = v6.segments()[0];
                !(v6.is_loopback()
                    || v6.is_unspecified()
                    || v6.is_multicast()
                    || first & 0xfe00 == 0xfc00
                    || first & 0xffc0 == 0xfe80)
            }
        },
    }
}

/// 公開アドレスだけを返す名前解決。
struct PublicOnly;

impl Resolve for PublicOnly {
    fn resolve(&self, name: Name) -> Resolving {
        Box::pin(async move {
            let addrs: Vec<_> = (name.as_str(), 0)
                .to_socket_addrs()?
                .filter(|a| public(a.ip()))
                .collect();
            if addrs.is_empty() {
                return Err("公開アドレスがありません".into());
            }
            Ok(Box::new(addrs.into_iter()) as Addrs)
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn cached(days: u64, result: Result<Page, Failure>) -> Cached {
        Cached {
            url: "https://example.com/".into(),
            accept: None,
            saved: now(),
            days,
            result,
        }
    }

    #[test]
    fn rejects_local_destinations() {
        for url in [
            "http://127.0.0.1/",
            "http://localhost:8080/",
            "http://10.0.0.1/",
            "http://169.254.169.254/",
            "http://[::1]/",
            "http://[::ffff:192.168.0.1]/",
            "file:///etc/passwd",
        ] {
            assert!(!allowed(&Url::parse(url).unwrap()), "{url}");
        }
        assert!(allowed(&Url::parse("https://aclanthology.org/").unwrap()));
    }

    #[test]
    fn offline_reads_cache_only() {
        let dir = tempfile::tempdir().unwrap();
        let web = Web::new(dir.path().into(), true, false).unwrap();
        let url = "https://example.com/";
        assert_eq!(web.get(url, None), Err(Failure::Offline));
        let failure = Err(Failure::Unavailable("HTTP 403".into()));
        web.save(&cached(0, failure.clone()));
        assert_eq!(web.get(url, None), failure);
        assert_eq!(
            web.get(url, Some("application/json")),
            Err(Failure::Offline)
        );
    }

    #[test]
    fn online_uses_fresh_cache_without_network() {
        let dir = tempfile::tempdir().unwrap();
        let web = Web::new(dir.path().into(), false, false).unwrap();
        let page = Page {
            status: 200,
            url: "https://example.com/".into(),
            kind: Kind::Data,
            body: "x".into(),
        };
        web.save(&cached(1, Ok(page.clone())));
        web.keep("https://example.com/", None);
        assert_eq!(web.load("https://example.com/", None).unwrap().days, 30);
        assert_eq!(web.get("https://example.com/", None), Ok(page));
    }

    #[test]
    fn decodes_legacy_japanese_pages() {
        let (bytes, _, _) =
            encoding_rs::EUC_JP.encode("<meta charset=\"euc-jp\"><title>言語処理</title>");
        assert!(decode(&bytes, "text/html").contains("言語処理"));
    }
}
