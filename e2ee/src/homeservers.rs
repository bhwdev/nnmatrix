//! The homeservers the proxy serves, and which one a request is for.
//!
//! One proxy serves every account of the Emacs that runs it, on whatever
//! homeservers they are. A request names its homeserver in a path prefix,
//! `/_nnmatrix/hs/BASE64URL(BASE-URL)/`, which the proxy strips before
//! routing; nnmatrix puts it in front of every URL it makes, media URLs
//! too, so that a URL alone says where it goes. Without the prefix, a
//! request goes to the config's `homeserver`, if any.
//!
//! The proxy only serves homeservers on its list: the config's
//! `homeserver` and `homeservers`, and those added through the admin API
//! (`POST /_nnmatrix/homeservers`), which are kept in homeservers.json in
//! the store directory. A web page can make a browser send requests to
//! the proxy; without the list, it could have the proxy send requests
//! anywhere.

use std::collections::BTreeMap;
use std::path::PathBuf;
use std::sync::RwLock;

use anyhow::Context as _;
use base64::Engine as _;
use reqwest::Url;

use crate::config::{Config, parse_homeserver};
use crate::upstream::Upstream;

/// The prefix of a path that names its homeserver.
pub const PREFIX: &str = "/_nnmatrix/hs/";

/// Name of the file, in the store directory, of homeservers added through
/// the admin API.
const FILE: &str = "homeservers.json";

pub struct Homeservers {
    /// Where homeservers added through the admin API are kept.
    path: PathBuf,
    /// The config's `homeserver`: for requests that name none.
    default: Option<Upstream>,
    /// Every homeserver served, by base URL.
    served: RwLock<BTreeMap<String, Upstream>>,
}

/// What a request's path says about its homeserver.
#[derive(Debug, PartialEq)]
pub enum Named<'a> {
    /// No prefix: the default homeserver, and the path as it is.
    None,
    /// A homeserver base URL, and the rest of the path (from its "/").
    Homeserver(Url, &'a str),
    /// A prefix that does not decode to a homeserver URL.
    Invalid(String),
}

/// Split a request path into the homeserver it names and the rest.
pub fn named(path: &str) -> Named<'_> {
    let Some(rest) = path.strip_prefix(PREFIX) else {
        return Named::None;
    };
    let (segment, rest) = match rest.find('/') {
        Some(i) => (&rest[..i], &rest[i..]),
        None => (rest, "/"),
    };
    let decoded = base64::engine::general_purpose::URL_SAFE_NO_PAD
        .decode(segment.trim_end_matches('='))
        .ok()
        .and_then(|bytes| String::from_utf8(bytes).ok());
    match decoded.map(|url| parse_homeserver(&url)) {
        Some(Ok(url)) => Named::Homeserver(url, rest),
        Some(Err(e)) => Named::Invalid(format!("{e:#}")),
        None => Named::Invalid(format!("{segment:?} is not a base64url-encoded URL")),
    }
}

/// The path prefix that names HOMESERVER (for tests and clients).
#[cfg(test)]
pub fn prefix_for(homeserver: &str) -> String {
    format!(
        "{PREFIX}{}",
        base64::engine::general_purpose::URL_SAFE_NO_PAD.encode(homeserver)
    )
}

impl Homeservers {
    /// The homeservers of CONFIG, and those added earlier.
    pub fn load(config: &Config) -> anyhow::Result<Self> {
        let path = config.store_dir.join(FILE);
        let mut served = BTreeMap::new();
        let mut add = |url: &Url| -> anyhow::Result<Upstream> {
            let upstream = Upstream::new(url.clone())?;
            served.insert(url.to_string(), upstream.clone());
            Ok(upstream)
        };
        let default = config.homeserver.as_ref().map(&mut add).transpose()?;
        for url in &config.homeservers {
            add(url)?;
        }
        if path.exists() {
            let text = std::fs::read_to_string(&path)
                .with_context(|| format!("failed to read {}", path.display()))?;
            let urls: Vec<String> = serde_json::from_str(&text)
                .with_context(|| format!("invalid {}", path.display()))?;
            for url in urls {
                match parse_homeserver(&url) {
                    Ok(url) => {
                        add(&url)?;
                    }
                    Err(e) => tracing::warn!(url, error = %e, "ignoring a homeserver"),
                }
            }
        }
        Ok(Self {
            path,
            default,
            served: RwLock::new(served),
        })
    }

    /// The upstream of the config's `homeserver`, if it names one.
    pub fn default(&self) -> Option<Upstream> {
        self.default.clone()
    }

    /// The upstream of HOMESERVER, if it is served.
    pub fn get(&self, homeserver: &Url) -> Option<Upstream> {
        self.served
            .read()
            .unwrap()
            .get(homeserver.as_str())
            .cloned()
    }

    /// Every homeserver served.
    pub fn list(&self) -> Vec<String> {
        self.served.read().unwrap().keys().cloned().collect()
    }

    /// Serve HOMESERVER, a base URL, from now on (and after restarts).
    pub fn add(&self, homeserver: &str) -> anyhow::Result<Url> {
        let url = parse_homeserver(homeserver)?;
        let mut served = self.served.write().unwrap();
        if served.contains_key(url.as_str()) {
            return Ok(url);
        }
        served.insert(url.to_string(), Upstream::new(url.clone())?);
        let added: Vec<&String> = served
            .keys()
            .filter(|key| {
                self.default
                    .as_ref()
                    .is_none_or(|d| d.base.as_str() != *key)
            })
            .collect();
        std::fs::create_dir_all(self.path.parent().unwrap_or(&self.path))
            .with_context(|| format!("failed to create {}", self.path.display()))?;
        let tmp = self.path.with_extension("json.tmp");
        std::fs::write(&tmp, serde_json::to_vec_pretty(&added)?)
            .with_context(|| format!("failed to write {}", tmp.display()))?;
        std::fs::rename(&tmp, &self.path)
            .with_context(|| format!("failed to write {}", self.path.display()))?;
        tracing::info!(homeserver = %url, "serving a homeserver");
        Ok(url)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn paths_name_their_homeserver() {
        let prefix = prefix_for("https://matrix.example.org");
        let path = format!("{prefix}/_matrix/client/v3/sync");
        assert_eq!(
            named(&path),
            Named::Homeserver(
                "https://matrix.example.org/".parse().unwrap(),
                "/_matrix/client/v3/sync"
            )
        );
        assert_eq!(named("/_matrix/client/v3/sync"), Named::None);
        assert_eq!(named("/_nnmatrix/status"), Named::None);
        assert!(matches!(named("/_nnmatrix/hs/%%%/x"), Named::Invalid(_)));
        // A homeserver must be https (unless local) and have no path.
        let plain = format!("{}/x", prefix_for("http://matrix.example.org"));
        assert!(matches!(named(&plain), Named::Invalid(_)));
        let with_path = format!("{}/x", prefix_for("https://example.org/matrix"));
        assert!(matches!(named(&with_path), Named::Invalid(_)));
        let local = format!("{}/x", prefix_for("http://127.0.0.1:8008"));
        assert!(matches!(named(&local), Named::Homeserver(_, "/x")));
    }
}
