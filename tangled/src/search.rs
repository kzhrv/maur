use std::collections::BTreeMap;
use std::future::Future;
use std::time::{Duration, Instant};

use futures::future::join_all;
use reqwest::header::{ACCEPT, AUTHORIZATION};
use secrecy::{ExposeSecret as _, SecretString};
use serde::Deserialize;

use crate::error::{Error, Result};
use crate::protocol::{Coverage, SCHEMA_V1, SearchHit, SearchResponse};
use crate::refs::{split_recipe_path, validate_did};

pub const USER_AGENT: &str = concat!("maur-tangled/", env!("CARGO_PKG_VERSION"));

#[derive(Debug, Clone)]
pub struct SearchOpts {
    pub query: String,
    pub repo: Option<String>,
    pub limit: usize,
    pub max_pages: usize,
    pub timeout: Duration,
    pub cursor: Option<String>,
    pub fallback_queries: Vec<String>,
}

#[derive(Debug, Deserialize)]
#[serde(rename_all = "camelCase")]
struct RawSearchReply {
    #[serde(default)]
    results: Vec<RawFileResult>,
    #[serde(default)]
    cursor: Option<String>,
}

#[derive(Debug, Deserialize)]
#[serde(rename_all = "camelCase")]
struct RawFileResult {
    repo: RawRepoViewBasic,
    path: String,
    commit: String,
    #[serde(default)]
    branches: Vec<String>,
}

#[derive(Debug, Deserialize)]
#[serde(rename_all = "camelCase")]
struct RawRepoViewBasic {
    did: String,
    owner: RawOwnerBasic,
    slug: String,
    #[serde(default)]
    description: Option<String>,
    #[serde(default)]
    star_count: Option<u64>,
}

#[derive(Debug, Deserialize)]
#[serde(rename_all = "camelCase")]
struct RawOwnerBasic {
    did: String,
    #[serde(default)]
    handle: Option<String>,
}

pub fn build_http_client() -> Result<reqwest::Client> {
    reqwest::Client::builder()
        .user_agent(USER_AGENT)
        .connect_timeout(Duration::from_secs(5))
        .build()
        .map_err(|e| Error::internal(format!("building HTTP client: {e}")))
}

/// Execute authenticated Bobbin `org.tangled.temp.search.searchCode` using a
/// fixed bearer token (convenience wrapper used in tests).
pub async fn search_with_bearer(
    http: &reqwest::Client,
    appview_url: &str,
    bearer: &SecretString,
    opts: &SearchOpts,
) -> Result<SearchResponse> {
    search_with_token_provider(
        http,
        appview_url,
        || async { Ok(bearer.clone()) },
        opts,
    )
    .await
}

/// Execute authenticated Bobbin `org.tangled.temp.search.searchCode`, minting a
/// fresh single-use service-auth JWT per HTTP request to satisfy Bobbin's
/// `JwtNonce` replay protection across pagination and fallback queries.
pub async fn search_with_token_provider<F, Fut>(
    http: &reqwest::Client,
    appview_url: &str,
    mint_token: F,
    opts: &SearchOpts,
) -> Result<SearchResponse>
where
    F: Fn() -> Fut,
    Fut: Future<Output = Result<SecretString>>,
{
    let query = opts.query.trim();
    if query.is_empty() {
        return Err(Error::invalid("search query must not be empty"));
    }
    if let Some(repo) = &opts.repo {
        validate_did(repo)?;
    }

    let base = appview_url.trim_end_matches('/');
    let endpoint = url::Url::parse(&format!("{base}/xrpc/org.tangled.temp.search.searchCode"))
        .map_err(|e| Error::invalid(format!("invalid appview URL {appview_url:?}: {e}")))?;
    let limit = opts.limit.clamp(1, 100);
    let max_pages = opts.max_pages.max(1);
    let deadline = Instant::now() + opts.timeout.max(Duration::from_secs(1));

    match run_single_query(
        http,
        &endpoint,
        &mint_token,
        query,
        opts.repo.as_deref(),
        limit,
        max_pages,
        opts.cursor.clone(),
        deadline,
    )
    .await
    {
        Ok(resp) => Ok(resp),
        Err(Error::InvalidInput { .. }) if !opts.fallback_queries.is_empty() => {
            let mut merged: BTreeMap<(String, String, String), SearchHit> = BTreeMap::new();
            let mut total_pages = 0usize;
            let mut worst_coverage = Coverage::Complete;
            let mut last_cursor = None;

            for fb in &opts.fallback_queries {
                let sub = run_single_query(
                    http,
                    &endpoint,
                    &mint_token,
                    fb.trim(),
                    opts.repo.as_deref(),
                    limit,
                    max_pages,
                    None,
                    deadline,
                )
                .await?;
                total_pages += sub.pages_fetched;
                worst_coverage = combine_coverage(worst_coverage, sub.coverage);
                if sub.next_cursor.is_some() {
                    last_cursor = sub.next_cursor;
                }
                for hit in sub.hits {
                    merge_hit(&mut merged, hit);
                }
            }

            Ok(SearchResponse {
                schema: SCHEMA_V1,
                ok: true,
                coverage: worst_coverage,
                next_cursor: last_cursor,
                pages_fetched: total_pages,
                hits: merged.into_values().collect(),
            })
        }
        Err(err) => Err(err),
    }
}

/// Execute one or more Zoekt queries concurrently, minting a fresh single-use
/// service-auth JWT for each HTTP request and merging/deduplicating hits by
/// `(repo_did, pkg_dir, commit)`.
pub async fn search_many_with_token_provider<F, Fut>(
    http: &reqwest::Client,
    appview_url: &str,
    mint_token: F,
    queries: &[String],
    base_opts: &SearchOpts,
) -> Result<SearchResponse>
where
    F: Fn() -> Fut,
    Fut: Future<Output = Result<SecretString>>,
{
    let cleaned: Vec<&str> = queries
        .iter()
        .map(|s| s.trim())
        .filter(|s| !s.is_empty())
        .collect();
    if cleaned.is_empty() {
        return Err(Error::invalid("search query must not be empty"));
    }
    if cleaned.len() == 1 {
        let mut opts = base_opts.clone();
        opts.query = cleaned[0].to_owned();
        return search_with_token_provider(http, appview_url, mint_token, &opts).await;
    }

    let mint_ref = &mint_token;
    let futs = cleaned.into_iter().map(|q| {
        let mut opts = base_opts.clone();
        opts.query = q.to_owned();
        async move {
            search_with_token_provider(http, appview_url, || mint_ref(), &opts).await
        }
    });
    let results = join_all(futs).await;

    let mut merged: BTreeMap<(String, String, String), SearchHit> = BTreeMap::new();
    let mut total_pages = 0usize;
    let mut worst_coverage = Coverage::Complete;
    let mut last_cursor = None;
    let mut ok_count = 0usize;
    let mut first_err: Option<Error> = None;

    for res in results {
        match res {
            Ok(sub) => {
                ok_count += 1;
                total_pages += sub.pages_fetched;
                worst_coverage = combine_coverage(worst_coverage, sub.coverage);
                if sub.next_cursor.is_some() {
                    last_cursor = sub.next_cursor;
                }
                for hit in sub.hits {
                    merge_hit(&mut merged, hit);
                }
            }
            Err(err) => {
                tracing::warn!(error = %err, "one concurrent search query failed");
                if first_err.is_none() {
                    first_err = Some(err);
                }
                worst_coverage = Coverage::ErrorPartial;
            }
        }
    }

    if ok_count == 0 {
        return Err(first_err.unwrap_or_else(|| Error::transport("all search queries failed")));
    }

    Ok(SearchResponse {
        schema: SCHEMA_V1,
        ok: true,
        coverage: worst_coverage,
        next_cursor: last_cursor,
        pages_fetched: total_pages,
        hits: merged.into_values().collect(),
    })
}

fn combine_coverage(a: Coverage, b: Coverage) -> Coverage {
    match (a, b) {
        (Coverage::ErrorPartial, _) | (_, Coverage::ErrorPartial) => Coverage::ErrorPartial,
        (Coverage::Capped, _) | (_, Coverage::Capped) => Coverage::Capped,
        (Coverage::Complete, Coverage::Complete) => Coverage::Complete,
    }
}

#[allow(clippy::too_many_arguments)]
async fn run_single_query<F, Fut>(
    http: &reqwest::Client,
    endpoint: &url::Url,
    mint_token: &F,
    query: &str,
    repo: Option<&str>,
    limit: usize,
    max_pages: usize,
    initial_cursor: Option<String>,
    deadline: Instant,
) -> Result<SearchResponse>
where
    F: Fn() -> Fut,
    Fut: Future<Output = Result<SecretString>>,
{
    let mut merged: BTreeMap<(String, String, String), SearchHit> = BTreeMap::new();
    let mut cursor = initial_cursor;
    let mut pages_fetched = 0usize;

    loop {
        if pages_fetched >= max_pages {
            return Ok(SearchResponse {
                schema: SCHEMA_V1,
                ok: true,
                coverage: Coverage::Capped,
                next_cursor: cursor,
                pages_fetched,
                hits: merged.into_values().collect(),
            });
        }

        let Some(remaining) = deadline.checked_duration_since(Instant::now()) else {
            if pages_fetched == 0 {
                return Err(Error::transport("code search timed out before first page"));
            }
            return Ok(SearchResponse {
                schema: SCHEMA_V1,
                ok: true,
                coverage: Coverage::Capped,
                next_cursor: cursor,
                pages_fetched,
                hits: merged.into_values().collect(),
            });
        };

        let mut url = endpoint.clone();
        {
            let mut pairs = url.query_pairs_mut();
            pairs.append_pair("q", query);
            pairs.append_pair("limit", &limit.to_string());
            if let Some(r) = repo {
                pairs.append_pair("repo", r);
            }
            if let Some(c) = &cursor {
                pairs.append_pair("cursor", c);
            }
        }

        let page_result = match mint_token().await {
            Ok(bearer) => fetch_page(http, url, &bearer, remaining).await,
            Err(err) => Err(err),
        };
        match page_result {
            Ok(raw) => {
                pages_fetched += 1;
                for item in raw.results {
                    let Ok((pkg_dir, recipe_file)) = split_recipe_path(&item.path) else {
                        continue;
                    };
                    let hit = SearchHit {
                        repo_did: item.repo.did,
                        owner_did: item.repo.owner.did,
                        owner_handle: item
                            .repo
                            .owner
                            .handle
                            .unwrap_or_else(|| "handle.invalid".to_owned()),
                        slug: item.repo.slug,
                        pkg_dir,
                        recipe_files: vec![recipe_file],
                        commit: item.commit,
                        branches: item.branches,
                        stars: item.repo.star_count.unwrap_or(0),
                        description: item.repo.description,
                    };
                    merge_hit(&mut merged, hit);
                }

                // Follow cursor presence strictly — even if this page had 0 results
                // after Bobbin's visibility/hydration filtering!
                match raw.cursor.filter(|c| !c.is_empty()) {
                    Some(next) => cursor = Some(next),
                    None => {
                        return Ok(SearchResponse {
                            schema: SCHEMA_V1,
                            ok: true,
                            coverage: Coverage::Complete,
                            next_cursor: None,
                            pages_fetched,
                            hits: merged.into_values().collect(),
                        });
                    }
                }
            }
            Err(err) => {
                if pages_fetched == 0 {
                    return Err(err);
                }
                tracing::warn!(error = %err, pages_fetched, "search stopped with partial coverage");
                return Ok(SearchResponse {
                    schema: SCHEMA_V1,
                    ok: true,
                    coverage: Coverage::ErrorPartial,
                    next_cursor: cursor,
                    pages_fetched,
                    hits: merged.into_values().collect(),
                });
            }
        }
    }
}

async fn fetch_page(
    http: &reqwest::Client,
    url: url::Url,
    bearer: &SecretString,
    timeout: Duration,
) -> Result<RawSearchReply> {
    let resp = http
        .get(url)
        .header(ACCEPT, "application/json")
        .header(AUTHORIZATION, format!("Bearer {}", bearer.expose_secret()))
        .timeout(timeout)
        .send()
        .await
        .map_err(|e| Error::transport(format!("code search request failed: {e}")))?;

    let status = resp.status();
    let body = resp
        .text()
        .await
        .map_err(|e| Error::transport(format!("reading code search reply: {e}")))?;

    if !status.is_success() {
        return Err(match status {
            http::StatusCode::BAD_REQUEST => Error::invalid(format!("code search rejected query: {body}")),
            http::StatusCode::UNAUTHORIZED => Error::auth_with_hint(
                format!("code search unauthorized: {body}"),
                "Run `maur auth login <handle>` to authenticate.",
            ),
            http::StatusCode::FORBIDDEN => Error::forbidden(format!("code search forbidden: {body}")),
            _ => Error::transport(format!("code search returned {status}: {body}")),
        });
    }

    serde_json::from_str(&body)
        .map_err(|e| Error::transport(format!("decoding code search JSON: {e}")))
}

fn merge_hit(merged: &mut BTreeMap<(String, String, String), SearchHit>, hit: SearchHit) {
    let key = (
        hit.repo_did.clone(),
        hit.pkg_dir.clone(),
        hit.commit.clone(),
    );
    match merged.get_mut(&key) {
        Some(existing) => {
            for f in hit.recipe_files {
                if !existing.recipe_files.contains(&f) {
                    existing.recipe_files.push(f);
                }
            }
            existing.recipe_files.sort();
            for b in hit.branches {
                if !existing.branches.contains(&b) {
                    existing.branches.push(b);
                }
            }
            if existing.stars < hit.stars {
                existing.stars = hit.stars;
            }
            if existing.description.is_none() {
                existing.description = hit.description;
            }
        }
        None => {
            let mut hit = hit;
            hit.recipe_files.sort();
            merged.insert(key, hit);
        }
    }
}
