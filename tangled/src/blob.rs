use std::time::Duration;

use base64::Engine as _;
use base64::engine::general_purpose::STANDARD;
use reqwest::header::AUTHORIZATION;
use secrecy::{ExposeSecret as _, SecretString};
use sha2::{Digest as _, Sha256};

use crate::error::{Error, Result};
use crate::protocol::{BlobResponse, SCHEMA_V1};
use crate::refs::{normalize_rel_path, validate_did};
use crate::resolve::{KnotAuthFn, validate_service_url};

const BLOB_TIMEOUT: Duration = Duration::from_secs(20);
pub const GET_BLOB_NSID: &str = "org.tangled.git.getBlob";

/// Fetch a raw file blob directly from an authoritative knot (`org.tangled.git.getBlob`)
/// strictly unauthenticated, with path validation and a hard streaming byte ceiling (`max_bytes`).
pub async fn fetch_blob_bytes(
    http: &reqwest::Client,
    knot_url: &str,
    repo_did: &str,
    commit: &str,
    path: &str,
    max_bytes: usize,
) -> Result<(String, Vec<u8>)> {
    fetch_blob_bytes_with_auth(http, knot_url, repo_did, commit, path, max_bytes, None).await
}

/// Like [`fetch_blob_bytes`], always attempting an unauthenticated GET first and
/// retrying with a knot-scoped `org.tangled.git.getBlob` service-auth JWT ONLY if
/// the knot rejects anonymous access (401/403/404 on a private repo).
pub async fn fetch_blob_bytes_with_auth(
    http: &reqwest::Client,
    knot_url: &str,
    repo_did: &str,
    commit: &str,
    path: &str,
    max_bytes: usize,
    knot_auth: Option<KnotAuthFn<'_>>,
) -> Result<(String, Vec<u8>)> {
    let knot_host = validate_service_url(knot_url)?;
    let repo_did = validate_did(repo_did)?;
    let commit = commit.trim();
    if commit.is_empty() || commit.bytes().any(|b| b <= 0x20 || b == 0x7f) {
        return Err(Error::invalid(format!("invalid commit/ref {commit:?}")));
    }
    let norm_path = normalize_rel_path(path, false)?;

    let mut url = url::Url::parse(&format!(
        "{}/xrpc/org.tangled.git.getBlob",
        knot_url.trim_end_matches('/')
    ))
    .map_err(|e| Error::invalid(format!("invalid knot URL {knot_url:?}: {e}")))?;
    url.query_pairs_mut()
        .append_pair("repo", &repo_did)
        .append_pair("ref", commit)
        .append_pair("path", &norm_path);

    match send_and_stream_blob(http, url.clone(), &repo_did, commit, &norm_path, max_bytes, None).await {
        Ok(bytes) => Ok((norm_path, bytes)),
        Err(first_err @ (Error::Forbidden { .. } | Error::AuthRequired { .. } | Error::NotFound { .. })) => {
            if let Some(auth_fn) = knot_auth
                && let Some(tok) = auth_fn(knot_host, GET_BLOB_NSID).await
            {
                let bytes = send_and_stream_blob(
                    http,
                    url,
                    &repo_did,
                    commit,
                    &norm_path,
                    max_bytes,
                    Some(&tok),
                )
                .await?;
                return Ok((norm_path, bytes));
            }
            Err(first_err)
        }
        Err(err) => Err(err),
    }
}

async fn send_and_stream_blob(
    http: &reqwest::Client,
    url: url::Url,
    repo_did: &str,
    commit: &str,
    norm_path: &str,
    max_bytes: usize,
    bearer: Option<&SecretString>,
) -> Result<Vec<u8>> {
    let mut req = http.get(url).timeout(BLOB_TIMEOUT);
    if let Some(tok) = bearer {
        req = req.header(AUTHORIZATION, format!("Bearer {}", tok.expose_secret()));
    }
    let mut resp = req
        .send()
        .await
        .map_err(|e| Error::transport(format!("getBlob {norm_path}: {e}")))?;

    let status = resp.status();
    if !status.is_success() {
        let body = resp.text().await.unwrap_or_default();
        return Err(match status {
            http::StatusCode::NOT_FOUND => Error::not_found(format!(
                "blob {norm_path:?} not found at {commit} in {repo_did}"
            )),
            http::StatusCode::BAD_REQUEST => {
                if body.contains("NotFound") || body.contains("not found") {
                    Error::not_found(format!(
                        "blob {norm_path:?} not found at {commit} in {repo_did}: {body}"
                    ))
                } else {
                    Error::invalid(format!("getBlob rejected request: {body}"))
                }
            }
            http::StatusCode::UNAUTHORIZED => {
                Error::auth(format!("getBlob unauthorized ({status}): {body}"))
            }
            http::StatusCode::FORBIDDEN => {
                Error::forbidden(format!("getBlob access denied ({status}): {body}"))
            }
            _ => Error::transport(format!("getBlob returned {status}: {body}")),
        });
    }

    if let Some(len) = resp.content_length()
        && len as usize > max_bytes
    {
        return Err(Error::invalid(format!(
            "blob {norm_path:?} size {len} exceeds max_bytes limit {max_bytes}"
        )));
    }

    let mut buf = Vec::new();
    while let Some(chunk) = resp
        .chunk()
        .await
        .map_err(|e| Error::transport(format!("streaming blob {norm_path}: {e}")))?
    {
        if buf.len().saturating_add(chunk.len()) > max_bytes {
            return Err(Error::invalid(format!(
                "blob {norm_path:?} exceeds max_bytes limit {max_bytes}"
            )));
        }
        buf.extend_from_slice(&chunk);
    }

    Ok(buf)
}

pub fn build_blob_response(
    repo_did: String,
    commit: String,
    path: String,
    bytes: &[u8],
) -> BlobResponse {
    let mut hasher = Sha256::new();
    hasher.update(bytes);
    let sha256 = format!("{:x}", hasher.finalize());
    let content = STANDARD.encode(bytes);
    let content_utf8 = std::str::from_utf8(bytes).ok().map(str::to_owned);
    BlobResponse {
        schema: SCHEMA_V1,
        ok: true,
        repo_did,
        commit,
        path,
        size: bytes.len(),
        sha256,
        encoding: "base64",
        content,
        content_utf8,
    }
}
