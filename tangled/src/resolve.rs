use std::future::Future;
use std::pin::Pin;
use std::time::Duration;

use base64::Engine as _;
use base64::engine::general_purpose::STANDARD_NO_PAD;
use reqwest::header::{ACCEPT, AUTHORIZATION};
use secrecy::{ExposeSecret as _, SecretString};
use serde::Deserialize;

use crate::error::{Error, Result};
use crate::protocol::{ProvenanceClaim, ResolveResponse, SCHEMA_V1, StarCounts};
use crate::refs::{RepoRef, normalize_rel_path, parse_repo_ref};

const RESOLVE_TIMEOUT: Duration = Duration::from_secs(15);
pub const GET_RECORD_NSID: &str = "com.atproto.repo.getRecord";
pub const GET_BRANCH_NSID: &str = "org.tangled.git.getBranch";

/// Lazy knot-scoped bearer minter `(knot_host, lxm) -> Option<SecretString>`.
/// Only invoked if a knot refuses anonymous access on a private repo (401/403/404).
pub type KnotAuthFn<'a> =
    &'a (dyn Fn(String, &'static str) -> Pin<Box<dyn Future<Output = Option<SecretString>> + Send>>
             + Send
             + Sync);

#[derive(Debug, Clone)]
pub struct ResolveConfig {
    pub appview_url: String,
    pub plc_url: String,
    pub include_stars: bool,
}

#[derive(Debug, Deserialize)]
struct DidDoc {
    #[serde(default, rename = "alsoKnownAs")]
    also_known_as: Vec<String>,
    #[serde(default)]
    service: Vec<DidService>,
}

#[derive(Debug, Deserialize)]
struct DidService {
    id: String,
    #[serde(rename = "type")]
    service_type: String,
    #[serde(rename = "serviceEndpoint")]
    service_endpoint: String,
}

#[derive(Debug, Deserialize)]
struct ResolveHandleReply {
    did: String,
}

#[derive(Debug, Deserialize)]
struct GetRecordReply<T> {
    value: T,
}

#[derive(Debug, Deserialize)]
struct DeclarationRecord {
    repo: String,
}

#[derive(Debug, Deserialize)]
#[serde(rename_all = "camelCase")]
struct ManifestRecord {
    declaration: ManifestDeclaration,
    #[serde(default)]
    description: Option<String>,
    #[serde(default)]
    website: Option<String>,
    #[serde(default)]
    visibility: Option<String>,
    #[serde(default)]
    contribution_policy: Option<String>,
}

#[derive(Debug, Deserialize)]
struct ManifestDeclaration {
    owner: String,
    name: String,
}

#[derive(Debug, Deserialize)]
#[serde(rename_all = "camelCase")]
struct GitRefsRecord {
    #[serde(default)]
    default_branch: Option<String>,
    #[serde(default)]
    refs: Option<BytesField>,
}

#[derive(Debug, Deserialize)]
struct BytesField {
    #[serde(rename = "$bytes")]
    bytes: String,
}

#[derive(Debug, Deserialize)]
struct GetBranchReply {
    hash: String,
}

#[derive(Debug, Deserialize)]
#[serde(rename_all = "camelCase")]
struct CountStarsReply {
    count: u64,
    distinct_authors: u64,
}

/// Authoritatively resolve a Tangled repository reference via DID documents,
/// origin knot manifest/refs, and two-sided PDS declaration verification.
/// All requests are strictly unauthenticated public HTTP GETs.
pub async fn resolve_repo(
    http: &reqwest::Client,
    cfg: &ResolveConfig,
    target: &str,
    explicit_dir: Option<&str>,
    explicit_ref: Option<&str>,
) -> Result<ResolveResponse> {
    resolve_repo_with_auth(http, cfg, target, explicit_dir, explicit_ref, None).await
}

/// Like [`resolve_repo`], always trying unauthenticated HTTP GETs first and
/// falling back to a knot-scoped service-auth JWT ONLY if the origin knot
/// denies anonymous access (401/403/404 on a private repo).
/// PLC, Bobbin, and owner PDS lookups remain strictly unauthenticated.
pub async fn resolve_repo_with_auth(
    http: &reqwest::Client,
    cfg: &ResolveConfig,
    target: &str,
    explicit_dir: Option<&str>,
    explicit_ref: Option<&str>,
    knot_auth: Option<KnotAuthFn<'_>>,
) -> Result<ResolveResponse> {
    let parsed = parse_repo_ref(target)?;

    let pkg_dir = merge_override(
        parsed.pkg_dir(),
        explicit_dir,
        |d| normalize_rel_path(d, true),
        "--dir",
    )?;
    let requested_ref = merge_opt_override(parsed.git_ref(), explicit_ref, "--ref")?;

    // Step 1: obtain repo_did (for owner/slug, resolve owner -> owner PDS -> declaration record).
    let (repo_did, preloaded_owner) = match &parsed {
        RepoRef::Did { repo_did, .. } => (repo_did.clone(), None),
        RepoRef::Named { owner, slug, .. } => {
            let owner_did = if owner.starts_with("did:") {
                owner.clone()
            } else {
                resolve_handle_to_did(http, &cfg.appview_url, owner).await?
            };
            let owner_doc = fetch_did_doc(http, &cfg.plc_url, &owner_did).await?;
            let owner_handle = extract_handle(&owner_doc);
            if !owner.starts_with("did:") {
                let claimed = owner_doc.also_known_as.iter().any(|aka| {
                    aka.strip_prefix("at://")
                        .is_some_and(|h| h.eq_ignore_ascii_case(owner))
                });
                if !claimed {
                    return Err(Error::provenance(format!(
                        "DID document for {owner_did} does not claim handle {owner:?} in alsoKnownAs"
                    )));
                }
            }
            let owner_pds = extract_pds_endpoint(&owner_doc, &owner_did)?;
            let decl = fetch_declaration(http, &owner_pds, &owner_did, slug).await?;
            let Some(decl) = decl else {
                return Err(Error::not_found(format!(
                    "repository declaration {owner}/{slug} not found on PDS {owner_pds}"
                )));
            };
            (decl.repo, Some((owner_did, owner_pds, owner_handle)))
        }
    };

    // Step 2: resolve repo_did DID doc -> authoritative knot URL.
    let repo_doc = fetch_did_doc(http, &cfg.plc_url, &repo_did).await?;
    let knot_url = extract_pds_endpoint(&repo_doc, &repo_did)?;
    let knot_host = validate_service_url(&knot_url)?;

    // Step 3: fetch authoritative manifest directly from the knot (public first,
    // knot-scoped service-auth retry only on 401/403/404 for private repos).
    let (manifest, used_knot_auth): (ManifestRecord, bool) =
        match fetch_record_with_bearer(
            http,
            &knot_url,
            &repo_did,
            "org.tangled.repo.manifest",
            "self",
            None,
        )
        .await
        {
            Ok(Some(m)) => (m, false),
            Ok(None) | Err(Error::AuthRequired { .. }) | Err(Error::Forbidden { .. }) => {
                if let Some(auth_fn) = knot_auth
                    && let Some(tok) = auth_fn(knot_host.clone(), GET_RECORD_NSID).await
                {
                    match fetch_record_with_bearer(
                        http,
                        &knot_url,
                        &repo_did,
                        "org.tangled.repo.manifest",
                        "self",
                        Some(&tok),
                    )
                    .await?
                    {
                        Some(m) => (m, true),
                        None => {
                            return Err(Error::not_found(format!(
                                "record at://{repo_did}/org.tangled.repo.manifest/self not found on {knot_url}"
                            )));
                        }
                    }
                } else {
                    return Err(Error::not_found(format!(
                        "record at://{repo_did}/org.tangled.repo.manifest/self not found on {knot_url}"
                    )));
                }
            }
            Err(e) => return Err(e),
        };

    let owner_did = manifest.declaration.owner;
    let slug = manifest.declaration.name;
    let visibility = manifest
        .visibility
        .filter(|v| !v.is_empty())
        .unwrap_or_else(|| "public".to_owned());
    let needs_knot_auth = used_knot_auth || visibility != "public";

    // Step 4: verify two-sided ownership claim on owner_did's PDS (always unauthenticated).
    let (provenance_claim, owner_handle) = verify_two_sided_claim(
        http,
        &cfg.plc_url,
        &owner_did,
        &slug,
        &repo_did,
        preloaded_owner.as_ref(),
    )
    .await;

    // Step 5: fetch authoritative refs/self and resolve target commit from knot.
    let refs_bearer = if needs_knot_auth {
        match knot_auth {
            Some(f) => f(knot_host.clone(), GET_RECORD_NSID).await,
            None => None,
        }
    } else {
        None
    };
    let refs_rec: Option<GitRefsRecord> = fetch_record_with_bearer(
        http,
        &knot_url,
        &repo_did,
        "org.tangled.git.refs",
        "self",
        refs_bearer.as_ref(),
    )
    .await?;

    let default_branch = refs_rec
        .as_ref()
        .and_then(|r| r.default_branch.clone())
        .filter(|b| !b.is_empty());
    let target_ref = requested_ref.or_else(|| default_branch.clone());

    let commit_oid = match &target_ref {
        Some(r) if is_hex_oid(r) => Some(r.to_ascii_lowercase()),
        Some(branch_or_tag) => {
            let branch_bearer = if needs_knot_auth {
                match knot_auth {
                    Some(f) => f(knot_host.clone(), GET_BRANCH_NSID).await,
                    None => None,
                }
            } else {
                None
            };
            match fetch_branch_hash(
                http,
                &knot_url,
                &repo_did,
                branch_or_tag,
                branch_bearer.as_ref(),
            )
            .await?
            {
                Some(h) => Some(h),
                None => refs_rec
                    .as_ref()
                    .and_then(|r| r.refs.as_ref())
                    .and_then(|b| find_ref_oid_in_show_ref(&b.bytes, branch_or_tag)),
            }
        }
        None => None,
    };

    // Step 6: best-effort Bobbin star counts (distinctAuthors + raw count).
    let stars = if cfg.include_stars {
        fetch_star_counts(http, &cfg.appview_url, &repo_did).await
    } else {
        None
    };

    let git_url = format!("{}/{}", knot_url.trim_end_matches('/'), repo_did);

    Ok(ResolveResponse {
        schema: SCHEMA_V1,
        ok: true,
        repo_did,
        pkg_dir,
        knot_host,
        knot_url: knot_url.trim_end_matches('/').to_owned(),
        git_url,
        owner_did,
        owner_handle,
        slug,
        description: manifest.description,
        website: manifest.website,
        visibility,
        contribution_policy: manifest.contribution_policy,
        provenance_claim,
        default_branch,
        resolved_ref: target_ref,
        commit_oid,
        stars,
    })
}

fn merge_override(
    inline: &str,
    flag: Option<&str>,
    norm: impl Fn(&str) -> Result<String>,
    flag_name: &str,
) -> Result<String> {
    match (inline.is_empty(), flag) {
        (true, None) => Ok(String::new()),
        (false, None) => Ok(inline.to_owned()),
        (true, Some(f)) => norm(f),
        (false, Some(f)) => {
            let nf = norm(f)?;
            if nf == inline {
                Ok(nf)
            } else {
                Err(Error::invalid(format!(
                    "conflicting inline path {inline:?} and {flag_name} {nf:?}"
                )))
            }
        }
    }
}

fn merge_opt_override(
    inline: Option<&str>,
    flag: Option<&str>,
    flag_name: &str,
) -> Result<Option<String>> {
    match (inline, flag) {
        (None, None) => Ok(None),
        (Some(a), None) => Ok(Some(a.to_owned())),
        (None, Some(b)) => Ok(Some(b.trim().to_owned())),
        (Some(a), Some(b)) => {
            let b = b.trim();
            if a == b {
                Ok(Some(a.to_owned()))
            } else {
                Err(Error::invalid(format!(
                    "conflicting inline @ref {a:?} and {flag_name} {b:?}"
                )))
            }
        }
    }
}

async fn resolve_handle_to_did(
    http: &reqwest::Client,
    appview_url: &str,
    handle: &str,
) -> Result<String> {
    let base = appview_url.trim_end_matches('/');

    // 1. Tangled appview (`api.tangled.org`) uses `blue.microcosm.identity.resolveMiniDoc`.
    let mut mini_url = url::Url::parse(&format!(
        "{base}/xrpc/blue.microcosm.identity.resolveMiniDoc"
    ))
    .map_err(|e| Error::invalid(format!("invalid appview URL: {e}")))?;
    mini_url.query_pairs_mut().append_pair("identifier", handle);

    let mini_resp = http
        .get(mini_url)
        .header(ACCEPT, "application/json")
        .timeout(RESOLVE_TIMEOUT)
        .send()
        .await
        .map_err(|e| Error::transport(format!("resolving handle {handle}: {e}")))?;

    if mini_resp.status().is_success() {
        let body: ResolveHandleReply = mini_resp
            .json()
            .await
            .map_err(|e| Error::transport(format!("decoding resolveMiniDoc reply: {e}")))?;
        return Ok(body.did);
    }

    // 2. Fallback to standard ATProto `com.atproto.identity.resolveHandle` for custom appviews.
    if mini_resp.status() == http::StatusCode::NOT_FOUND {
        let mut url = url::Url::parse(&format!(
            "{base}/xrpc/com.atproto.identity.resolveHandle"
        ))
        .map_err(|e| Error::invalid(format!("invalid appview URL: {e}")))?;
        url.query_pairs_mut().append_pair("handle", handle);

        let resp = http
            .get(url)
            .header(ACCEPT, "application/json")
            .timeout(RESOLVE_TIMEOUT)
            .send()
            .await
            .map_err(|e| Error::transport(format!("resolving handle {handle}: {e}")))?;

        if resp.status() == http::StatusCode::NOT_FOUND
            || resp.status() == http::StatusCode::BAD_REQUEST
        {
            return Err(Error::not_found(format!(
                "handle {handle:?} could not be resolved"
            )));
        }
        if !resp.status().is_success() {
            return Err(Error::transport(format!(
                "resolveHandle for {handle} returned {}",
                resp.status()
            )));
        }
        let body: ResolveHandleReply = resp
            .json()
            .await
            .map_err(|e| Error::transport(format!("decoding resolveHandle reply: {e}")))?;
        return Ok(body.did);
    }

    if mini_resp.status() == http::StatusCode::BAD_REQUEST {
        return Err(Error::not_found(format!(
            "handle {handle:?} could not be resolved"
        )));
    }
    Err(Error::transport(format!(
        "resolveMiniDoc for {handle} returned {}",
        mini_resp.status()
    )))
}

async fn fetch_did_doc(http: &reqwest::Client, plc_url: &str, did: &str) -> Result<DidDoc> {
    let doc_url = if did.starts_with("did:plc:") {
        format!("{}/{did}", plc_url.trim_end_matches('/'))
    } else if let Some(rest) = did.strip_prefix("did:web:") {
        if rest.contains('/') || rest.contains('?') || rest.contains('#') {
            return Err(Error::invalid(format!("unsupported did:web {did:?}")));
        }
        let host = rest.replace("%3A", ":").replace("%3a", ":");
        let scheme = if crate::git_cred::is_loopback(&host) {
            "http"
        } else {
            "https"
        };
        format!("{scheme}://{host}/.well-known/did.json")
    } else {
        return Err(Error::invalid(format!("unsupported DID method: {did:?}")));
    };

    let resp = http
        .get(&doc_url)
        .header(ACCEPT, "application/did+ld+json, application/json")
        .timeout(RESOLVE_TIMEOUT)
        .send()
        .await
        .map_err(|e| Error::transport(format!("fetching DID document for {did}: {e}")))?;

    if resp.status() == http::StatusCode::NOT_FOUND {
        return Err(Error::not_found(format!("DID document not found for {did}")));
    }
    if !resp.status().is_success() {
        return Err(Error::transport(format!(
            "DID document lookup for {did} returned {}",
            resp.status()
        )));
    }
    resp.json()
        .await
        .map_err(|e| Error::transport(format!("decoding DID document for {did}: {e}")))
}

fn extract_pds_endpoint(doc: &DidDoc, did: &str) -> Result<String> {
    let svc = doc
        .service
        .iter()
        .find(|s| s.id == "#atproto_pds" || s.service_type == "AtprotoPersonalDataServer")
        .ok_or_else(|| {
            Error::provenance(format!("DID {did} has no #atproto_pds service endpoint"))
        })?;
    let _ = validate_service_url(&svc.service_endpoint)?;
    Ok(svc.service_endpoint.trim_end_matches('/').to_owned())
}

fn extract_handle(doc: &DidDoc) -> Option<String> {
    doc.also_known_as
        .iter()
        .find_map(|aka| aka.strip_prefix("at://"))
        .map(str::to_owned)
}

pub fn validate_service_url(raw: &str) -> Result<String> {
    let parsed = url::Url::parse(raw)
        .map_err(|e| Error::provenance(format!("invalid service URL {raw:?}: {e}")))?;
    let host = parsed
        .host_str()
        .ok_or_else(|| Error::provenance(format!("service URL missing host: {raw:?}")))?;
    let host_with_port = match parsed.port() {
        Some(p) => format!("{host}:{p}"),
        None => host.to_owned(),
    };
    let ok_scheme = match parsed.scheme() {
        "https" => true,
        "http" => crate::git_cred::is_loopback(&host_with_port),
        _ => false,
    };
    if !ok_scheme {
        return Err(Error::provenance(format!(
            "refusing non-HTTPS remote service endpoint {raw:?}"
        )));
    }
    Ok(host_with_port)
}

async fn fetch_declaration(
    http: &reqwest::Client,
    pds_url: &str,
    owner_did: &str,
    slug: &str,
) -> Result<Option<DeclarationRecord>> {
    fetch_record_optional(
        http,
        pds_url,
        owner_did,
        "org.tangled.repo.declaration",
        &slug.to_ascii_lowercase(),
    )
    .await
}

async fn verify_two_sided_claim(
    http: &reqwest::Client,
    plc_url: &str,
    owner_did: &str,
    slug: &str,
    repo_did: &str,
    preloaded: Option<&(String, String, Option<String>)>,
) -> (ProvenanceClaim, Option<String>) {
    let (owner_pds, owner_handle) = match preloaded {
        Some((did, pds, handle)) if did == owner_did => (pds.clone(), handle.clone()),
        _ => match fetch_did_doc(http, plc_url, owner_did).await {
            Ok(doc) => match extract_pds_endpoint(&doc, owner_did) {
                Ok(pds) => (pds, extract_handle(&doc)),
                Err(_) => return (ProvenanceClaim::Unclaimed, extract_handle(&doc)),
            },
            Err(Error::NotFound { .. }) => return (ProvenanceClaim::Unclaimed, None),
            Err(_) => return (ProvenanceClaim::PdsUnreachable, None),
        },
    };

    match fetch_declaration(http, &owner_pds, owner_did, slug).await {
        Ok(Some(decl)) if decl.repo == repo_did => (ProvenanceClaim::Verified, owner_handle),
        Ok(_) => (ProvenanceClaim::Unclaimed, owner_handle),
        Err(_) => (ProvenanceClaim::PdsUnreachable, owner_handle),
    }
}

async fn fetch_record_optional<T: for<'de> Deserialize<'de>>(
    http: &reqwest::Client,
    host_url: &str,
    repo: &str,
    collection: &str,
    rkey: &str,
) -> Result<Option<T>> {
    fetch_record_with_bearer(http, host_url, repo, collection, rkey, None).await
}

async fn fetch_record_with_bearer<T: for<'de> Deserialize<'de>>(
    http: &reqwest::Client,
    host_url: &str,
    repo: &str,
    collection: &str,
    rkey: &str,
    bearer: Option<&SecretString>,
) -> Result<Option<T>> {
    let mut url = url::Url::parse(&format!(
        "{}/xrpc/com.atproto.repo.getRecord",
        host_url.trim_end_matches('/')
    ))
    .map_err(|e| Error::invalid(format!("invalid host URL {host_url:?}: {e}")))?;
    url.query_pairs_mut()
        .append_pair("repo", repo)
        .append_pair("collection", collection)
        .append_pair("rkey", rkey);

    let mut req = http
        .get(url)
        .header(ACCEPT, "application/json")
        .timeout(RESOLVE_TIMEOUT);
    if let Some(tok) = bearer {
        req = req.header(AUTHORIZATION, format!("Bearer {}", tok.expose_secret()));
    }
    let resp = req
        .send()
        .await
        .map_err(|e| Error::transport(format!("getRecord {collection}/{rkey}: {e}")))?;

    if resp.status() == http::StatusCode::UNAUTHORIZED {
        return Err(Error::auth(format!(
            "getRecord {collection}/{rkey} requires authentication"
        )));
    }
    if resp.status() == http::StatusCode::FORBIDDEN {
        return Err(Error::forbidden(format!(
            "getRecord {collection}/{rkey} forbidden"
        )));
    }
    if resp.status() == http::StatusCode::NOT_FOUND {
        return Ok(None);
    }
    if resp.status() == http::StatusCode::BAD_REQUEST {
        let body = resp.text().await.unwrap_or_default();
        if body.contains("RecordNotFound") || body.contains("Could not locate record") {
            return Ok(None);
        }
        return Err(Error::not_found(format!(
            "record {collection}/{rkey} unavailable: {body}"
        )));
    }
    if !resp.status().is_success() {
        return Err(Error::transport(format!(
            "getRecord {collection}/{rkey} returned {}",
            resp.status()
        )));
    }

    let wrapper: GetRecordReply<T> = resp
        .json()
        .await
        .map_err(|e| Error::transport(format!("decoding getRecord {collection}/{rkey}: {e}")))?;
    Ok(Some(wrapper.value))
}

async fn fetch_branch_hash(
    http: &reqwest::Client,
    knot_url: &str,
    repo_did: &str,
    branch: &str,
    bearer: Option<&SecretString>,
) -> Result<Option<String>> {
    let mut url = url::Url::parse(&format!(
        "{}/xrpc/org.tangled.git.getBranch",
        knot_url.trim_end_matches('/')
    ))
    .map_err(|e| Error::invalid(format!("invalid knot URL {knot_url:?}: {e}")))?;
    url.query_pairs_mut()
        .append_pair("repo", repo_did)
        .append_pair("name", branch);

    let mut req = http
        .get(url)
        .header(ACCEPT, "application/json")
        .timeout(RESOLVE_TIMEOUT);
    if let Some(tok) = bearer {
        req = req.header(AUTHORIZATION, format!("Bearer {}", tok.expose_secret()));
    }
    let resp = req
        .send()
        .await
        .map_err(|e| Error::transport(format!("getBranch {branch}: {e}")))?;

    if resp.status() == http::StatusCode::NOT_FOUND
        || resp.status() == http::StatusCode::BAD_REQUEST
    {
        return Ok(None);
    }
    if !resp.status().is_success() {
        return Err(Error::transport(format!(
            "getBranch {branch} returned {}",
            resp.status()
        )));
    }
    let reply: GetBranchReply = resp
        .json()
        .await
        .map_err(|e| Error::transport(format!("decoding getBranch reply: {e}")))?;
    Ok(Some(reply.hash))
}

fn is_hex_oid(s: &str) -> bool {
    (s.len() == 40 || s.len() == 64) && s.bytes().all(|b| b.is_ascii_hexdigit())
}

fn find_ref_oid_in_show_ref(b64_raw: &str, target: &str) -> Option<String> {
    let decoded = STANDARD_NO_PAD
        .decode(b64_raw.trim_end_matches('='))
        .ok()?;
    let text = std::str::from_utf8(&decoded).ok()?;
    let head_ref = format!("refs/heads/{target}");
    let tag_ref = format!("refs/tags/{target}");
    for line in text.lines() {
        let Some((oid, rname)) = line.trim().split_once(' ') else {
            continue;
        };
        if (rname == head_ref || rname == tag_ref || rname == target) && is_hex_oid(oid) {
            return Some(oid.to_ascii_lowercase());
        }
    }
    None
}

async fn fetch_star_counts(
    http: &reqwest::Client,
    appview_url: &str,
    repo_did: &str,
) -> Option<StarCounts> {
    let mut url = url::Url::parse(&format!(
        "{}/xrpc/org.tangled.feed.countStars",
        appview_url.trim_end_matches('/')
    ))
    .ok()?;
    url.query_pairs_mut().append_pair("subject", repo_did);
    let resp = http
        .get(url)
        .header(ACCEPT, "application/json")
        .timeout(Duration::from_secs(5))
        .send()
        .await
        .ok()?;
    if !resp.status().is_success() {
        return None;
    }
    let reply: CountStarsReply = resp.json().await.ok()?;
    Some(StarCounts {
        distinct_authors: reply.distinct_authors,
        raw_count: reply.count,
    })
}
