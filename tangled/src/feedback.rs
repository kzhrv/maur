use std::future::Future;
use std::path::Path;
use std::time::Duration;

use reqwest::header::ACCEPT;
use serde::Deserialize;

use crate::error::{Error, Result};
use crate::journal::{
    PendingFeedbackPost, PendingFeedbackSetup, load_journal, sha256_hex, update_journal,
};
use crate::protocol::{
    FeedbackCommentEntry, FeedbackHintEntry, FeedbackListResponse, FeedbackPostResponse,
    FeedbackResolveResponse, FeedbackSetupResponse, FeedbackTicketInfo, SCHEMA_V1,
};
use crate::refs::validate_did;
use crate::resolve::validate_service_url;

pub const TICKET_COLLECTION: &str = "org.tangled.track.ticket";
pub const COMMENT_COLLECTION: &str = "org.tangled.feed.comment";
pub const FEEDBACK_LABEL: &str = "package-feedback";
const HTTP_TIMEOUT: Duration = Duration::from_secs(15);

/// Parse and strictly validate a canonical feedback AT-URI:
/// `at://<authority>/org.tangled.track.ticket/<rkey>`.
/// Rejects any cross-repo / upstream authority with `Error::ProvenanceFailed` (exit 6).
pub fn parse_canonical_ticket_uri(raw: &str, expected_repo_did: &str) -> Result<String> {
    let expected = validate_did(expected_repo_did)?;
    let trimmed = raw.trim();
    let Some(rest) = trimmed.strip_prefix("at://") else {
        return Err(Error::provenance(format!(
            "feedback URI must be an AT-URI (`at://...`), got {raw:?}"
        )));
    };
    let parts: Vec<&str> = rest.split('/').collect();
    if parts.len() != 3 {
        return Err(Error::provenance(format!(
            "malformed ticket AT-URI {raw:?} (expected at://<repo_did>/{TICKET_COLLECTION}/<rkey>)"
        )));
    }
    let (authority, collection, rkey) = (parts[0], parts[1], parts[2]);
    if authority != expected {
        return Err(Error::provenance(format!(
            "cross-repo feedback URI rejected: authority {authority:?} does not match repository DID {expected:?}"
        )));
    }
    if collection != TICKET_COLLECTION {
        return Err(Error::provenance(format!(
            "feedback URI collection {collection:?} must be {TICKET_COLLECTION:?}"
        )));
    }
    if rkey.is_empty() || rkey.bytes().any(|b| b <= 0x20 || b == 0x7f) {
        return Err(Error::provenance(format!(
            "invalid ticket rkey {rkey:?} in {raw:?}"
        )));
    }
    Ok(rkey.to_owned())
}

#[derive(Debug, Deserialize)]
struct GetRecordReply {
    uri: String,
    #[serde(default)]
    cid: Option<String>,
    value: serde_json::Value,
}

#[derive(Debug, Deserialize)]
struct ListRecordsReply {
    #[serde(default)]
    records: Vec<GetRecordReply>,
    #[serde(default)]
    cursor: Option<String>,
}

fn extract_markdown_text(val: &serde_json::Value) -> String {
    if let Some(s) = val.as_str() {
        return s.to_owned();
    }
    if let Some(s) = val.get("content").and_then(|c| c.as_str()) {
        return s.to_owned();
    }
    if let Some(s) = val.get("text").and_then(|c| c.as_str()) {
        return s.to_owned();
    }
    if let Some(s) = val.get("raw").and_then(|c| c.as_str()) {
        return s.to_owned();
    }
    String::new()
}

fn parse_ticket_info(
    repo_did: &str,
    rkey: &str,
    rec: &GetRecordReply,
) -> Result<FeedbackTicketInfo> {
    let val = &rec.value;
    if val
        .get("targetBranch")
        .and_then(|v| v.as_str())
        .is_some_and(|s| !s.is_empty())
    {
        return Err(Error::provenance(format!(
            "ticket {rkey} in {repo_did} is a pull request (has targetBranch), not a feedback issue"
        )));
    }
    let title = val.get("title").map(extract_markdown_text).unwrap_or_default();
    let state = val
        .get("state")
        .and_then(|s| s.as_str())
        .unwrap_or("open")
        .to_owned();
    let cid = rec.cid.clone().unwrap_or_default();
    let created_at = val
        .get("createdAt")
        .and_then(|s| s.as_str())
        .map(str::to_owned);
    Ok(FeedbackTicketInfo {
        uri: format!("at://{repo_did}/{TICKET_COLLECTION}/{rkey}"),
        rkey: rkey.to_owned(),
        cid,
        title,
        state,
        created_at,
        verified: true,
    })
}

/// Fetch one ticket directly from the authoritative knot (strictly unauthenticated).
pub async fn fetch_ticket_from_knot(
    http: &reqwest::Client,
    knot_url: &str,
    repo_did: &str,
    rkey: &str,
) -> Result<FeedbackTicketInfo> {
    let _ = validate_service_url(knot_url)?;
    let repo_did = validate_did(repo_did)?;
    let mut url = url::Url::parse(&format!(
        "{}/xrpc/com.atproto.repo.getRecord",
        knot_url.trim_end_matches('/')
    ))
    .map_err(|e| Error::invalid(e.to_string()))?;
    url.query_pairs_mut()
        .append_pair("repo", &repo_did)
        .append_pair("collection", TICKET_COLLECTION)
        .append_pair("rkey", rkey);

    let resp = http
        .get(url)
        .header(ACCEPT, "application/json")
        .timeout(HTTP_TIMEOUT)
        .send()
        .await
        .map_err(|e| Error::transport(format!("fetching ticket {rkey}: {e}")))?;

    if resp.status() == http::StatusCode::NOT_FOUND {
        return Err(Error::not_found(format!(
            "feedback ticket {rkey} not found in {repo_did}"
        )));
    }
    if resp.status() == http::StatusCode::BAD_REQUEST {
        let body = resp.text().await.unwrap_or_default();
        return Err(Error::not_found(format!(
            "feedback ticket {rkey} unavailable in {repo_did}: {body}"
        )));
    }
    if !resp.status().is_success() {
        return Err(Error::transport(format!(
            "getRecord ticket {rkey} returned {}",
            resp.status()
        )));
    }
    let rec: GetRecordReply = resp
        .json()
        .await
        .map_err(|e| Error::transport(format!("decoding ticket {rkey}: {e}")))?;
    parse_ticket_info(&repo_did, rkey, &rec)
}

/// Resolve canonical feedback thread (strictly validating `authority == repo_did`)
/// and optionally return strictly non-authoritative (`verified: false`) label/title hints.
pub async fn resolve_feedback_thread(
    http: &reqwest::Client,
    knot_url: &str,
    repo_did: &str,
    uri_opt: Option<&str>,
    include_hints: bool,
) -> Result<FeedbackResolveResponse> {
    let _ = validate_service_url(knot_url)?;
    let repo_did = validate_did(repo_did)?;

    if let Some(uri) = uri_opt {
        let rkey = parse_canonical_ticket_uri(uri, &repo_did)?;
        let ticket = fetch_ticket_from_knot(http, knot_url, &repo_did, &rkey).await?;
        return Ok(FeedbackResolveResponse {
            schema: SCHEMA_V1,
            ok: true,
            repo_did,
            canonical: Some(ticket),
            hints: vec![],
        });
    }

    let hints = if include_hints {
        fetch_non_authoritative_hints(http, knot_url, &repo_did).await
    } else {
        vec![]
    };
    Ok(FeedbackResolveResponse {
        schema: SCHEMA_V1,
        ok: true,
        repo_did,
        canonical: None,
        hints,
    })
}

async fn fetch_non_authoritative_hints(
    http: &reqwest::Client,
    knot_url: &str,
    repo_did: &str,
) -> Vec<FeedbackHintEntry> {
    let Ok(mut url) = url::Url::parse(&format!(
        "{}/xrpc/com.atproto.repo.listRecords",
        knot_url.trim_end_matches('/')
    )) else {
        return vec![];
    };
    url.query_pairs_mut()
        .append_pair("repo", repo_did)
        .append_pair("collection", TICKET_COLLECTION)
        .append_pair("limit", "100");

    let Ok(resp) = http
        .get(url)
        .header(ACCEPT, "application/json")
        .timeout(HTTP_TIMEOUT)
        .send()
        .await
    else {
        return vec![];
    };
    if !resp.status().is_success() {
        return vec![];
    }
    let Ok(list) = resp.json::<ListRecordsReply>().await else {
        return vec![];
    };

    let mut out = Vec::new();
    for rec in list.records {
        let val = &rec.value;
        // Skip pull requests and closed tickets
        if val.get("targetBranch").and_then(|v| v.as_str()).is_some_and(|s| !s.is_empty()) {
            continue;
        }
        let state = val.get("state").and_then(|s| s.as_str()).unwrap_or("open");
        if state != "open" {
            continue;
        }
        let title = val.get("title").map(extract_markdown_text).unwrap_or_default();
        let has_label = val
            .get("tangledLabels")
            .and_then(|a| a.as_array())
            .is_some_and(|arr| {
                arr.iter().any(|l| {
                    l.as_str().is_some_and(|s| s.eq_ignore_ascii_case(FEEDBACK_LABEL))
                        || l.get("key")
                            .and_then(|k| k.as_str())
                            .is_some_and(|s| s.eq_ignore_ascii_case(FEEDBACK_LABEL))
                })
            });
        let title_matches = title.to_ascii_lowercase().contains(FEEDBACK_LABEL);
        if has_label || title_matches {
            let rkey = rec.uri.rsplit('/').next().unwrap_or_default().to_owned();
            out.push(FeedbackHintEntry {
                uri: rec.uri,
                rkey,
                title,
                state: state.to_owned(),
                verified: false, // STRICT INVARIANT: hints are NEVER auto-promoted to canonical!
            });
        }
    }
    out
}

/// List comments on a canonical feedback ticket directly from the authoritative knot
/// (strictly unauthenticated).
pub async fn list_feedback_comments(
    http: &reqwest::Client,
    knot_url: &str,
    repo_did: &str,
    ticket_rkey: &str,
    limit: usize,
    cursor: Option<&str>,
) -> Result<FeedbackListResponse> {
    let _ = validate_service_url(knot_url)?;
    let repo_did = validate_did(repo_did)?;
    let ticket_uri = format!("at://{repo_did}/{TICKET_COLLECTION}/{ticket_rkey}");

    let mut url = url::Url::parse(&format!(
        "{}/xrpc/com.atproto.repo.listRecords",
        knot_url.trim_end_matches('/')
    ))
    .map_err(|e| Error::invalid(e.to_string()))?;
    {
        let mut qp = url.query_pairs_mut();
        qp.append_pair("repo", &repo_did);
        qp.append_pair("collection", COMMENT_COLLECTION);
        qp.append_pair("limit", &limit.clamp(1, 100).to_string());
        if let Some(c) = cursor {
            qp.append_pair("cursor", c);
        }
    }

    let resp = http
        .get(url)
        .header(ACCEPT, "application/json")
        .timeout(HTTP_TIMEOUT)
        .send()
        .await
        .map_err(|e| Error::transport(format!("listing comments on {ticket_rkey}: {e}")))?;

    if !resp.status().is_success() {
        return Err(Error::transport(format!(
            "listRecords comments returned {}",
            resp.status()
        )));
    }
    let raw: ListRecordsReply = resp
        .json()
        .await
        .map_err(|e| Error::transport(format!("decoding comments list: {e}")))?;

    let mut comments = Vec::new();
    for rec in raw.records {
        let val = &rec.value;
        let subj_uri = val
            .get("subject")
            .and_then(|s| s.get("uri"))
            .and_then(|u| u.as_str())
            .unwrap_or_default();
        if subj_uri != ticket_uri {
            continue;
        }
        let rkey = rec.uri.rsplit('/').next().unwrap_or_default().to_owned();
        let body = val.get("body").map(extract_markdown_text).unwrap_or_default();
        let author_did = val
            .get("author")
            .and_then(|a| a.as_str())
            .or_else(|| val.get("did").and_then(|a| a.as_str()))
            .map(str::to_owned);
        let reply_to_rkey = val
            .get("replyTo")
            .and_then(|r| r.get("uri"))
            .and_then(|u| u.as_str())
            .and_then(|u| u.rsplit('/').next())
            .map(str::to_owned);
        let created_at = val
            .get("createdAt")
            .and_then(|s| s.as_str())
            .map(str::to_owned);
        comments.push(FeedbackCommentEntry {
            uri: rec.uri,
            rkey,
            cid: rec.cid.unwrap_or_default(),
            author_did,
            body,
            reply_to_rkey,
            created_at,
        });
    }

    Ok(FeedbackListResponse {
        schema: SCHEMA_V1,
        ok: true,
        repo_did,
        ticket_rkey: ticket_rkey.to_owned(),
        next_cursor: raw.cursor.filter(|c| !c.is_empty()),
        comments,
    })
}

/// Write outcome distinguishing stale-CID conflicts and ambiguous `MaybeWritten` timeouts.
#[derive(Debug)]
pub enum WriteOutcome<T> {
    Written(T),
    StaleCid(String),
    MaybeWritten(String),
}

#[derive(Debug, Clone)]
pub struct CreatedRecord {
    pub uri: String,
    pub rkey: String,
    pub cid: String,
}

/// Abstract knot+PDS feedback write backend so both real `tangled-sdk` `Writer`
/// and wiremock stale-CID / `MaybeWritten` tests share the exact retry & journal logic.
pub trait FeedbackWriteBackend {
    fn create_comment(
        &self,
        repo_did: &str,
        ticket_rkey: &str,
        ticket_cid: &str,
        reply_rkey: Option<&str>,
        body: &str,
    ) -> impl Future<Output = Result<WriteOutcome<CreatedRecord>>> + Send;

    fn ensure_feedback_label(&self, repo_did: &str) -> impl Future<Output = ()> + Send;

    fn create_feedback_issue(
        &self,
        repo_did: &str,
        title: &str,
        body: &str,
    ) -> impl Future<Output = Result<WriteOutcome<CreatedRecord>>> + Send;
}

pub struct SdkFeedbackBackend<'a> {
    pub client: &'a tangled::Tangled,
}

impl FeedbackWriteBackend for SdkFeedbackBackend<'_> {
    async fn create_comment(
        &self,
        repo_did: &str,
        ticket_rkey: &str,
        _ticket_cid: &str,
        reply_rkey: Option<&str>,
        body: &str,
    ) -> Result<WriteOutcome<CreatedRecord>> {
        let did: tangled::RepoDid = repo_did.parse().map_err(Error::from_sdk)?;
        let comments = self.client.repo(did).comments();
        let res = match reply_rkey {
            Some(rk) => comments.reply(rk).body(body).send().await,
            None => comments.create().on(ticket_rkey).body(body).send().await,
        };
        match res {
            Ok(written) => Ok(WriteOutcome::Written(CreatedRecord {
                uri: written.uri.to_string(),
                rkey: written.rkey().to_owned(),
                cid: written.cid.to_string(),
            })),
            Err(tangled::Error::Stale { .. }) => {
                Ok(WriteOutcome::StaleCid("ticket CID changed concurrently".into()))
            }
            Err(tangled::Error::MaybeWritten { .. }) => Ok(WriteOutcome::MaybeWritten(
                "remote write timed out after sending request".into(),
            )),
            Err(e) => Err(Error::from_sdk(e)),
        }
    }

    async fn ensure_feedback_label(&self, repo_did: &str) {
        let Ok(did) = repo_did.parse::<tangled::RepoDid>() else {
            return;
        };
        let _ = self
            .client
            .repo(did)
            .labels()
            .create()
            .name(FEEDBACK_LABEL)
            .color("#0e8a16")
            .send()
            .await;
    }

    async fn create_feedback_issue(
        &self,
        repo_did: &str,
        title: &str,
        body: &str,
    ) -> Result<WriteOutcome<CreatedRecord>> {
        let did: tangled::RepoDid = repo_did.parse().map_err(Error::from_sdk)?;
        let res = self
            .client
            .repo(did)
            .issues()
            .create()
            .title(title)
            .body(body)
            .labels([FEEDBACK_LABEL])
            .send()
            .await;
        match res {
            Ok(written) => Ok(WriteOutcome::Written(CreatedRecord {
                uri: written.uri.to_string(),
                rkey: written.rkey().to_owned(),
                cid: written.cid.to_string(),
            })),
            Err(tangled::Error::Stale { .. }) => {
                Ok(WriteOutcome::StaleCid("repository state changed".into()))
            }
            Err(tangled::Error::MaybeWritten { .. }) => Ok(WriteOutcome::MaybeWritten(
                "issue creation timed out after sending request".into(),
            )),
            Err(e) => Err(Error::from_sdk(e)),
        }
    }
}

/// Post a comment to a canonical feedback ticket with:
/// - Fresh ticket CID fetch from authoritative knot
/// - Automatic retry on `StaleCid` (up to 2 retries)
/// - `journal.json` `MaybeWritten` recording (exit 8) and duplicate-free `--resume` recovery
#[allow(clippy::too_many_arguments)]
pub async fn execute_feedback_post<B: FeedbackWriteBackend>(
    backend: &B,
    http: &reqwest::Client,
    state_dir: &Path,
    knot_url: &str,
    repo_did: &str,
    ticket_rkey: &str,
    reply_rkey: Option<&str>,
    acting_did: &str,
    body: &str,
    resume: bool,
) -> Result<FeedbackPostResponse> {
    let repo_did = validate_did(repo_did)?;
    let trimmed = body.trim();
    if trimmed.is_empty() {
        return Err(Error::invalid("feedback comment body must not be empty"));
    }
    let body_hash = sha256_hex(trimmed.as_bytes());

    // Step 1: If resuming from a prior `maybe_written`, scan recent comments first!
    if resume {
        let journal = load_journal(state_dir)?;
        let has_pending = journal.pending_posts.iter().any(|p| {
            p.repo_did == repo_did
                && p.ticket_rkey == ticket_rkey
                && p.acting_did == acting_did
                && p.body_sha256 == body_hash
        });
        if has_pending {
            let existing =
                list_feedback_comments(http, knot_url, &repo_did, ticket_rkey, 100, None).await?;
            if let Some(found) = existing.comments.into_iter().find(|c| {
                sha256_hex(c.body.trim().as_bytes()) == body_hash
                    && (c.author_did.is_none() || c.author_did.as_deref() == Some(acting_did))
            }) {
                let _ = update_journal(state_dir, |j| {
                    j.pending_posts.retain(|p| {
                        !(p.repo_did == repo_did
                            && p.ticket_rkey == ticket_rkey
                            && p.acting_did == acting_did
                            && p.body_sha256 == body_hash)
                    });
                });
                return Ok(FeedbackPostResponse {
                    schema: SCHEMA_V1,
                    ok: true,
                    repo_did,
                    ticket_rkey: ticket_rkey.to_owned(),
                    uri: found.uri,
                    rkey: found.rkey,
                    cid: found.cid,
                    retries: 0,
                    recovered_from_journal: true,
                });
            }
        }
    }

    // Step 2: Record pending intent in journal.json before writing
    let started_at = jacquard_common::types::string::Datetime::now()
        .as_str()
        .to_owned();
    update_journal(state_dir, |j| {
        j.pending_posts.retain(|p| {
            !(p.repo_did == repo_did
                && p.ticket_rkey == ticket_rkey
                && p.acting_did == acting_did
                && p.body_sha256 == body_hash)
        });
        j.pending_posts.push(PendingFeedbackPost {
            repo_did: repo_did.clone(),
            ticket_rkey: ticket_rkey.to_owned(),
            reply_rkey: reply_rkey.map(str::to_owned),
            acting_did: acting_did.to_owned(),
            body_sha256: body_hash.clone(),
            started_at,
            maybe_written: false,
        });
    })?;

    // Step 3: Fetch fresh CID and write, retrying StaleCid up to 2 times
    for attempt in 0..=2u8 {
        let ticket = fetch_ticket_from_knot(http, knot_url, &repo_did, ticket_rkey).await?;
        match backend
            .create_comment(&repo_did, ticket_rkey, &ticket.cid, reply_rkey, trimmed)
            .await?
        {
            WriteOutcome::Written(created) => {
                let _ = update_journal(state_dir, |j| {
                    j.pending_posts.retain(|p| {
                        !(p.repo_did == repo_did
                            && p.ticket_rkey == ticket_rkey
                            && p.acting_did == acting_did
                            && p.body_sha256 == body_hash)
                    });
                });
                return Ok(FeedbackPostResponse {
                    schema: SCHEMA_V1,
                    ok: true,
                    repo_did,
                    ticket_rkey: ticket_rkey.to_owned(),
                    uri: created.uri,
                    rkey: created.rkey,
                    cid: created.cid,
                    retries: attempt,
                    recovered_from_journal: false,
                });
            }
            WriteOutcome::StaleCid(_) if attempt < 2 => continue,
            WriteOutcome::StaleCid(msg) => {
                return Err(Error::transport(format!(
                    "feedback post failed after 2 stale-CID retries: {msg}"
                )));
            }
            WriteOutcome::MaybeWritten(msg) => {
                let _ = update_journal(state_dir, |j| {
                    for p in &mut j.pending_posts {
                        if p.repo_did == repo_did
                            && p.ticket_rkey == ticket_rkey
                            && p.acting_did == acting_did
                            && p.body_sha256 == body_hash
                        {
                            p.maybe_written = true;
                        }
                    }
                });
                return Err(Error::MaybeWritten {
                    message: msg,
                    hint: Some(
                        "Pending comment saved in journal.json; re-run with `--resume` to verify and avoid double-posting."
                            .into(),
                    ),
                });
            }
        }
    }

    unreachable!()
}

/// Resumably create or adopt a canonical `package-feedback` issue on `repo_did`.
#[allow(clippy::too_many_arguments)]
pub async fn execute_feedback_setup<B: FeedbackWriteBackend>(
    backend: &B,
    http: &reqwest::Client,
    state_dir: &Path,
    knot_url: &str,
    repo_did: &str,
    acting_did: &str,
    title: &str,
    adopt_ticket: Option<&str>,
    resume: bool,
) -> Result<FeedbackSetupResponse> {
    let repo_did = validate_did(repo_did)?;

    // Adopt an existing ticket explicitly (still verifies authority == repo_did and non-PR!)
    if let Some(raw_ticket) = adopt_ticket {
        let rkey = if raw_ticket.starts_with("at://") {
            parse_canonical_ticket_uri(raw_ticket, &repo_did)?
        } else {
            raw_ticket.trim().to_owned()
        };
        let info = fetch_ticket_from_knot(http, knot_url, &repo_did, &rkey).await?;
        return Ok(FeedbackSetupResponse {
            schema: SCHEMA_V1,
            ok: true,
            repo_did,
            ticket_uri: info.uri,
            ticket_rkey: info.rkey,
            title: info.title,
            adopted: true,
            resumed: false,
        });
    }

    // Resume from journal.json if prior setup already created an issue or ended MaybeWritten
    if resume {
        let j = load_journal(state_dir)?;
        if let Some(prev) = j
            .pending_setups
            .iter()
            .find(|s| s.repo_did == repo_did && s.acting_did == acting_did)
            .cloned()
        {
            if let (Some(uri), Some(rkey)) = (prev.created_uri, prev.created_rkey) {
                return Ok(FeedbackSetupResponse {
                    schema: SCHEMA_V1,
                    ok: true,
                    repo_did,
                    ticket_uri: uri,
                    ticket_rkey: rkey,
                    title: prev.title,
                    adopted: false,
                    resumed: true,
                });
            }
            if prev.maybe_written {
                let hints = fetch_non_authoritative_hints(http, knot_url, &repo_did).await;
                if let Some(existing) = hints.into_iter().find(|h| h.title == prev.title) {
                    let _ = update_journal(state_dir, |jj| {
                        for s in &mut jj.pending_setups {
                            if s.repo_did == repo_did && s.acting_did == acting_did {
                                s.created_uri = Some(existing.uri.clone());
                                s.created_rkey = Some(existing.rkey.clone());
                                s.maybe_written = false;
                            }
                        }
                    });
                    return Ok(FeedbackSetupResponse {
                        schema: SCHEMA_V1,
                        ok: true,
                        repo_did,
                        ticket_uri: existing.uri,
                        ticket_rkey: existing.rkey,
                        title: existing.title,
                        adopted: false,
                        resumed: true,
                    });
                }
            }
        }
    }

    let started_at = jacquard_common::types::string::Datetime::now()
        .as_str()
        .to_owned();
    update_journal(state_dir, |j| {
        j.pending_setups
            .retain(|s| !(s.repo_did == repo_did && s.acting_did == acting_did));
        j.pending_setups.push(PendingFeedbackSetup {
            repo_did: repo_did.clone(),
            acting_did: acting_did.to_owned(),
            title: title.to_owned(),
            started_at,
            created_uri: None,
            created_rkey: None,
            maybe_written: false,
        });
    })?;

    backend.ensure_feedback_label(&repo_did).await;
    let body = "Canonical package feedback thread managed by `maur`.\n\n\
                Comments here are displayed by `maur feedback <ref>` and posted via `maur feedback post <ref>`.";

    match backend.create_feedback_issue(&repo_did, title, body).await? {
        WriteOutcome::Written(created) => {
            let _ = update_journal(state_dir, |j| {
                for s in &mut j.pending_setups {
                    if s.repo_did == repo_did && s.acting_did == acting_did {
                        s.created_uri = Some(created.uri.clone());
                        s.created_rkey = Some(created.rkey.clone());
                        s.maybe_written = false;
                    }
                }
            });
            Ok(FeedbackSetupResponse {
                schema: SCHEMA_V1,
                ok: true,
                repo_did,
                ticket_uri: created.uri,
                ticket_rkey: created.rkey,
                title: title.to_owned(),
                adopted: false,
                resumed: false,
            })
        }
        WriteOutcome::MaybeWritten(msg) => {
            let _ = update_journal(state_dir, |j| {
                for s in &mut j.pending_setups {
                    if s.repo_did == repo_did && s.acting_did == acting_did {
                        s.maybe_written = true;
                    }
                }
            });
            Err(Error::MaybeWritten {
                message: msg,
                hint: Some(
                    "Setup intent saved in journal.json; re-run `maur feedback setup --resume` to recover without creating a duplicate issue."
                        .into(),
                ),
            })
        }
        WriteOutcome::StaleCid(msg) => Err(Error::transport(msg)),
    }
}
