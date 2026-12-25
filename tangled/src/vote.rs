use std::future::Future;
use std::time::Duration;

use reqwest::header::ACCEPT;
use serde::{Deserialize, Serialize};

use crate::error::{Error, Result};
use crate::protocol::{SCHEMA_V1, SettlementStatus, VoteResponse};
use crate::refs::validate_did;

pub const STAR_COLLECTION: &str = "org.tangled.feed.star";
const AWAIT_TIMEOUT: Duration = Duration::from_secs(12);

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct StarRecordEntry {
    pub uri: String,
    pub rkey: String,
    pub subject_repo_did: Option<String>,
}

/// Abstract PDS record operations for `org.tangled.feed.star` so both real
/// DPoP/password `tangled::Tangled::pds_xrpc` and wiremock tests share exact logic.
pub trait StarPdsBackend {
    fn list_star_records(
        &self,
        acting_did: &str,
        cursor: Option<&str>,
    ) -> impl Future<Output = Result<(Vec<StarRecordEntry>, Option<String>)>> + Send;

    fn create_star_record(
        &self,
        acting_did: &str,
        repo_did: &str,
    ) -> impl Future<Output = Result<(String, String)>> + Send;

    fn delete_star_record(
        &self,
        acting_did: &str,
        rkey: &str,
    ) -> impl Future<Output = Result<()>> + Send;
}

/// Real ATProto PDS backend backed by `tangled::Tangled::pds_xrpc` (DPoP OAuth / Bearer).
pub struct SdkStarBackend<'a> {
    pub client: &'a tangled::Tangled,
}

#[derive(Debug, Clone, Serialize)]
struct ListRecordsReq {
    repo: jacquard_common::types::string::Did,
    collection: jacquard_common::types::string::Nsid,
    limit: u8,
    #[serde(skip_serializing_if = "Option::is_none")]
    cursor: Option<String>,
}

#[derive(Debug, Deserialize)]
struct RawListRecordsOutput {
    #[serde(default)]
    records: Vec<RawRecordItem>,
    #[serde(default)]
    cursor: Option<String>,
}

#[derive(Debug, Deserialize)]
struct RawRecordItem {
    uri: String,
    value: serde_json::Value,
}

struct ListRecordsResp;

impl jacquard_common::xrpc::XrpcResp for ListRecordsResp {
    const NSID: &'static str = "com.atproto.repo.listRecords";
    const ENCODING: &'static str = "application/json";
    type Output<S: jacquard_common::BosStr> = RawListRecordsOutput;
    type Err = jacquard_common::xrpc::GenericError;
}

impl jacquard_common::xrpc::XrpcRequest for ListRecordsReq {
    const NSID: &'static str = "com.atproto.repo.listRecords";
    const METHOD: jacquard_common::xrpc::XrpcMethod = jacquard_common::xrpc::XrpcMethod::Query;
    type Response = ListRecordsResp;
}

fn parse_star_entry(uri: String, value: &serde_json::Value) -> StarRecordEntry {
    let rkey = uri.rsplit('/').next().unwrap_or_default().to_owned();
    let subject_repo_did = value
        .get("subject")
        .and_then(|s| s.get("identity"))
        .and_then(|i| i.as_str())
        .map(str::to_owned);
    StarRecordEntry {
        uri,
        rkey,
        subject_repo_did,
    }
}

impl StarPdsBackend for SdkStarBackend<'_> {
    async fn list_star_records(
        &self,
        acting_did: &str,
        cursor: Option<&str>,
    ) -> Result<(Vec<StarRecordEntry>, Option<String>)> {
        let repo = jacquard_common::types::string::Did::new_owned(acting_did)
            .map_err(|_| Error::invalid(format!("invalid DID {acting_did:?}")))?;
        let collection = jacquard_common::types::string::Nsid::new_static(STAR_COLLECTION)
            .map_err(|e| Error::internal(e.to_string()))?;
        let req = ListRecordsReq {
            repo,
            collection,
            limit: 100,
            cursor: cursor.map(str::to_owned),
        };
        let out = self.client.pds_xrpc(&req).await.map_err(Error::from_sdk)?;
        let entries = out
            .records
            .into_iter()
            .map(|r| parse_star_entry(r.uri, &r.value))
            .collect();
        Ok((entries, out.cursor.filter(|c| !c.is_empty())))
    }

    async fn create_star_record(&self, acting_did: &str, repo_did: &str) -> Result<(String, String)> {
        let repo = jacquard_common::types::string::Did::new_owned(acting_did)
            .map_err(|_| Error::invalid(format!("invalid DID {acting_did:?}")))?;
        let collection = jacquard_common::types::string::Nsid::new_static(STAR_COLLECTION)
            .map_err(|e| Error::internal(e.to_string()))?;
        let created_at = jacquard_common::types::string::Datetime::now()
            .as_str()
            .to_owned();
        let req = tangled::xrpc::CreateRecord {
            repo,
            collection,
            rkey: None,
            record: serde_json::json!({
                "$type": STAR_COLLECTION,
                "subject": {
                    "$type": "org.tangled.feed.star#repo",
                    "identity": repo_did,
                },
                "createdAt": created_at,
            }),
        };
        let written = self.client.pds_xrpc(&req).await.map_err(Error::from_sdk)?;
        Ok((written.uri.to_string(), written.cid.to_string()))
    }

    async fn delete_star_record(&self, acting_did: &str, rkey: &str) -> Result<()> {
        let repo = jacquard_common::types::string::Did::new_owned(acting_did)
            .map_err(|_| Error::invalid(format!("invalid DID {acting_did:?}")))?;
        let collection = jacquard_common::types::string::Nsid::new_static(STAR_COLLECTION)
            .map_err(|e| Error::internal(e.to_string()))?;
        let rk = jacquard_common::types::recordkey::RecordKey(
            jacquard_common::types::recordkey::Rkey::new_owned(rkey)
                .map_err(|_| Error::invalid(format!("invalid rkey {rkey:?}")))?,
        );
        let req = tangled::xrpc::DeleteRecord {
            repo,
            collection,
            rkey: rk,
            swap_record: None,
        };
        let _ = self.client.pds_xrpc(&req).await.map_err(Error::from_sdk)?;
        Ok(())
    }
}

/// Direct HTTP PDS backend (useful for wiremock integration testing).
pub struct HttpStarBackend<'a> {
    pub http: &'a reqwest::Client,
    pub pds_url: String,
    pub bearer: String,
}

#[derive(Debug, Deserialize)]
struct HttpCreateOut {
    uri: String,
    cid: String,
}

impl StarPdsBackend for HttpStarBackend<'_> {
    async fn list_star_records(
        &self,
        acting_did: &str,
        cursor: Option<&str>,
    ) -> Result<(Vec<StarRecordEntry>, Option<String>)> {
        let mut url = url::Url::parse(&format!(
            "{}/xrpc/com.atproto.repo.listRecords",
            self.pds_url.trim_end_matches('/')
        ))
        .map_err(|e| Error::invalid(e.to_string()))?;
        {
            let mut qp = url.query_pairs_mut();
            qp.append_pair("repo", acting_did);
            qp.append_pair("collection", STAR_COLLECTION);
            qp.append_pair("limit", "100");
            if let Some(c) = cursor {
                qp.append_pair("cursor", c);
            }
        }
        let resp = self
            .http
            .get(url)
            .header(ACCEPT, "application/json")
            .bearer_auth(&self.bearer)
            .send()
            .await
            .map_err(|e| Error::transport(e.to_string()))?;
        if !resp.status().is_success() {
            return Err(Error::transport(format!("listRecords returned {}", resp.status())));
        }
        let out: RawListRecordsOutput = resp
            .json()
            .await
            .map_err(|e| Error::transport(e.to_string()))?;
        let entries = out
            .records
            .into_iter()
            .map(|r| parse_star_entry(r.uri, &r.value))
            .collect();
        Ok((entries, out.cursor.filter(|c| !c.is_empty())))
    }

    async fn create_star_record(&self, acting_did: &str, repo_did: &str) -> Result<(String, String)> {
        let url = format!(
            "{}/xrpc/com.atproto.repo.createRecord",
            self.pds_url.trim_end_matches('/')
        );
        let created_at = jacquard_common::types::string::Datetime::now()
            .as_str()
            .to_owned();
        let resp = self
            .http
            .post(&url)
            .bearer_auth(&self.bearer)
            .json(&serde_json::json!({
                "repo": acting_did,
                "collection": STAR_COLLECTION,
                "record": {
                    "$type": STAR_COLLECTION,
                    "subject": {
                        "$type": "org.tangled.feed.star#repo",
                        "identity": repo_did
                    },
                    "createdAt": created_at
                }
            }))
            .send()
            .await
            .map_err(|e| Error::transport(e.to_string()))?;
        if !resp.status().is_success() {
            return Err(Error::transport(format!("createRecord returned {}", resp.status())));
        }
        let out: HttpCreateOut = resp
            .json()
            .await
            .map_err(|e| Error::transport(e.to_string()))?;
        Ok((out.uri, out.cid))
    }

    async fn delete_star_record(&self, acting_did: &str, rkey: &str) -> Result<()> {
        let url = format!(
            "{}/xrpc/com.atproto.repo.deleteRecord",
            self.pds_url.trim_end_matches('/')
        );
        let resp = self
            .http
            .post(&url)
            .bearer_auth(&self.bearer)
            .json(&serde_json::json!({
                "repo": acting_did,
                "collection": STAR_COLLECTION,
                "rkey": rkey,
            }))
            .send()
            .await
            .map_err(|e| Error::transport(e.to_string()))?;
        if !resp.status().is_success() {
            return Err(Error::transport(format!("deleteRecord returned {}", resp.status())));
        }
        Ok(())
    }
}

#[derive(Debug, Deserialize)]
struct RawAwaitOutput {
    status: String,
    #[serde(default)]
    reason: Option<String>,
    #[serde(default)]
    detail: Option<String>,
}

#[derive(Debug, Deserialize)]
struct RawXrpcError {
    #[serde(default)]
    error: String,
}

/// Wait for a written/deleted record to settle on Bobbin (`org.tangled.bobbin.awaitRecord`).
/// Pass `cid = Some(...)` after create/put, or `cid = None` after delete.
pub async fn await_record(
    http: &reqwest::Client,
    appview_url: &str,
    uri: &str,
    cid: Option<&str>,
) -> SettlementStatus {
    let Ok(mut url) = url::Url::parse(&format!(
        "{}/xrpc/org.tangled.bobbin.awaitRecord",
        appview_url.trim_end_matches('/')
    )) else {
        return SettlementStatus::Timeout;
    };
    {
        let mut qp = url.query_pairs_mut();
        qp.append_pair("uri", uri);
        if let Some(c) = cid {
            qp.append_pair("cid", c);
        }
    }

    let resp = match http
        .get(url)
        .header(ACCEPT, "application/json")
        .timeout(AWAIT_TIMEOUT)
        .send()
        .await
    {
        Ok(r) => r,
        Err(_) => return SettlementStatus::Timeout,
    };

    let status = resp.status();
    let body = resp.text().await.unwrap_or_default();
    if status.is_success() {
        if let Ok(parsed) = serde_json::from_str::<RawAwaitOutput>(&body) {
            return match parsed.status.as_str() {
                "indexed" => SettlementStatus::Indexed,
                "deleted" => SettlementStatus::Deleted,
                "rejected" => SettlementStatus::Rejected {
                    reason: parsed.reason,
                    detail: parsed.detail,
                },
                _ => SettlementStatus::NotSettled,
            };
        }
        return SettlementStatus::NotSettled;
    }

    if let Ok(xerr) = serde_json::from_str::<RawXrpcError>(&body) {
        if xerr.error == "Overloaded" {
            return SettlementStatus::Overloaded;
        }
        if xerr.error == "NotSettled" {
            return SettlementStatus::NotSettled;
        }
    }
    if status == http::StatusCode::SERVICE_UNAVAILABLE || status == http::StatusCode::TOO_MANY_REQUESTS {
        SettlementStatus::Overloaded
    } else if status == http::StatusCode::GATEWAY_TIMEOUT || status == http::StatusCode::REQUEST_TIMEOUT {
        SettlementStatus::Timeout
    } else {
        SettlementStatus::NotSettled
    }
}

async fn find_all_matching_stars<B: StarPdsBackend>(
    backend: &B,
    acting_did: &str,
    repo_did: &str,
) -> Result<Vec<StarRecordEntry>> {
    let mut matches = Vec::new();
    let mut cursor: Option<String> = None;
    let mut pages = 0usize;
    loop {
        if pages >= 50 {
            break;
        }
        let (items, next) = backend
            .list_star_records(acting_did, cursor.as_deref())
            .await?;
        pages += 1;
        for item in items {
            if item.subject_repo_did.as_deref() == Some(repo_did) {
                matches.push(item);
            }
        }
        match next {
            Some(c) => cursor = Some(c),
            None => break,
        }
    }
    Ok(matches)
}

/// Idempotently star `repo_did` on the acting user's PDS (enumerating PDS records directly).
pub async fn execute_vote<B: StarPdsBackend>(
    backend: &B,
    http: &reqwest::Client,
    appview_url: &str,
    acting_did: &str,
    acting_handle: &str,
    repo_did: &str,
    dedup: bool,
) -> Result<VoteResponse> {
    let repo_did = validate_did(repo_did)?;
    let existing = find_all_matching_stars(backend, acting_did, &repo_did).await?;
    if !existing.is_empty() {
        let had_duplicates = existing.len() > 1;
        let mut kept_uris = vec![existing[0].uri.clone()];
        let mut settlement = None;
        if dedup && had_duplicates {
            for dup in &existing[1..] {
                backend.delete_star_record(acting_did, &dup.rkey).await?;
                settlement = Some(await_record(http, appview_url, &dup.uri, None).await);
            }
        } else {
            kept_uris = existing.iter().map(|e| e.uri.clone()).collect();
        }
        return Ok(VoteResponse {
            schema: SCHEMA_V1,
            ok: true,
            action: if dedup && had_duplicates {
                "already_voted_deduped"
            } else {
                "already_voted"
            },
            repo_did,
            acting_did: acting_did.to_owned(),
            acting_handle: acting_handle.to_owned(),
            uris: kept_uris,
            duplicate_records: had_duplicates && !dedup,
            deleted_count: if dedup && had_duplicates {
                existing.len() - 1
            } else {
                0
            },
            settlement,
        });
    }

    let (uri, cid) = backend.create_star_record(acting_did, &repo_did).await?;
    let settlement = await_record(http, appview_url, &uri, Some(&cid)).await;
    Ok(VoteResponse {
        schema: SCHEMA_V1,
        ok: true,
        action: "voted",
        repo_did,
        acting_did: acting_did.to_owned(),
        acting_handle: acting_handle.to_owned(),
        uris: vec![uri],
        duplicate_records: false,
        deleted_count: 0,
        settlement: Some(settlement),
    })
}

/// Remove ALL matching `org.tangled.feed.star` records for `repo_did` on the acting user's PDS.
pub async fn execute_unvote<B: StarPdsBackend>(
    backend: &B,
    http: &reqwest::Client,
    appview_url: &str,
    acting_did: &str,
    acting_handle: &str,
    repo_did: &str,
) -> Result<VoteResponse> {
    let repo_did = validate_did(repo_did)?;
    let existing = find_all_matching_stars(backend, acting_did, &repo_did).await?;
    if existing.is_empty() {
        return Ok(VoteResponse {
            schema: SCHEMA_V1,
            ok: true,
            action: "not_voted",
            repo_did,
            acting_did: acting_did.to_owned(),
            acting_handle: acting_handle.to_owned(),
            uris: vec![],
            duplicate_records: false,
            deleted_count: 0,
            settlement: None,
        });
    }

    let mut deleted_uris = Vec::with_capacity(existing.len());
    let mut last_settlement = None;
    for rec in &existing {
        backend.delete_star_record(acting_did, &rec.rkey).await?;
        let s = await_record(http, appview_url, &rec.uri, None).await;
        last_settlement = Some(s);
        deleted_uris.push(rec.uri.clone());
    }
    Ok(VoteResponse {
        schema: SCHEMA_V1,
        ok: true,
        action: "unvoted",
        repo_did,
        acting_did: acting_did.to_owned(),
        acting_handle: acting_handle.to_owned(),
        uris: deleted_uris,
        duplicate_records: existing.len() > 1,
        deleted_count: existing.len(),
        settlement: last_settlement,
    })
}
