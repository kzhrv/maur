use serde::{Deserialize, Serialize};

use crate::error::Error;

pub const SCHEMA_V1: &str = "maur.tangled/v1";

#[derive(Debug, Serialize, Deserialize)]
pub struct ErrorBody {
    pub code: String,
    pub message: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub hint: Option<String>,
}

#[derive(Debug, Serialize, Deserialize)]
pub struct ErrorResponse {
    pub schema: &'static str,
    pub ok: bool,
    pub error: ErrorBody,
}

impl ErrorResponse {
    pub fn from_error(err: &Error) -> Self {
        Self {
            schema: SCHEMA_V1,
            ok: false,
            error: ErrorBody {
                code: err.code_str().to_owned(),
                message: err.to_string(),
                hint: err.hint().map(str::to_owned),
            },
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct AccountStatusEntry {
    pub did: String,
    pub handle: String,
    pub pds: String,
    pub method: String,
    pub default: bool,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub valid: Option<bool>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub status: Option<String>,
}

#[derive(Debug, Serialize, Deserialize)]
pub struct AuthStatusResponse {
    pub schema: &'static str,
    pub ok: bool,
    pub state_dir: String,
    pub default_did: Option<String>,
    pub accounts: Vec<AccountStatusEntry>,
}

#[derive(Debug, Serialize, Deserialize)]
pub struct AuthActionResponse {
    pub schema: &'static str,
    pub ok: bool,
    pub action: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub did: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub handle: Option<String>,
}

#[derive(Debug, Serialize, Deserialize)]
pub struct PushTokenResponse {
    pub schema: &'static str,
    pub ok: bool,
    pub knot_host: String,
    pub username: &'static str,
    pub token: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub expires_at_utc: Option<u64>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum Coverage {
    Complete,
    Capped,
    ErrorPartial,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct SearchHit {
    pub repo_did: String,
    pub owner_did: String,
    pub owner_handle: String,
    pub slug: String,
    pub pkg_dir: String,
    pub recipe_files: Vec<String>,
    pub commit: String,
    pub branches: Vec<String>,
    pub stars: u64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub description: Option<String>,
}

#[derive(Debug, Serialize, Deserialize)]
pub struct SearchResponse {
    pub schema: &'static str,
    pub ok: bool,
    pub coverage: Coverage,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub next_cursor: Option<String>,
    pub pages_fetched: usize,
    pub hits: Vec<SearchHit>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum ProvenanceClaim {
    Verified,
    Unclaimed,
    PdsUnreachable,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct StarCounts {
    pub distinct_authors: u64,
    pub raw_count: u64,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ResolveResponse {
    pub schema: &'static str,
    pub ok: bool,
    pub repo_did: String,
    pub pkg_dir: String,
    pub knot_host: String,
    pub knot_url: String,
    pub git_url: String,
    pub owner_did: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub owner_handle: Option<String>,
    pub slug: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub description: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub website: Option<String>,
    pub visibility: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub contribution_policy: Option<String>,
    pub provenance_claim: ProvenanceClaim,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub default_branch: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub resolved_ref: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub commit_oid: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub stars: Option<StarCounts>,
}

#[derive(Debug, Serialize, Deserialize)]
pub struct BlobResponse {
    pub schema: &'static str,
    pub ok: bool,
    pub repo_did: String,
    pub commit: String,
    pub path: String,
    pub size: usize,
    pub sha256: String,
    pub encoding: &'static str,
    pub content: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub content_utf8: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(tag = "status", rename_all = "snake_case")]
pub enum SettlementStatus {
    Indexed,
    Deleted,
    Rejected {
        #[serde(skip_serializing_if = "Option::is_none")]
        reason: Option<String>,
        #[serde(skip_serializing_if = "Option::is_none")]
        detail: Option<String>,
    },
    NotSettled,
    Overloaded,
    Timeout,
}

#[derive(Debug, Serialize, Deserialize)]
pub struct VoteResponse {
    pub schema: &'static str,
    pub ok: bool,
    pub action: &'static str,
    pub repo_did: String,
    pub acting_did: String,
    pub acting_handle: String,
    pub uris: Vec<String>,
    pub duplicate_records: bool,
    pub deleted_count: usize,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub settlement: Option<SettlementStatus>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct FeedbackTicketInfo {
    pub uri: String,
    pub rkey: String,
    pub cid: String,
    pub title: String,
    pub state: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub created_at: Option<String>,
    pub verified: bool,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct FeedbackHintEntry {
    pub uri: String,
    pub rkey: String,
    pub title: String,
    pub state: String,
    pub verified: bool,
}

#[derive(Debug, Serialize, Deserialize)]
pub struct FeedbackResolveResponse {
    pub schema: &'static str,
    pub ok: bool,
    pub repo_did: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub canonical: Option<FeedbackTicketInfo>,
    pub hints: Vec<FeedbackHintEntry>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct FeedbackCommentEntry {
    pub uri: String,
    pub rkey: String,
    pub cid: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub author_did: Option<String>,
    pub body: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub reply_to_rkey: Option<String>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub created_at: Option<String>,
}

#[derive(Debug, Serialize, Deserialize)]
pub struct FeedbackListResponse {
    pub schema: &'static str,
    pub ok: bool,
    pub repo_did: String,
    pub ticket_rkey: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub next_cursor: Option<String>,
    pub comments: Vec<FeedbackCommentEntry>,
}

#[derive(Debug, Serialize, Deserialize)]
pub struct FeedbackPostResponse {
    pub schema: &'static str,
    pub ok: bool,
    pub repo_did: String,
    pub ticket_rkey: String,
    pub uri: String,
    pub rkey: String,
    pub cid: String,
    pub retries: u8,
    pub recovered_from_journal: bool,
}

#[derive(Debug, Serialize, Deserialize)]
pub struct FeedbackSetupResponse {
    pub schema: &'static str,
    pub ok: bool,
    pub repo_did: String,
    pub ticket_uri: String,
    pub ticket_rkey: String,
    pub title: String,
    pub adopted: bool,
    pub resumed: bool,
}

#[derive(Debug, Serialize, Deserialize)]
pub struct RepoCreateResponse {
    pub schema: &'static str,
    pub ok: bool,
    pub repo_did: String,
    pub knot_host: String,
    pub knot_url: String,
    pub git_url: String,
    pub web_url: String,
    pub owner_did: String,
    pub owner_handle: String,
    pub slug: String,
    pub default_branch: String,
    pub visibility: String,
}
