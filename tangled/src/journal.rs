use std::path::Path;

use serde::{Deserialize, Serialize};
use sha2::{Digest as _, Sha256};

use crate::error::{Error, Result};
use crate::store::lock_file;

const JOURNAL_FILE: &str = "journal.json";
const JOURNAL_LOCK: &str = "journal.lock";

#[derive(Debug, Default, Clone, Serialize, Deserialize)]
pub struct WriteJournal {
    #[serde(default)]
    pub pending_posts: Vec<PendingFeedbackPost>,
    #[serde(default)]
    pub pending_setups: Vec<PendingFeedbackSetup>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct PendingFeedbackPost {
    pub repo_did: String,
    pub ticket_rkey: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub reply_rkey: Option<String>,
    pub acting_did: String,
    pub body_sha256: String,
    pub started_at: String,
    pub maybe_written: bool,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct PendingFeedbackSetup {
    pub repo_did: String,
    pub acting_did: String,
    pub title: String,
    pub started_at: String,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub created_uri: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pub created_rkey: Option<String>,
    pub maybe_written: bool,
}

pub fn sha256_hex(bytes: &[u8]) -> String {
    let mut h = Sha256::new();
    h.update(bytes);
    format!("{:x}", h.finalize())
}

pub fn load_journal(state_dir: &Path) -> Result<WriteJournal> {
    let path = state_dir.join(JOURNAL_FILE);
    match std::fs::read(&path) {
        Ok(bytes) => serde_json::from_slice(&bytes).map_err(|e| {
            Error::internal(format!("damaged write journal {}: {e}", path.display()))
        }),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => Ok(WriteJournal::default()),
        Err(source) => Err(Error::Io {
            doing: "reading",
            path,
            source,
        }),
    }
}

pub fn update_journal<T>(state_dir: &Path, f: impl FnOnce(&mut WriteJournal) -> T) -> Result<T> {
    let _lock = lock_file(state_dir, JOURNAL_LOCK)?;
    let mut j = load_journal(state_dir)?;
    let res = f(&mut j);
    let bytes = serde_json::to_vec_pretty(&j)
        .map_err(|e| Error::internal(format!("encoding journal: {e}")))?;

    let path = state_dir.join(JOURNAL_FILE);
    let mut staged = tempfile::NamedTempFile::new_in(state_dir).map_err(|source| Error::Io {
        doing: "creating temp",
        path: path.clone(),
        source,
    })?;
    use std::io::Write as _;
    staged.write_all(&bytes).map_err(|source| Error::Io {
        doing: "writing",
        path: path.clone(),
        source,
    })?;
    staged.as_file().sync_all().map_err(|source| Error::Io {
        doing: "syncing",
        path: path.clone(),
        source,
    })?;
    staged.persist(&path).map_err(|e| Error::Io {
        doing: "persisting",
        path,
        source: e.error,
    })?;
    Ok(res)
}
