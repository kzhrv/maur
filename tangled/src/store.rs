use std::collections::BTreeMap;
use std::fs::{File, OpenOptions};
use std::io::Write as _;
use std::path::{Path, PathBuf};

use futures::future::BoxFuture;
use secrecy::{ExposeSecret as _, SecretString};
use serde::{Deserialize, Serialize};

use crate::error::{Error, Result};
use crate::refs::clean_handle;

const ACCOUNTS_FILE: &str = "accounts.json";
const ACCOUNTS_LOCK: &str = "accounts.lock";
const SESSION_LOCK: &str = "session.lock";
const SECRETS_FILE: &str = "secrets.json";
const SECRETS_LOCK: &str = "secrets.lock";

/// Resolve the isolated default state directory (`$XDG_STATE_HOME/maur/tangled`
/// or `$HOME/.local/state/maur/tangled`).
pub fn default_state_dir() -> Result<PathBuf> {
    if let Ok(xdg) = std::env::var("XDG_STATE_HOME") {
        let trimmed = xdg.trim();
        if !trimmed.is_empty() {
            return Ok(PathBuf::from(trimmed).join("maur").join("tangled"));
        }
    }
    let home = std::env::var("HOME")
        .map_err(|_| Error::internal("neither XDG_STATE_HOME nor HOME is set"))?;
    Ok(PathBuf::from(home)
        .join(".local")
        .join("state")
        .join("maur")
        .join("tangled"))
}

fn io_err(doing: &'static str, path: &Path) -> impl FnOnce(std::io::Error) -> Error {
    let path = path.to_owned();
    move |source| Error::Io {
        doing,
        path,
        source,
    }
}

fn ensure_private_dir(dir: &Path) -> Result<()> {
    let existed = dir.exists();
    std::fs::create_dir_all(dir).map_err(io_err("creating", dir))?;
    #[cfg(unix)]
    if !existed {
        use std::os::unix::fs::PermissionsExt as _;
        let _ = std::fs::set_permissions(dir, std::fs::Permissions::from_mode(0o700));
    }
    Ok(())
}

pub fn lock_file(dir: &Path, name: &str) -> Result<File> {
    ensure_private_dir(dir)?;
    let path = dir.join(name);
    let file = OpenOptions::new()
        .create(true)
        .truncate(false)
        .write(true)
        .open(&path)
        .map_err(io_err("opening", &path))?;
    file.lock().map_err(io_err("locking", &path))?;
    Ok(file)
}

fn write_atomic(dir: &Path, name: &str, bytes: &[u8], private: bool) -> Result<()> {
    ensure_private_dir(dir)?;
    let path = dir.join(name);
    let mut staged = tempfile::NamedTempFile::new_in(dir).map_err(io_err("creating temp", &path))?;
    #[cfg(unix)]
    if private {
        use std::os::unix::fs::PermissionsExt as _;
        staged
            .as_file()
            .set_permissions(std::fs::Permissions::from_mode(0o600))
            .map_err(io_err("restricting permissions on", &path))?;
    }
    staged.write_all(bytes).map_err(io_err("writing", &path))?;
    staged
        .as_file()
        .sync_all()
        .map_err(io_err("syncing", &path))?;
    staged
        .persist(&path)
        .map_err(|e| io_err("persisting", &path)(e.error))?;
    #[cfg(unix)]
    if private {
        use std::os::unix::fs::PermissionsExt as _;
        std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o600))
            .map_err(io_err("restricting permissions on", &path))?;
    }
    Ok(())
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(tag = "method", rename_all = "lowercase")]
pub enum Method {
    Oauth {
        session_id: String,
        client_id: String,
        scope: String,
        #[serde(default, skip_serializing_if = "Option::is_none")]
        redirect_uri: Option<String>,
    },
    Password,
}

impl Method {
    pub fn as_str(&self) -> &'static str {
        match self {
            Self::Oauth { .. } => "oauth",
            Self::Password => "password",
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
pub struct StoredAccount {
    pub did: String,
    pub handle: String,
    pub pds: String,
    #[serde(flatten)]
    pub method: Method,
}

impl StoredAccount {
    pub fn matches(&self, query: &str) -> bool {
        let cleaned = clean_handle(query);
        self.did == cleaned || self.handle.eq_ignore_ascii_case(&cleaned)
    }

    pub fn secret_key(&self) -> String {
        match &self.method {
            Method::Oauth { session_id, .. } => format!("oauth:{}:{session_id}", self.did),
            Method::Password => format!("password:{}", self.did),
        }
    }
}

#[derive(Debug, Default, Clone, Serialize, Deserialize)]
pub struct Accounts {
    #[serde(default)]
    pub default: Option<String>,
    #[serde(default)]
    pub accounts: Vec<StoredAccount>,
}

impl Accounts {
    pub fn find(&self, query: &str) -> Option<&StoredAccount> {
        self.accounts.iter().find(|a| a.matches(query))
    }

    pub fn by_did(&self, did: &str) -> Option<&StoredAccount> {
        self.accounts.iter().find(|a| a.did == did)
    }

    pub fn default_account(&self) -> Option<&StoredAccount> {
        self.default.as_deref().and_then(|did| self.by_did(did))
    }

    pub fn known_list(&self) -> String {
        self.accounts
            .iter()
            .map(|a| format!("{} ({})", a.handle, a.did))
            .collect::<Vec<_>>()
            .join(", ")
    }

    pub fn upsert(&mut self, account: StoredAccount) -> Option<StoredAccount> {
        if let Some(existing) = self.accounts.iter_mut().find(|a| a.did == account.did) {
            Some(std::mem::replace(existing, account))
        } else {
            self.accounts.push(account);
            None
        }
    }

    pub fn remove(&mut self, did: &str) -> Option<StoredAccount> {
        let idx = self.accounts.iter().position(|a| a.did == did)?;
        let removed = self.accounts.remove(idx);
        if self.default.as_deref() == Some(did) {
            self.default = self.accounts.first().map(|a| a.did.clone());
        }
        Some(removed)
    }
}

pub fn load_accounts(state_dir: &Path) -> Result<Accounts> {
    let path = state_dir.join(ACCOUNTS_FILE);
    match std::fs::read(&path) {
        Ok(bytes) => serde_json::from_slice(&bytes).map_err(|e| {
            Error::internal(format!(
                "damaged accounts file {}: {e} (run `maur auth logout --all` to reset)",
                path.display()
            ))
        }),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => Ok(Accounts::default()),
        Err(e) => Err(io_err("reading", &path)(e)),
    }
}

pub fn update_accounts<T>(state_dir: &Path, f: impl FnOnce(&mut Accounts) -> T) -> Result<T> {
    let _lock = lock_file(state_dir, ACCOUNTS_LOCK)?;
    let mut accounts = load_accounts(state_dir)?;
    let res = f(&mut accounts);
    let bytes = serde_json::to_vec_pretty(&accounts)
        .map_err(|e| Error::internal(format!("encoding accounts: {e}")))?;
    write_atomic(state_dir, ACCOUNTS_FILE, &bytes, false)?;
    Ok(res)
}

pub fn lock_session(state_dir: &Path) -> Result<File> {
    lock_file(state_dir, SESSION_LOCK)
}

/// Locked `0600` JSON secret store implementing `tangled::auth::SessionStore`.
#[derive(Debug, Clone)]
pub struct SecretStore {
    dir: PathBuf,
}

impl SecretStore {
    pub fn new(dir: impl Into<PathBuf>) -> Self {
        Self { dir: dir.into() }
    }

    pub fn get_sync(&self, key: &str) -> Result<Option<SecretString>> {
        let _lock = lock_file(&self.dir, SECRETS_LOCK)?;
        let mut map = self.read_map()?;
        Ok(map.remove(key).map(SecretString::from))
    }

    pub fn set_sync(&self, key: &str, value: &str) -> Result<()> {
        let _lock = lock_file(&self.dir, SECRETS_LOCK)?;
        let mut map = self.read_map()?;
        map.insert(key.to_owned(), value.to_owned());
        self.write_map(&map)
    }

    pub fn delete_sync(&self, key: &str) -> Result<()> {
        let _lock = lock_file(&self.dir, SECRETS_LOCK)?;
        let mut map = self.read_map()?;
        if map.remove(key).is_some() {
            self.write_map(&map)?;
        }
        Ok(())
    }

    fn read_map(&self) -> Result<BTreeMap<String, String>> {
        let path = self.dir.join(SECRETS_FILE);
        match std::fs::read(&path) {
            Ok(bytes) => serde_json::from_slice(&bytes).map_err(|e| {
                Error::internal(format!("damaged secrets file {}: {e}", path.display()))
            }),
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => Ok(BTreeMap::new()),
            Err(e) => Err(io_err("reading", &path)(e)),
        }
    }

    fn write_map(&self, map: &BTreeMap<String, String>) -> Result<()> {
        let bytes = serde_json::to_vec_pretty(map)
            .map_err(|e| Error::internal(format!("encoding secrets: {e}")))?;
        write_atomic(&self.dir, SECRETS_FILE, &bytes, true)
    }
}

impl tangled::auth::SessionStore for SecretStore {
    fn get<'a>(
        &'a self,
        key: &'a str,
    ) -> BoxFuture<'a, std::result::Result<Option<String>, tangled::auth::StoreError>> {
        Box::pin(async move {
            self.get_sync(key)
                .map(|opt| opt.map(|s| s.expose_secret().to_owned()))
                .map_err(|e| e.to_string().into())
        })
    }

    fn set<'a>(
        &'a self,
        key: &'a str,
        value: String,
    ) -> BoxFuture<'a, std::result::Result<(), tangled::auth::StoreError>> {
        Box::pin(async move {
            self.set_sync(key, &value)
                .map_err(|e| e.to_string().into())
        })
    }

    fn delete<'a>(
        &'a self,
        key: &'a str,
    ) -> BoxFuture<'a, std::result::Result<(), tangled::auth::StoreError>> {
        Box::pin(async move { self.delete_sync(key).map_err(|e| e.to_string().into()) })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[cfg(unix)]
    #[test]
    fn secret_store_is_mode_0600_and_round_trips() {
        use std::os::unix::fs::PermissionsExt as _;

        let dir = tempfile::tempdir().unwrap();
        let store = SecretStore::new(dir.path());
        store.set_sync("k1", "super-secret").unwrap();

        let mode = std::fs::metadata(dir.path().join(SECRETS_FILE))
            .unwrap()
            .permissions()
            .mode();
        assert_eq!(mode & 0o777, 0o600);

        let val = store.get_sync("k1").unwrap().unwrap();
        assert_eq!(val.expose_secret(), "super-secret");

        store.delete_sync("k1").unwrap();
        assert!(store.get_sync("k1").unwrap().is_none());
    }

    #[test]
    fn accounts_store_upsert_and_remove() {
        let dir = tempfile::tempdir().unwrap();
        let acc = StoredAccount {
            did: "did:plc:alice123".into(),
            handle: "alice.test".into(),
            pds: "https://pds.test".into(),
            method: Method::Password,
        };
        update_accounts(dir.path(), |a| {
            a.upsert(acc.clone());
            a.default = Some(acc.did.clone());
        })
        .unwrap();

        let loaded = load_accounts(dir.path()).unwrap();
        assert_eq!(loaded.default.as_deref(), Some("did:plc:alice123"));
        assert!(loaded.find("@ALICE.TEST").is_some());

        update_accounts(dir.path(), |a| a.remove("did:plc:alice123")).unwrap();
        let after = load_accounts(dir.path()).unwrap();
        assert!(after.accounts.is_empty());
        assert!(after.default.is_none());
    }
}
