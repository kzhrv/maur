use std::io::{BufRead as _, IsTerminal as _, Write as _};
use std::path::Path;
use std::sync::Arc;
use std::time::{Duration, UNIX_EPOCH};

use secrecy::ExposeSecret as _;

use crate::cli::{AuthCommand, LoginArgs, LogoutArgs, ScopeMode, StatusArgs};
use crate::error::{Error, Result};
use crate::protocol::{
    AccountStatusEntry, AuthActionResponse, AuthStatusResponse, PushTokenResponse, SCHEMA_V1,
};
use crate::refs::clean_handle;
use crate::store::{
    Method, SecretStore, StoredAccount, load_accounts, lock_session, update_accounts,
};

pub const GROUPED_SCOPES: &str = "atproto \
    repo:org.tangled.feed.star \
    repo:org.tangled.repo.declaration \
    repo:org.tangled.graph.attestation \
    rpc?lxm=org.tangled.temp.search.searchCode\
&lxm=org.tangled.git.receivePack\
&lxm=org.tangled.git.uploadPack\
&lxm=org.tangled.git.getBranch\
&lxm=org.tangled.git.getBlob\
&lxm=org.tangled.repo.createRepo\
&lxm=org.tangled.repo.deleteRepo\
&lxm=com.atproto.repo.createRecord\
&lxm=com.atproto.repo.getRecord\
&lxm=com.atproto.repo.putRecord\
&lxm=com.atproto.repo.deleteRecord\
&aud=*";

pub const TRANSITION_SCOPES: &str = "atproto transition:generic";
const LOOPBACK_CLIENT_ID: &str = "loopback";
const RESTORE_REDIRECT: &str = "http://127.0.0.1/oauth/callback";
const LOGIN_TIMEOUT: Duration = Duration::from_secs(5 * 60);
const SEARCH_CODE_NSID: &str = "org.tangled.temp.search.searchCode";
pub const UPLOAD_PACK_NSID: &str = "org.tangled.git.uploadPack";
pub const RECEIVE_PACK_NSID: &str = "org.tangled.git.receivePack";

pub struct RuntimeCtx {
    pub appview: String,
    pub plc: String,
    pub state_dir: std::path::PathBuf,
    pub account: Option<String>,
}

impl RuntimeCtx {
    pub fn build_client(&self) -> Result<tangled::Tangled> {
        let builder = tangled::Tangled::builder()
            .appview(&self.appview)
            .map_err(Error::from_sdk)?;
        Ok(builder.build())
    }
}

pub struct OpenedSession {
    pub client: tangled::Tangled,
    pub account: StoredAccount,
}

fn oauth_config(
    plc: &str,
    store: SecretStore,
    client_id: &str,
    scope: &str,
    redirect_uri: Option<&str>,
) -> tangled::oauth::OAuthConfig {
    let redir = redirect_uri.unwrap_or(RESTORE_REDIRECT);
    let cfg = if client_id == LOOPBACK_CLIENT_ID {
        tangled::oauth::OAuthConfig::loopback(scope).redirect_uri(redir)
    } else {
        tangled::oauth::OAuthConfig::new(client_id, redir, scope).client_name("maur-tangled")
    };
    cfg.plc(plc.trim_end_matches('/'))
        .shared_store(Arc::new(store))
}

/// Read an optional per-clone pinned account from local git config (`maur.user`).
pub fn read_pinned_git_user() -> Option<String> {
    let out = std::process::Command::new("git")
        .args(["config", "--local", "--get", "maur.user"])
        .output()
        .ok()?;
    if !out.status.success() {
        return None;
    }
    let val = String::from_utf8(out.stdout).ok()?;
    let trimmed = val.trim();
    (!trimmed.is_empty()).then(|| trimmed.to_owned())
}

pub fn select_account(state_dir: &Path, requested: Option<&str>) -> Result<StoredAccount> {
    let pinned = if requested.is_none() {
        read_pinned_git_user()
    } else {
        None
    };
    select_account_with_pin(state_dir, requested, pinned.as_deref())
}

pub fn select_account_with_pin(
    state_dir: &Path,
    requested: Option<&str>,
    pinned: Option<&str>,
) -> Result<StoredAccount> {
    let all = load_accounts(state_dir)?;
    if all.accounts.is_empty() {
        return Err(Error::auth_with_hint(
            "No Tangled account is logged in",
            "Run `maur auth login <handle>` first.",
        ));
    }
    if let Some(user) = requested {
        return all.find(user).cloned().ok_or_else(|| {
            Error::auth_with_hint(
                format!(
                    "Account {user:?} is not logged in (known: {})",
                    all.known_list()
                ),
                format!("Run `maur auth login {user}` to add this account."),
            )
        });
    }
    if let Some(user) = pinned {
        return all.find(user).cloned().ok_or_else(|| {
            Error::auth_with_hint(
                format!(
                    "Local git config `maur.user` is pinned to {user:?}, which is not logged in (known: {})",
                    all.known_list()
                ),
                format!("Run `maur auth login {user}` or update `git config --local maur.user`."),
            )
        });
    }
    if let Some(acc) = all.default_account() {
        return Ok(acc.clone());
    }
    match all.accounts.as_slice() {
        [only] => Ok(only.clone()),
        _ => Err(Error::auth_with_hint(
            format!(
                "Multiple accounts are logged in ({}) and none is set as default",
                all.known_list()
            ),
            "Pass `--account <handle>` or run `maur auth switch <handle>`.",
        )),
    }
}

pub async fn open_account(ctx: &RuntimeCtx, account: StoredAccount) -> Result<OpenedSession> {
    let base = ctx.build_client()?;
    let store = SecretStore::new(&ctx.state_dir);
    let did = tangled::Did::new_owned(&account.did)
        .map_err(|_| Error::invalid(format!("stored DID {:?} is invalid", account.did)))?;

    match &account.method {
        Method::Password => {
            let client = base
                .with_session_store(store)
                .restore(&did)
                .await
                .map_err(Error::from_sdk)?
                .ok_or_else(|| {
                    Error::auth_with_hint(
                        format!("Saved password session for {} is missing", account.handle),
                        format!("Run `maur auth login {} --password` again.", account.handle),
                    )
                })?;
            Ok(OpenedSession { client, account })
        }
        Method::Oauth {
            session_id,
            client_id,
            scope,
            redirect_uri,
        } => {
            let flow = base
                .oauth(oauth_config(
                    &ctx.plc,
                    store,
                    client_id,
                    scope,
                    redirect_uri.as_deref(),
                ))
                .map_err(Error::from_sdk)?;
            let _lock = lock_session(&ctx.state_dir)?;
            let client = flow
                .restore(&did, session_id)
                .await
                .map_err(Error::from_sdk)?;
            Ok(OpenedSession { client, account })
        }
    }
}

pub async fn open_session(ctx: &RuntimeCtx) -> Result<OpenedSession> {
    let account = select_account(&ctx.state_dir, ctx.account.as_deref())?;
    open_account(ctx, account).await
}

/// Mint a short-lived `60s` Bobbin service-auth JWT strictly scoped to
/// `org.tangled.temp.search.searchCode` and `did:web:<appview-host>`.
pub async fn mint_search_token(
    client: &tangled::Tangled,
    appview_url: &str,
) -> Result<tangled::current::ServiceAuthToken> {
    let parsed = url::Url::parse(appview_url)
        .map_err(|e| Error::invalid(format!("invalid appview URL {appview_url:?}: {e}")))?;
    let host = parsed
        .host_str()
        .ok_or_else(|| Error::invalid(format!("appview URL has no host: {appview_url:?}")))?;
    let audience = tangled::did_web::from_host(host).map_err(Error::from_sdk)?;
    let method = tangled::Nsid::new_static(SEARCH_CODE_NSID)
        .map_err(|e| Error::internal(format!("invalid searchCode NSID: {e}")))?;
    client
        .current()
        .service_auth_token()
        .audience(audience)
        .method(method)
        .expires_in(Duration::from_secs(60))
        .send()
        .await
        .map_err(Error::from_sdk)
}

/// Mint a knot-scoped service-auth JWT (`aud = did:web:<knot_host>`, exact `lxm` NSID).
pub async fn mint_knot_service_token(
    client: &tangled::Tangled,
    knot_host: &str,
    lxm: &'static str,
    expires_in_secs: u64,
) -> Result<tangled::current::ServiceAuthToken> {
    let host = knot_host.trim();
    if host.is_empty() || host.contains('/') || host.bytes().any(|b| b <= 0x20) {
        return Err(Error::invalid(format!("invalid knot host {knot_host:?}")));
    }
    if expires_in_secs == 0 || expires_in_secs > 300 {
        return Err(Error::invalid(format!(
            "expires-in must be between 1 and 300 seconds, got {expires_in_secs}"
        )));
    }
    let audience = tangled::did_web::from_host(host).map_err(Error::from_sdk)?;
    let method = tangled::Nsid::new_static(lxm)
        .map_err(|e| Error::internal(format!("invalid lxm NSID {lxm:?}: {e}")))?;
    client
        .current()
        .service_auth_token()
        .audience(audience)
        .method(method)
        .expires_in(Duration::from_secs(expires_in_secs))
        .send()
        .await
        .map_err(Error::from_sdk)
}

/// Mint a knot-scoped push JWT (`org.tangled.git.receivePack`, default `240s`).
pub async fn mint_push_token(
    client: &tangled::Tangled,
    knot_host: &str,
    expires_in_secs: u64,
) -> Result<tangled::current::ServiceAuthToken> {
    let host = knot_host.trim();
    if host.is_empty() || host.contains('/') || host.bytes().any(|b| b <= 0x20) {
        return Err(Error::invalid(format!("invalid knot host {knot_host:?}")));
    }
    if expires_in_secs == 0 || expires_in_secs > 300 {
        return Err(Error::invalid(format!(
            "expires-in must be between 1 and 300 seconds, got {expires_in_secs}"
        )));
    }
    client
        .current()
        .push_token(host)
        .expires_in(Duration::from_secs(expires_in_secs))
        .send()
        .await
        .map_err(Error::from_sdk)
}

/// Mint a strictly read-only knot fetch JWT (`org.tangled.git.uploadPack`, default `240s`)
/// for sealed-`memfd` handoff into `maur`'s `fetchSandbox` (cannot push).
pub async fn mint_fetch_token(
    client: &tangled::Tangled,
    knot_host: &str,
    expires_in_secs: u64,
) -> Result<tangled::current::ServiceAuthToken> {
    mint_knot_service_token(client, knot_host, UPLOAD_PACK_NSID, expires_in_secs).await
}

pub async fn run_push_token(
    ctx: &RuntimeCtx,
    knot_host: &str,
    expires_in_secs: u64,
    read_only: bool,
) -> Result<PushTokenResponse> {
    let opened = open_session(ctx).await?;
    let token = if read_only {
        mint_fetch_token(&opened.client, knot_host, expires_in_secs).await?
    } else {
        mint_push_token(&opened.client, knot_host, expires_in_secs).await?
    };
    let expires_at_utc = token
        .expires
        .and_then(|t| t.duration_since(UNIX_EPOCH).ok())
        .map(|d| d.as_secs());
    Ok(PushTokenResponse {
        schema: SCHEMA_V1,
        ok: true,
        knot_host: knot_host.trim().to_owned(),
        username: crate::git_cred::USERNAME,
        token: token.token.expose_secret().to_owned(),
        expires_at_utc,
    })
}

/// Best-effort helper to mint a knot-scoped read token when a private repo returns 401/403/404.
/// Returns `Ok(None)` if no Tangled account is currently logged in (so public unauthenticated
/// callers never break or see misleading auth errors on genuinely missing public repos).
pub async fn try_mint_knot_read_token(
    ctx: &RuntimeCtx,
    knot_host: &str,
    lxm: &'static str,
) -> Option<secrecy::SecretString> {
    let opened = open_session(ctx).await.ok()?;
    let tok = mint_knot_service_token(&opened.client, knot_host, lxm, 60)
        .await
        .ok()?;
    Some(tok.token)
}

pub async fn run_auth(ctx: &RuntimeCtx, cmd: AuthCommand) -> Result<serde_json::Value> {
    match cmd {
        AuthCommand::Login(args) => {
            let acc = login(ctx, args).await?;
            Ok(serde_json::to_value(AuthActionResponse {
                schema: SCHEMA_V1,
                ok: true,
                action: "login".into(),
                did: Some(acc.did),
                handle: Some(acc.handle),
            })
            .map_err(|e| Error::internal(e.to_string()))?)
        }
        AuthCommand::Status(args) => {
            let resp = status(ctx, args).await?;
            Ok(serde_json::to_value(resp).map_err(|e| Error::internal(e.to_string()))?)
        }
        AuthCommand::Switch { account } => {
            let switched = switch(ctx, &account)?;
            Ok(serde_json::to_value(AuthActionResponse {
                schema: SCHEMA_V1,
                ok: true,
                action: "switch".into(),
                did: Some(switched.did),
                handle: Some(switched.handle),
            })
            .map_err(|e| Error::internal(e.to_string()))?)
        }
        AuthCommand::Logout(args) => {
            let resp = logout(ctx, args).await?;
            Ok(serde_json::to_value(resp).map_err(|e| Error::internal(e.to_string()))?)
        }
    }
}

async fn login(ctx: &RuntimeCtx, args: LoginArgs) -> Result<StoredAccount> {
    let handle_in = clean_handle(&args.handle);
    if handle_in.is_empty() {
        return Err(Error::invalid("handle must not be empty"));
    }
    if handle_in.contains('@') {
        return Err(Error::invalid(format!(
            "{:?} looks like an email address; pass an AT Protocol handle or DID",
            args.handle
        )));
    }

    let base = ctx.build_client()?;
    let resolver = base.resolver();
    let did = resolver
        .resolve_user_fresh(&handle_in)
        .await
        .map_err(Error::from_sdk)?;
    let doc = resolver
        .lookup_user_fresh(&did)
        .await
        .map_err(Error::from_sdk)?;
    let store = SecretStore::new(&ctx.state_dir);

    let account = if args.password {
        let password = read_password(&doc.handle)?;
        let mut req = base
            .with_session_store(store.clone())
            .login(doc.did.as_str(), password)
            .pds(doc.pds.clone());
        if let Some(code) = args.auth_factor {
            req = req.auth_factor(code);
        }
        let client = req.send().await.map_err(Error::from_sdk)?;
        let Some(tangled::auth::Session::Password(session)) = client.session() else {
            return Err(Error::auth("PDS did not establish a password session"));
        };
        StoredAccount {
            did: session.did.to_string(),
            handle: session.handle,
            pds: session.pds,
            method: Method::Password,
        }
    } else {
        let client_id = args
            .oauth_client_id
            .unwrap_or_else(|| LOOPBACK_CLIENT_ID.to_owned());
        let scope = match args.scope_mode {
            ScopeMode::Grouped => GROUPED_SCOPES.to_owned(),
            ScopeMode::Transition => TRANSITION_SCOPES.to_owned(),
        };
        let flow = base
            .oauth(oauth_config(&ctx.plc, store.clone(), &client_id, &scope, None))
            .map_err(Error::from_sdk)?;
        let open_browser = !args.no_browser && std::io::stderr().is_terminal();
        let paste_mode =
            !open_browser && std::io::stdin().is_terminal() && std::io::stderr().is_terminal();

        let display_handle = doc.handle.clone();
        let loopback = flow.loopback(doc.did.as_str()).timeout(LOGIN_TIMEOUT);
        let client = if paste_mode {
            loopback
                .on_url(move |url| {
                    let _ = writeln!(
                        std::io::stderr(),
                        "Open this URL in a browser to log in as {display_handle}:\n  {url}\n\
                         Then paste the full 127.0.0.1 callback URL here:"
                    );
                })
                .pasted(read_pasted_callback())
                .send()
                .await
                .map_err(Error::from_sdk)?
        } else {
            loopback
                .on_url(move |url| {
                    if open_browser && open::that(url).is_err() {
                        let _ = writeln!(
                            std::io::stderr(),
                            "warning: could not launch browser automatically"
                        );
                    }
                    let _ = writeln!(
                        std::io::stderr(),
                        "Open this URL in a browser to log in as {display_handle}:\n  {url}"
                    );
                })
                .send()
                .await
                .map_err(Error::from_sdk)?
        };

        let authed_did = client
            .did()
            .cloned()
            .ok_or_else(|| Error::auth("OAuth login completed without an account DID"))?;
        if authed_did != doc.did {
            return Err(Error::auth(format!(
                "logged in as {authed_did}, but requested {}",
                doc.did
            )));
        }
        let Some(tangled::auth::Session::OAuth(session)) = client.session() else {
            return Err(Error::auth("OAuth flow did not produce an OAuth session"));
        };
        let session_id = session.data.read().await.session_id.to_string();
        let redirect_uri = session
            .registry
            .client_data
            .config
            .redirect_uris
            .first()
            .map(|u| u.as_str().to_owned());
        let pds = client.current().pds().await.map_err(Error::from_sdk)?;
        StoredAccount {
            did: authed_did.to_string(),
            handle: doc.handle,
            pds,
            method: Method::Oauth {
                session_id,
                client_id,
                scope,
                redirect_uri,
            },
        }
    };

    let make_default = !args.no_switch;
    let previous = update_accounts(&ctx.state_dir, |all| {
        let prev = all.upsert(account.clone());
        if make_default || all.default_account().is_none() {
            all.default = Some(account.did.clone());
        }
        prev
    })?;
    if let Some(prev) = previous
        && prev.secret_key() != account.secret_key()
    {
        let _ = store.delete_sync(&prev.secret_key());
    }
    Ok(account)
}

fn read_password(handle: &str) -> Result<String> {
    if std::io::stdin().is_terminal() {
        rpassword::prompt_password(format!("App password for {handle}: "))
            .map_err(|e| Error::internal(format!("reading password from TTY: {e}")))
    } else {
        let mut line = String::new();
        std::io::stdin()
            .lock()
            .read_line(&mut line)
            .map_err(|e| Error::internal(format!("reading password from stdin: {e}")))?;
        let trimmed = line.trim_end_matches(&['\r', '\n'][..]).to_owned();
        if trimmed.is_empty() {
            return Err(Error::invalid("empty password supplied on stdin"));
        }
        Ok(trimmed)
    }
}

async fn read_pasted_callback() -> Option<
    std::result::Result<
        tangled::oauth::jacquard_oauth::types::CallbackParams,
        tangled::oauth::CallbackError,
    >,
> {
    let (tx, mut rx) = tokio::sync::mpsc::unbounded_channel();
    std::thread::spawn(move || {
        for line in std::io::stdin().lock().lines() {
            let Ok(line) = line else { break };
            if tx.send(line).is_err() {
                break;
            }
        }
    });
    while let Some(line) = rx.recv().await {
        match tangled::oauth::pasted_callback(&line) {
            Ok(params) => return Some(Ok(params)),
            Err(e @ tangled::oauth::CallbackError::Denied { .. }) => return Some(Err(e)),
            Err(tangled::oauth::CallbackError::Empty) => {}
            Err(e) => {
                let _ = writeln!(std::io::stderr(), "invalid callback URL ({e}); try again:");
            }
        }
    }
    None
}

async fn status(ctx: &RuntimeCtx, args: StatusArgs) -> Result<AuthStatusResponse> {
    let all = load_accounts(&ctx.state_dir)?;
    let mut entries = Vec::with_capacity(all.accounts.len());
    for acc in all.accounts {
        let is_default = all.default.as_deref() == Some(acc.did.as_str());
        let (valid, status_str, handle) = if args.offline {
            (None, None, acc.handle.clone())
        } else {
            match open_account(ctx, acc.clone()).await {
                Ok(opened) => match opened.client.current().user().await {
                    Ok(info) if info.active == Some(false) => {
                        (Some(false), Some("deactivated".into()), info.handle)
                    }
                    Ok(info) => (Some(true), Some("valid".into()), info.handle),
                    Err(err) => (Some(false), Some(err.to_string()), acc.handle.clone()),
                },
                Err(err) => (Some(false), Some(err.to_string()), acc.handle.clone()),
            }
        };
        entries.push(AccountStatusEntry {
            did: acc.did,
            handle,
            pds: acc.pds,
            method: acc.method.as_str().to_owned(),
            default: is_default,
            valid,
            status: status_str,
        });
    }
    Ok(AuthStatusResponse {
        schema: SCHEMA_V1,
        ok: true,
        state_dir: ctx.state_dir.display().to_string(),
        default_did: all.default,
        accounts: entries,
    })
}

fn switch(ctx: &RuntimeCtx, target: &str) -> Result<StoredAccount> {
    let all = load_accounts(&ctx.state_dir)?;
    let acc = all.find(target).cloned().ok_or_else(|| {
        Error::auth_with_hint(
            format!("Account {target:?} not found (known: {})", all.known_list()),
            format!("Run `maur auth login {target}` first."),
        )
    })?;
    update_accounts(&ctx.state_dir, |a| {
        a.default = Some(acc.did.clone());
    })?;
    Ok(acc)
}

async fn logout(ctx: &RuntimeCtx, args: LogoutArgs) -> Result<AuthActionResponse> {
    let store = SecretStore::new(&ctx.state_dir);
    if args.all {
        let all = load_accounts(&ctx.state_dir)?;
        for acc in &all.accounts {
            if let Ok(opened) = open_account(ctx, acc.clone()).await {
                let _ = opened.client.logout().await;
            }
            let _ = store.delete_sync(&acc.secret_key());
        }
        update_accounts(&ctx.state_dir, |a| {
            a.accounts.clear();
            a.default = None;
        })?;
        return Ok(AuthActionResponse {
            schema: SCHEMA_V1,
            ok: true,
            action: "logout_all".into(),
            did: None,
            handle: None,
        });
    }

    let target = args.account.as_deref().or(ctx.account.as_deref());
    let acc = select_account(&ctx.state_dir, target)?;
    if let Ok(opened) = open_account(ctx, acc.clone()).await {
        let _ = opened.client.logout().await;
    }
    let _ = store.delete_sync(&acc.secret_key());
    update_accounts(&ctx.state_dir, |a| {
        a.remove(&acc.did);
    })?;
    Ok(AuthActionResponse {
        schema: SCHEMA_V1,
        ok: true,
        action: "logout".into(),
        did: Some(acc.did),
        handle: Some(acc.handle),
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn loopback_restore_preserves_redirect_port_in_client_id() {
        let dir = tempfile::tempdir().unwrap();
        let store = SecretStore::new(dir.path());
        let base = tangled::Tangled::builder().build();
        let redir = "http://127.0.0.1:41235/oauth/callback";
        let flow = base
            .oauth(oauth_config(
                crate::cli::DEFAULT_PLC,
                store,
                LOOPBACK_CLIENT_ID,
                GROUPED_SCOPES,
                Some(redir),
            ))
            .unwrap();
        let cid = flow.client().registry.client_data.config.client_id.as_str();
        assert!(
            cid.contains("41235"),
            "expected loopback client_id to preserve ephemeral port, got {cid}"
        );
        assert_eq!(
            flow.client().registry.client_data.config.redirect_uris[0].as_str(),
            redir
        );
    }

    #[test]
    fn oauth_method_serde_backward_compatible() {
        let legacy = r#"{"method":"oauth","session_id":"s1","client_id":"loopback","scope":"atproto"}"#;
        let parsed: Method = serde_json::from_str(legacy).unwrap();
        assert_eq!(
            parsed,
            Method::Oauth {
                session_id: "s1".into(),
                client_id: "loopback".into(),
                scope: "atproto".into(),
                redirect_uri: None,
            }
        );
    }
}
