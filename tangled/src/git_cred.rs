use std::future::Future;
use std::io::{self, BufRead, Write};
use std::time::UNIX_EPOCH;

use secrecy::{ExposeSecret as _, SecretString};

use crate::cli::GitCredOp;
use crate::error::{Error, Result};

pub const USERNAME: &str = "x-tangled-token";

#[derive(Debug, Default, PartialEq, Eq)]
pub struct CredRequest {
    pub protocol: String,
    pub host: String,
    pub username: Option<String>,
}

impl CredRequest {
    pub fn parse(input: impl BufRead) -> Result<Self> {
        let mut req = Self::default();
        for line in input.lines() {
            let line = line.map_err(|e| Error::internal(format!("reading git-credential: {e}")))?;
            if line.is_empty() {
                break;
            }
            let (key, value) = line
                .split_once('=')
                .ok_or_else(|| Error::invalid(format!("malformed credential line {line:?}")))?;
            match key {
                "protocol" => req.protocol = value.to_owned(),
                "host" => req.host = value.to_owned(),
                "username" => req.username = Some(value.to_owned()),
                _ => {}
            }
        }
        Ok(req)
    }

    /// Returns the target knot host iff the request is over `https` (or loopback `http`)
    /// and the username is unset, empty, or `x-tangled-token`.
    pub fn target_knot(&self) -> Option<&str> {
        let secure = match self.protocol.as_str() {
            "https" => true,
            "http" => is_loopback(&self.host),
            _ => false,
        };
        let user_ok = self
            .username
            .as_deref()
            .is_none_or(|u| u.is_empty() || u == USERNAME);
        (secure && user_ok && !self.host.is_empty()).then_some(self.host.as_str())
    }
}

pub fn is_loopback(host: &str) -> bool {
    let name = match host.rsplit_once(':') {
        Some((name, port)) if !port.is_empty() && port.bytes().all(|b| b.is_ascii_digit()) => name,
        _ => host,
    };
    matches!(name, "localhost" | "127.0.0.1" | "[::1]")
}

#[derive(Debug)]
pub enum CredReply {
    Silent,
    Credential {
        token: SecretString,
        expires_at_utc: Option<u64>,
    },
    Quit,
}

impl CredReply {
    pub fn write(&self, mut out: impl Write) -> io::Result<()> {
        match self {
            Self::Silent => Ok(()),
            Self::Credential {
                token,
                expires_at_utc,
            } => {
                writeln!(out, "username={USERNAME}")?;
                writeln!(out, "password={}", token.expose_secret())?;
                if let Some(secs) = expires_at_utc {
                    writeln!(out, "password_expiry_utc={secs}")?;
                }
                Ok(())
            }
            Self::Quit => writeln!(out, "quit=1"),
        }
    }
}

pub async fn run_git_credential<F, Fut>(
    op: GitCredOp,
    input: impl BufRead,
    mut out: impl Write,
    mut err_out: impl Write,
    mint: F,
) -> Result<()>
where
    F: FnOnce(String) -> Fut,
    Fut: Future<Output = Result<(SecretString, Option<u64>)>>,
{
    // Always drain up to blank line / EOF for store and erase.
    let req = CredRequest::parse(input)?;
    if !matches!(op, GitCredOp::Get) {
        return Ok(());
    }

    let Some(host) = req.target_knot() else {
        return Ok(());
    };

    let reply = match mint(host.to_owned()).await {
        Ok((token, expires_at_utc)) => CredReply::Credential {
            token,
            expires_at_utc,
        },
        Err(err) => {
            // Emit `quit=1` on ANY mint failure (auth refusal, expired session,
            // or transient PDS error) so Git stops cleanly instead of falling
            // back to a hanging interactive password prompt.
            let _ = writeln!(err_out, "maur-tangled: {err}");
            if let Some(hint) = err.hint() {
                let _ = writeln!(err_out, "hint: {hint}");
            }
            CredReply::Quit
        }
    };

    reply
        .write(&mut out)
        .map_err(|e| Error::internal(format!("writing git-credential reply: {e}")))
}

pub fn token_expiry_secs(token: &tangled::current::ServiceAuthToken) -> Option<u64> {
    token
        .expires
        .and_then(|e| e.duration_since(UNIX_EPOCH).ok())
        .map(|d| d.as_secs())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn accepts_https_and_loopback_http_only() {
        let https = CredRequest::parse("protocol=https\nhost=knot1.tangled.sh\n\n".as_bytes()).unwrap();
        assert_eq!(https.target_knot(), Some("knot1.tangled.sh"));

        let loopback = CredRequest::parse("protocol=http\nhost=127.0.0.1:8080\n".as_bytes()).unwrap();
        assert_eq!(loopback.target_knot(), Some("127.0.0.1:8080"));

        let remote_http = CredRequest::parse("protocol=http\nhost=knot1.tangled.sh\n".as_bytes()).unwrap();
        assert_eq!(remote_http.target_knot(), None);

        let other_user = CredRequest::parse(
            "protocol=https\nhost=knot1.tangled.sh\nusername=octocat\n".as_bytes(),
        )
        .unwrap();
        assert_eq!(other_user.target_knot(), None);

        let explicit_user = CredRequest::parse(
            "protocol=https\nhost=knot1.tangled.sh\nusername=x-tangled-token\n".as_bytes(),
        )
        .unwrap();
        assert_eq!(explicit_user.target_knot(), Some("knot1.tangled.sh"));
    }

    #[tokio::test]
    async fn emits_quit_on_auth_refusal_and_credential_on_success() {
        let mut out = Vec::new();
        let mut err = Vec::new();
        run_git_credential(
            GitCredOp::Get,
            "protocol=https\nhost=knot1.tangled.sh\n\n".as_bytes(),
            &mut out,
            &mut err,
            |_| async { Err(Error::auth_with_hint("not logged in", "run login")) },
        )
        .await
        .unwrap();
        assert_eq!(String::from_utf8(out).unwrap(), "quit=1\n");
        assert!(String::from_utf8(err).unwrap().contains("not logged in"));

        let mut out2 = Vec::new();
        let mut err2 = Vec::new();
        run_git_credential(
            GitCredOp::Get,
            "protocol=https\nhost=knot1.tangled.sh\n\n".as_bytes(),
            &mut out2,
            &mut err2,
            |host| async move {
                assert_eq!(host, "knot1.tangled.sh");
                Ok((SecretString::from("jwt-secret".to_owned()), Some(1700000000)))
            },
        )
        .await
        .unwrap();
        assert_eq!(
            String::from_utf8(out2).unwrap(),
            "username=x-tangled-token\npassword=jwt-secret\npassword_expiry_utc=1700000000\n"
        );

        let mut out3 = Vec::new();
        let mut err3 = Vec::new();
        run_git_credential(
            GitCredOp::Get,
            "protocol=https\nhost=knot1.tangled.sh\n\n".as_bytes(),
            &mut out3,
            &mut err3,
            |_| async { Err(Error::transport("PDS unreachable")) },
        )
        .await
        .unwrap();
        assert_eq!(String::from_utf8(out3).unwrap(), "quit=1\n");
        assert!(String::from_utf8(err3).unwrap().contains("PDS unreachable"));
    }

    #[tokio::test]
    async fn store_and_erase_are_silent_noops() {
        let mut out = Vec::new();
        let mut err = Vec::new();
        run_git_credential(
            GitCredOp::Store,
            "protocol=https\nhost=knot1.tangled.sh\n\n".as_bytes(),
            &mut out,
            &mut err,
            |_| async { panic!("must not mint on store") },
        )
        .await
        .unwrap();
        assert!(out.is_empty());
    }
}
