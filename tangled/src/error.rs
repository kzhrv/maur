use std::path::PathBuf;

/// Deterministic exit codes aligned with `maur.tangled/v1`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(u8)]
pub enum ExitCode {
    Ok = 0,
    Generic = 1,
    InvalidInput = 2,
    AuthRequired = 3,
    NotFound = 4,
    ProvenanceFailed = 6,
    Forbidden = 7,
    MaybeWritten = 8,
}

impl ExitCode {
    pub fn as_i32(self) -> i32 {
        self as i32
    }
}

#[derive(Debug, thiserror::Error)]
pub enum Error {
    #[error("{message}")]
    InvalidInput {
        message: String,
        hint: Option<String>,
    },
    #[error("{message}")]
    AuthRequired {
        message: String,
        hint: Option<String>,
    },
    #[error("{message}")]
    NotFound {
        message: String,
        hint: Option<String>,
    },
    #[error("{message}")]
    ProvenanceFailed {
        message: String,
        hint: Option<String>,
    },
    #[error("{message}")]
    Forbidden {
        message: String,
        hint: Option<String>,
    },
    #[error("{message}")]
    MaybeWritten {
        message: String,
        hint: Option<String>,
    },
    #[error("{message}")]
    Transport {
        message: String,
        hint: Option<String>,
    },
    #[error("{doing} {}: {source}", path.display())]
    Io {
        doing: &'static str,
        path: PathBuf,
        #[source]
        source: std::io::Error,
    },
    #[error("{message}")]
    Internal {
        message: String,
        hint: Option<String>,
    },
}

pub type Result<T> = std::result::Result<T, Error>;

impl Error {
    pub fn invalid(message: impl Into<String>) -> Self {
        Self::InvalidInput {
            message: message.into(),
            hint: None,
        }
    }

    pub fn auth(message: impl Into<String>) -> Self {
        Self::AuthRequired {
            message: message.into(),
            hint: None,
        }
    }

    pub fn auth_with_hint(message: impl Into<String>, hint: impl Into<String>) -> Self {
        Self::AuthRequired {
            message: message.into(),
            hint: Some(hint.into()),
        }
    }

    pub fn not_found(message: impl Into<String>) -> Self {
        Self::NotFound {
            message: message.into(),
            hint: None,
        }
    }

    pub fn provenance(message: impl Into<String>) -> Self {
        Self::ProvenanceFailed {
            message: message.into(),
            hint: None,
        }
    }

    pub fn forbidden(message: impl Into<String>) -> Self {
        Self::Forbidden {
            message: message.into(),
            hint: None,
        }
    }

    pub fn transport(message: impl Into<String>) -> Self {
        Self::Transport {
            message: message.into(),
            hint: None,
        }
    }

    pub fn internal(message: impl Into<String>) -> Self {
        Self::Internal {
            message: message.into(),
            hint: None,
        }
    }

    pub fn exit_code(&self) -> ExitCode {
        match self {
            Self::InvalidInput { .. } => ExitCode::InvalidInput,
            Self::AuthRequired { .. } => ExitCode::AuthRequired,
            Self::NotFound { .. } => ExitCode::NotFound,
            Self::ProvenanceFailed { .. } => ExitCode::ProvenanceFailed,
            Self::Forbidden { .. } => ExitCode::Forbidden,
            Self::MaybeWritten { .. } => ExitCode::MaybeWritten,
            Self::Transport { .. } | Self::Io { .. } | Self::Internal { .. } => ExitCode::Generic,
        }
    }

    pub fn code_str(&self) -> &'static str {
        match self {
            Self::InvalidInput { .. } => "invalid_input",
            Self::AuthRequired { .. } => "auth_required",
            Self::NotFound { .. } => "not_found",
            Self::ProvenanceFailed { .. } => "provenance_failed",
            Self::Forbidden { .. } => "forbidden",
            Self::MaybeWritten { .. } => "maybe_written",
            Self::Transport { .. } => "transport",
            Self::Io { .. } | Self::Internal { .. } => "internal",
        }
    }

    pub fn hint(&self) -> Option<&str> {
        match self {
            Self::InvalidInput { hint, .. }
            | Self::AuthRequired { hint, .. }
            | Self::NotFound { hint, .. }
            | Self::ProvenanceFailed { hint, .. }
            | Self::Forbidden { hint, .. }
            | Self::MaybeWritten { hint, .. }
            | Self::Transport { hint, .. }
            | Self::Internal { hint, .. } => hint.as_deref(),
            Self::Io { .. } => None,
        }
    }

    pub fn from_sdk(err: tangled::Error) -> Self {
        match &err {
            tangled::Error::Unauthenticated => Self::auth_with_hint(
                "No active Tangled session",
                "Run `maur auth login <handle>` first.",
            ),
            tangled::Error::Auth { message, .. } => Self::auth_with_hint(
                format!("Authentication failed: {message}"),
                "Your session may have expired or been revoked; run `maur auth login <handle>`.",
            ),
            tangled::Error::Xrpc {
                status,
                error,
                message,
                ..
            } => {
                let detail = match message {
                    Some(m) if !m.is_empty() => format!("{error}: {m}"),
                    _ => error.clone(),
                };
                match *status {
                    http::StatusCode::UNAUTHORIZED => Self::auth_with_hint(
                        detail,
                        "Run `maur auth login <handle>` to refresh authentication.",
                    ),
                    http::StatusCode::FORBIDDEN => Self::forbidden(detail),
                    http::StatusCode::NOT_FOUND => Self::not_found(detail),
                    http::StatusCode::BAD_REQUEST => Self::invalid(detail),
                    _ if error == "ExpiredToken" || error == "InvalidToken" => {
                        Self::auth_with_hint(
                            detail,
                            "Run `maur auth login <handle>` to log in again.",
                        )
                    }
                    _ => Self::transport(format!("XRPC {status}: {detail}")),
                }
            }
            tangled::Error::MaybeWritten { .. } => Self::MaybeWritten {
                message: err.to_string(),
                hint: Some(
                    "The remote knot may have accepted the write before timing out; re-run with `--resume` to check and recover without duplicating."
                        .to_owned(),
                ),
            },
            tangled::Error::Transport { .. } => Self::transport(err.to_string()),
            _ => Self::internal(err.to_string()),
        }
    }
}
