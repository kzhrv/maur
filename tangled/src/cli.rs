use std::path::PathBuf;

use clap::{Args, Parser, Subcommand, ValueEnum};

pub const DEFAULT_APPVIEW: &str = "https://api.tangled.org";
pub const DEFAULT_KNOT: &str = "knot1.tangled.sh";
pub const DEFAULT_PLC: &str = "https://plc.directory";

#[derive(Debug, Parser)]
#[command(
    name = "maur-tangled",
    version,
    about = "Tangled / AT Protocol companion bridge for maur (maur.tangled/v1)"
)]
pub struct Cli {
    /// Acting AT Protocol handle or DID.
    #[arg(long = "account", alias = "user", global = true, env = "MAUR_TANGLED_USER")]
    pub account: Option<String>,

    /// Tangled appview URL (Bobbin).
    #[arg(
        long,
        global = true,
        default_value = DEFAULT_APPVIEW,
        env = "MAUR_TANGLED_APPVIEW"
    )]
    pub appview: String,

    /// Default Tangled knot host.
    #[arg(
        long,
        global = true,
        default_value = DEFAULT_KNOT,
        env = "MAUR_TANGLED_KNOT"
    )]
    pub knot: String,

    /// AT Protocol PLC directory URL.
    #[arg(
        long,
        global = true,
        default_value = DEFAULT_PLC,
        env = "MAUR_TANGLED_PLC"
    )]
    pub plc: String,

    /// Isolated state directory for Tangled sessions and journals.
    #[arg(long, global = true, env = "MAUR_TANGLED_STATE_DIR")]
    pub state_dir: Option<PathBuf>,

    #[command(subcommand)]
    pub command: Command,
}

#[derive(Debug, Subcommand)]
pub enum Command {
    /// Manage AT Protocol accounts for maur's Tangled integration.
    Auth {
        #[command(subcommand)]
        command: AuthCommand,
    },

    /// Mint a single short-lived knot-scoped push/fetch JWT for sealed-memfd handoff.
    PushToken(PushTokenArgs),

    /// Git credential helper protocol (`username=x-tangled-token`).
    GitCredential(GitCredentialArgs),

    /// Search Tangled repositories via authenticated Bobbin code search.
    Search(SearchArgs),

    /// Authoritatively resolve a Tangled repo ref via DID doc, knot manifest, PDS claim & refs.
    Resolve(ResolveArgs),

    /// Fetch a raw file blob directly from an authoritative knot at an explicit commit/ref.
    Blob(BlobArgs),

    /// Idempotently star a Tangled repository on the acting user's PDS.
    Vote(VoteArgs),

    /// Remove all star records for a Tangled repository on the acting user's PDS.
    Unvote(UnvoteArgs),

    /// Resolve, list, post, or set up canonical native Tangled package feedback threads.
    Feedback {
        #[command(subcommand)]
        command: FeedbackCommand,
    },

    /// Manage Tangled repositories (`create`).
    Repo {
        #[command(subcommand)]
        command: RepoCommand,
    },
}

#[derive(Debug, Clone, Copy, ValueEnum)]
pub enum ScopeMode {
    Grouped,
    Transition,
}

#[derive(Debug, Subcommand)]
pub enum AuthCommand {
    /// Log in to an AT Protocol account via OAuth loopback or app-password.
    Login(LoginArgs),
    /// Show stored accounts and optionally validate sessions against PDS.
    Status(StatusArgs),
    /// Switch the default acting account.
    Switch {
        /// Handle or DID of a stored account.
        account: String,
    },
    /// Remove stored session(s).
    Logout(LogoutArgs),
}

#[derive(Debug, Args)]
pub struct LoginArgs {
    /// AT Protocol handle or DID.
    pub handle: String,
    /// Use app-password login instead of OAuth loopback (prompts on TTY or reads stdin).
    #[arg(long)]
    pub password: bool,
    /// Optional 2FA code for password login.
    #[arg(long)]
    pub auth_factor: Option<String>,
    /// Do not automatically open a browser during OAuth loopback.
    #[arg(long)]
    pub no_browser: bool,
    /// OAuth scope style (`grouped` least-privilege or `transition` generic fallback).
    #[arg(long, value_enum, default_value_t = ScopeMode::Grouped)]
    pub scope_mode: ScopeMode,
    /// Optional hosted OAuth client metadata URL (default: loopback client).
    #[arg(long)]
    pub oauth_client_id: Option<String>,
    /// Keep current default account unchanged.
    #[arg(long)]
    pub no_switch: bool,
}

#[derive(Debug, Args)]
pub struct StatusArgs {
    /// Skip live PDS session validation checks.
    #[arg(long)]
    pub offline: bool,
}

#[derive(Debug, Args)]
pub struct LogoutArgs {
    /// Specific handle or DID to log out.
    pub account: Option<String>,
    /// Log out all stored accounts.
    #[arg(long)]
    pub all: bool,
}

#[derive(Debug, Args)]
pub struct PushTokenArgs {
    /// Target knot host (e.g. `knot1.tangled.sh`).
    #[arg(long)]
    pub knot: String,
    /// Token lifetime in seconds (1..=300, default 240).
    #[arg(long, default_value_t = 240)]
    pub expires_in: u64,
    /// Mint a strictly read-only fetch token (`org.tangled.git.uploadPack`) that cannot push.
    #[arg(long)]
    pub read_only: bool,
}

#[derive(Debug, Clone, Copy, ValueEnum)]
pub enum GitCredOp {
    Get,
    Store,
    Erase,
}

#[derive(Debug, Args)]
pub struct GitCredentialArgs {
    pub op: GitCredOp,
}

#[derive(Debug, Args)]
pub struct SearchArgs {
    /// Zoekt query string(s) (repeatable; multiple --query values run concurrently and merge hits).
    #[arg(long, required = true)]
    pub query: Vec<String>,
    /// Optional repo DID scope (`meta.did:<did>`).
    #[arg(long)]
    pub repo: Option<String>,
    /// Per-page limit (clamped to 1..=100).
    #[arg(long, default_value_t = 100)]
    pub limit: usize,
    /// Maximum pages to follow.
    #[arg(long, default_value_t = 10)]
    pub max_pages: usize,
    /// Overall wall-clock timeout across all pages in seconds.
    #[arg(long, default_value_t = 20)]
    pub timeout_secs: u64,
    /// Optional starting cursor.
    #[arg(long)]
    pub cursor: Option<String>,
    /// Optional explicit fallback query if the primary alternation query fails with 400.
    #[arg(long)]
    pub fallback_query: Vec<String>,
}

#[derive(Debug, Args)]
pub struct ResolveArgs {
    /// Tangled reference (`did:plc:...`, `owner/slug`, `owner/slug//dir@ref`, or URL).
    pub target: String,
    /// Explicit git branch, tag, or commit SHA override.
    #[arg(long = "ref")]
    pub git_ref: Option<String>,
    /// Explicit package subdirectory override.
    #[arg(long)]
    pub dir: Option<String>,
    /// Skip best-effort Bobbin star count lookup.
    #[arg(long)]
    pub no_stars: bool,
}

#[derive(Debug, Args)]
pub struct BlobArgs {
    /// Authoritative knot base URL (e.g. `https://knot1.tangled.sh`).
    #[arg(long)]
    pub knot_url: String,
    /// Repository DID (`did:plc:...`).
    #[arg(long)]
    pub repo_did: String,
    /// Git commit SHA, branch, or tag.
    #[arg(long)]
    pub commit: String,
    /// Repository-relative file path (e.g. `PKGBUILD`, `ndppd/.SRCINFO`).
    #[arg(long)]
    pub path: String,
    /// Maximum allowed blob size in bytes (default 1 MiB).
    #[arg(long, default_value_t = 1_048_576)]
    pub max_bytes: usize,
    /// Write exact raw bytes directly to stdout instead of JSON envelope.
    #[arg(long)]
    pub raw: bool,
}

#[derive(Debug, Args)]
pub struct VoteArgs {
    /// Repository DID (`did:plc:...`).
    pub repo_did: String,
    /// Trim duplicate star records for this repo if >1 exist on the acting user's PDS.
    #[arg(long)]
    pub dedup: bool,
}

#[derive(Debug, Args)]
pub struct UnvoteArgs {
    /// Repository DID (`did:plc:...`).
    pub repo_did: String,
}

#[derive(Debug, Subcommand)]
pub enum FeedbackCommand {
    /// Validate canonical feedback AT-URI (or return non-authoritative hints).
    Resolve(FeedbackResolveArgs),
    /// List comments on a canonical feedback ticket.
    List(FeedbackListArgs),
    /// Post a comment (or 1-level reply) to a canonical feedback ticket.
    Post(FeedbackPostArgs),
    /// Create or adopt a canonical `package-feedback` issue on the origin knot.
    Setup(FeedbackSetupArgs),
}

#[derive(Debug, Args)]
pub struct FeedbackResolveArgs {
    #[arg(long)]
    pub repo_did: String,
    #[arg(long)]
    pub knot_url: String,
    #[arg(long)]
    pub uri: Option<String>,
    #[arg(long)]
    pub hints: bool,
}

#[derive(Debug, Args)]
pub struct FeedbackListArgs {
    #[arg(long)]
    pub repo_did: String,
    #[arg(long)]
    pub knot_url: String,
    #[arg(long)]
    pub rkey: String,
    #[arg(long, default_value_t = 50)]
    pub limit: usize,
    #[arg(long)]
    pub cursor: Option<String>,
}

#[derive(Debug, Args)]
pub struct FeedbackPostArgs {
    #[arg(long)]
    pub repo_did: String,
    #[arg(long)]
    pub knot_url: String,
    #[arg(long)]
    pub rkey: String,
    /// Read comment markdown body from stdin.
    #[arg(long)]
    pub body_stdin: bool,
    /// Inline comment markdown body (alternative to `--body-stdin`).
    #[arg(long)]
    pub body: Option<String>,
    /// Optional parent comment rkey for 1-level reply.
    #[arg(long)]
    pub reply: Option<String>,
    /// Check journal.json + recent comments before posting to avoid duplicates after MaybeWritten.
    #[arg(long)]
    pub resume: bool,
}

#[derive(Debug, Args)]
pub struct FeedbackSetupArgs {
    #[arg(long)]
    pub repo_did: String,
    #[arg(long)]
    pub knot_url: String,
    #[arg(long, default_value = "package-feedback")]
    pub title: String,
    /// Adopt an existing ticket rkey or AT-URI on `repo_did`.
    #[arg(long)]
    pub ticket: Option<String>,
    /// Resume a prior interrupted/MaybeWritten setup recorded in journal.json.
    #[arg(long)]
    pub resume: bool,
}

#[derive(Debug, Subcommand)]
pub enum RepoCommand {
    /// Create a new Tangled repository on a knot and declare it on the acting user's PDS.
    Create(RepoCreateArgs),
}

#[derive(Debug, Args)]
pub struct RepoCreateArgs {
    /// Repository slug name.
    #[arg(long)]
    pub name: String,
    /// Target knot host (defaults to `--knot`).
    #[arg(long)]
    pub knot: Option<String>,
    /// Default git branch name.
    #[arg(long, default_value = "main")]
    pub default_branch: String,
    /// Optional short repository description (<= 140 chars).
    #[arg(long)]
    pub description: Option<String>,
    /// Create as a private repository.
    #[arg(long)]
    pub private: bool,
}
