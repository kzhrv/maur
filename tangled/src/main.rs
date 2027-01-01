use std::io::{self, Read as _, Write as _};
use std::process::ExitCode as StdExitCode;
use std::time::Duration;

use clap::Parser as _;

use maur_tangled::auth::{
    RuntimeCtx, mint_push_token, mint_search_token, open_session, run_auth, run_push_token,
    try_mint_knot_read_token,
};
use maur_tangled::blob::{build_blob_response, fetch_blob_bytes_with_auth};
use maur_tangled::cli::{Cli, Command, FeedbackCommand, RepoCommand};
use maur_tangled::error::{Error, Result};
use maur_tangled::feedback::{
    SdkFeedbackBackend, execute_feedback_post, execute_feedback_setup, list_feedback_comments,
    resolve_feedback_thread,
};
use maur_tangled::git_cred::{run_git_credential, token_expiry_secs};
use maur_tangled::protocol::ErrorResponse;
use maur_tangled::repo::run_repo_create;
use maur_tangled::resolve::{ResolveConfig, resolve_repo_with_auth};
use maur_tangled::search::{SearchOpts, build_http_client, search_many_with_token_provider};
use maur_tangled::store::default_state_dir;
use maur_tangled::vote::{SdkStarBackend, execute_unvote, execute_vote};

#[tokio::main]
async fn main() -> StdExitCode {
    tracing_subscriber::fmt()
        .with_writer(io::stderr)
        .with_env_filter(tracing_subscriber::EnvFilter::from_default_env())
        .init();

    let cli = Cli::parse();
    let is_git_cred = matches!(cli.command, Command::GitCredential(_));

    match dispatch(cli).await {
        Ok(()) => StdExitCode::SUCCESS,
        Err(err) => {
            if is_git_cred {
                let _ = writeln!(io::stderr(), "maur-tangled: {err}");
            } else {
                let envelope = ErrorResponse::from_error(&err);
                if let Ok(json) = serde_json::to_string_pretty(&envelope) {
                    let _ = writeln!(io::stdout(), "{json}");
                }
            }
            StdExitCode::from(err.exit_code().as_i32() as u8)
        }
    }
}

async fn dispatch(cli: Cli) -> Result<()> {
    let state_dir = match cli.state_dir {
        Some(dir) => dir,
        None => default_state_dir()?,
    };
    let ctx = RuntimeCtx {
        appview: cli.appview,
        plc: cli.plc,
        state_dir,
        account: cli.account,
    };

    match cli.command {
        Command::Auth { command } => {
            let value = run_auth(&ctx, command).await?;
            write_json(&value)
        }
        Command::PushToken(args) => {
            let resp = run_push_token(&ctx, &args.knot, args.expires_in, args.read_only).await?;
            write_json(&resp)
        }
        Command::GitCredential(args) => {
            let stdin = io::stdin();
            let stdout = io::stdout();
            let stderr = io::stderr();
            run_git_credential(
                args.op,
                stdin.lock(),
                stdout.lock(),
                stderr.lock(),
                |knot_host| async move {
                    let opened = open_session(&ctx).await?;
                    let token = mint_push_token(&opened.client, &knot_host, 240).await?;
                    let expires = token_expiry_secs(&token);
                    Ok((token.token, expires))
                },
            )
            .await
        }
        Command::Search(args) => {
            let opened = open_session(&ctx).await?;
            let http = build_http_client()?;
            let appview = ctx.appview.clone();
            let client = &opened.client;
            let base_opts = SearchOpts {
                query: String::new(),
                repo: args.repo,
                limit: args.limit,
                max_pages: args.max_pages,
                timeout: Duration::from_secs(args.timeout_secs),
                cursor: args.cursor,
                fallback_queries: args.fallback_query,
            };
            let resp = search_many_with_token_provider(
                &http,
                &appview,
                || async {
                    let tok = mint_search_token(client, &appview).await?;
                    Ok(tok.token)
                },
                &args.query,
                &base_opts,
            )
            .await?;
            write_json(&resp)
        }
        Command::Resolve(args) => {
            let http = build_http_client()?;
            let cfg = ResolveConfig {
                appview_url: ctx.appview.clone(),
                plc_url: ctx.plc.clone(),
                include_stars: !args.no_stars,
            };
            let ctx_for_auth = RuntimeCtx {
                appview: ctx.appview,
                plc: ctx.plc,
                state_dir: ctx.state_dir,
                account: ctx.account,
            };
            let auth_cb = |knot_host: String, lxm: &'static str| {
                let c = RuntimeCtx {
                    appview: ctx_for_auth.appview.clone(),
                    plc: ctx_for_auth.plc.clone(),
                    state_dir: ctx_for_auth.state_dir.clone(),
                    account: ctx_for_auth.account.clone(),
                };
                Box::pin(async move { try_mint_knot_read_token(&c, &knot_host, lxm).await })
                    as std::pin::Pin<Box<dyn std::future::Future<Output = Option<secrecy::SecretString>> + Send>>
            };
            let resp = resolve_repo_with_auth(
                &http,
                &cfg,
                &args.target,
                args.dir.as_deref(),
                args.git_ref.as_deref(),
                Some(&auth_cb),
            )
            .await?;
            write_json(&resp)
        }
        Command::Blob(args) => {
            let http = build_http_client()?;
            let ctx_for_auth = RuntimeCtx {
                appview: ctx.appview,
                plc: ctx.plc,
                state_dir: ctx.state_dir,
                account: ctx.account,
            };
            let auth_cb = |knot_host: String, lxm: &'static str| {
                let c = RuntimeCtx {
                    appview: ctx_for_auth.appview.clone(),
                    plc: ctx_for_auth.plc.clone(),
                    state_dir: ctx_for_auth.state_dir.clone(),
                    account: ctx_for_auth.account.clone(),
                };
                Box::pin(async move { try_mint_knot_read_token(&c, &knot_host, lxm).await })
                    as std::pin::Pin<Box<dyn std::future::Future<Output = Option<secrecy::SecretString>> + Send>>
            };
            let (norm_path, bytes) = fetch_blob_bytes_with_auth(
                &http,
                &args.knot_url,
                &args.repo_did,
                &args.commit,
                &args.path,
                args.max_bytes,
                Some(&auth_cb),
            )
            .await?;
            if args.raw {
                let mut out = io::stdout().lock();
                out.write_all(&bytes)
                    .map_err(|e| Error::internal(format!("writing raw blob: {e}")))?;
                Ok(())
            } else {
                let resp = build_blob_response(args.repo_did, args.commit, norm_path, &bytes);
                write_json(&resp)
            }
        }
        Command::Vote(args) => {
            let opened = open_session(&ctx).await?;
            let http = build_http_client()?;
            let backend = SdkStarBackend {
                client: &opened.client,
            };
            let resp = execute_vote(
                &backend,
                &http,
                &ctx.appview,
                &opened.account.did,
                &opened.account.handle,
                &args.repo_did,
                args.dedup,
            )
            .await?;
            write_json(&resp)
        }
        Command::Unvote(args) => {
            let opened = open_session(&ctx).await?;
            let http = build_http_client()?;
            let backend = SdkStarBackend {
                client: &opened.client,
            };
            let resp = execute_unvote(
                &backend,
                &http,
                &ctx.appview,
                &opened.account.did,
                &opened.account.handle,
                &args.repo_did,
            )
            .await?;
            write_json(&resp)
        }
        Command::Feedback { command } => match command {
            FeedbackCommand::Resolve(args) => {
                let http = build_http_client()?;
                let resp = resolve_feedback_thread(
                    &http,
                    &args.knot_url,
                    &args.repo_did,
                    args.uri.as_deref(),
                    args.hints,
                )
                .await?;
                write_json(&resp)
            }
            FeedbackCommand::List(args) => {
                let http = build_http_client()?;
                let resp = list_feedback_comments(
                    &http,
                    &args.knot_url,
                    &args.repo_did,
                    &args.rkey,
                    args.limit,
                    args.cursor.as_deref(),
                )
                .await?;
                write_json(&resp)
            }
            FeedbackCommand::Post(args) => {
                let body = if args.body_stdin {
                    let mut s = String::new();
                    io::stdin()
                        .read_to_string(&mut s)
                        .map_err(|e| Error::internal(format!("reading comment body from stdin: {e}")))?;
                    s
                } else if let Some(b) = args.body {
                    b
                } else {
                    return Err(Error::invalid("pass `--body-stdin` or `--body <text>`"));
                };
                let opened = open_session(&ctx).await?;
                let http = build_http_client()?;
                let backend = SdkFeedbackBackend {
                    client: &opened.client,
                };
                let resp = execute_feedback_post(
                    &backend,
                    &http,
                    &ctx.state_dir,
                    &args.knot_url,
                    &args.repo_did,
                    &args.rkey,
                    args.reply.as_deref(),
                    &opened.account.did,
                    &body,
                    args.resume,
                )
                .await?;
                write_json(&resp)
            }
            FeedbackCommand::Setup(args) => {
                let opened = open_session(&ctx).await?;
                let http = build_http_client()?;
                let backend = SdkFeedbackBackend {
                    client: &opened.client,
                };
                let resp = execute_feedback_setup(
                    &backend,
                    &http,
                    &ctx.state_dir,
                    &args.knot_url,
                    &args.repo_did,
                    &opened.account.did,
                    &args.title,
                    args.ticket.as_deref(),
                    args.resume,
                )
                .await?;
                write_json(&resp)
            }
        },
        Command::Repo { command } => match command {
            RepoCommand::Create(args) => {
                let resp = run_repo_create(&ctx, &cli.knot, args).await?;
                write_json(&resp)
            }
        },
    }
}

fn write_json<T: serde::Serialize>(val: &T) -> Result<()> {
    let text = serde_json::to_string_pretty(val)
        .map_err(|e| Error::internal(format!("encoding JSON response: {e}")))?;
    writeln!(io::stdout(), "{text}")
        .map_err(|e| Error::internal(format!("writing JSON stdout: {e}")))?;
    Ok(())
}
