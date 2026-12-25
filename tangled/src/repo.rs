use crate::auth::{RuntimeCtx, open_session};
use crate::cli::RepoCreateArgs;
use crate::error::{Error, Result};
use crate::protocol::{RepoCreateResponse, SCHEMA_V1};

pub async fn run_repo_create(
    ctx: &RuntimeCtx,
    default_knot: &str,
    args: RepoCreateArgs,
) -> Result<RepoCreateResponse> {
    let opened = open_session(ctx).await?;
    let knot = args
        .knot
        .as_deref()
        .map(str::trim)
        .filter(|s| !s.is_empty())
        .unwrap_or(default_knot);

    let desc = args
        .description
        .as_deref()
        .map(str::trim)
        .filter(|s| !s.is_empty());
    let visibility = if args.private {
        tangled::models::repos::Visibility::Private
    } else {
        tangled::models::repos::Visibility::Public
    };

    let created = opened
        .client
        .repos()
        .create()
        .name(args.name.trim())
        .knot(knot)
        .default_branch(args.default_branch.trim())
        .maybe_description(desc)
        .visibility(visibility)
        .send()
        .await
        .map_err(Error::from_sdk)?;
    let repo_did = created.did.to_string();
    let knot_scheme = if crate::git_cred::is_loopback(knot) {
        "http"
    } else {
        "https"
    };
    let knot_url = format!("{knot_scheme}://{knot}");
    let git_url = format!("{knot_url}/{repo_did}");
    let web_url = format!(
        "https://tangled.org/{}/{}",
        opened.account.handle,
        args.name.trim()
    );

    Ok(RepoCreateResponse {
        schema: SCHEMA_V1,
        ok: true,
        repo_did,
        knot_host: knot.to_owned(),
        knot_url,
        git_url,
        web_url,
        owner_did: opened.account.did,
        owner_handle: opened.account.handle,
        slug: args.name.trim().to_owned(),
        default_branch: args.default_branch.trim().to_owned(),
        visibility: if args.private {
            "private".into()
        } else {
            "public".into()
        },
    })
}
