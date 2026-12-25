use crate::error::{Error, Result};

/// Maximum length of a normalized relative path inside a repository.
pub const MAX_REL_PATH_BYTES: usize = 256;

/// Parsed Tangled repository reference.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum RepoRef {
    Did {
        repo_did: String,
        pkg_dir: String,
        git_ref: Option<String>,
    },
    Named {
        owner: String,
        slug: String,
        pkg_dir: String,
        git_ref: Option<String>,
    },
}

impl RepoRef {
    pub fn pkg_dir(&self) -> &str {
        match self {
            Self::Did { pkg_dir, .. } | Self::Named { pkg_dir, .. } => pkg_dir,
        }
    }

    pub fn git_ref(&self) -> Option<&str> {
        match self {
            Self::Did { git_ref, .. } | Self::Named { git_ref, .. } => git_ref.as_deref(),
        }
    }
}

/// Strip a leading `@` from an AT Protocol handle and lowercase it (leaving DIDs untouched).
pub fn clean_handle(raw: &str) -> String {
    let trimmed = raw.trim();
    if trimmed.starts_with("did:") {
        trimmed.to_owned()
    } else {
        trimmed.trim_start_matches('@').to_ascii_lowercase()
    }
}

/// Validate and normalize a relative path (e.g. `pkg_dir` or blob path).
///
/// Strips leading/trailing `/` and collapses `.` to `""`. Rejects `..`, empty
/// inner segments, backslashes, NUL bytes, control characters, and paths over
/// `MAX_REL_PATH_BYTES`.
pub fn normalize_rel_path(raw: &str, allow_empty: bool) -> Result<String> {
    if raw.contains('\0') {
        return Err(Error::invalid("path must not contain NUL bytes"));
    }
    if raw.contains('\\') {
        return Err(Error::invalid(format!(
            "path must use forward slashes: {raw:?}"
        )));
    }
    if raw.bytes().any(|b| b < 0x20 || b == 0x7f) {
        return Err(Error::invalid(format!(
            "path contains control characters: {raw:?}"
        )));
    }
    let trimmed = raw.trim_matches('/');
    if trimmed.is_empty() || trimmed == "." {
        if allow_empty {
            return Ok(String::new());
        }
        return Err(Error::invalid("relative file path must not be empty"));
    }
    let mut segments = Vec::new();
    for seg in trimmed.split('/') {
        if seg.is_empty() || seg == "." || seg == ".." {
            return Err(Error::invalid(format!(
                "invalid path segment {seg:?} in {raw:?}"
            )));
        }
        segments.push(seg);
    }
    let normalized = segments.join("/");
    if normalized.len() > MAX_REL_PATH_BYTES {
        return Err(Error::invalid(format!(
            "path exceeds {MAX_REL_PATH_BYTES} bytes: {}",
            normalized.len()
        )));
    }
    Ok(normalized)
}

/// Validate a DID string (`did:<method>:<id>`).
pub fn validate_did(raw: &str) -> Result<String> {
    let s = raw.trim();
    let Some(rest) = s.strip_prefix("did:") else {
        return Err(Error::invalid(format!("expected a DID, got {raw:?}")));
    };
    let Some((method, id)) = rest.split_once(':') else {
        return Err(Error::invalid(format!("malformed DID {raw:?}")));
    };
    if method.is_empty()
        || !method.bytes().all(|b| b.is_ascii_lowercase() || b.is_ascii_digit())
        || id.is_empty()
        || id.contains('/')
        || id.contains('?')
        || id.contains('#')
        || id.bytes().any(|b| b <= 0x20 || b == 0x7f)
    {
        return Err(Error::invalid(format!("malformed DID {raw:?}")));
    }
    Ok(s.to_owned())
}

/// Parse a Tangled reference:
/// - `did:plc:<repo_did>[//<pkg_dir>][@<git_ref>]`
/// - `did:plc:<owner_did>/<slug>[//<pkg_dir>][@<git_ref>]`
/// - `[@]<handle>/<slug>[//<pkg_dir>][@<git_ref>]`
/// - `[@]<handle>/<slug>/<pkg_dir>[@<git_ref>]`
/// - `https://<host>/<did_or_owner>/<slug>...`
pub fn parse_repo_ref(raw: &str) -> Result<RepoRef> {
    let trimmed = raw.trim();
    if trimmed.is_empty() {
        return Err(Error::invalid("empty repository reference"));
    }

    // Split optional trailing `@<git_ref>` (ignoring a leading `@handle`).
    let (without_ref, git_ref) = split_trailing_git_ref(trimmed)?;

    // Handle full HTTP(S) URLs like `https://tangled.org/owner/slug` or `https://knot1.tangled.sh/did:plc:...`.
    if without_ref.starts_with("https://") || without_ref.starts_with("http://") {
        let parsed = url::Url::parse(without_ref)
            .map_err(|e| Error::invalid(format!("invalid Tangled URL {raw:?}: {e}")))?;
        let path = parsed.path().trim_matches('/');
        let path = path.strip_suffix(".git").unwrap_or(path);
        return parse_non_url_ref(path, git_ref);
    }

    parse_non_url_ref(without_ref, git_ref)
}

fn split_trailing_git_ref(input: &str) -> Result<(&str, Option<String>)> {
    // Only consider `@` after index 0 (index 0 may be `@handle`) and after any `://host`.
    let search_start = if let Some(idx) = input.find("://") {
        let after_scheme = idx + 3;
        input[after_scheme..]
            .find('/')
            .map(|slash| after_scheme + slash)
            .unwrap_or(input.len())
    } else if input.starts_with('@') {
        1
    } else {
        0
    };

    if let Some(rel) = input[search_start..].rfind('@') {
        let at_pos = search_start + rel;
        let head = &input[..at_pos];
        let tail = &input[at_pos + 1..];
        if tail.is_empty() || tail.bytes().any(|b| b <= 0x20 || b == 0x7f) {
            return Err(Error::invalid(format!("invalid @ref in {input:?}")));
        }
        return Ok((head, Some(tail.to_owned())));
    }
    Ok((input, None))
}

fn parse_non_url_ref(input: &str, git_ref: Option<String>) -> Result<RepoRef> {
    // Split explicit `//<pkg_dir>` if present.
    let (base, explicit_dir) = match input.split_once("//") {
        Some((left, right)) => (left, Some(normalize_rel_path(right, false)?)),
        None => (input, None),
    };

    if base.starts_with("did:") {
        if let Some((owner_did, rest)) = base.split_once('/') {
            let owner_did = validate_did(owner_did)?;
            let (slug, extra_dir) = split_slug_and_dir(rest)?;
            let pkg_dir = merge_pkg_dir(explicit_dir, extra_dir)?;
            return Ok(RepoRef::Named {
                owner: owner_did,
                slug,
                pkg_dir,
                git_ref,
            });
        }
        let repo_did = validate_did(base)?;
        return Ok(RepoRef::Did {
            repo_did,
            pkg_dir: explicit_dir.unwrap_or_default(),
            git_ref,
        });
    }

    let Some((raw_owner, rest)) = base.split_once('/') else {
        return Err(Error::invalid(format!(
            "expected a Tangled repo DID (`did:plc:...`), `owner/slug`, or Tangled URL; got {input:?}"
        )));
    };
    let owner = clean_handle(raw_owner);
    if owner.is_empty() || owner.contains('@') {
        return Err(Error::invalid(format!("invalid owner in {input:?}")));
    }
    let (slug, extra_dir) = split_slug_and_dir(rest)?;
    let pkg_dir = merge_pkg_dir(explicit_dir, extra_dir)?;
    Ok(RepoRef::Named {
        owner,
        slug,
        pkg_dir,
        git_ref,
    })
}

fn split_slug_and_dir(rest: &str) -> Result<(String, Option<String>)> {
    let trimmed = rest.trim_matches('/');
    if trimmed.is_empty() {
        return Err(Error::invalid("missing repository slug"));
    }
    match trimmed.split_once('/') {
        Some((slug, sub)) => {
            let slug = clean_slug(slug)?;
            let dir = normalize_rel_path(sub, false)?;
            Ok((slug, Some(dir)))
        }
        None => Ok((clean_slug(trimmed)?, None)),
    }
}

fn clean_slug(raw: &str) -> Result<String> {
    let s = raw.strip_suffix(".git").unwrap_or(raw).trim();
    if s.is_empty() || s == "." || s == ".." || s.bytes().any(|b| b <= 0x20 || b == 0x7f) {
        return Err(Error::invalid(format!("invalid repository slug {raw:?}")));
    }
    Ok(s.to_owned())
}

fn merge_pkg_dir(explicit: Option<String>, inline: Option<String>) -> Result<String> {
    match (explicit, inline) {
        (Some(_), Some(_)) => Err(Error::invalid(
            "ambiguous package directory: specify either `owner/slug//dir` or `owner/slug/dir`, not both",
        )),
        (Some(d), None) | (None, Some(d)) => Ok(d),
        (None, None) => Ok(String::new()),
    }
}

/// Extract `(pkg_dir, filename)` from a repository-relative recipe path such as
/// `"PKGBUILD"`, `"aur/PKGBUILD"`, or `"ndppd/KBUILD.kl"`.
pub fn split_recipe_path(rel_path: &str) -> Result<(String, String)> {
    let norm = normalize_rel_path(rel_path, false)?;
    match norm.rsplit_once('/') {
        Some((dir, file)) => Ok((dir.to_owned(), file.to_owned())),
        None => Ok((String::new(), norm)),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn parses_did_refs() {
        assert_eq!(
            parse_repo_ref("did:plc:2ixo2uvqiis4ia7ranhcd7gh").unwrap(),
            RepoRef::Did {
                repo_did: "did:plc:2ixo2uvqiis4ia7ranhcd7gh".into(),
                pkg_dir: String::new(),
                git_ref: None,
            }
        );
        assert_eq!(
            parse_repo_ref("did:plc:3cxhc5ls565v7twf73axggzs//ndppd@next").unwrap(),
            RepoRef::Did {
                repo_did: "did:plc:3cxhc5ls565v7twf73axggzs".into(),
                pkg_dir: "ndppd".into(),
                git_ref: Some("next".into()),
            }
        );
    }

    #[test]
    fn parses_named_and_url_refs() {
        assert_eq!(
            parse_repo_ref("@mutantmonkey.in/archpkgs//ymuse@main").unwrap(),
            RepoRef::Named {
                owner: "mutantmonkey.in".into(),
                slug: "archpkgs".into(),
                pkg_dir: "ymuse".into(),
                git_ref: Some("main".into()),
            }
        );
        assert_eq!(
            parse_repo_ref("did:plc:owner123/my-pkg//sub").unwrap(),
            RepoRef::Named {
                owner: "did:plc:owner123".into(),
                slug: "my-pkg".into(),
                pkg_dir: "sub".into(),
                git_ref: None,
            }
        );
        assert_eq!(
            parse_repo_ref("https://tangled.org/kandake.africa/tangled-cli-aur").unwrap(),
            RepoRef::Named {
                owner: "kandake.africa".into(),
                slug: "tangled-cli-aur".into(),
                pkg_dir: String::new(),
                git_ref: None,
            }
        );
    }

    #[test]
    fn rejects_path_traversal() {
        assert!(normalize_rel_path("../etc/passwd", false).is_err());
        assert!(normalize_rel_path("a/../b", false).is_err());
        assert!(normalize_rel_path("a\\b", false).is_err());
        assert!(normalize_rel_path("a\0b", false).is_err());
    }
}
