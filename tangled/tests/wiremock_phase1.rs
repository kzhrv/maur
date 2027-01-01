use std::process::{Command, Stdio};
use std::time::Duration;

use base64::Engine as _;
use base64::engine::general_purpose::STANDARD;
use secrecy::SecretString;
use serde_json::json;
use wiremock::matchers::{header, method, path, query_param};
use wiremock::{Mock, MockServer, ResponseTemplate};

use maur_tangled::auth::select_account_with_pin;
use maur_tangled::blob::{build_blob_response, fetch_blob_bytes, fetch_blob_bytes_with_auth};
use maur_tangled::error::{Error, ExitCode};
use maur_tangled::protocol::{Coverage, ProvenanceClaim, SCHEMA_V1, StarCounts};
use maur_tangled::resolve::{ResolveConfig, resolve_repo, resolve_repo_with_auth};
use maur_tangled::search::{SearchOpts, build_http_client, search_with_bearer};
use maur_tangled::store::{Method, StoredAccount, update_accounts};

#[tokio::test]
async fn search_follows_cursor_across_empty_page_and_dedups_dual_recipes() {
    let server = MockServer::start().await;
    let bearer = SecretString::from("test-bobbin-jwt".to_owned());

    // Page 1: PKGBUILD hit + cursor "p2"
    Mock::given(method("GET"))
        .and(path("/xrpc/org.tangled.temp.search.searchCode"))
        .and(header("authorization", "Bearer test-bobbin-jwt"))
        .and(query_param("q", "file:(^|/)(PKGBUILD|KBUILD\\.kl)$"))
        .and(query_param("limit", "100"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "results": [
                {
                    "repo": {
                        "did": "did:plc:repo111",
                        "owner": { "did": "did:plc:owner1", "handle": "alice.test" },
                        "slug": "dual-pkg",
                        "description": "Dual recipe package",
                        "starCount": 5
                    },
                    "path": "PKGBUILD",
                    "commit": "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",
                    "branches": ["main"]
                }
            ],
            "cursor": "p2"
        })))
        .up_to_n_times(1)
        .mount(&server)
        .await;

    // Page 2: EMPTY page after Bobbin visibility filtering, still carrying cursor "p3"
    Mock::given(method("GET"))
        .and(path("/xrpc/org.tangled.temp.search.searchCode"))
        .and(header("authorization", "Bearer test-bobbin-jwt"))
        .and(query_param("cursor", "p2"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "results": [],
            "cursor": "p3"
        })))
        .expect(1)
        .mount(&server)
        .await;

    // Page 3: KBUILD.kl in the same (repo_did, pkg_dir, commit) + a monorepo hit, cursor null
    Mock::given(method("GET"))
        .and(path("/xrpc/org.tangled.temp.search.searchCode"))
        .and(header("authorization", "Bearer test-bobbin-jwt"))
        .and(query_param("cursor", "p3"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "results": [
                {
                    "repo": {
                        "did": "did:plc:repo111",
                        "owner": { "did": "did:plc:owner1", "handle": "alice.test" },
                        "slug": "dual-pkg",
                        "starCount": 5
                    },
                    "path": "KBUILD.kl",
                    "commit": "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",
                    "branches": ["main", "next"]
                },
                {
                    "repo": {
                        "did": "did:plc:repo222",
                        "owner": { "did": "did:plc:owner2", "handle": "bob.test" },
                        "slug": "archpkgs",
                        "starCount": 12
                    },
                    "path": "ndppd/PKGBUILD",
                    "commit": "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",
                    "branches": ["main"]
                }
            ],
            "cursor": null
        })))
        .expect(1)
        .mount(&server)
        .await;

    let http = build_http_client().unwrap();
    let resp = search_with_bearer(
        &http,
        &server.uri(),
        &bearer,
        &SearchOpts {
            query: "file:(^|/)(PKGBUILD|KBUILD\\.kl)$".into(),
            repo: None,
            limit: 100,
            max_pages: 10,
            timeout: Duration::from_secs(10),
            cursor: None,
            fallback_queries: vec![],
        },
    )
    .await
    .unwrap();

    assert_eq!(resp.schema, SCHEMA_V1);
    assert!(resp.ok);
    assert_eq!(resp.coverage, Coverage::Complete);
    assert_eq!(resp.next_cursor, None);
    assert_eq!(resp.pages_fetched, 3);
    assert_eq!(resp.hits.len(), 2);

    let dual = resp.hits.iter().find(|h| h.repo_did == "did:plc:repo111").unwrap();
    assert_eq!(dual.pkg_dir, "");
    assert_eq!(dual.recipe_files, vec!["KBUILD.kl", "PKGBUILD"]);
    assert_eq!(dual.branches, vec!["main", "next"]);

    let mono = resp.hits.iter().find(|h| h.repo_did == "did:plc:repo222").unwrap();
    assert_eq!(mono.pkg_dir, "ndppd");
    assert_eq!(mono.recipe_files, vec!["PKGBUILD"]);
    assert_eq!(mono.stars, 12);
}

#[tokio::test]
async fn search_reports_capped_and_error_partial() {
    let server = MockServer::start().await;
    let bearer = SecretString::from("jwt-cap".to_owned());

    Mock::given(method("GET"))
        .and(path("/xrpc/org.tangled.temp.search.searchCode"))
        .and(query_param("q", "file:PKGBUILD"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "results": [
                {
                    "repo": {
                        "did": "did:plc:repo1",
                        "owner": { "did": "did:plc:owner1", "handle": "alice.test" },
                        "slug": "pkg1"
                    },
                    "path": "PKGBUILD",
                    "commit": "1111111111111111111111111111111111111111",
                    "branches": ["main"]
                }
            ],
            "cursor": "cur-page-2"
        })))
        .mount(&server)
        .await;

    let http = build_http_client().unwrap();

    // Capped at max_pages = 1
    let capped = search_with_bearer(
        &http,
        &server.uri(),
        &bearer,
        &SearchOpts {
            query: "file:PKGBUILD".into(),
            repo: None,
            limit: 100,
            max_pages: 1,
            timeout: Duration::from_secs(10),
            cursor: None,
            fallback_queries: vec![],
        },
    )
    .await
    .unwrap();
    assert_eq!(capped.coverage, Coverage::Capped);
    assert_eq!(capped.pages_fetched, 1);
    assert_eq!(capped.next_cursor.as_deref(), Some("cur-page-2"));
    assert_eq!(capped.hits.len(), 1);

    // Mid-pagination 500 -> error_partial preserving page 1 hits
    let server2 = MockServer::start().await;
    Mock::given(method("GET"))
        .and(path("/xrpc/org.tangled.temp.search.searchCode"))
        .and(query_param("cursor", "cur-page-2"))
        .respond_with(ResponseTemplate::new(500).set_body_string("upstream boom"))
        .expect(1)
        .mount(&server2)
        .await;
    Mock::given(method("GET"))
        .and(path("/xrpc/org.tangled.temp.search.searchCode"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "results": [
                {
                    "repo": {
                        "did": "did:plc:repo1",
                        "owner": { "did": "did:plc:owner1", "handle": "alice.test" },
                        "slug": "pkg1"
                    },
                    "path": "PKGBUILD",
                    "commit": "1111111111111111111111111111111111111111",
                    "branches": ["main"]
                }
            ],
            "cursor": "cur-page-2"
        })))
        .mount(&server2)
        .await;

    let partial = search_with_bearer(
        &http,
        &server2.uri(),
        &bearer,
        &SearchOpts {
            query: "file:PKGBUILD".into(),
            repo: None,
            limit: 100,
            max_pages: 5,
            timeout: Duration::from_secs(10),
            cursor: None,
            fallback_queries: vec![],
        },
    )
    .await
    .unwrap();
    assert_eq!(partial.coverage, Coverage::ErrorPartial);
    assert_eq!(partial.pages_fetched, 1);
    assert_eq!(partial.next_cursor.as_deref(), Some("cur-page-2"));
    assert_eq!(partial.hits.len(), 1);
}

#[tokio::test]
async fn search_falls_back_on_400_alternation_and_merges_dual_hits() {
    let server = MockServer::start().await;
    let bearer = SecretString::from("jwt-fb".to_owned());

    Mock::given(method("GET"))
        .and(path("/xrpc/org.tangled.temp.search.searchCode"))
        .and(query_param("q", "file:(^|/)(PKGBUILD|KBUILD\\.kl)$"))
        .respond_with(ResponseTemplate::new(400).set_body_string("regex syntax unsupported"))
        .expect(1)
        .mount(&server)
        .await;

    Mock::given(method("GET"))
        .and(path("/xrpc/org.tangled.temp.search.searchCode"))
        .and(query_param("q", "file:(^|/)PKGBUILD$"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "results": [
                {
                    "repo": {
                        "did": "did:plc:dual1",
                        "owner": { "did": "did:plc:owner1", "handle": "alice.test" },
                        "slug": "both-pkg",
                        "starCount": 3
                    },
                    "path": "PKGBUILD",
                    "commit": "cccccccccccccccccccccccccccccccccccccccc",
                    "branches": ["main"]
                }
            ]
        })))
        .expect(1)
        .mount(&server)
        .await;

    Mock::given(method("GET"))
        .and(path("/xrpc/org.tangled.temp.search.searchCode"))
        .and(query_param("q", "file:(^|/)KBUILD\\.kl$"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "results": [
                {
                    "repo": {
                        "did": "did:plc:dual1",
                        "owner": { "did": "did:plc:owner1", "handle": "alice.test" },
                        "slug": "both-pkg",
                        "starCount": 3
                    },
                    "path": "KBUILD.kl",
                    "commit": "cccccccccccccccccccccccccccccccccccccccc",
                    "branches": ["main"]
                }
            ]
        })))
        .expect(1)
        .mount(&server)
        .await;

    let http = build_http_client().unwrap();
    let resp = search_with_bearer(
        &http,
        &server.uri(),
        &bearer,
        &SearchOpts {
            query: "file:(^|/)(PKGBUILD|KBUILD\\.kl)$".into(),
            repo: None,
            limit: 100,
            max_pages: 5,
            timeout: Duration::from_secs(10),
            cursor: None,
            fallback_queries: vec![
                "file:(^|/)PKGBUILD$".into(),
                "file:(^|/)KBUILD\\.kl$".into(),
            ],
        },
    )
    .await
    .unwrap();

    assert_eq!(resp.coverage, Coverage::Complete);
    assert_eq!(resp.pages_fetched, 2);
    assert_eq!(resp.hits.len(), 1);
    assert_eq!(resp.hits[0].recipe_files, vec!["KBUILD.kl", "PKGBUILD"]);
}

#[tokio::test]
async fn search_mints_fresh_nonce_per_page_and_runs_multi_query_concurrently() {
    use maur_tangled::search::search_many_with_token_provider;
    use std::collections::HashSet;
    use std::sync::atomic::{AtomicUsize, Ordering};
    use std::sync::{Arc, Mutex};
    use wiremock::Respond;

    struct ReplayCheckingResponder {
        seen_auth: Mutex<HashSet<String>>,
    }

    impl Respond for ReplayCheckingResponder {
        fn respond(&self, req: &wiremock::Request) -> ResponseTemplate {
            let auth = req
                .headers
                .get("authorization")
                .and_then(|v| v.to_str().ok())
                .unwrap_or("")
                .to_owned();
            let mut seen = self.seen_auth.lock().unwrap();
            if !seen.insert(auth) {
                return ResponseTemplate::new(401).set_body_json(json!({
                    "error": "AuthenticationRequired",
                    "message": "replay protection failed: JwtNonce has already been presented"
                }));
            }
            let mut q = String::new();
            let mut cursor = String::new();
            for (k, v) in req.url.query_pairs() {
                if k == "q" {
                    q = v.into_owned();
                } else if k == "cursor" {
                    cursor = v.into_owned();
                }
            }
            if q == "demo f:KBUILD.kl" && cursor.is_empty() {
                ResponseTemplate::new(200).set_body_json(json!({
                    "results": [
                        {
                            "repo": {
                                "did": "did:plc:multi1",
                                "owner": { "did": "did:plc:owner1", "handle": "alice.test" },
                                "slug": "demo",
                                "starCount": 5
                            },
                            "path": "KBUILD.kl",
                            "commit": "dddddddddddddddddddddddddddddddddddddddd",
                            "branches": ["main"]
                        }
                    ],
                    "cursor": "p2"
                }))
            } else if q == "demo f:KBUILD.kl" && cursor == "p2" {
                ResponseTemplate::new(200).set_body_json(json!({
                    "results": [
                        {
                            "repo": {
                                "did": "did:plc:multi2",
                                "owner": { "did": "did:plc:owner2", "handle": "bob.test" },
                                "slug": "demo-extra",
                                "starCount": 2
                            },
                            "path": "sub/KBUILD.kl",
                            "commit": "eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee",
                            "branches": ["main"]
                        }
                    ]
                }))
            } else if q == "demo f:PKGBUILD" {
                ResponseTemplate::new(200).set_body_json(json!({
                    "results": [
                        {
                            "repo": {
                                "did": "did:plc:multi1",
                                "owner": { "did": "did:plc:owner1", "handle": "alice.test" },
                                "slug": "demo",
                                "starCount": 5
                            },
                            "path": "PKGBUILD",
                            "commit": "dddddddddddddddddddddddddddddddddddddddd",
                            "branches": ["main"]
                        }
                    ]
                }))
            } else {
                ResponseTemplate::new(400).set_body_string("unexpected query")
            }
        }
    }

    let server = MockServer::start().await;
    Mock::given(method("GET"))
        .and(path("/xrpc/org.tangled.temp.search.searchCode"))
        .respond_with(ReplayCheckingResponder {
            seen_auth: Mutex::new(HashSet::new()),
        })
        .mount(&server)
        .await;

    let counter = Arc::new(AtomicUsize::new(0));
    let http = build_http_client().unwrap();
    let resp = search_many_with_token_provider(
        &http,
        &server.uri(),
        || {
            let n = counter.fetch_add(1, Ordering::SeqCst);
            async move { Ok(SecretString::from(format!("fresh-jwt-{n}"))) }
        },
        &["demo f:KBUILD.kl".into(), "demo f:PKGBUILD".into()],
        &SearchOpts {
            query: String::new(),
            repo: None,
            limit: 100,
            max_pages: 5,
            timeout: Duration::from_secs(10),
            cursor: None,
            fallback_queries: vec![],
        },
    )
    .await
    .unwrap();

    assert_eq!(resp.coverage, Coverage::Complete);
    assert_eq!(resp.pages_fetched, 3);
    assert_eq!(counter.load(Ordering::SeqCst), 3);
    assert_eq!(resp.hits.len(), 2);
    let dual = resp.hits.iter().find(|h| h.repo_did == "did:plc:multi1").unwrap();
    assert_eq!(dual.recipe_files, vec!["KBUILD.kl", "PKGBUILD"]);
}

#[tokio::test]
async fn resolve_verified_two_sided_claim_stays_strictly_unauthenticated() {
    let appview = MockServer::start().await;
    let plc = MockServer::start().await;
    let owner_pds = MockServer::start().await;
    let knot = MockServer::start().await;

    let commit_sha = "e7b160a7d4197e1940e8d776c1fc2e17ecc445bf";

    // Handle -> owner DID (Tangled appview uses blue.microcosm.identity.resolveMiniDoc)
    Mock::given(method("GET"))
        .and(path("/xrpc/blue.microcosm.identity.resolveMiniDoc"))
        .and(query_param("identifier", "alice.test"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "did": "did:plc:aliceowner",
            "handle": "alice.test",
            "pds": owner_pds.uri()
        })))
        .mount(&appview)
        .await;

    // PLC docs for owner and repo
    Mock::given(method("GET"))
        .and(path("/did:plc:aliceowner"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "alsoKnownAs": ["at://alice.test"],
            "service": [{
                "id": "#atproto_pds",
                "type": "AtprotoPersonalDataServer",
                "serviceEndpoint": owner_pds.uri()
            }]
        })))
        .mount(&plc)
        .await;

    Mock::given(method("GET"))
        .and(path("/did:plc:repo123"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "service": [{
                "id": "#atproto_pds",
                "type": "AtprotoPersonalDataServer",
                "serviceEndpoint": knot.uri()
            }]
        })))
        .mount(&plc)
        .await;

    // Owner PDS declaration record (rkey MUST be lowercase slug)
    Mock::given(method("GET"))
        .and(path("/xrpc/com.atproto.repo.getRecord"))
        .and(query_param("repo", "did:plc:aliceowner"))
        .and(query_param("collection", "org.tangled.repo.declaration"))
        .and(query_param("rkey", "archpkgs"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "value": { "repo": "did:plc:repo123" }
        })))
        .mount(&owner_pds)
        .await;

    // Authoritative knot manifest/self
    Mock::given(method("GET"))
        .and(path("/xrpc/com.atproto.repo.getRecord"))
        .and(query_param("repo", "did:plc:repo123"))
        .and(query_param("collection", "org.tangled.repo.manifest"))
        .and(query_param("rkey", "self"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "value": {
                "declaration": { "owner": "did:plc:aliceowner", "name": "ArchPkgs" },
                "description": "Alice's monorepo",
                "website": "https://example.org",
                "visibility": "public",
                "contributionPolicy": "anyone"
            }
        })))
        .mount(&knot)
        .await;

    // Authoritative knot refs/self + getBranch
    Mock::given(method("GET"))
        .and(path("/xrpc/com.atproto.repo.getRecord"))
        .and(query_param("repo", "did:plc:repo123"))
        .and(query_param("collection", "org.tangled.git.refs"))
        .and(query_param("rkey", "self"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "value": { "defaultBranch": "main" }
        })))
        .mount(&knot)
        .await;

    Mock::given(method("GET"))
        .and(path("/xrpc/org.tangled.git.getBranch"))
        .and(query_param("repo", "did:plc:repo123"))
        .and(query_param("name", "main"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "name": "main",
            "hash": commit_sha
        })))
        .mount(&knot)
        .await;

    // Bobbin star count (distinctAuthors != raw count)
    Mock::given(method("GET"))
        .and(path("/xrpc/org.tangled.feed.countStars"))
        .and(query_param("subject", "did:plc:repo123"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "count": 9,
            "distinctAuthors": 4
        })))
        .mount(&appview)
        .await;

    let http = build_http_client().unwrap();
    let cfg = ResolveConfig {
        appview_url: appview.uri(),
        plc_url: plc.uri(),
        include_stars: true,
    };

    let resolved = resolve_repo(&http, &cfg, "@alice.test/ArchPkgs//ymuse", None, None)
        .await
        .unwrap();

    assert_eq!(resolved.schema, SCHEMA_V1);
    assert!(resolved.ok);
    assert_eq!(resolved.repo_did, "did:plc:repo123");
    assert_eq!(resolved.pkg_dir, "ymuse");
    assert_eq!(resolved.owner_did, "did:plc:aliceowner");
    assert_eq!(resolved.owner_handle.as_deref(), Some("alice.test"));
    assert_eq!(resolved.slug, "ArchPkgs");
    assert_eq!(resolved.provenance_claim, ProvenanceClaim::Verified);
    assert_eq!(resolved.default_branch.as_deref(), Some("main"));
    assert_eq!(resolved.commit_oid.as_deref(), Some(commit_sha));
    assert_eq!(
        resolved.stars,
        Some(StarCounts {
            distinct_authors: 4,
            raw_count: 9,
        })
    );

    // Destination-scoped auth isolation: NO public resolution call may send Authorization!
    for srv in [&appview, &plc, &owner_pds, &knot] {
        for req in srv.received_requests().await.unwrap() {
            assert!(
                !req.headers.contains_key("authorization"),
                "unexpected Authorization header on public request to {}",
                req.url
            );
        }
    }
}

#[tokio::test]
async fn resolve_classifies_unclaimed_pds_unreachable_and_rejects_bad_endpoints() {
    let appview = MockServer::start().await;
    let plc = MockServer::start().await;
    let owner_pds = MockServer::start().await;
    let knot = MockServer::start().await;

    // 1. Unclaimed: manifest claims owner_victim, but victim PDS points to a DIFFERENT repo DID
    Mock::given(method("GET"))
        .and(path("/did:plc:impostor"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "service": [{ "id": "#atproto_pds", "type": "AtprotoPersonalDataServer", "serviceEndpoint": knot.uri() }]
        })))
        .mount(&plc)
        .await;
    Mock::given(method("GET"))
        .and(path("/did:plc:victim"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "alsoKnownAs": ["at://victim.test"],
            "service": [{ "id": "#atproto_pds", "type": "AtprotoPersonalDataServer", "serviceEndpoint": owner_pds.uri() }]
        })))
        .mount(&plc)
        .await;
    Mock::given(method("GET"))
        .and(path("/xrpc/com.atproto.repo.getRecord"))
        .and(query_param("repo", "did:plc:impostor"))
        .and(query_param("collection", "org.tangled.repo.manifest"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "value": { "declaration": { "owner": "did:plc:victim", "name": "real-pkg" } }
        })))
        .mount(&knot)
        .await;
    Mock::given(method("GET"))
        .and(path("/xrpc/com.atproto.repo.getRecord"))
        .and(query_param("repo", "did:plc:victim"))
        .and(query_param("collection", "org.tangled.repo.declaration"))
        .and(query_param("rkey", "real-pkg"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "value": { "repo": "did:plc:different_real_repo" }
        })))
        .mount(&owner_pds)
        .await;

    // 2. PDS unreachable (500 on owner PDS)
    Mock::given(method("GET"))
        .and(path("/did:plc:repo_pdsdown"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "service": [{ "id": "#atproto_pds", "type": "AtprotoPersonalDataServer", "serviceEndpoint": knot.uri() }]
        })))
        .mount(&plc)
        .await;
    Mock::given(method("GET"))
        .and(path("/did:plc:downowner"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "service": [{ "id": "#atproto_pds", "type": "AtprotoPersonalDataServer", "serviceEndpoint": owner_pds.uri() }]
        })))
        .mount(&plc)
        .await;
    Mock::given(method("GET"))
        .and(path("/xrpc/com.atproto.repo.getRecord"))
        .and(query_param("repo", "did:plc:repo_pdsdown"))
        .and(query_param("collection", "org.tangled.repo.manifest"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "value": { "declaration": { "owner": "did:plc:downowner", "name": "down-pkg" } }
        })))
        .mount(&knot)
        .await;
    Mock::given(method("GET"))
        .and(path("/xrpc/com.atproto.repo.getRecord"))
        .and(query_param("repo", "did:plc:downowner"))
        .and(query_param("collection", "org.tangled.repo.declaration"))
        .respond_with(ResponseTemplate::new(500))
        .mount(&owner_pds)
        .await;

    // 3. Non-HTTPS remote service endpoint -> ProvenanceFailed (exit 6)
    Mock::given(method("GET"))
        .and(path("/did:plc:badhttp"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "service": [{ "id": "#atproto_pds", "type": "AtprotoPersonalDataServer", "serviceEndpoint": "http://evil.example" }]
        })))
        .mount(&plc)
        .await;

    let http = build_http_client().unwrap();
    let cfg = ResolveConfig {
        appview_url: appview.uri(),
        plc_url: plc.uri(),
        include_stars: false,
    };

    let unclaimed = resolve_repo(&http, &cfg, "did:plc:impostor", None, None)
        .await
        .unwrap();
    assert_eq!(unclaimed.provenance_claim, ProvenanceClaim::Unclaimed);

    let pds_down = resolve_repo(&http, &cfg, "did:plc:repo_pdsdown", None, None)
        .await
        .unwrap();
    assert_eq!(pds_down.provenance_claim, ProvenanceClaim::PdsUnreachable);

    let bad_http = resolve_repo(&http, &cfg, "did:plc:badhttp", None, None)
        .await
        .unwrap_err();
    assert_eq!(bad_http.exit_code(), ExitCode::ProvenanceFailed);

    let conflict_dir = resolve_repo(&http, &cfg, "did:plc:impostor//a", Some("b"), None)
        .await
        .unwrap_err();
    assert_eq!(conflict_dir.exit_code(), ExitCode::InvalidInput);

    let conflict_ref = resolve_repo(&http, &cfg, "did:plc:impostor@main", None, Some("dev"))
        .await
        .unwrap_err();
    assert_eq!(conflict_ref.exit_code(), ExitCode::InvalidInput);

    // 4. Lying appview returning a DID whose PLC doc does not claim the handle -> ProvenanceFailed
    Mock::given(method("GET"))
        .and(path("/xrpc/blue.microcosm.identity.resolveMiniDoc"))
        .and(query_param("identifier", "spoofed.test"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "did": "did:plc:victim"
        })))
        .mount(&appview)
        .await;
    let spoofed = resolve_repo(&http, &cfg, "spoofed.test/real-pkg", None, None)
        .await
        .unwrap_err();
    assert_eq!(spoofed.exit_code(), ExitCode::ProvenanceFailed);
}

#[tokio::test]
async fn blob_fetches_enforces_size_limit_and_rejects_traversal() {
    let knot = MockServer::start().await;
    let body = "pkgname=demo\npkgver=1.0\n";

    Mock::given(method("GET"))
        .and(path("/xrpc/org.tangled.git.getBlob"))
        .and(query_param("repo", "did:plc:repo123"))
        .and(query_param("ref", "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa"))
        .and(query_param("path", "sub/PKGBUILD"))
        .respond_with(ResponseTemplate::new(200).set_body_string(body))
        .mount(&knot)
        .await;

    Mock::given(method("GET"))
        .and(path("/xrpc/org.tangled.git.getBlob"))
        .and(query_param("path", "missing"))
        .respond_with(ResponseTemplate::new(404).set_body_string("not found"))
        .mount(&knot)
        .await;

    let http = build_http_client().unwrap();

    // Valid fetch + response build
    let (norm, bytes) = fetch_blob_bytes(
        &http,
        &knot.uri(),
        "did:plc:repo123",
        "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",
        "/sub/PKGBUILD/",
        1024,
    )
    .await
    .unwrap();
    assert_eq!(norm, "sub/PKGBUILD");
    assert_eq!(bytes, body.as_bytes());
    let resp = build_blob_response(
        "did:plc:repo123".into(),
        "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa".into(),
        norm,
        &bytes,
    );
    assert_eq!(resp.content_utf8.as_deref(), Some(body));
    assert_eq!(resp.content, STANDARD.encode(body.as_bytes()));
    assert_eq!(resp.size, body.len());

    // Size limit enforcement
    let too_big = fetch_blob_bytes(
        &http,
        &knot.uri(),
        "did:plc:repo123",
        "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",
        "sub/PKGBUILD",
        4,
    )
    .await
    .unwrap_err();
    assert!(matches!(too_big, Error::InvalidInput { .. }));

    // 404 -> NotFound (exit 4)
    let missing = fetch_blob_bytes(
        &http,
        &knot.uri(),
        "did:plc:repo123",
        "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",
        "missing",
        1024,
    )
    .await
    .unwrap_err();
    assert_eq!(missing.exit_code(), ExitCode::NotFound);

    // Path traversal rejected locally before hitting server
    let reqs_before = knot.received_requests().await.unwrap().len();
    for bad in ["../etc/passwd", "sub/../PKGBUILD", "a\\b", "a/./b", ""] {
        let err = fetch_blob_bytes(
            &http,
            &knot.uri(),
            "did:plc:repo123",
            "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",
            bad,
            1024,
        )
        .await
        .unwrap_err();
        assert_eq!(err.exit_code(), ExitCode::InvalidInput, "for path {bad:?}");
    }
    let reqs_after = knot.received_requests().await.unwrap().len();
    assert_eq!(reqs_before, reqs_after, "bad paths must not send HTTP requests");

    // Non-HTTPS remote knot URL rejected with ProvenanceFailed
    let bad_url = fetch_blob_bytes(
        &http,
        "http://knot1.tangled.sh",
        "did:plc:repo123",
        "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",
        "PKGBUILD",
        1024,
    )
    .await
    .unwrap_err();
    assert_eq!(bad_url.exit_code(), ExitCode::ProvenanceFailed);
}

#[test]
fn cli_binary_deterministic_exit_codes_and_git_credential_refusal() {
    let bin = env!("CARGO_BIN_EXE_maur-tangled");
    let state = tempfile::tempdir().unwrap();

    // 1. auth status --offline on fresh isolated state dir -> exit 0, empty accounts
    let status_out = Command::new(bin)
        .args(["--state-dir", state.path().to_str().unwrap(), "auth", "status", "--offline"])
        .output()
        .unwrap();
    assert_eq!(status_out.status.code(), Some(0));
    let v: serde_json::Value = serde_json::from_slice(&status_out.stdout).unwrap();
    assert_eq!(v["schema"], SCHEMA_V1);
    assert_eq!(v["ok"], true);
    assert_eq!(v["accounts"].as_array().unwrap().len(), 0);

    // 2. push-token with no login -> exit 3 + maur.tangled/v1 auth_required JSON
    let pt_out = Command::new(bin)
        .args([
            "--state-dir",
            state.path().to_str().unwrap(),
            "push-token",
            "--knot",
            "knot1.tangled.sh",
        ])
        .output()
        .unwrap();
    assert_eq!(pt_out.status.code(), Some(3));
    let v: serde_json::Value = serde_json::from_slice(&pt_out.stdout).unwrap();
    assert_eq!(v["schema"], SCHEMA_V1);
    assert_eq!(v["ok"], false);
    assert_eq!(v["error"]["code"], "auth_required");

    // 3. search with no login -> exit 3
    let search_out = Command::new(bin)
        .args([
            "--state-dir",
            state.path().to_str().unwrap(),
            "search",
            "--query",
            "file:PKGBUILD",
        ])
        .output()
        .unwrap();
    assert_eq!(search_out.status.code(), Some(3));
    let v: serde_json::Value = serde_json::from_slice(&search_out.stdout).unwrap();
    assert_eq!(v["error"]["code"], "auth_required");

    // 4. resolve malformed ref -> exit 2
    let bad_ref = Command::new(bin)
        .args([
            "--state-dir",
            state.path().to_str().unwrap(),
            "resolve",
            "not-a-valid-ref",
        ])
        .output()
        .unwrap();
    assert_eq!(bad_ref.status.code(), Some(2));
    let v: serde_json::Value = serde_json::from_slice(&bad_ref.stdout).unwrap();
    assert_eq!(v["error"]["code"], "invalid_input");

    // 5. git-credential get with no login -> exit 0 with `quit=1` on stdout
    let mut child = Command::new(bin)
        .args([
            "--state-dir",
            state.path().to_str().unwrap(),
            "git-credential",
            "get",
        ])
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    {
        use std::io::Write as _;
        child
            .stdin
            .as_mut()
            .unwrap()
            .write_all(b"protocol=https\nhost=knot1.tangled.sh\n\n")
            .unwrap();
    }
    let cred_out = child.wait_with_output().unwrap();
    assert_eq!(cred_out.status.code(), Some(0));
    assert_eq!(String::from_utf8(cred_out.stdout).unwrap(), "quit=1\n");
}

#[tokio::test]
async fn private_repo_resolve_and_blob_use_knot_scoped_auth_only_after_anon_refusal() {
    use std::sync::Arc;
    use std::sync::atomic::{AtomicUsize, Ordering};

    let appview = MockServer::start().await;
    let plc = MockServer::start().await;
    let owner_pds = MockServer::start().await;
    let knot = MockServer::start().await;
    let commit_sha = "1234567890abcdef1234567890abcdef12345678";

    Mock::given(method("GET"))
        .and(path("/did:plc:privrepo"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "service": [{
                "id": "#atproto_pds",
                "type": "AtprotoPersonalDataServer",
                "serviceEndpoint": knot.uri()
            }]
        })))
        .mount(&plc)
        .await;
    Mock::given(method("GET"))
        .and(path("/did:plc:privowner"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "alsoKnownAs": ["at://owner.test"],
            "service": [{
                "id": "#atproto_pds",
                "type": "AtprotoPersonalDataServer",
                "serviceEndpoint": owner_pds.uri()
            }]
        })))
        .mount(&plc)
        .await;
    Mock::given(method("GET"))
        .and(path("/xrpc/com.atproto.repo.getRecord"))
        .and(query_param("repo", "did:plc:privowner"))
        .and(query_param("collection", "org.tangled.repo.declaration"))
        .and(query_param("rkey", "secret-pkg"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "value": { "repo": "did:plc:privrepo" }
        })))
        .mount(&owner_pds)
        .await;

    // Knot requires scoped Bearer JWTs on private repo (higher priority for authenticated matchers)
    Mock::given(method("GET"))
        .and(path("/xrpc/com.atproto.repo.getRecord"))
        .and(query_param("repo", "did:plc:privrepo"))
        .and(query_param("collection", "org.tangled.repo.manifest"))
        .and(header("authorization", "Bearer tok:com.atproto.repo.getRecord"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "value": {
                "declaration": { "owner": "did:plc:privowner", "name": "secret-pkg" },
                "visibility": "private"
            }
        })))
        .with_priority(1)
        .mount(&knot)
        .await;
    Mock::given(method("GET"))
        .and(path("/xrpc/com.atproto.repo.getRecord"))
        .and(query_param("repo", "did:plc:privrepo"))
        .and(query_param("collection", "org.tangled.git.refs"))
        .and(header("authorization", "Bearer tok:com.atproto.repo.getRecord"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "value": { "defaultBranch": "main" }
        })))
        .with_priority(1)
        .mount(&knot)
        .await;
    Mock::given(method("GET"))
        .and(path("/xrpc/org.tangled.git.getBranch"))
        .and(query_param("repo", "did:plc:privrepo"))
        .and(header("authorization", "Bearer tok:org.tangled.git.getBranch"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "name": "main",
            "hash": commit_sha
        })))
        .with_priority(1)
        .mount(&knot)
        .await;
    Mock::given(method("GET"))
        .and(path("/xrpc/org.tangled.git.getBlob"))
        .and(query_param("repo", "did:plc:privrepo"))
        .and(header("authorization", "Bearer tok:org.tangled.git.getBlob"))
        .respond_with(ResponseTemplate::new(200).set_body_string("pkgname=secret-pkg\n"))
        .with_priority(1)
        .mount(&knot)
        .await;

    // Anonymous requests to knot return 401
    Mock::given(method("GET"))
        .respond_with(ResponseTemplate::new(401).set_body_string("auth required"))
        .with_priority(10)
        .mount(&knot)
        .await;

    let http = build_http_client().unwrap();
    let cfg = ResolveConfig {
        appview_url: appview.uri(),
        plc_url: plc.uri(),
        include_stars: false,
    };
    let mint_calls = Arc::new(AtomicUsize::new(0));
    let mc = mint_calls.clone();
    let auth_cb = move |_host: String, lxm: &'static str| {
        mc.fetch_add(1, Ordering::SeqCst);
        Box::pin(async move { Some(SecretString::from(format!("tok:{lxm}"))) })
            as std::pin::Pin<Box<dyn std::future::Future<Output = Option<SecretString>> + Send>>
    };

    let resolved = resolve_repo_with_auth(&http, &cfg, "did:plc:privrepo", None, None, Some(&auth_cb))
        .await
        .unwrap();
    assert_eq!(resolved.visibility, "private");
    assert_eq!(resolved.provenance_claim, ProvenanceClaim::Verified);
    assert_eq!(resolved.commit_oid.as_deref(), Some(commit_sha));

    let (norm, bytes) = fetch_blob_bytes_with_auth(
        &http,
        &knot.uri(),
        "did:plc:privrepo",
        commit_sha,
        "PKGBUILD",
        1024,
        Some(&auth_cb),
    )
    .await
    .unwrap();
    assert_eq!(norm, "PKGBUILD");
    assert_eq!(bytes, b"pkgname=secret-pkg\n");
    assert!(mint_calls.load(Ordering::SeqCst) >= 4);

    // PLC and Owner PDS must NEVER receive Authorization headers!
    for srv in [&plc, &owner_pds, &appview] {
        for req in srv.received_requests().await.unwrap() {
            assert!(
                !req.headers.contains_key("authorization"),
                "leaked Authorization to non-knot endpoint {}",
                req.url
            );
        }
    }
}

#[test]
fn select_account_respects_flag_over_pinned_maur_user_over_default() {
    let dir = tempfile::tempdir().unwrap();
    let a1 = StoredAccount {
        did: "did:plc:alice".into(),
        handle: "alice.test".into(),
        pds: "https://pds.test".into(),
        method: Method::Password,
    };
    let a2 = StoredAccount {
        did: "did:plc:work".into(),
        handle: "work.test".into(),
        pds: "https://pds.test".into(),
        method: Method::Password,
    };
    update_accounts(dir.path(), |a| {
        a.upsert(a1.clone());
        a.upsert(a2.clone());
        a.default = Some(a1.did.clone());
    })
    .unwrap();

    // Default when neither flag nor pin
    assert_eq!(
        select_account_with_pin(dir.path(), None, None).unwrap().did,
        "did:plc:alice"
    );
    // Pinned maur.user overrides default
    assert_eq!(
        select_account_with_pin(dir.path(), None, Some("work.test")).unwrap().did,
        "did:plc:work"
    );
    // Explicit --account flag overrides pinned maur.user
    assert_eq!(
        select_account_with_pin(dir.path(), Some("alice.test"), Some("work.test"))
            .unwrap()
            .did,
        "did:plc:alice"
    );
    // Pinned unknown account fails clearly with AuthRequired mentioning maur.user
    let err = select_account_with_pin(dir.path(), None, Some("ghost.test")).unwrap_err();
    assert_eq!(err.exit_code(), ExitCode::AuthRequired);
    assert!(err.to_string().contains("maur.user"));
}
