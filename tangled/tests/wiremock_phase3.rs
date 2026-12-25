use std::sync::Arc;
use std::sync::atomic::{AtomicUsize, Ordering};

use serde_json::json;
use wiremock::matchers::{method, path, query_param, query_param_is_missing};
use wiremock::{Mock, MockServer, ResponseTemplate};

use maur_tangled::error::{Error, ExitCode, Result};
use maur_tangled::feedback::{
    CreatedRecord, FeedbackWriteBackend, WriteOutcome, execute_feedback_post,
    execute_feedback_setup, list_feedback_comments, parse_canonical_ticket_uri,
    resolve_feedback_thread,
};
use maur_tangled::protocol::SettlementStatus;
use maur_tangled::search::build_http_client;
use maur_tangled::vote::{HttpStarBackend, await_record, execute_unvote, execute_vote};

#[tokio::test]
async fn vote_is_idempotent_and_unvote_deletes_all_duplicate_star_records() {
    let pds = MockServer::start().await;
    let appview = MockServer::start().await;
    let http = build_http_client().unwrap();

    // Page 1 of user's PDS listRecords: 1 match + 1 unrelated star + cursor "p2"
    Mock::given(method("GET"))
        .and(path("/xrpc/com.atproto.repo.listRecords"))
        .and(query_param("repo", "did:plc:alice"))
        .and(query_param("collection", "org.tangled.feed.star"))
        .and(query_param_is_missing("cursor"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "records": [
                {
                    "uri": "at://did:plc:alice/org.tangled.feed.star/rkey1",
                    "value": { "subject": { "$type": "org.tangled.feed.star#repo", "identity": "did:plc:repo1" } }
                },
                {
                    "uri": "at://did:plc:alice/org.tangled.feed.star/other",
                    "value": { "subject": { "$type": "org.tangled.feed.star#repo", "identity": "did:plc:otherrepo" } }
                }
            ],
            "cursor": "p2"
        })))
        .mount(&pds)
        .await;

    // Page 2: duplicate star for did:plc:repo1
    Mock::given(method("GET"))
        .and(path("/xrpc/com.atproto.repo.listRecords"))
        .and(query_param("cursor", "p2"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "records": [
                {
                    "uri": "at://did:plc:alice/org.tangled.feed.star/rkey2",
                    "value": { "subject": { "$type": "org.tangled.feed.star#repo", "identity": "did:plc:repo1" } }
                }
            ]
        })))
        .mount(&pds)
        .await;

    Mock::given(method("POST"))
        .and(path("/xrpc/com.atproto.repo.deleteRecord"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({})))
        .expect(2)
        .mount(&pds)
        .await;

    // Bobbin awaitRecord for deletes MUST omit `cid`
    Mock::given(method("GET"))
        .and(path("/xrpc/org.tangled.bobbin.awaitRecord"))
        .and(query_param_is_missing("cid"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({ "status": "deleted" })))
        .expect(2)
        .mount(&appview)
        .await;

    let backend = HttpStarBackend {
        http: &http,
        pds_url: pds.uri(),
        bearer: "pds-tok".into(),
    };

    // Idempotent vote detects existing duplicates without creating a 3rd record
    let v = execute_vote(
        &backend,
        &http,
        &appview.uri(),
        "did:plc:alice",
        "alice.test",
        "did:plc:repo1",
        false,
    )
    .await
    .unwrap();
    assert_eq!(v.action, "already_voted");
    assert!(v.duplicate_records);
    assert_eq!(v.uris.len(), 2);

    // Complete unvote deletes BOTH duplicate records
    let u = execute_unvote(
        &backend,
        &http,
        &appview.uri(),
        "did:plc:alice",
        "alice.test",
        "did:plc:repo1",
    )
    .await
    .unwrap();
    assert_eq!(u.action, "unvoted");
    assert_eq!(u.deleted_count, 2);
    assert!(u.duplicate_records);
    assert_eq!(u.settlement, Some(SettlementStatus::Deleted));
}

#[tokio::test]
async fn await_record_maps_all_settlement_outcomes() {
    let appview = MockServer::start().await;
    let http = build_http_client().unwrap();

    Mock::given(method("GET"))
        .and(path("/xrpc/org.tangled.bobbin.awaitRecord"))
        .and(query_param("uri", "at://did:plc:a/org.tangled.feed.star/1"))
        .and(query_param("cid", "cid1"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({ "status": "indexed" })))
        .mount(&appview)
        .await;

    Mock::given(method("GET"))
        .and(path("/xrpc/org.tangled.bobbin.awaitRecord"))
        .and(query_param("uri", "at://did:plc:a/org.tangled.feed.star/2"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "status": "rejected",
            "reason": "invalid",
            "detail": "bad subject"
        })))
        .mount(&appview)
        .await;

    Mock::given(method("GET"))
        .and(path("/xrpc/org.tangled.bobbin.awaitRecord"))
        .and(query_param("uri", "at://did:plc:a/org.tangled.feed.star/3"))
        .respond_with(ResponseTemplate::new(503).set_body_json(json!({ "error": "Overloaded" })))
        .mount(&appview)
        .await;

    Mock::given(method("GET"))
        .and(path("/xrpc/org.tangled.bobbin.awaitRecord"))
        .and(query_param("uri", "at://did:plc:a/org.tangled.feed.star/4"))
        .respond_with(ResponseTemplate::new(400).set_body_json(json!({ "error": "NotSettled" })))
        .mount(&appview)
        .await;

    assert_eq!(
        await_record(&http, &appview.uri(), "at://did:plc:a/org.tangled.feed.star/1", Some("cid1")).await,
        SettlementStatus::Indexed
    );
    assert_eq!(
        await_record(&http, &appview.uri(), "at://did:plc:a/org.tangled.feed.star/2", None).await,
        SettlementStatus::Rejected {
            reason: Some("invalid".into()),
            detail: Some("bad subject".into()),
        }
    );
    assert_eq!(
        await_record(&http, &appview.uri(), "at://did:plc:a/org.tangled.feed.star/3", None).await,
        SettlementStatus::Overloaded
    );
    assert_eq!(
        await_record(&http, &appview.uri(), "at://did:plc:a/org.tangled.feed.star/4", None).await,
        SettlementStatus::NotSettled
    );
}

#[tokio::test]
async fn feedback_rejects_cross_repo_uris_and_prs_and_keeps_hints_unverified() {
    let knot = MockServer::start().await;
    let http = build_http_client().unwrap();

    // 1. Cross-repo authority rejected locally with exit 6
    let cross = parse_canonical_ticket_uri(
        "at://did:plc:upstream/org.tangled.track.ticket/42",
        "did:plc:pkgrepo",
    )
    .unwrap_err();
    assert_eq!(cross.exit_code(), ExitCode::ProvenanceFailed);

    // 2. PR ticket (has targetBranch) rejected with exit 6
    Mock::given(method("GET"))
        .and(path("/xrpc/com.atproto.repo.getRecord"))
        .and(query_param("repo", "did:plc:pkgrepo"))
        .and(query_param("collection", "org.tangled.track.ticket"))
        .and(query_param("rkey", "99"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "uri": "at://did:plc:pkgrepo/org.tangled.track.ticket/99",
            "cid": "cid-pr",
            "value": { "title": "PR", "state": "open", "targetBranch": "main" }
        })))
        .mount(&knot)
        .await;
    let pr_err = resolve_feedback_thread(
        &http,
        &knot.uri(),
        "did:plc:pkgrepo",
        Some("at://did:plc:pkgrepo/org.tangled.track.ticket/99"),
        false,
    )
    .await
    .unwrap_err();
    assert_eq!(pr_err.exit_code(), ExitCode::ProvenanceFailed);

    // 3. Unconfigured URI with include_hints=true returns strictly verified=false hints
    Mock::given(method("GET"))
        .and(path("/xrpc/com.atproto.repo.listRecords"))
        .and(query_param("repo", "did:plc:pkgrepo"))
        .and(query_param("collection", "org.tangled.track.ticket"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "records": [
                {
                    "uri": "at://did:plc:pkgrepo/org.tangled.track.ticket/7",
                    "cid": "cid-7",
                    "value": {
                        "title": "package-feedback",
                        "state": "open",
                        "tangledLabels": ["package-feedback"]
                    }
                }
            ]
        })))
        .mount(&knot)
        .await;

    let hinted = resolve_feedback_thread(&http, &knot.uri(), "did:plc:pkgrepo", None, true)
        .await
        .unwrap();
    assert!(hinted.canonical.is_none());
    assert_eq!(hinted.hints.len(), 1);
    assert!(!hinted.hints[0].verified);
    assert_eq!(hinted.hints[0].rkey, "7");
}

struct MockWriter {
    calls: Arc<AtomicUsize>,
    stale_before_ok: usize,
    force_maybe_written: bool,
}

impl FeedbackWriteBackend for MockWriter {
    async fn create_comment(
        &self,
        repo_did: &str,
        _ticket_rkey: &str,
        _ticket_cid: &str,
        _reply_rkey: Option<&str>,
        _body: &str,
    ) -> Result<WriteOutcome<CreatedRecord>> {
        let idx = self.calls.fetch_add(1, Ordering::SeqCst);
        if self.force_maybe_written {
            return Ok(WriteOutcome::MaybeWritten("network timeout after send".into()));
        }
        if idx < self.stale_before_ok {
            return Ok(WriteOutcome::StaleCid("stale cid".into()));
        }
        Ok(WriteOutcome::Written(CreatedRecord {
            uri: format!("at://{repo_did}/org.tangled.feed.comment/c-new"),
            rkey: "c-new".into(),
            cid: "cid-new".into(),
        }))
    }

    async fn ensure_feedback_label(&self, _repo_did: &str) {}

    async fn create_feedback_issue(
        &self,
        repo_did: &str,
        _title: &str,
        _body: &str,
    ) -> Result<WriteOutcome<CreatedRecord>> {
        self.calls.fetch_add(1, Ordering::SeqCst);
        Ok(WriteOutcome::Written(CreatedRecord {
            uri: format!("at://{repo_did}/org.tangled.track.ticket/10"),
            rkey: "10".into(),
            cid: "cid-10".into(),
        }))
    }
}

#[tokio::test]
async fn feedback_post_retries_stale_cid_and_recovers_maybe_written_without_double_post() {
    let knot = MockServer::start().await;
    let http = build_http_client().unwrap();
    let state = tempfile::tempdir().unwrap();

    Mock::given(method("GET"))
        .and(path("/xrpc/com.atproto.repo.getRecord"))
        .and(query_param("repo", "did:plc:pkgrepo"))
        .and(query_param("collection", "org.tangled.track.ticket"))
        .and(query_param("rkey", "1"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "uri": "at://did:plc:pkgrepo/org.tangled.track.ticket/1",
            "cid": "cid-fresh",
            "value": { "title": "package-feedback", "state": "open" }
        })))
        .mount(&knot)
        .await;

    // 1. Stale CID retries twice and succeeds on attempt 3
    let calls1 = Arc::new(AtomicUsize::new(0));
    let w1 = MockWriter {
        calls: calls1.clone(),
        stale_before_ok: 2,
        force_maybe_written: false,
    };
    let posted = execute_feedback_post(
        &w1,
        &http,
        state.path(),
        &knot.uri(),
        "did:plc:pkgrepo",
        "1",
        None,
        "did:plc:alice",
        "Builds cleanly on 6.12!",
        false,
    )
    .await
    .unwrap();
    assert_eq!(posted.retries, 2);
    assert!(!posted.recovered_from_journal);
    assert_eq!(calls1.load(Ordering::SeqCst), 3);

    // 2. MaybeWritten records journal & exits 8; --resume finds already-written comment and does 0 writes
    let calls2 = Arc::new(AtomicUsize::new(0));
    let w2 = MockWriter {
        calls: calls2.clone(),
        stale_before_ok: 0,
        force_maybe_written: true,
    };
    let err = execute_feedback_post(
        &w2,
        &http,
        state.path(),
        &knot.uri(),
        "did:plc:pkgrepo",
        "1",
        None,
        "did:plc:alice",
        "Unique review body",
        false,
    )
    .await
    .unwrap_err();
    assert!(matches!(err, Error::MaybeWritten { .. }));
    assert_eq!(err.exit_code(), ExitCode::MaybeWritten);
    assert_eq!(calls2.load(Ordering::SeqCst), 1);

    // Knot actually accepted the comment before timeout: listRecords now contains it!
    Mock::given(method("GET"))
        .and(path("/xrpc/com.atproto.repo.listRecords"))
        .and(query_param("repo", "did:plc:pkgrepo"))
        .and(query_param("collection", "org.tangled.feed.comment"))
        .respond_with(ResponseTemplate::new(200).set_body_json(json!({
            "records": [
                {
                    "uri": "at://did:plc:pkgrepo/org.tangled.feed.comment/c-accepted",
                    "cid": "cid-accepted",
                    "value": {
                        "subject": { "uri": "at://did:plc:pkgrepo/org.tangled.track.ticket/1" },
                        "author": "did:plc:alice",
                        "body": { "content": "Unique review body" },
                        "createdAt": "2026-12-23T00:00:00Z"
                    }
                }
            ]
        })))
        .mount(&knot)
        .await;

    // Verify list_feedback_comments reads it cleanly too
    let listed = list_feedback_comments(&http, &knot.uri(), "did:plc:pkgrepo", "1", 50, None)
        .await
        .unwrap();
    assert_eq!(listed.comments.len(), 1);
    assert_eq!(listed.comments[0].rkey, "c-accepted");

    let calls3 = Arc::new(AtomicUsize::new(0));
    let w3 = MockWriter {
        calls: calls3.clone(),
        stale_before_ok: 0,
        force_maybe_written: false,
    };
    let recovered = execute_feedback_post(
        &w3,
        &http,
        state.path(),
        &knot.uri(),
        "did:plc:pkgrepo",
        "1",
        None,
        "did:plc:alice",
        "Unique review body",
        true,
    )
    .await
    .unwrap();
    assert!(recovered.recovered_from_journal);
    assert_eq!(recovered.rkey, "c-accepted");
    assert_eq!(calls3.load(Ordering::SeqCst), 0, "must NOT double-post on --resume!");

    // 3. Resumable feedback setup does not create duplicate issues
    let setup_calls = Arc::new(AtomicUsize::new(0));
    let ws = MockWriter {
        calls: setup_calls.clone(),
        stale_before_ok: 0,
        force_maybe_written: false,
    };
    let s1 = execute_feedback_setup(
        &ws,
        &http,
        state.path(),
        &knot.uri(),
        "did:plc:pkgrepo",
        "did:plc:alice",
        "package-feedback",
        None,
        false,
    )
    .await
    .unwrap();
    assert!(!s1.resumed);
    assert_eq!(s1.ticket_rkey, "10");
    assert_eq!(setup_calls.load(Ordering::SeqCst), 1);

    let s2 = execute_feedback_setup(
        &ws,
        &http,
        state.path(),
        &knot.uri(),
        "did:plc:pkgrepo",
        "did:plc:alice",
        "package-feedback",
        None,
        true,
    )
    .await
    .unwrap();
    assert!(s2.resumed);
    assert_eq!(s2.ticket_uri, s1.ticket_uri);
    assert_eq!(setup_calls.load(Ordering::SeqCst), 1, "resumed setup must not create duplicate issue");
}
