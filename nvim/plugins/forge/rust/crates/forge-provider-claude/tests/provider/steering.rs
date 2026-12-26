use super::*;

/// Report each tracked steer once before its answer, whether folded into the running CLI
/// turn or deferred to a follow-up that supersedes the first result.
#[tokio::test]
async fn tracked_steers_report_consumption_before_their_answer() {
    let folded: ScriptedReply = |uuids| {
        let mut frames = vec![
            lifecycle(&uuids[1], "queued"),
            lifecycle(&uuids[1], "started"),
        ];
        frames.extend(text_message("msg-2", &[" second"]));
        frames.extend([
            lifecycle(&uuids[1], "completed"),
            lifecycle(&uuids[0], "completed"),
            result_success(),
        ]);
        frames
    };
    let deferred: ScriptedReply = |uuids| {
        // A queued follow-up supersedes the previous native result.
        let mut superseded = result_success();
        superseded.turn_result().is_error = true;
        superseded
            .turn_result()
            .errors
            .push("superseded failure".into());
        let mut frames = vec![
            lifecycle(&uuids[1], "queued"),
            lifecycle(&uuids[0], "completed"),
            superseded,
            lifecycle(&uuids[1], "started"),
        ];
        frames.extend(text_message("msg-2", &[" second"]));
        frames.extend([lifecycle(&uuids[1], "completed"), result_success()]);
        frames
    };
    for answer in [folded, deferred] {
        let directory = tempfile::tempdir().unwrap();
        let launcher = scripted_peer(vec![first_reply, answer]);
        let (provider, mut opened) = open(launcher, directory.path()).await;
        let binding = opened.binding.id.clone();
        let scope = start_prompt(&provider, &binding, "turn-1").await;
        until_message(&mut opened.events).await;
        let mut request = steering_request(scope.clone(), "more", "steer");
        let receipt = &request.receipt;
        let (reporter, handoff) = forge_provider_api::submission::SendReporter::channel(
            binding.clone(),
            scope,
            receipt.id().clone(),
            receipt.attempt_id().unwrap(),
        );
        request.send = Some(reporter);
        steer(&provider, &binding, request).await;
        assert!(handoff.current().unwrap().is_some());
        let (events, completed) = until_completed(&mut opened.events).await;
        assert_eq!(
            consumption_trace(&events),
            ["user more steer", "user done", " second"]
        );
        assert_eq!(completed.result().failure_message(), None);
        assert!(matches!(
            completed.result().outcome(),
            forge_provider_api::turn::TurnOutcome::Completed { .. }
        ));
        provider.shutdown(operation_context()).await.unwrap();
    }
}

/// Only a steer the CLI starts reports consumption, and only once: the prompt, a cancelled steer,
/// and a steer that completes without starting report nothing.
#[tokio::test]
async fn only_started_steers_report_consumption() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = scripted_peer(vec![
        first_reply,
        |uuids| {
            vec![
                lifecycle(&uuids[1], "queued"),
                lifecycle(&uuids[1], "cancelled"),
            ]
        },
        |uuids| {
            vec![
                lifecycle(&uuids[2], "queued"),
                lifecycle(&uuids[2], "completed"),
            ]
        },
        |uuids| {
            let mut frames = vec![
                lifecycle(&uuids[3], "queued"),
                lifecycle(&uuids[3], "started"),
                lifecycle(&uuids[3], "started"),
            ];
            frames.extend(text_message("msg-2", &[" second"]));
            frames.extend([
                lifecycle(&uuids[3], "completed"),
                lifecycle(&uuids[0], "completed"),
                result_success(),
            ]);
            frames
        },
    ]);
    let (provider, mut opened) = open(launcher, directory.path()).await;
    let binding = opened.binding.id.clone();
    let scope = start_prompt(&provider, &binding, "turn-1").await;
    until_message(&mut opened.events).await;
    for request in [
        steering_request(scope.clone(), "cancelled", "cancelled"),
        steering_request(scope.clone(), "skipped", "skipped"),
        steering_request(scope, "twice", "twice"),
    ] {
        provider
            .turn_steer(operation_context(), &binding, request)
            .await
            .unwrap();
    }
    let (events, _) = until_completed(&mut opened.events).await;
    assert_eq!(
        consumption_trace(&events),
        ["user twice twice", "user done", " second"]
    );
    provider.shutdown(operation_context()).await.unwrap();
}

/// A steer its interrupted invocation never started cannot report into the next invocation.
#[tokio::test]
async fn stale_steer_start_reports_nothing_to_a_successor() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = scripted_peer(vec![
        first_reply,
        |uuids| vec![lifecycle(&uuids[1], "queued")],
        |uuids| {
            let mut frames = vec![
                lifecycle(&uuids[1], "started"),
                lifecycle(&uuids[2], "queued"),
                lifecycle(&uuids[2], "started"),
            ];
            frames.extend(text_message("msg-3", &["next"]));
            frames.extend([lifecycle(&uuids[2], "completed"), result_success()]);
            frames
        },
    ]);
    let (provider, mut opened) = open(launcher, directory.path()).await;
    let binding = opened.binding.id.clone();
    let scope = start_prompt(&provider, &binding, "turn-1").await;
    until_message(&mut opened.events).await;
    steer(
        &provider,
        &binding,
        steering_request(scope.clone(), "late", "late"),
    )
    .await;
    interrupt(&provider, &binding, scope).await;
    let (first, completed) = until_completed(&mut opened.events).await;
    assert_eq!(
        completed.result().outcome(),
        forge_provider_api::turn::TurnOutcome::Interrupted
    );
    assert!(
        consumption_trace(&first)
            .iter()
            .all(|entry| !entry.starts_with("user"))
    );
    start_prompt(&provider, &binding, "turn-2").await;
    let (second, _) = until_completed(&mut opened.events).await;
    assert_eq!(consumption_trace(&second), ["next"]);
    provider.shutdown(operation_context()).await.unwrap();
}
