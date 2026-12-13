use super::*;

/// A manual compaction's notifications and result carry the host operation identity.
///
/// The adapter once named the attempt after the `/compact` input's own uuid, so the host
/// settled its own record from the result and kept the notifications as a second compaction:
/// the transcript drew `Context compacted` twice for one `/compact`.
#[tokio::test]
async fn manual_compaction_reports_the_host_operation_identity() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = scripted_peer(vec![|_| {
        let system = |fields: Value| {
            let mut frame = json!({"type": "system", "uuid": uuid::Uuid::new_v4().to_string()});
            frame
                .as_object_mut()
                .unwrap()
                .extend(fields.as_object().unwrap().clone());
            frame
        };
        vec![
            system(json!({"subtype": "status", "status": "compacting"})),
            system(json!({"subtype": "compact_boundary", "compact_metadata":
                {"trigger": "manual", "pre_tokens": 62121, "post_tokens": 13787}})),
            system(json!({"subtype": "status", "status": null, "compact_result": "success"})),
            json!({"type": "result", "subtype": "success", "is_error": false,
                "local_command": "compact", "uuid": uuid::Uuid::new_v4().to_string()}),
        ]
    }]);
    let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
    let context = operation_context();
    let operation_id = context.id().clone();
    let request = forge_provider_api::CompactionRequest {
        scope: forge_provider_api::EventScope::SessionOperation {
            thread_id: forge_provider_api::testing::root_thread("claude-owner"),
            operation_id: operation_id.clone(),
        },
    };
    let compacted = provider
        .thread_compact(context, &opened.binding.id, request)
        .await
        .unwrap()
        .compaction;
    let command = &launcher.frames("user")[0];
    assert_eq!(command["message"]["content"][0]["text"], "/compact");
    assert!(command.get("client_composed").is_none());
    assert_eq!(compacted.id, operation_id.as_str());
    assert_eq!(compacted.result.context_tokens_after, Some(13787));
    let mut observed = Vec::new();
    while let Some(envelope) = opened.events.try_next().unwrap() {
        if let forge_provider_api::ProviderEvent::Thread {
            event: forge_provider_api::ThreadEvent::CompactionUpdated { compaction, .. },
            ..
        } = envelope.event
        {
            observed.push(compaction.id.clone());
        }
    }
    assert!(!observed.is_empty());
    assert!(
        observed.iter().all(|id| id == operation_id.as_str()),
        "{observed:?}"
    );
    provider.shutdown(operation_context()).await.unwrap();
}

/// Compaction the CLI starts on its own mid-turn is reported on the running turn.
///
/// The adapter once dropped these frames unless a Forge `/compact` was active, so Harness never
/// learned the context had been replaced.
#[tokio::test]
async fn automatic_compaction_is_reported_on_the_running_turn() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = scripted_peer(vec![|uuids| {
        let system = |fields: Value| {
            let mut frame = json!({"type": "system", "uuid": uuid::Uuid::new_v4().to_string()});
            frame
                .as_object_mut()
                .unwrap()
                .extend(fields.as_object().unwrap().clone());
            frame
        };
        let mut frames = vec![
            lifecycle(&uuids[0], "queued"),
            lifecycle(&uuids[0], "started"),
        ];
        frames.extend(text_message("msg-1", &["working"]));
        frames.extend([
            system(json!({"subtype": "status", "status": "compacting"})),
            system(json!({"subtype": "compact_boundary", "compact_metadata":
                {"trigger": "auto", "pre_tokens": 972171, "post_tokens": 17495}})),
            system(json!({"subtype": "status", "status": null, "compact_result": "success"})),
            lifecycle(&uuids[0], "completed"),
            result_success(),
        ]);
        frames
    }]);
    let (provider, mut opened) = open(launcher, directory.path()).await;
    let scope = start_prompt(&provider, &opened.binding.id, "turn-1").await;
    let (events, _) = until_completed(&mut opened.events).await;

    let updates: Vec<_> = events
        .iter()
        .filter_map(|event| match event {
            forge_provider_api::ProviderEvent::Thread {
                event:
                    forge_provider_api::ThreadEvent::CompactionUpdated {
                        turn_id,
                        compaction,
                    },
                ..
            } => Some((turn_id.clone(), compaction.clone())),
            _ => None,
        })
        .collect();
    let (turn_id, last) = updates.last().expect("the compaction was reported");
    assert_eq!(turn_id.as_ref(), Some(&scope.turn_id));
    assert_eq!(last.state, forge_provider_api::CompactionState::Completed);
    assert!(!last.manual);
    assert_eq!(last.result.pre_compaction_tokens, Some(972171));
    assert_eq!(last.result.post_compaction_tokens, Some(17495));
    assert_eq!(last.result.context_tokens_before, Some(972171));
    assert_eq!(last.result.context_tokens_after, Some(17495));
    assert_eq!(last.result.tokens_removed, Some(972171 - 17495));
    assert!(updates.iter().all(|(_, update)| update.id == last.id));
    provider.shutdown(operation_context()).await.unwrap();
}

/// A `/compact` the CLI declines keeps the CLI's own words as the explanation.
///
/// With too little conversation the CLI answers "Not enough messages to compact." through a
/// failed compaction status, whose `compact_error` it sends only in some sessions, and through
/// the command's result text. The adapter once kept neither, so the transcript read
/// `Context compaction failed` and the notice `context compaction failed (Unknown)`.
#[tokio::test]
async fn declined_compaction_keeps_the_cli_explanation() {
    let directory = tempfile::tempdir().unwrap();
    fn declined(compact_error: Option<&str>) -> Vec<Value> {
        let mut status = json!({"type": "system", "subtype": "status", "status": null,
            "compact_result": "failed", "uuid": uuid::Uuid::new_v4().to_string()});
        if let Some(compact_error) = compact_error {
            status["compact_error"] = json!(compact_error);
        }
        vec![
            status,
            json!({"type": "result", "subtype": "success", "is_error": false,
                "result": "Not enough messages to compact.", "local_command": "compact",
                "uuid": uuid::Uuid::new_v4().to_string()}),
        ]
    }
    let launcher = scripted_peer(vec![
        |_| declined(Some("Not enough messages to compact.")),
        |_| declined(None),
    ]);
    let (provider, opened) = open(launcher, directory.path()).await;
    for _ in 0..2 {
        let context = operation_context();
        let request = forge_provider_api::CompactionRequest {
            scope: forge_provider_api::EventScope::SessionOperation {
                thread_id: forge_provider_api::testing::root_thread("claude-owner"),
                operation_id: context.id().clone(),
            },
        };
        let compaction = provider
            .thread_compact(context, &opened.binding.id, request)
            .await
            .unwrap()
            .compaction;
        assert_eq!(
            compaction.state,
            forge_provider_api::CompactionState::Failed
        );
        assert_eq!(
            compaction
                .result
                .provider_explanation
                .as_ref()
                .map(forge_provider_api::SanitizedMessage::as_str),
            Some("Not enough messages to compact.")
        );
    }
    provider.shutdown(operation_context()).await.unwrap();
}
