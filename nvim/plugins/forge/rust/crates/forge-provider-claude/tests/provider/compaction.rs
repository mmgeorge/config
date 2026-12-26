use super::*;

fn system(update: peer::System) -> Reply {
    Reply::System {
        uuid: uuid::Uuid::new_v4(),
        update,
    }
}

fn compact_result(result: Option<&'static str>) -> Reply {
    Reply::Result(peer::TurnResult {
        subtype: "success",
        is_error: false,
        result: result.map(Into::into),
        local_command: Some("compact"),
        uuid: uuid::Uuid::new_v4(),
        duration_ms: None,
        num_turns: None,
        stop_reason: None,
        usage: None,
        terminal_reason: None,
        errors: Vec::new(),
    })
}

fn compaction_frames(trigger: &str, before: u64, after: u64) -> [Reply; 3] {
    [
        system(peer::System::Status {
            status: Some("compacting"),
            compact_result: None,
            compact_error: None,
        }),
        system(peer::System::CompactBoundary {
            compact_metadata: peer::Compaction {
                trigger: trigger.into(),
                pre_tokens: before,
                post_tokens: after,
            },
        }),
        system(peer::System::Status {
            status: None,
            compact_result: Some("success"),
            compact_error: None,
        }),
    ]
}

/// A manual compaction's notifications and result carry the host operation identity.
///
/// The adapter once named the attempt after the `/compact` input's own uuid, so the host
/// settled its own record from the result and kept the notifications as a second compaction:
/// the transcript drew `Context compacted` twice for one `/compact`.
#[tokio::test]
async fn manual_compaction_reports_the_host_operation_identity() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = scripted_peer(vec![|_| {
        let mut frames = compaction_frames("manual", 62121, 13787).to_vec();
        frames.push(compact_result(None));
        frames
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
    assert_eq!(command.message.content[0].text(), "/compact");
    assert!(command.client_composed.is_none());
    assert_eq!(compacted.id, operation_id.as_str());
    assert_eq!(compacted.result.context_tokens_after, Some(13787));
    let mut compaction_ids = Vec::new();
    while let Some(envelope) = opened.events.try_next().unwrap() {
        if let forge_provider_api::ProviderEvent::Thread {
            event: forge_provider_api::ThreadEvent::CompactionUpdated { compaction, .. },
            ..
        } = envelope.event
        {
            compaction_ids.push(compaction.id.clone());
        }
    }
    assert!(!compaction_ids.is_empty());
    assert!(
        compaction_ids.iter().all(|id| id == operation_id.as_str()),
        "{compaction_ids:?}"
    );
    provider.shutdown(operation_context()).await.unwrap();
}

/// Compaction the CLI starts on its own mid-turn is reported on the running turn.
///
/// The adapter once dropped these frames unless a Forge `/compact` was active, so Harness never
/// learned the context had been replaced.
#[tokio::test]
async fn automatic_compaction_keeps_the_turn_identity() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = scripted_peer(vec![|uuids| {
        let mut frames = first_reply(uuids);
        frames.extend(compaction_frames("auto", 972171, 17495));
        frames.extend([lifecycle(&uuids[0], "completed"), result_success()]);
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

#[tokio::test]
async fn native_compaction_progress_updates_one_record() {
    use forge_provider_api::{CompactionState, ProviderEvent, ThreadEvent};
    let directory = tempfile::tempdir().unwrap();
    let launcher = scripted_peer(vec![|uuids| {
        let mut frames = first_reply(uuids);
        frames.extend([
            Reply::CompactStart {
                uuid: uuid::Uuid::new_v4(),
            },
            Reply::CompactProgress {
                uuid: uuid::Uuid::new_v4(),
                compact_metadata: peer::Compaction {
                    trigger: "auto".into(),
                    pre_tokens: 1200,
                    post_tokens: 240,
                },
            },
            Reply::CompactEnd {
                uuid: uuid::Uuid::new_v4(),
            },
            lifecycle(&uuids[0], "completed"),
            result_success(),
        ]);
        frames
    }]);
    let (provider, mut opened) = open(launcher, directory.path()).await;
    start_prompt(&provider, &opened.binding.id, "turn-1").await;
    let (events, _) = until_completed(&mut opened.events).await;
    let updates: Vec<_> = events
        .into_iter()
        .filter_map(|event| match event {
            ProviderEvent::Thread {
                event: ThreadEvent::CompactionUpdated { compaction, .. },
                ..
            } => Some(compaction),
            _ => None,
        })
        .collect();
    let [start, progress, end] = updates.as_slice() else {
        panic!("expected three compaction updates")
    };
    assert_eq!(start.id, end.id);
    assert_eq!(progress.id, end.id);
    assert_eq!(progress.state, CompactionState::Running);
    assert_eq!(progress.result.post_compaction_tokens, Some(240));
    assert_eq!(end.state, CompactionState::Completed);
    provider.shutdown(operation_context()).await.unwrap();
}

/// A `/compact` the CLI declines keeps the CLI's own words as the explanation.
///
/// With too little history the CLI answers "Not enough messages to compact." through a
/// failed compaction status, whose `compact_error` it sends only in some sessions, and through
/// the command's result text. The adapter once kept neither, so the transcript read
/// `Context compaction failed` and the notice `context compaction failed (Unknown)`.
#[tokio::test]
async fn declined_compaction_keeps_the_cli_explanation() {
    let directory = tempfile::tempdir().unwrap();
    fn declined(compact_error: Option<&str>) -> Vec<Reply> {
        vec![
            system(peer::System::Status {
                status: None,
                compact_result: Some("failed"),
                compact_error: compact_error.map(str::to_owned),
            }),
            compact_result(Some("Not enough messages to compact.")),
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
