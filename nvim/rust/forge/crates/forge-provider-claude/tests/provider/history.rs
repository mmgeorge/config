use super::*;

/// The prompts of the modelled CLI chain at each model request, the requesting prompt last.
type ModelRequestLog = Arc<Mutex<Vec<Vec<String>>>>;

/// Model a CLI that answers every prompt except the one at `unanswered_request`, whose answer
/// only starts to stream and is never recorded, and that records an interrupt as a user entry.
///
/// The real CLI writes `[Request interrupted by user]` as a user entry that queries nothing, and
/// a `--resume-session-at` launch truncates the chain after the named entry.
fn unanswered_interrupt_peer(
    unanswered_request: usize,
) -> (
    Arc<PeerLauncher>,
    Arc<Mutex<Vec<NativeEntry>>>,
    ModelRequestLog,
) {
    let chain: Arc<Mutex<Vec<NativeEntry>>> = Arc::default();
    let model_requests: ModelRequestLog = Arc::default();
    let peer_chain = chain.clone();
    let peer_requests = model_requests.clone();
    let launcher = PeerLauncher::with_arguments(move |arguments| {
        if !resume_native_chain(&mut peer_chain.lock().unwrap(), arguments) {
            return None;
        }
        let chain = peer_chain.clone();
        let requests = peer_requests.clone();
        let handler: PeerHandler = Box::new(move |frame: &Value| {
            if frame["request"]["subtype"] == "interrupt" {
                chain
                    .lock()
                    .unwrap()
                    .push(NativeEntry::Note(uuid::Uuid::new_v4().to_string()));
                return Some(vec![
                    success(frame["request_id"].clone(), json!({})),
                    result_interrupted(),
                ]);
            }
            let uuid = user_uuid(frame)?;
            let entry_uuid = uuid.as_str().unwrap().to_owned();
            let mut chain = chain.lock().unwrap();
            if frame["shouldQuery"] == false {
                chain.push(NativeEntry::Note(entry_uuid));
                return Some(vec![
                    lifecycle(&uuid, "queued"),
                    lifecycle(&uuid, "completed"),
                ]);
            }
            chain.push(NativeEntry::Prompt(entry_uuid));
            let mut requests = requests.lock().unwrap();
            requests.push(
                chain
                    .iter()
                    .filter_map(|entry| match entry {
                        NativeEntry::Prompt(prompt) => Some(prompt.clone()),
                        _ => None,
                    })
                    .collect(),
            );
            let message_id = format!("msg-{}", requests.len());
            let mut frames = vec![lifecycle(&uuid, "queued"), lifecycle(&uuid, "started")];
            let answer = text_message(&message_id, &["ok"]);
            if requests.len() == unanswered_request + 1 {
                // `message_start`, `content_block_start`, and the first delta only.
                frames.extend(answer.into_iter().take(3));
                return Some(frames);
            }
            let answer_uuid = answer
                .iter()
                .find(|frame| frame["type"] == "assistant")
                .and_then(|frame| frame["uuid"].as_str())
                .unwrap()
                .to_owned();
            chain.push(NativeEntry::Answer(answer_uuid));
            frames.extend(answer);
            frames.push(lifecycle(&uuid, "completed"));
            frames.push(result_success());
            Some(frames)
        });
        Some(handler)
    });
    (launcher, chain, model_requests)
}

/// The prompt after an interrupt the CLI recorded no answer for reaches the model without the
/// interrupted request.
///
/// The CLI keeps the interrupted prompt and its interrupt marker as user entries, and the API
/// joins consecutive user entries into one message, so the next prompt once reached the model in
/// one message with the cancelled request, and the model answered the cancelled request.
#[tokio::test]
async fn prompt_after_an_unanswered_interrupt_omits_the_interrupted_request() {
    let directory = tempfile::tempdir().unwrap();
    let (launcher, _, model_requests) = unanswered_interrupt_peer(1);
    let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
    run_turn(&provider, &mut opened, "answered", false).await;
    let interrupted = run_turn(&provider, &mut opened, "interrupted", true).await;
    assert_eq!(
        interrupted.result().outcome(),
        forge_provider_api::turn::TurnOutcome::Interrupted
    );
    let next = run_turn(&provider, &mut opened, "next", false).await;

    assert!(matches!(
        next.result().outcome(),
        forge_provider_api::turn::TurnOutcome::Completed { .. }
    ));
    let requests = model_requests.lock().unwrap().clone();
    assert_eq!(requests.len(), 3);
    let interrupted_prompt = requests[1].last().unwrap();
    assert!(
        !requests[2].contains(interrupted_prompt),
        "the next prompt reached the model after the interrupted request: {requests:?}"
    );
    assert_eq!(
        requests[2],
        vec![requests[0][0].clone(), requests[2][1].clone()]
    );
    provider.shutdown(operation_context()).await.unwrap();
}

/// An unanswered interrupted request that no known entry precedes is withdrawn by a note.
///
/// The binding's first prompt follows history this process never saw, so no resume point can
/// drop it; a note written without a model request tells the model the request was withdrawn.
#[tokio::test]
async fn unanswered_first_interrupt_is_withdrawn_by_a_note() {
    let directory = tempfile::tempdir().unwrap();
    let (launcher, chain, _) = unanswered_interrupt_peer(0);
    let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
    run_turn(&provider, &mut opened, "interrupted", true).await;
    run_turn(&provider, &mut opened, "next", false).await;

    let entries = chain.lock().unwrap().clone();
    let next_prompt = entries
        .iter()
        .rposition(|entry| matches!(entry, NativeEntry::Prompt(_)))
        .unwrap();
    let withdrawal = launcher
        .frames("user")
        .into_iter()
        .find(|frame| frame["shouldQuery"] == false)
        .expect("a note withdrew the interrupted request");
    assert!(
        matches!(&entries[next_prompt - 1], NativeEntry::Note(uuid) if frame_uuid(&withdrawal) == uuid),
        "the withdrawal note directly precedes the next prompt: {entries:?}"
    );
    assert!(
        withdrawal["message"]["content"][0]["text"]
            .as_str()
            .unwrap()
            .contains("withdrew")
    );
    provider.shutdown(operation_context()).await.unwrap();
}

/// Read a written frame's client-stamped uuid.
fn frame_uuid(frame: &Value) -> &str {
    frame["uuid"].as_str().unwrap()
}

/// Cut at the first discarded prompt and continue through the same binding.
#[tokio::test]
async fn rewind_keeps_the_live_cli_when_the_cut_is_known() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| {
        let mut answer = answering_peer(&["ok"]);
        Box::new(move |frame| {
            if frame["request"]["subtype"] == "rewind_conversation" {
                return Some(vec![success(
                    frame["request_id"].clone(),
                    json!({
                        "rewound": true,
                        "targetMessageUuid": frame["request"]["target_message_uuid"],
                    }),
                )]);
            }
            answer(frame)
        })
    });
    let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
    let binding = opened.binding.id.clone();
    let kept = run_turn(&provider, &mut opened, "keep", false)
        .await
        .result()
        .checkpoint_id()
        .cloned()
        .unwrap();
    run_turn(&provider, &mut opened, "discard", false).await;
    run_turn(&provider, &mut opened, "discard later", false).await;
    let prompts = launcher.frames("user");

    provider
        .thread_rewind(
            operation_context(),
            &binding,
            forge_provider_api::ThreadRewindRequest {
                after: Some(kept.clone()),
            },
        )
        .await
        .unwrap();
    provider
        .thread_rewind(
            operation_context(),
            &binding,
            forge_provider_api::ThreadRewindRequest { after: Some(kept) },
        )
        .await
        .unwrap();
    run_turn(&provider, &mut opened, "after rewind", false).await;

    assert_eq!(launcher.record.lock().unwrap().launches.len(), 1);
    let rewinds: Vec<_> = launcher
        .frames("control_request")
        .into_iter()
        .filter(|frame| frame["request"]["subtype"] == "rewind_conversation")
        .collect();
    assert_eq!(rewinds.len(), 1);
    assert_eq!(
        rewinds[0]["request"]["target_message_uuid"],
        prompts[1]["uuid"]
    );
    assert_eq!(
        rewinds[0]["request"]["last_seen_user_message_uuid"],
        prompts[2]["uuid"]
    );
    provider.shutdown(operation_context()).await.unwrap();
}

/// Keep live rewind explanations independent of the binding's disposition.
#[tokio::test]
async fn provider_error_message_claude_rewind() {
    use forge_provider_api::FailureDisposition;

    for (reason, disposition) in [
        ("unseen_later_turn", FailureDisposition::Unchanged),
        ("persist_failed", FailureDisposition::Invalidated),
    ] {
        let directory = tempfile::tempdir().unwrap();
        let launcher = PeerLauncher::new(move || {
            let mut answer = answering_peer(&["ok"]);
            Box::new(move |frame| {
                if frame["request"]["subtype"] == "rewind_conversation" {
                    return Some(vec![success(
                        frame["request_id"].clone(),
                        json!({
                            "rewound": false,
                            "reason": reason,
                            "error": "unseen later turn",
                        }),
                    )]);
                }
                answer(frame)
            })
        });
        let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
        let binding = opened.binding.id.clone();
        let kept = run_turn(&provider, &mut opened, "keep", false)
            .await
            .result()
            .checkpoint_id()
            .cloned()
            .unwrap();
        run_turn(&provider, &mut opened, "discard", false).await;

        let error = provider
            .thread_rewind(
                operation_context(),
                &binding,
                forge_provider_api::ThreadRewindRequest { after: Some(kept) },
            )
            .await
            .unwrap_err();

        assert_eq!(error.message(), Some("unseen later turn"));
        assert_eq!(error.primary_failure().unwrap().disposition(), disposition);
        if disposition == FailureDisposition::Unchanged {
            run_turn(&provider, &mut opened, "after refusal", false).await;
        }
        assert_eq!(launcher.record.lock().unwrap().launches.len(), 1);
        provider.shutdown(operation_context()).await.unwrap();
    }
}

/// Rewinding restarts the process; the deliberate exit of the old process must not invalidate the
/// binding, so the next prompt runs on the resumed process.
///
/// The rewind truncates in one process and then resumes plainly in another, so that the
/// truncating process's exit records the kept branch as the transcript's leaf.
#[tokio::test]
async fn prompts_run_after_a_rewind_restart() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(|| {
        Box::new(|frame| {
            let uuid = user_uuid(frame)?;
            if frame["shouldQuery"] == false {
                return Some(vec![
                    lifecycle(&uuid, "queued"),
                    lifecycle(&uuid, "completed"),
                ]);
            }
            let mut frames = vec![lifecycle(&uuid, "queued"), lifecycle(&uuid, "started")];
            frames.extend(text_message("msg-1", &["ok"]));
            frames.push(lifecycle(&uuid, "completed"));
            frames.push(result_success());
            Some(frames)
        })
    });
    let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
    let binding = opened.binding.id.clone();
    let mut checkpoints = Vec::new();
    for turn in ["turn-1", "turn-2"] {
        provider
            .turn_start(
                operation_context(),
                &binding,
                prompt_request(
                    &binding,
                    turn,
                    receipt(turn),
                    forge_provider_api::permissions::PermissionResponse::Allow,
                ),
            )
            .await
            .unwrap();
        let (_, completed) = until_completed(&mut opened.events).await;
        checkpoints.push(completed.result().checkpoint_id().cloned().unwrap());
    }
    provider
        .thread_rewind(
            operation_context(),
            &binding,
            forge_provider_api::ThreadRewindRequest {
                after: Some(checkpoints[0].clone()),
            },
        )
        .await
        .unwrap();
    provider
        .turn_start(
            operation_context(),
            &binding,
            prompt_request(
                &binding,
                "turn-3",
                receipt("turn-3"),
                forge_provider_api::permissions::PermissionResponse::Allow,
            ),
        )
        .await
        .unwrap();
    until_completed(&mut opened.events).await;

    let launches = launcher.record.lock().unwrap().launches.clone();
    assert_eq!(launches.len(), 3);
    assert_eq!(
        argument_value(&launches[1], "--resume-session-at"),
        Some(checkpoints[0].as_str())
    );
    assert_eq!(
        argument_value(&launches[2], "--resume"),
        argument_value(&launches[1], "--resume")
    );
    assert_eq!(argument_value(&launches[2], "--resume-session-at"), None);
    provider.shutdown(operation_context()).await.unwrap();
}

/// One persisted transcript chain entry of the modelled CLI conversation.
#[derive(Clone, Debug, PartialEq)]
enum NativeEntry {
    /// The user entry that starts a turn.
    Prompt(String),
    /// An assistant entry, which a turn reports as its checkpoint.
    Answer(String),
    /// A user entry written with `shouldQuery: false`, such as the adapter's rewind note.
    Note(String),
    /// A steer the running turn absorbed, which the CLI records as a `queued_command` attachment.
    Queued(String),
}

impl NativeEntry {
    fn uuid(&self) -> &str {
        match self {
            Self::Prompt(uuid) | Self::Answer(uuid) | Self::Note(uuid) | Self::Queued(uuid) => uuid,
        }
    }
}

/// Read the value of one `--name=value` argument.
fn argument_value<'arguments>(
    arguments: &'arguments [String],
    name: &str,
) -> Option<&'arguments str> {
    arguments
        .iter()
        .find_map(|argument| argument.strip_prefix(name)?.strip_prefix('='))
}

/// Apply the CLI's truncating resume to a persisted chain, or refuse it as the CLI does.
///
/// `--resume-drops-turn` declares the prompt of the one turn the truncation discards; the CLI
/// exits when the discarded range does not start with that prompt or holds another user entry
/// or absorbed queued content.
fn resume_native_chain(chain: &mut Vec<NativeEntry>, arguments: &[String]) -> bool {
    if argument_value(arguments, "--resume").is_none() {
        chain.clear();
        return true;
    }
    let Some(resume_at) = argument_value(arguments, "--resume-session-at") else {
        return true;
    };
    let Some(kept) = chain.iter().position(|entry| entry.uuid() == resume_at) else {
        return false;
    };
    let discarded = &chain[kept + 1..];
    if let Some(dropped_prompt) = argument_value(arguments, "--resume-drops-turn") {
        let starts_with_prompt =
            discarded.is_empty() || discarded[0] == NativeEntry::Prompt(dropped_prompt.to_owned());
        let attributable = discarded
            .iter()
            .skip(1)
            .all(|entry| matches!(entry, NativeEntry::Answer(_)));
        if !starts_with_prompt || !attributable {
            return false;
        }
    }
    chain.truncate(kept + 1);
    true
}

/// A rewind succeeds however many rewinds came before it in the session, because each rewind
/// appends a note to the native chain that a later guarded resume must not count as content of
/// the dropped turn: neither the note before a dropped turn's prompt nor the note after it.
#[tokio::test]
async fn rewinds_after_earlier_rewinds_resume_past_their_notes() {
    let directory = tempfile::tempdir().unwrap();
    let chain: Arc<Mutex<Vec<NativeEntry>>> = Arc::default();
    let peer_chain = chain.clone();
    let launcher = PeerLauncher::with_arguments(move |arguments| {
        if !resume_native_chain(&mut peer_chain.lock().unwrap(), arguments) {
            return None;
        }
        let chain = peer_chain.clone();
        let handler: PeerHandler = Box::new(move |frame: &Value| {
            let uuid = user_uuid(frame)?;
            let entry_uuid = uuid.as_str().unwrap().to_owned();
            if frame["shouldQuery"] == false {
                chain.lock().unwrap().push(NativeEntry::Note(entry_uuid));
                return Some(vec![
                    lifecycle(&uuid, "queued"),
                    lifecycle(&uuid, "completed"),
                ]);
            }
            let answer = text_message("msg-1", &["ok"]);
            let answer_uuid = answer
                .iter()
                .find(|frame| frame["type"] == "assistant")
                .and_then(|frame| frame["uuid"].as_str())
                .unwrap()
                .to_owned();
            chain.lock().unwrap().extend([
                NativeEntry::Prompt(entry_uuid),
                NativeEntry::Answer(answer_uuid),
            ]);
            let mut frames = vec![lifecycle(&uuid, "queued"), lifecycle(&uuid, "started")];
            frames.extend(answer);
            frames.push(lifecycle(&uuid, "completed"));
            frames.push(result_success());
            Some(frames)
        });
        Some(handler)
    });
    let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
    let binding = opened.binding.id.clone();
    let mut checkpoint_of_turn =
        std::collections::HashMap::<&str, forge_provider_api::CheckpointId>::new();
    let mut rewind_count = 0;
    for step in [
        "turn-1",
        "turn-2",
        "rewind:turn-1",
        "turn-3",
        "rewind:turn-1",
        "turn-4",
        "turn-5",
        "rewind:turn-4",
        "rewind:turn-1",
    ] {
        if let Some(target) = step.strip_prefix("rewind:") {
            rewind_count += 1;
            let rewound = provider
                .thread_rewind(
                    operation_context(),
                    &binding,
                    forge_provider_api::ThreadRewindRequest {
                        after: Some(checkpoint_of_turn[target].clone()),
                    },
                )
                .await;
            assert!(
                rewound.is_ok(),
                "rewind {rewind_count} to {target} failed: {rewound:?}"
            );
            continue;
        }
        provider
            .turn_start(
                operation_context(),
                &binding,
                prompt_request(
                    &binding,
                    step,
                    receipt(step),
                    forge_provider_api::permissions::PermissionResponse::Allow,
                ),
            )
            .await
            .unwrap();
        let (_, completed) = until_completed(&mut opened.events).await;
        checkpoint_of_turn.insert(step, completed.result().checkpoint_id().cloned().unwrap());
    }

    let kept_turns = chain
        .lock()
        .unwrap()
        .iter()
        .filter(|entry| !matches!(entry, NativeEntry::Note(_)))
        .count();
    assert_eq!(kept_turns, 2, "only turn-1 remains in the native chain");
    provider.shutdown(operation_context()).await.unwrap();
}

/// A rewind that drops a turn which absorbed a steer succeeds, because the CLI records the
/// absorbed steer as queued content that its `--resume-drops-turn` guard refuses to discard, so
/// the adapter resumes such a range unguarded.
#[tokio::test]
async fn rewinds_drop_a_turn_that_absorbed_a_steer() {
    let directory = tempfile::tempdir().unwrap();
    let chain: Arc<Mutex<Vec<NativeEntry>>> = Arc::default();
    let peer_chain = chain.clone();
    let launcher = PeerLauncher::with_arguments(move |arguments| {
        if !resume_native_chain(&mut peer_chain.lock().unwrap(), arguments) {
            return None;
        }
        let chain = peer_chain.clone();
        let mut held_prompt: Option<Value> = None;
        let handler: PeerHandler = Box::new(move |frame: &Value| {
            let uuid = user_uuid(frame)?;
            let entry_uuid = uuid.as_str().unwrap().to_owned();
            if frame["shouldQuery"] == false {
                chain.lock().unwrap().push(NativeEntry::Note(entry_uuid));
                return Some(vec![
                    lifecycle(&uuid, "queued"),
                    lifecycle(&uuid, "completed"),
                ]);
            }
            let answer = text_message("msg-1", &["ok"]);
            let answer_uuid = answer
                .iter()
                .find(|frame| frame["type"] == "assistant")
                .and_then(|frame| frame["uuid"].as_str())
                .unwrap()
                .to_owned();
            let steered = chain.lock().unwrap().len() == 2;
            if let Some(original) = held_prompt.take() {
                chain.lock().unwrap().extend([
                    NativeEntry::Queued(entry_uuid),
                    NativeEntry::Answer(answer_uuid),
                ]);
                let mut frames = vec![lifecycle(&uuid, "queued"), lifecycle(&uuid, "started")];
                frames.extend(answer);
                frames.push(lifecycle(&original, "completed"));
                frames.push(lifecycle(&uuid, "completed"));
                frames.push(result_success());
                return Some(frames);
            }
            chain.lock().unwrap().extend([
                NativeEntry::Prompt(entry_uuid),
                NativeEntry::Answer(answer_uuid),
            ]);
            let mut frames = vec![lifecycle(&uuid, "queued"), lifecycle(&uuid, "started")];
            frames.extend(answer);
            if steered {
                held_prompt = Some(uuid);
                return Some(frames);
            }
            frames.push(lifecycle(&uuid, "completed"));
            frames.push(result_success());
            Some(frames)
        });
        Some(handler)
    });
    let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
    let binding = opened.binding.id.clone();
    provider
        .turn_start(
            operation_context(),
            &binding,
            prompt_request(
                &binding,
                "turn-1",
                receipt("turn-1"),
                forge_provider_api::permissions::PermissionResponse::Allow,
            ),
        )
        .await
        .unwrap();
    let (_, kept) = until_completed(&mut opened.events).await;
    let kept_checkpoint = kept.result().checkpoint_id().cloned().unwrap();
    let steered = prompt_request(
        &binding,
        "steered-turn",
        receipt("steered-turn"),
        forge_provider_api::permissions::PermissionResponse::Allow,
    );
    let scope = steered.scope.clone();
    provider
        .turn_start(operation_context(), &binding, steered)
        .await
        .unwrap();
    until_message(&mut opened.events).await;
    provider
        .turn_steer(
            operation_context(),
            &binding,
            steering_request(scope, "check results arrived"),
        )
        .await
        .unwrap();
    until_completed(&mut opened.events).await;

    let rewound = provider
        .thread_rewind(
            operation_context(),
            &binding,
            forge_provider_api::ThreadRewindRequest {
                after: Some(kept_checkpoint),
            },
        )
        .await;

    assert!(
        rewound.is_ok(),
        "rewind past the steered turn failed: {rewound:?}"
    );
    let remaining = chain
        .lock()
        .unwrap()
        .iter()
        .filter(|entry| !matches!(entry, NativeEntry::Note(_)))
        .count();
    assert_eq!(remaining, 2, "only turn-1 remains in the native chain");
    provider.shutdown(operation_context()).await.unwrap();
}

/// Fork a live binding into a separately owned target conversation.
async fn fork_binding(
    provider: &ClaudeProvider,
    binding: &forge_provider_api::BindingId,
    workspace: &std::path::Path,
) -> forge_provider_api::ProviderSessionId {
    let source = session_request(workspace);
    provider
        .thread_fork(
            operation_context(),
            forge_provider_api::session::SessionForkRequest {
                source: forge_provider_api::ForkSource::Binding(binding.clone()),
                target: forge_provider_api::ForkTarget {
                    thread_id: forge_provider_api::testing::root_thread("claude-fork-owner"),
                    workspace: source.workspace,
                    configuration: source.configuration,
                    system_instructions: source.system_instructions,
                },
            },
        )
        .await
        .unwrap()
        .provider_session_id
}

/// A fork made after a rewind copies the history the rewind kept, and the fork's first turn
/// follows that history directly.
///
/// The rewind leaves the discarded turn in the CLI transcript beside the kept history, and an
/// unpositioned `--fork-session` copied the discarded branch, so the fork names the kept turn's
/// checkpoint. The note that materializes the fork is the target's newest entry; resuming the
/// target at the same checkpoint discards it when the first prompt is appended, so the model never
/// reads the note or the "No response requested." reply the CLI adds after a trailing user entry.
#[tokio::test]
async fn forks_after_a_rewind_copy_the_kept_history() {
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::new(noting_peer);
    let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
    let binding = opened.binding.id.clone();
    let mut checkpoints = Vec::new();
    for turn in ["turn-1", "turn-2"] {
        provider
            .turn_start(
                operation_context(),
                &binding,
                prompt_request(
                    &binding,
                    turn,
                    receipt(turn),
                    forge_provider_api::permissions::PermissionResponse::Allow,
                ),
            )
            .await
            .unwrap();
        let (_, completed) = until_completed(&mut opened.events).await;
        checkpoints.push(completed.result().checkpoint_id().cloned().unwrap());
    }
    provider
        .thread_rewind(
            operation_context(),
            &binding,
            forge_provider_api::ThreadRewindRequest {
                after: Some(checkpoints[0].clone()),
            },
        )
        .await
        .unwrap();

    let target = fork_binding(&provider, &binding, directory.path()).await;
    let mut target_request = session_request(directory.path());
    target_request.thread_id = forge_provider_api::testing::root_thread("claude-fork-owner");
    target_request.history = forge_provider_api::SessionHistory::Durable {
        resume: Some(target.clone()),
    };
    provider
        .thread_open(operation_context(), target_request)
        .await
        .unwrap();

    let launches = launcher.record.lock().unwrap().launches.clone();
    let fork = launches
        .iter()
        .find(|arguments| {
            arguments
                .iter()
                .any(|argument| argument == "--fork-session")
        })
        .expect("the fork launched a process");
    assert_eq!(
        argument_value(fork, "--resume-session-at"),
        Some(checkpoints[0].as_str()),
        "the fork copies the kept history, not the discarded turn"
    );
    let target_open = launches.last().unwrap();
    assert_eq!(
        argument_value(target_open, "--resume"),
        Some(target.as_str())
    );
    assert_eq!(
        argument_value(target_open, "--resume-session-at"),
        Some(checkpoints[0].as_str()),
        "the target resumes before the note that materialized it"
    );
    provider.shutdown(operation_context()).await.unwrap();
}

/// One modelled CLI session transcript: every entry under the entry it follows, and the leaf
/// checkpoints the CLI's processes recorded when they exited.
#[derive(Clone, Default)]
struct SessionTranscript {
    parent_of: std::collections::HashMap<String, Option<String>>,
    entries: Vec<String>,
    checkpoints: Vec<String>,
}

impl SessionTranscript {
    fn append(&mut self, entry: String, parent: Option<String>) {
        self.parent_of.insert(entry.clone(), parent);
        self.entries.push(entry);
    }

    /// Report whether `entry` is `ancestor` or follows it.
    fn descends(&self, entry: &str, ancestor: &str) -> bool {
        let mut current = Some(entry.to_owned());
        while let Some(visited) = current {
            if visited == ancestor {
                return true;
            }
            current = self.parent_of.get(&visited).cloned().flatten();
        }
        false
    }

    /// Get the chain a resume loads, oldest entry first.
    ///
    /// The CLI loads the chain of its newest entry when that entry follows the newest recorded
    /// checkpoint, and otherwise the chain of the checkpoint, which it takes for the branch the
    /// user kept.
    fn loaded_chain(&self) -> Vec<String> {
        let leaf = match (self.checkpoints.last(), self.entries.last()) {
            (Some(checkpoint), Some(newest)) if !self.descends(newest, checkpoint) => checkpoint,
            (_, Some(newest)) => newest,
            (Some(checkpoint), None) => checkpoint,
            (None, None) => return Vec::new(),
        };
        let mut chain = Vec::new();
        let mut current = Some(leaf.clone());
        while let Some(entry) = current {
            current = self.parent_of.get(&entry).cloned().flatten();
            chain.push(entry);
        }
        chain.reverse();
        chain
    }
}

/// The modelled transcripts of every session one CLI installation wrote.
type SessionTranscripts = Arc<Mutex<std::collections::HashMap<String, SessionTranscript>>>;

/// The session and newest entry of one modelled CLI process.
struct ModelledProcess {
    transcripts: SessionTranscripts,
    session: Option<String>,
    tip: Option<String>,
}

impl ModelledProcess {
    fn append(&mut self, entry: String) {
        if let Some(session) = &self.session {
            self.transcripts
                .lock()
                .unwrap()
                .entry(session.clone())
                .or_default()
                .append(entry.clone(), self.tip.clone());
        }
        self.tip = Some(entry);
    }
}

impl Drop for ModelledProcess {
    /// Record the process's newest entry as the session's leaf checkpoint, as the CLI does when
    /// its input closes and it exits.
    fn drop(&mut self) {
        if let (Some(session), Some(tip)) = (&self.session, &self.tip) {
            self.transcripts
                .lock()
                .unwrap()
                .entry(session.clone())
                .or_default()
                .checkpoints
                .push(tip.clone());
        }
    }
}

/// Model a CLI whose transcripts branch where a resume truncates them, which answers every prompt
/// except the one at `unanswered_request` and records an interrupt as a user entry.
///
/// A resume or fork names `--resume-session-at` only within the chain it loaded, and otherwise
/// prints the CLI's "No message found" refusal and exits.
fn branching_transcript_peer(unanswered_request: usize) -> (Arc<PeerLauncher>, SessionTranscripts) {
    let transcripts: SessionTranscripts = Arc::default();
    let requests = Arc::new(std::sync::atomic::AtomicUsize::new(0));
    let peer_transcripts = transcripts.clone();
    let launcher = PeerLauncher::with_refusals(move |arguments| {
        let resume_at = argument_value(arguments, "--resume-session-at");
        let named_session = argument_value(arguments, "--session-id").map(str::to_owned);
        let (session, tip) = match argument_value(arguments, "--resume") {
            Some(resumed) => {
                let mut sessions = peer_transcripts.lock().unwrap();
                let mut chain = sessions
                    .get(resumed)
                    .cloned()
                    .unwrap_or_default()
                    .loaded_chain();
                if let Some(resume_at) = resume_at {
                    let kept = chain
                        .iter()
                        .position(|entry| entry == resume_at)
                        .ok_or_else(|| {
                            format!("No message found with message.uuid of: {resume_at}")
                        })?;
                    chain.truncate(kept + 1);
                }
                let session = if arguments
                    .iter()
                    .any(|argument| argument == "--fork-session")
                {
                    let target = named_session
                        .clone()
                        .expect("a fork names its target session");
                    let copy = sessions.entry(target.clone()).or_default();
                    let mut parent = None;
                    for entry in &chain {
                        copy.append(entry.clone(), parent.replace(entry.clone()));
                    }
                    target
                } else {
                    resumed.to_owned()
                };
                (Some(session), chain.last().cloned())
            }
            None => (named_session, None),
        };
        let mut process = ModelledProcess {
            transcripts: peer_transcripts.clone(),
            session,
            tip,
        };
        let requests = requests.clone();
        let handler: PeerHandler = Box::new(move |frame: &Value| {
            if frame["request"]["subtype"] == "interrupt" {
                process.append(uuid::Uuid::new_v4().to_string());
                return Some(vec![
                    success(frame["request_id"].clone(), json!({})),
                    result_interrupted(),
                ]);
            }
            let uuid = user_uuid(frame)?;
            process.append(uuid.as_str().unwrap().to_owned());
            if frame["shouldQuery"] == false {
                return Some(vec![
                    lifecycle(&uuid, "queued"),
                    lifecycle(&uuid, "completed"),
                ]);
            }
            let request = requests.fetch_add(1, std::sync::atomic::Ordering::AcqRel);
            let message_id = format!("msg-{request}");
            let mut frames = vec![lifecycle(&uuid, "queued"), lifecycle(&uuid, "started")];
            let answer = text_message(&message_id, &["ok"]);
            if request == unanswered_request {
                // `message_start`, `content_block_start`, and the first delta only.
                frames.extend(answer.into_iter().take(3));
                return Some(frames);
            }
            let answer_uuid = answer
                .iter()
                .find(|frame| frame["type"] == "assistant")
                .and_then(|frame| frame["uuid"].as_str())
                .unwrap()
                .to_owned();
            process.append(answer_uuid);
            frames.extend(answer);
            frames.push(lifecycle(&uuid, "completed"));
            frames.push(result_success());
            Some(frames)
        });
        Ok(handler)
    });
    (launcher, transcripts)
}

/// Fork the conversation at a checkpoint into a separately owned target, as a session fork does.
async fn fork_checkpoint(
    provider: &ClaudeProvider,
    provider_session_id: forge_provider_api::ProviderSessionId,
    checkpoint: forge_provider_api::CheckpointId,
    workspace: &std::path::Path,
) -> Result<forge_provider_api::ProviderSessionId, ProviderError> {
    let source = session_request(workspace);
    provider
        .thread_fork(
            operation_context(),
            forge_provider_api::session::SessionForkRequest {
                source: forge_provider_api::ForkSource::Checkpoint {
                    provider_session_id,
                    checkpoint,
                },
                target: forge_provider_api::ForkTarget {
                    thread_id: forge_provider_api::testing::root_thread("claude-fork-owner"),
                    workspace: source.workspace,
                    configuration: source.configuration,
                    system_instructions: source.system_instructions,
                },
            },
        )
        .await
        .map(|forked| forked.provider_session_id)
}

/// A session whose stopped request was withdrawn forks at its last answered turn.
///
/// The withdrawal restarts the CLI at the answer before the request. The process it replaces
/// records the request's interrupt marker as the transcript's leaf checkpoint when it exits, and
/// the CLI keeps loading that abandoned branch while every later entry follows another one, so a
/// fork at a later answer was refused: "No message found with message.uuid of" that answer.
#[tokio::test]
async fn a_session_with_a_withdrawn_request_forks_at_its_last_answer() {
    let directory = tempfile::tempdir().unwrap();
    let (launcher, transcripts) = branching_transcript_peer(1);
    let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
    let source = opened.binding.provider_session_id.clone().unwrap();
    let first = run_turn(&provider, &mut opened, "answered", false).await;
    run_turn(&provider, &mut opened, "stopped", true).await;
    let last = run_turn(&provider, &mut opened, "after the stop", false).await;
    let last_answer = last.result().checkpoint_id().cloned().unwrap();

    let forked = fork_checkpoint(&provider, source, last_answer.clone(), directory.path()).await;

    let target = forked.expect("the fork at the last answered turn was refused");
    let copied = transcripts.lock().unwrap()[target.as_str()].entries.clone();
    for answer in [first.result().checkpoint_id().unwrap(), &last_answer] {
        assert!(
            copied.iter().any(|entry| entry == answer.as_str()),
            "the fork lacks the answer {answer:?}: {copied:?}"
        );
    }
    provider.shutdown(operation_context()).await.unwrap();
}

/// A fork the CLI refuses reports the CLI's own reason, not only the failed initialization.
#[tokio::test]
async fn a_refused_fork_reports_the_cli_reason() {
    let directory = tempfile::tempdir().unwrap();
    let (launcher, _) = branching_transcript_peer(usize::MAX);
    let (provider, mut opened) = open(launcher.clone(), directory.path()).await;
    let source = opened.binding.provider_session_id.clone().unwrap();
    run_turn(&provider, &mut opened, "answered", false).await;
    let missing = forge_provider_api::CheckpointId::new("entry-the-cli-never-wrote").unwrap();

    let refused = fork_checkpoint(&provider, source, missing, directory.path())
        .await
        .expect_err("the CLI refuses a fork at an entry it never wrote");

    assert!(
        refused
            .to_string()
            .contains("No message found with message.uuid of: entry-the-cli-never-wrote"),
        "the fork failure omits the CLI's reason: {refused}"
    );
    provider.shutdown(operation_context()).await.unwrap();
}

/// How the modelled CLI of `stopped_steer_peer` answers one prompt.
#[derive(Clone, Copy)]
enum PromptReply {
    /// Answer and end the CLI turn.
    Answered,
    /// Answer, then hold the CLI turn's result until a steer arrives. The steer stays queued
    /// across that result and starts a follow-up CLI turn, which no answer ever ends.
    AnsweredAwaitingSteer,
    /// Start the prompt and answer nothing, as a model request that a stop ends first.
    Started,
}

/// Build the notice the modelled CLI sends once it started an input that it will not answer,
/// which tells a test that the adapter has read every frame before it.
fn retry_notice() -> Value {
    json!({"type": "system", "subtype": "api_retry", "attempt": 1, "max_retries": 3,
        "error": "overloaded"})
}

/// Collect events until the modelled CLI's retry notice arrives.
async fn until_notice(
    stream: &mut forge_provider_api::ProviderEventStream,
) -> Vec<forge_provider_api::ProviderEvent> {
    let mut events = Vec::new();
    loop {
        let envelope = stream.recv().await.unwrap().unwrap();
        if matches!(
            envelope.event,
            forge_provider_api::ProviderEvent::Provider {
                event: forge_provider_api::ProviderConnectionEvent::Warning(_),
            }
        ) {
            return events;
        }
        events.push(envelope.event);
    }
}

/// Model a CLI that records every started input as a user entry, answers prompts by `script`,
/// records an interrupt as a user entry, and refuses a guarded resume as the real CLI does.
///
/// The CLI writes a steer it runs after a result as its own prompt entry, and its
/// `[Request interrupted by user]` marker as a user entry that queries nothing. Each model
/// request logs the prompts of the chain it reads, the requesting prompt last.
fn stopped_steer_peer(
    script: &'static [PromptReply],
) -> (
    Arc<PeerLauncher>,
    Arc<Mutex<Vec<NativeEntry>>>,
    ModelRequestLog,
) {
    let chain: Arc<Mutex<Vec<NativeEntry>>> = Arc::default();
    let model_requests: ModelRequestLog = Arc::default();
    // The script position survives the restarts that rewinds and withdrawals cause.
    let answered_prompts = Arc::new(std::sync::atomic::AtomicUsize::new(0));
    let peer_chain = chain.clone();
    let peer_requests = model_requests.clone();
    let launcher = PeerLauncher::with_arguments(move |arguments| {
        if !resume_native_chain(&mut peer_chain.lock().unwrap(), arguments) {
            return None;
        }
        let chain = peer_chain.clone();
        let requests = peer_requests.clone();
        let answered_prompts = answered_prompts.clone();
        let mut held_prompt: Option<Value> = None;
        let handler: PeerHandler = Box::new(move |frame: &Value| {
            if frame["request"]["subtype"] == "interrupt" {
                chain
                    .lock()
                    .unwrap()
                    .push(NativeEntry::Note(uuid::Uuid::new_v4().to_string()));
                let mut interrupted = result_interrupted();
                interrupted["duration_ms"] = json!(1);
                return Some(vec![
                    success(frame["request_id"].clone(), json!({})),
                    interrupted,
                ]);
            }
            let uuid = user_uuid(frame)?;
            let entry_uuid = uuid.as_str().unwrap().to_owned();
            let mut chain = chain.lock().unwrap();
            if frame["shouldQuery"] == false {
                chain.push(NativeEntry::Note(entry_uuid));
                return Some(vec![
                    lifecycle(&uuid, "queued"),
                    lifecycle(&uuid, "completed"),
                ]);
            }
            chain.push(NativeEntry::Prompt(entry_uuid));
            let mut requests = requests.lock().unwrap();
            requests.push(
                chain
                    .iter()
                    .filter_map(|entry| match entry {
                        NativeEntry::Prompt(prompt) => Some(prompt.clone()),
                        _ => None,
                    })
                    .collect(),
            );
            if let Some(held) = held_prompt.take() {
                return Some(vec![
                    lifecycle(&uuid, "queued"),
                    lifecycle(&held, "completed"),
                    result_success(),
                    lifecycle(&uuid, "started"),
                    retry_notice(),
                ]);
            }
            let reply = script[answered_prompts.fetch_add(1, std::sync::atomic::Ordering::SeqCst)];
            let mut frames = vec![lifecycle(&uuid, "queued"), lifecycle(&uuid, "started")];
            if matches!(reply, PromptReply::Started) {
                frames.push(retry_notice());
                return Some(frames);
            }
            let answer = text_message(&format!("msg-{}", requests.len()), &["ok"]);
            let answer_uuid = answer
                .iter()
                .find(|frame| frame["type"] == "assistant")
                .and_then(|frame| frame["uuid"].as_str())
                .unwrap()
                .to_owned();
            chain.push(NativeEntry::Answer(answer_uuid));
            frames.extend(answer);
            if matches!(reply, PromptReply::AnsweredAwaitingSteer) {
                held_prompt = Some(uuid);
                return Some(frames);
            }
            frames.push(lifecycle(&uuid, "completed"));
            frames.push(result_success());
            Some(frames)
        });
        Some(handler)
    });
    (launcher, chain, model_requests)
}

/// A turn whose steer the CLI ran after the turn's answer, stopped before the follow-up answered.
struct StoppedFollowUp {
    provider: ClaudeProvider,
    opened: forge_provider_api::OpenedSession,
    model_requests: ModelRequestLog,
    /// Every event of the steered turn after its answer began.
    events: Vec<forge_provider_api::ProviderEvent>,
    completed: forge_provider_api::CompletedTurn,
}

/// Answer one turn, then steer the next one after its answer and stop it while the follow-up CLI
/// turn that the steer started has not answered.
async fn stop_a_follow_up_steer(directory: &std::path::Path) -> StoppedFollowUp {
    let (launcher, _, model_requests) = stopped_steer_peer(&[
        PromptReply::Answered,
        PromptReply::AnsweredAwaitingSteer,
        PromptReply::Answered,
    ]);
    let (provider, mut opened) = open(launcher, directory).await;
    let binding = opened.binding.id.clone();
    run_turn(&provider, &mut opened, "turn-1", false).await;
    let scope = start_prompt(&provider, &binding, "steered").await;
    until_message(&mut opened.events).await;
    provider
        .turn_steer(
            operation_context(),
            &binding,
            tracked_steering(scope.clone(), "mention anchor", "steer"),
        )
        .await
        .unwrap();
    let mut events = until_notice(&mut opened.events).await;
    provider
        .turn_interrupt(
            operation_context(),
            &binding,
            forge_provider_api::CancelRequest {
                scope,
                input: forge_provider_api::operations::InterruptInput::Retain,
            },
        )
        .await
        .unwrap();
    let (rest, completed) = until_completed(&mut opened.events).await;
    events.extend(rest);
    assert_eq!(
        completed.result().outcome(),
        forge_provider_api::turn::TurnOutcome::Interrupted
    );
    StoppedFollowUp {
        provider,
        opened,
        model_requests,
        events,
        completed,
    }
}

/// Keep an unanswered follow-up out of consumption, response timing, and resumed history.
#[tokio::test]
async fn a_steer_stopped_before_its_follow_up_answered_is_withdrawn() {
    let directory = tempfile::tempdir().unwrap();
    let mut stopped = stop_a_follow_up_steer(directory.path()).await;
    let trace = consumption_trace(&stopped.events);
    assert!(
        trace.iter().all(|entry| !entry.starts_with("user")),
        "the unanswered steer was reported read: {trace:?}"
    );
    // Only the first CLI turn supplied tokens for the reported response.
    assert_eq!(stopped.completed.result().reported_duration_ms(), Some(10));

    let binding = stopped.opened.binding.id.clone();
    let kept = stopped.completed.result().checkpoint_id().cloned().unwrap();
    run_turn(&stopped.provider, &mut stopped.opened, "next", false).await;

    let requests = stopped.model_requests.lock().unwrap().clone();
    let steer = requests[2].last().unwrap().clone();
    let next = requests.last().unwrap();
    assert!(
        !next.contains(&steer),
        "the next prompt reached the model after the stopped steer: {requests:?}"
    );
    let rewound = stopped
        .provider
        .thread_rewind(
            operation_context(),
            &binding,
            forge_provider_api::ThreadRewindRequest { after: Some(kept) },
        )
        .await;
    assert!(
        rewound.is_ok(),
        "rewind past the next turn failed: {rewound:?}"
    );
    stopped
        .provider
        .shutdown(operation_context())
        .await
        .unwrap();
}

/// A steer that Harness delivered as its own turn and that a stop ended before any answer is
/// removed from the CLI history, although the turn reports no execution.
///
/// The turn settled as cancelled without a ledger entry, so nothing withdrew its request: the next
/// prompt reached the model after it, and the guarded resume that drops the next turn refused the
/// steer's entry and its interrupt marker.
#[tokio::test]
async fn a_steer_turn_stopped_before_any_answer_is_withdrawn() {
    let directory = tempfile::tempdir().unwrap();
    let (launcher, _, model_requests) = stopped_steer_peer(&[
        PromptReply::Answered,
        PromptReply::Started,
        PromptReply::Answered,
    ]);
    let (provider, mut opened) = open(launcher, directory.path()).await;
    let binding = opened.binding.id.clone();
    let kept = run_turn(&provider, &mut opened, "turn-1", false)
        .await
        .result()
        .checkpoint_id()
        .cloned()
        .unwrap();
    let request = prompt_request(
        &binding,
        "steer-turn",
        receipt("steer-turn"),
        forge_provider_api::permissions::PermissionResponse::Allow,
    );
    let scope = request.scope.clone();
    // `turn_start` returns once the turn starts natively, which this input never does.
    let start = tokio::spawn({
        let provider = provider.clone();
        let binding = binding.clone();
        async move {
            provider
                .turn_start(operation_context(), &binding, request)
                .await
        }
    });
    until_notice(&mut opened.events).await;
    provider
        .turn_interrupt(
            operation_context(),
            &binding,
            forge_provider_api::CancelRequest {
                scope,
                input: forge_provider_api::operations::InterruptInput::Retain,
            },
        )
        .await
        .unwrap();
    assert!(matches!(
        start.await.unwrap(),
        Err(ProviderError::Cancelled)
    ));
    run_turn(&provider, &mut opened, "next", false).await;

    let requests = model_requests.lock().unwrap().clone();
    let steer = requests[1].last().unwrap().clone();
    assert!(
        !requests.last().unwrap().contains(&steer),
        "the next prompt reached the model after the stopped steer: {requests:?}"
    );
    let rewound = provider
        .thread_rewind(
            operation_context(),
            &binding,
            forge_provider_api::ThreadRewindRequest { after: Some(kept) },
        )
        .await;
    assert!(
        rewound.is_ok(),
        "rewind past the next turn failed: {rewound:?}"
    );
    provider.shutdown(operation_context()).await.unwrap();
}

/// A rewind the CLI refuses at startup logs the CLI's own reason, which it prints as an error
/// `result` before it exits, instead of only the closed output.
#[tokio::test]
async fn a_refused_rewind_logs_the_cli_reason() {
    use forge_test_support::diagnostics::CapturedFields;
    use tracing::instrument::WithSubscriber;
    use tracing_subscriber::layer::SubscriberExt;
    let directory = tempfile::tempdir().unwrap();
    let launcher = PeerLauncher::with_arguments(|arguments| {
        argument_value(arguments, "--resume-session-at")
            .is_none()
            .then(|| answering_peer(&["ok"]))
    });
    let (provider, mut opened) = open(launcher, directory.path()).await;
    let binding = opened.binding.id.clone();
    let kept = run_turn(&provider, &mut opened, "turn-1", false)
        .await
        .result()
        .checkpoint_id()
        .cloned()
        .unwrap();
    run_turn(&provider, &mut opened, "turn-2", false).await;
    let captured = Arc::new(Mutex::new(Vec::new()));
    let subscriber = tracing_subscriber::Registry::default().with(CapturedFields(captured.clone()));

    let rewound = provider
        .thread_rewind(
            operation_context(),
            &binding,
            forge_provider_api::ThreadRewindRequest { after: Some(kept) },
        )
        .with_subscriber(subscriber)
        .await;

    assert_eq!(rewound.unwrap_err().message(), Some(peer::LAUNCH_REFUSAL));
    let recorded = captured.lock().unwrap().join("\n");
    // The host's log keeps `error` among an event's free-text fields and drops other names.
    assert!(
        recorded.contains(&format!("error={}", peer::LAUNCH_REFUSAL)),
        "the CLI's reason is missing from the diagnostics: {recorded}"
    );
    provider.shutdown(operation_context()).await.unwrap();
}
