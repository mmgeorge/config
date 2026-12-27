use super::*;
use forge_buffer::identity::InputSequence;

#[test]
fn reconciliation_preserves_patch_order_across_moves_removals_and_replacements() {
    let entry = |id: &str, name: &str| TimelineEntry::SessionEvent {
        id: id.into(),
        created_at_ms: 0,
        event: SessionEventRecord {
            id: id.into(),
            session_id: "session".into(),
            placement: TimelinePlacement::session("session"),
            created_at_ms: 0,
            detail: SessionEventKind::TaskAdvancement {
                message: name.into(),
            },
        },
    };
    let original = vec![
        entry("first", "original"),
        entry("removed", "removed"),
        entry("last", "last"),
        entry("other", "other"),
    ];
    let mut editor_rows = original.clone();
    let mut records = Records::new("session".into());
    records.initialize_with_status(original, None).unwrap();
    let next = vec![
        entry("other", "other"),
        entry("last", "last"),
        entry("first", "changed"),
        entry("new", "new"),
    ];
    let edits = records
        .reconcile_entries(next.clone(), None, false)
        .unwrap();
    let published = |id: &str| records.entry(id).unwrap().clone();
    for operation in edits.operation {
        match operation {
            TimelineOperation::Remove { index, .. } => {
                editor_rows.remove(index);
            }
            TimelineOperation::Insert { index, entry } => {
                editor_rows.insert(index, published(entry.id.as_str()))
            }
            TimelineOperation::Replace { index, entry } => {
                editor_rows[index] = published(entry.id.as_str())
            }
            _ => panic!("reconciliation emitted a streaming operation"),
        }
    }
    assert_eq!(editor_rows, next);
    assert!(
        records
            .reconcile_entries(next, None, false)
            .unwrap()
            .change
            .is_empty()
    );
}

mod checkpoint_diffs {
    use super::*;
    use crate::history::HistoryStore;
    use forge_buffer::node::{NodeDisplay, NodeKind};
    use forge_diff::engine::DiffEngine;
    use forge_diff_view::view::DiffViewAction::{self, TogglePresentation, ToggleVisibility};
    use forge_syntax::syntax::SourceAnalysis;
    use forge_transcript::nodes::{NodeAction, NodeRequest};
    use std::sync::Mutex;

    // The per-document gate is private. Hold it to reproduce the queued request
    // and reuse the same document, view and node IDs in the next open.
    #[tokio::test]
    async fn queued_diff_cannot_open_a_node_in_a_replacement_document() -> Result<()> {
        let timeline = Timeline::new().await?;
        let frame = timeline.frame()?;
        let node = frame
            .block
            .iter()
            .filter_map(|block| block.metadata.node.as_ref())
            .find(|node| node.kind == NodeKind::Changes)
            .context("missing comparison heading")?;
        let request = NodeRequest {
            document: timeline.document.clone(),
            view: timeline.view.clone(),
            sequence: 1,
            node: node.id.0.clone(),
            generation: node.generation,
            action: NodeAction::SetExpansion { expanded: true },
            rows: 36,
            width: WidthProfile::default(),
        };
        let gate = Arc::clone(&timeline.owner.lock().unwrap().document_lifetime);
        let lock = gate.lock().await;
        let mut old = std::pin::pin!(timeline.update(ViewRequest::Node {
            request: request.clone(),
        }));
        assert!(futures_util::poll!(old.as_mut()).is_pending());
        let replacement = {
            let mut owner = timeline.owner.lock().unwrap();
            owner.close(&timeline.document)?;
            owner.open(
                timeline.document.clone(),
                timeline.view.clone(),
                WidthProfile::default(),
            )?;
            Arc::clone(&owner.document_lifetime)
        };
        let replacement_lock = replacement.lock().await;
        let mut current = std::pin::pin!(timeline.update(ViewRequest::Node { request }));
        assert!(futures_util::poll!(current.as_mut()).is_pending());
        drop(lock);
        assert!(old.await.is_err());
        drop(replacement_lock);
        assert!(current.await?.is_some());
        assert!(text(&timeline.frame()?).contains("source.rs"));
        Ok(())
    }

    #[tokio::test]
    async fn replacing_a_checkpoint_keeps_private_rows_hidden_across_source_pages() -> Result<()> {
        let mut timeline = Timeline::new().await?;
        timeline.expand(NodeKind::Changes).await?;
        timeline.expand(NodeKind::File).await?;
        timeline.toggle(ToggleVisibility).await?;
        // Cross two 128-row chunk boundaries in both display modes.
        let last_row = 260;
        let later = format!(
            "pub fn visible() {{\n{}}}\nfn hidden() {{ later_private(); }}\n",
            (0..=last_row)
                .map(|index| format!("    later_public_{index}();\n"))
                .collect::<String>()
        );
        timeline.replace_checkpoint(&later)?;
        let frame = timeline.frame()?;
        assert!(text(&frame).contains("updated();"));
        let sync = ViewRequest::Sync {
            document: frame.document,
            revision: frame.revision,
        };
        assert!(timeline.update(sync).await?.is_none());
        let first = timeline.expand(NodeKind::File).await?;
        assert!(first.contains("later_public"));
        let last = format!("later_public_{last_row}();");
        timeline.read_public_pages(&last, false).await?;
        let semantic = timeline.toggle(TogglePresentation).await?;
        // Semantic mode starts with collapsed functions. Expand the public group before paging.
        if !semantic.contains("later_public_0();") {
            timeline.open_visible_function().await?;
        }
        timeline.read_public_pages(&last, true).await
    }

    const BEFORE: &str = "pub fn visible() {\n    previous();\n}\nfn hidden() { old_private(); }\n";
    const AFTER: &str = "pub fn visible() {\n    updated();\n}\nfn hidden() { new_private(); }\n";

    struct Timeline {
        data: tempfile::TempDir,
        workspace: tempfile::TempDir,
        before: String,
        document: DocumentId,
        view: ViewId,
        sequence: u64,
        owner: Arc<Mutex<SessionTimeline>>,
        diff: Arc<DiffEngine>,
        syntax: Arc<SourceAnalysis>,
        repositories: Arc<forge_git::store::RepositoryStore>,
    }

    impl Timeline {
        async fn new() -> Result<Self> {
            Self::with_sources(BEFORE.to_owned(), AFTER.to_owned()).await
        }

        async fn with_sources(original: String, changed: String) -> Result<Self> {
            let data = tempfile::tempdir()?;
            let workspace = tempfile::tempdir()?;
            let saved_workspace = workspace.path().to_owned();
            let saved_data = data.path().to_owned();
            let (before, initial) = tokio::task::spawn_blocking(move || -> Result<_> {
                forge_git::test_support::init_repository(&saved_workspace);
                let mut store = HistoryStore::open(&saved_data)?;
                let workspace = saved_workspace.to_string_lossy();
                store.save_session(&crate::history::test::session("session", &workspace))?;
                let before = save(&mut store, &workspace, "before", &original)?;
                let after = save(&mut store, &workspace, "after", &changed)?;
                let initial = entry(&before, after, &original, &changed);
                Ok((before, initial))
            })
            .await??;
            let document = DocumentId("timeline:semantic".into());
            let view = ViewId("timeline:semantic:view".into());
            let mut owner = SessionTimeline::new("session".into());
            owner.initialize_with_status(vec![initial], None)?;
            owner.open(document.clone(), view.clone(), WidthProfile::default())?;
            let syntax = forge_syntax::syntax::SourceAnalysis::new(std::sync::Arc::new(
                forge_syntax::workers::AnalysisPool::new(forge_syntax::workers::PoolLimits {
                    workers: 2,
                    jobs: 2,
                }),
            ));
            let diff = forge_diff::engine::DiffEngine::new(
                std::sync::Arc::new(forge_diff::cache::AnalysisStore::new(Default::default())),
                syntax.clone(),
                syntax.pool(),
            );
            Ok(Self {
                data,
                workspace,
                before,
                document,
                view,
                sequence: 0,
                owner: Arc::new(Mutex::new(owner)),
                syntax,
                diff,
                repositories: Arc::new(forge_git::store::RepositoryStore::default()),
            })
        }

        fn frame(&self) -> Result<BufferSnapshot> {
            let mut owner = self.owner.lock().unwrap();
            owner.flush_document()?;
            owner.snapshot(&self.document)
        }

        fn replace_checkpoint(&self, later: &str) -> Result<()> {
            let mut store = HistoryStore::open(self.data.path())?;
            let workspace = self.workspace.path().to_string_lossy();
            let id = save(&mut store, &workspace, "after-next", later)?;
            self.owner
                .lock()
                .unwrap()
                .reconcile(vec![entry(&self.before, id, BEFORE, later)], None)?;
            Ok(())
        }

        async fn update(&self, request: ViewRequest) -> Result<Option<diff_view::DiffUpdate>> {
            diff_view::update(
                self.owner.clone(),
                &request,
                self.data.path().to_owned(),
                self.diff.clone(),
                self.syntax.clone(),
                self.repositories.clone(),
            )
            .await
        }

        async fn apply(&self, frame: &BufferSnapshot, request: ViewRequest) -> Result<String> {
            self.update(request)
                .await?
                .context("timeline diff input was not handled")?;
            let rendered = text(&self.frame()?);
            assert!(!rendered.contains("unrelated later worktree"));
            self.owner
                .lock()
                .unwrap()
                .sync(&self.document, frame.revision)?;
            Ok(rendered)
        }

        async fn toggle(&mut self, action: DiffViewAction) -> Result<String> {
            let frame = self.frame()?;
            let block = frame
                .block
                .iter()
                .find(|block| {
                    block
                        .metadata
                        .node
                        .as_ref()
                        .is_some_and(|node| node.kind == NodeKind::File)
                })
                .context("missing native file heading")?;
            self.sequence += 1;
            let input = DocumentInput {
                document: self.document.clone(),
                revision: frame.revision,
                view: self.view.clone(),
                sequence: InputSequence(self.sequence),
                action: match action {
                    TogglePresentation => "toggle_presentation",
                    DiffViewAction::ToggleContext => "toggle_context",
                    ToggleVisibility => "toggle_visibility",
                    DiffViewAction::ToggleAdds => "toggle_adds",
                    DiffViewAction::ToggleDeletes => "toggle_deletes",
                    DiffViewAction::ToggleModified => "toggle_modified",
                    DiffViewAction::ToggleComments => "toggle_comments",
                    DiffViewAction::ToggleImports => "toggle_imports",
                    DiffViewAction::ToggleTypes => "toggle_types",
                }
                .into(),
                block: block.id.clone(),
                position: forge_buffer::block::TextPosition { row: 0, column: 0 },
                target: block
                    .metadata
                    .target
                    .first()
                    .map(|target| target.id.clone()),
            };
            self.apply(&frame, ViewRequest::DiffInput { input }).await
        }

        async fn expand(&mut self, kind: NodeKind) -> Result<String> {
            let frame = self.frame()?;
            let node = frame
                .block
                .iter()
                .filter_map(|block| block.metadata.node.as_ref())
                .find(|node| node.kind == kind)
                .context("missing expansion node")?;
            self.node(&frame, node, NodeAction::SetExpansion { expanded: true })
                .await
        }

        async fn open_visible_function(&mut self) -> Result<String> {
            let frame = self.frame()?;
            let node = frame
                .block
                .iter()
                .find_map(|block| {
                    block.metadata.node.as_ref().filter(|_| {
                        block
                            .text
                            .row(0)
                            .is_some_and(|row| row.contains("pub fn visible()"))
                    })
                })
                .context("missing visible function")?;
            self.node(&frame, node, NodeAction::SetExpansion { expanded: true })
                .await
        }

        async fn node(
            &mut self,
            frame: &BufferSnapshot,
            node: &forge_buffer::node::NodeState,
            action: NodeAction,
        ) -> Result<String> {
            self.sequence += 1;
            let request = NodeRequest {
                document: self.document.clone(),
                view: self.view.clone(),
                sequence: self.sequence,
                node: node.id.0.clone(),
                generation: node.generation,
                action,
                rows: 80,
                width: WidthProfile::default(),
            };
            self.apply(frame, ViewRequest::Node { request }).await
        }

        async fn read_public_pages(&mut self, last: &str, semantic: bool) -> Result<()> {
            let mut previous = String::new();
            loop {
                let frame = self.frame()?;
                let rendered = text(&frame);
                assert!(!rendered.contains("later_private"));
                if rendered.contains(last) {
                    return Ok(());
                }
                ensure!(
                    rendered != previous,
                    "timeline source paging did not advance"
                );
                previous = rendered;
                let node = frame
                    .block
                    .iter()
                    .filter_map(|block| block.metadata.node.as_ref())
                    .find(|node| {
                        node.more
                            && (node.kind == NodeKind::File
                                || semantic && node.kind == NodeKind::Group)
                    })
                    .with_context(|| {
                        format!(
                            "source continuation is missing (semantic={semantic}, last row={:?})",
                            previous.lines().last()
                        )
                    })?;
                let action = if node.display == NodeDisplay::Heading {
                    NodeAction::SetExpansion { expanded: true }
                } else {
                    NodeAction::LoadMore
                };
                self.node(&frame, node, action)
                    .await
                    .with_context(|| format!("paging semantic={semantic} node={}", node.id.0))?;
            }
        }
    }

    fn text(frame: &BufferSnapshot) -> String {
        frame
            .block
            .iter()
            .flat_map(|block| block.text.rows())
            .collect::<Vec<_>>()
            .join("\n")
    }

    fn entry(before: &str, after: String, original: &str, source: &str) -> TimelineEntry {
        let mut entry = interaction_entry("semantic-inline");
        let exchange = entry.exchange_mut().unwrap();
        exchange.checkpoint_before = Some(before.into());
        exchange.checkpoint_after = Some(after);
        exchange.checkpoint_diff_text = Some(format!(
            "--- a/source.rs\n+++ b/source.rs\n@@ -1,{} +1,{} @@\n{}{}",
            original.lines().count(),
            source.lines().count(),
            original
                .lines()
                .map(|row| format!("-{row}\n"))
                .collect::<String>(),
            source
                .lines()
                .map(|row| format!("+{row}\n"))
                .collect::<String>()
        ));
        entry
    }

    fn save(store: &mut HistoryStore, workspace: &str, id: &str, text: &str) -> Result<String> {
        store.save_checkpoint(&crate::session::checkpoints::CheckpointRecord {
            id: id.into(),
            session_id: "session".into(),
            workspace: workspace.to_owned(),
            head: "UNBORN".into(),
            tree: None,
            retained: None,
            file: vec![crate::session::checkpoints::CheckpointFile {
                directory_link: false,
                path: "source.rs".into(),
                object_id: store.objects.put(text.as_bytes())?,
                mode: 0o100644,
            }],
            deleted: Vec::new(),
            checkout: Default::default(),
            excluded: Default::default(),
            created_at_ms: 0,
        })
    }
}

fn interaction_entry(identity: &str) -> TimelineEntry {
    let mut interaction = crate::history::test::running_exchange(identity);
    interaction.agent_id = "primary".into();
    interaction.prompt = format!("Prompt {identity}");
    interaction.opening = crate::session::ExchangeOpening::user_text(interaction.prompt.clone());
    interaction.created_at_ms = 0;
    interaction.clock = crate::session::ExchangeClock::Paused { elapsed_ms: 1 };
    let address = crate::session::turn_fixtures::address(&interaction, identity);
    interaction.start_turn(address.clone(), 0).unwrap();
    let event = forge_exchange::turn::test_support::reasoning(
        &address,
        "thought",
        forge_provider_api::ReasoningKind::Full,
        "Completed thought\nwith details",
    );
    interaction.apply_event(&event, 0).unwrap();
    crate::session::turn_fixtures::tool(
        &mut interaction,
        &address,
        "tool",
        forge_provider_api::ItemStart::CommandExecution(forge_provider_api::ToolDescriptor {
            semantics: Default::default(),
            title: "Read output".into(),
            name: "read".into(),
            arguments: forge_provider_api::InspectableArguments::empty(),
        }),
        crate::session::turn_fixtures::tool_updates(
            &(forge_provider_api::ItemStart::CommandExecution(
                forge_provider_api::ToolDescriptor {
                    semantics: Default::default(),
                    title: "Read output".into(),
                    name: "read".into(),
                    arguments: forge_provider_api::InspectableArguments::empty(),
                },
            )),
            crate::session::provider::ToolStatus::Succeeded,
            Some("first\nsecond\nthird\nfourth\nfifth\nsixth".into()),
            Default::default(),
        ),
        1,
    )
    .unwrap();
    let event = crate::session::turn_fixtures::completed_event(
        &(address),
        forge_exchange::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
        },
        1,
    );
    let crate::session::provider::HarnessEvent::Native { scope, event, .. } = event else {
        unreachable!("expected a native turn result");
    };
    interaction.update(&scope, &event, 1, Vec::new()).unwrap();
    interaction
        .finish(crate::session::ExchangeOutcome::Complete, 1)
        .unwrap();
    TimelineEntry::Exchange {
        id: identity.into(),

        created_at_ms: 0,

        agent_summaries: Vec::new(),
        exchange: (interaction).into(),
    }
}

#[test]
fn child_updates_keep_the_parent_in_place_and_allow_live_selection() -> Result<()> {
    use crate::session::agents::{Agent, AgentKey};
    use crate::session::provider::{InvocationScope, NativeEventSource, ThreadIdentity};
    use forge_buffer::node::NodeKind;
    use forge_provider_api::agent::{
        AgentActiveState, AgentDescription, AgentEvent, AgentId, AgentLifecycleEvent, AgentOutcome,
        AgentProfile,
    };
    use forge_provider_api::turn::{TurnOutcome, TurnStarted};
    use forge_provider_api::{
        AgentMessageRole, AgentMessageStart, BindingId, EventSequence, FinishedItem,
        InspectableArguments, ItemEvent, ItemId, ItemStart, MessageClassification,
        MessageItemEvent, ProviderEvent, TextUpdate, ToolDescriptor, ToolItemEvent, ToolOutcome,
        ToolSnapshot, TurnAddress, TurnEvent,
    };
    use forge_transcript::nodes::{NodeAction, NodeRequest};
    use std::sync::Arc;

    let mut parent = crate::history::test::running_exchange("exchange-parent");
    parent.session_id = "session-orchard".into();
    let parent_turn = crate::session::turn_fixtures::address(&parent, "root-turn");
    parent.start_turn(parent_turn, 10)?;

    let mut timeline = SessionTimeline::new("session-orchard".into());
    timeline.initialize_with_status(
        vec![TimelineEntry::Exchange {
            id: parent.id.clone(),
            created_at_ms: parent.created_at_ms,
            exchange: parent.into(),
            agent_summaries: Vec::new(),
        }],
        Some(crate::session::timeline::StatusState::idle(
            "session-orchard",
            false,
        )),
    )?;
    let document = DocumentId("transcript:live".into());
    let view = ViewId("transcript:live:view".into());
    timeline.open(document.clone(), view.clone(), WidthProfile::default())?;

    let binding = BindingId::new("binding-alpha")?;
    let agent_id = AgentId::new("child-scout")?;
    let parent_owner = ThreadIdentity::root("session-orchard");
    let parent_scope = InvocationScope::new(parent_owner, "exchange-parent");
    let child_owner = ThreadIdentity::new("session-orchard".into(), agent_id.clone())?;
    let thread_id = child_owner.thread_id();
    let mut description = AgentDescription {
        model: Some("model-a".to_owned()),
        reasoning_effort: None,
        parent_agent_id: None,
        delegation: None,
        thread_id: Some(thread_id.clone()),
        definition: AgentProfile::Pending,
        nickname: Some("Scout".to_owned()),
        task: None,
    };
    let started_event = AgentEvent::Lifecycle {
        event: AgentLifecycleEvent::Started {
            agent: Arc::new(description.clone()),
            state: AgentActiveState::Running,
        },
    };
    let key = AgentKey::new(binding.clone(), agent_id.clone());
    let child = Agent::registered(key, parent_scope.clone(), &started_event, 100)?;
    let history_key = child.key().history_key();
    timeline
        .agent_records_mut()
        .insert(history_key.clone(), Arc::new(child));

    let mut sequence = 0;
    let mut apply_child_event = |timeline: &mut SessionTimeline,
                                 scope: &InvocationScope,
                                 event: &ProviderEvent,
                                 now_ms|
     -> Result<EntryEdits> {
        sequence += 1;
        let child = timeline
            .agent_records_mut()
            .get_mut(&history_key)
            .context("child record")?;
        let change = Arc::make_mut(child).update(
            &NativeEventSource {
                binding_id: binding.clone(),
                sequence: EventSequence::new(sequence),
            },
            &scope.clone().into(),
            event,
            now_ms,
        )?;
        timeline.child_edits(&history_key, change.as_ref())
    };
    let patch = apply_child_event(
        &mut timeline,
        &parent_scope,
        &ProviderEvent::Agent {
            agent_id: agent_id.clone(),
            event: started_event,
        },
        100,
    )?;
    // The transcript alone cannot distinguish a summary update from a parent rebuild.
    assert!(
        patch
            .operation
            .iter()
            .any(|op| matches!(op, TimelineOperation::AgentSummaries { exchange_id, .. } if exchange_id.as_str() == "exchange-parent")),
        "expected targeted AgentSummaries op: {patch:?}"
    );
    assert!(
        !patch
            .operation
            .iter()
            .any(|op| matches!(op, TimelineOperation::Replace { entry, .. } if entry.id.as_str() == "exchange-parent")),
        "child registration must never emit parent Replace: {patch:?}"
    );

    let spawn_id = BlockId(format!("exchange-parent:spawn:{}", history_key.0));
    timeline.flush_document()?;
    let pending = timeline.snapshot(&document)?;
    let open = timeline.open.as_ref().context("open transcript")?;
    assert!(open.transcript.document.block(&spawn_id).is_none());
    let pending_text = pending
        .block
        .iter()
        .flat_map(|block| block.text.rows())
        .collect::<Vec<_>>()
        .join("\n");
    assert!(pending_text.contains("Agents ·"), "{pending_text}");
    assert!(!pending_text.contains("Scout"), "{pending_text}");

    description.definition = AgentProfile::Known("explorer".into());
    apply_child_event(
        &mut timeline,
        &parent_scope,
        &ProviderEvent::Agent {
            agent_id: agent_id.clone(),
            event: AgentEvent::Lifecycle {
                event: AgentLifecycleEvent::Updated {
                    agent: Arc::new(description.clone()),
                    state: AgentActiveState::Running,
                },
            },
        },
        110,
    )?;
    let open = timeline.open.as_mut().context("open transcript")?;
    open.sections.set(
        &mut open.transcript,
        forge_transcript::sections::SectionRequest {
            view: view.clone(),
            sequence: 1,
            id: "exchange-parent:exchange",
            expanded: true,
            more: false,
            page: None,
        },
    )?;
    open.queue_section_refresh();
    timeline.flush_document()?;
    let captured = timeline.snapshot(&document)?;
    let spawn = captured
        .block
        .iter()
        .find(|block| block.id == spawn_id)
        .context("spawn row is missing after profile resolution")?;
    assert!(
        spawn
            .text
            .rows()
            .any(|row| row.contains("Spawned Scout · explorer · model-a")),
        "{:?}",
        spawn.text
    );
    let target = spawn
        .metadata
        .target
        .first()
        .context("spawn row has no action target")?
        .id
        .clone();

    let start = |address: &TurnAddress, started_at_ms| ProviderEvent::Turn {
        thread_id: address.thread_id.clone(),
        turn_id: address.turn_id.clone(),
        event: TurnEvent::Started(TurnStarted {
            started_at_ms,
            native_turn_id: None,
        }),
    };
    let child_scope = InvocationScope::new(child_owner.clone(), "exchange-parent");
    let live = TurnAddress {
        turn_id: child_scope.turn_id.clone(),
        scope: child_scope,
        thread_id: thread_id.clone(),
    };
    let patch = apply_child_event(&mut timeline, &live.scope, &start(&live, 150), 150)?;
    assert!(!patch.operation.iter().any(
        |op| matches!(op, TimelineOperation::Replace { entry, .. } if entry.id.as_str() == "exchange-parent")
    ));

    let item_id = ItemId::new("item-1")?;
    let item_action = |turn: &TurnAddress, event| ProviderEvent::Item {
        thread_id: turn.thread_id.clone(),
        turn_id: turn.turn_id.clone(),
        item_id: item_id.clone(),
        event,
    };
    let msg_start = item_action(
        &live,
        ItemEvent::Started(ItemStart::AgentMessage(AgentMessageStart {
            text: Arc::new("First clue".into()),
            classification: MessageClassification::Known(AgentMessageRole::Response),
        })),
    );
    let delta_patch = apply_child_event(&mut timeline, &live.scope, &msg_start, 200)?;
    assert!(
        delta_patch.change.is_empty(),
        "child prose delta while viewing Main must emit no patch: {delta_patch:?}"
    );
    // Main transcript must never embed child prose inline inside Thought.
    timeline.flush_document()?;
    let main_text = timeline
        .snapshot(&document)?
        .block
        .iter()
        .flat_map(|block| block.text.rows())
        .collect::<Vec<_>>()
        .join("\n");
    assert!(main_text.contains("Agents ·"), "{main_text}");
    assert!(!main_text.contains("First clue"), "{main_text}");

    let action = timeline.action(DocumentInput {
        document: document.clone(),
        revision: captured.revision,
        view: view.clone(),
        sequence: InputSequence(2),
        action: "activate".into(),
        block: spawn_id,
        position: forge_buffer::block::TextPosition { row: 0, column: 0 },
        target: Some(target),
    })?;
    let TranscriptAction::AgentExchange {
        session_id,
        exchange_id,
    } = action
    else {
        panic!("expected native spawn navigation, got {action:?}");
    };
    assert_eq!(session_id, history_key.0);
    assert_eq!(exchange_id, "exchange-parent");

    // Open the live child without a saved history store.
    let owner = std::sync::Mutex::new(timeline);
    SessionTimeline::apply_request(
        &owner,
        ViewRequest::SelectAgent {
            document: document.clone(),
            sequence: 3,
            run_id: Some(session_id),
            exchange_id: Some(exchange_id),
        },
    )?;
    let mut timeline = owner.into_inner().unwrap();
    timeline.flush_document()?;
    let child_text = timeline
        .snapshot(&document)?
        .block
        .iter()
        .flat_map(|block| block.text.rows())
        .collect::<Vec<_>>()
        .join("\n");
    assert!(child_text.contains("First clue"), "{child_text}");

    // Streaming another delta while SelectAgent is open updates the scoped child view live.
    let msg_delta = item_action(
        &live,
        ItemEvent::Message {
            event: MessageItemEvent::Delta(" and second clue".into()),
        },
    );
    let scoped_patch = apply_child_event(&mut timeline, &live.scope, &msg_delta, 250)?;
    assert!(
        !scoped_patch.change.is_empty(),
        "active SelectAgent view must advance revision on live child deltas"
    );
    timeline.flush_document()?;
    let child_text = timeline
        .snapshot(&document)?
        .block
        .iter()
        .flat_map(|block| block.text.rows())
        .collect::<Vec<_>>()
        .join("\n");
    assert!(
        child_text.contains("First clue and second clue"),
        "{child_text}"
    );

    let complete = |turn: &TurnAddress, finished_at| {
        let crate::session::provider::HarnessEvent::Native { event, .. } =
            crate::session::turn_fixtures::completed_event(
                turn,
                TurnOutcome::Completed {
                    stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
                },
                finished_at,
            )
        else {
            unreachable!("fixture supplies a completed turn");
        };
        event
    };
    apply_child_event(&mut timeline, &live.scope, &complete(&live, 300), 300)?;

    // Start a follow-up that reuses the native item identity for a command.
    let command_scope = InvocationScope::new(child_owner, "exchange-parent");
    let command = TurnAddress {
        turn_id: command_scope.turn_id.clone(),
        scope: command_scope,
        thread_id,
    };
    apply_child_event(&mut timeline, &command.scope, &start(&command, 350), 350)?;
    for (event, at) in [
        (
            ItemEvent::Started(ItemStart::CommandExecution(ToolDescriptor {
                name: "inventory".into(),
                title: "List the nursery shelves".into(),
                arguments: InspectableArguments::empty(),
                semantics: Default::default(),
            })),
            355,
        ),
        (
            ItemEvent::Tool {
                event: ToolItemEvent::ExecutionStarted,
            },
            360,
        ),
    ] {
        apply_child_event(
            &mut timeline,
            &command.scope,
            &item_action(&command, event),
            at,
        )?;
    }
    let append_output = |chunk: &str| {
        item_action(
            &command,
            ItemEvent::Tool {
                event: ToolItemEvent::Output(TextUpdate::Append(chunk.into())),
            },
        )
    };
    apply_child_event(
        &mut timeline,
        &command.scope,
        &append_output("spruce\n"),
        370,
    )?;
    let owner = std::sync::Mutex::new(timeline);
    for (sequence, kind) in [
        (4, NodeKind::Exchange),
        (5, NodeKind::ToolGroup),
        (6, NodeKind::Tool),
    ] {
        owner.lock().unwrap().flush_document()?;
        let frame = owner.lock().unwrap().snapshot(&document)?;
        let heading = frame
            .block
            .iter()
            .rev()
            .filter_map(|block| block.metadata.node.as_ref())
            .find(|node| node.kind == kind)
            .with_context(|| format!("missing child {kind:?}"))?;
        SessionTimeline::apply_request(
            &owner,
            ViewRequest::Node {
                request: NodeRequest {
                    document: document.clone(),
                    view: view.clone(),
                    sequence,
                    node: heading.id.0.clone(),
                    generation: heading.generation,
                    action: NodeAction::SetExpansion { expanded: true },
                    rows: 80,
                    width: WidthProfile::default(),
                },
            },
        )?;
    }
    let mut timeline = owner.into_inner().unwrap();
    timeline.flush_document()?;
    let before_output = timeline.snapshot(&document)?;
    let earlier_turn = before_output
        .block
        .iter()
        .find(|block| {
            block
                .text
                .rows()
                .any(|row| row.contains("First clue and second clue"))
        })
        .context("earlier child response")?;
    apply_child_event(
        &mut timeline,
        &command.scope,
        &append_output("cedar\n"),
        380,
    )?;
    let sync = timeline.sync(&document, before_output.revision)?;
    assert!(
        sync.snapshot.is_none(),
        "child output should stream as buffer edits"
    );
    assert!(
        sync.patch
            .iter()
            .flat_map(|patch| &patch.text_edit)
            .any(|edit| edit.text.rows().any(|row| row.contains("cedar")))
    );
    timeline.flush_document()?;
    let after_output = timeline.snapshot(&document)?;
    assert_eq!(
        after_output
            .block
            .iter()
            .find(|block| block.id == earlier_turn.id),
        Some(earlier_turn)
    );
    let output = after_output
        .block
        .iter()
        .flat_map(|block| block.text.rows())
        .collect::<Vec<_>>()
        .join("\n");
    assert_eq!(output.matches("spruce").count(), 1, "{output}");
    assert_eq!(output.matches("cedar").count(), 1, "{output}");

    // Return to Main and finish the child while preserving the targeted summary update.
    let owner = std::sync::Mutex::new(timeline);
    SessionTimeline::apply_request(
        &owner,
        ViewRequest::SelectAgent {
            document: document.clone(),
            sequence: 7,
            run_id: None,
            exchange_id: None,
        },
    )?;
    let mut timeline = owner.into_inner().unwrap();
    let command_completed = item_action(
        &command,
        ItemEvent::Completed(FinishedItem::CommandExecution(ToolSnapshot {
            outcome: ToolOutcome::Succeeded,
            descriptor: None,
            output: None,
            changes: Default::default(),
        })),
    );
    apply_child_event(&mut timeline, &command.scope, &command_completed, 480)?;
    apply_child_event(&mut timeline, &command.scope, &complete(&command, 490), 490)?;
    let finished_event = ProviderEvent::Agent {
        agent_id,
        event: AgentEvent::Lifecycle {
            event: AgentLifecycleEvent::Finished {
                agent: Arc::new(description),
                outcome: AgentOutcome::Completed,
            },
        },
    };
    let finish_patch = apply_child_event(&mut timeline, &parent_scope, &finished_event, 500)?;
    assert!(finish_patch.operation.iter().any(
        |op| matches!(op, TimelineOperation::AgentSummaries { exchange_id, .. } if exchange_id.as_str() == "exchange-parent")
    ));
    assert!(!finish_patch.operation.iter().any(
        |op| matches!(op, TimelineOperation::Replace { entry, .. } if entry.id.as_str() == "exchange-parent")
    ));
    timeline.flush_document()?;
    let main_text = timeline
        .snapshot(&document)?
        .block
        .iter()
        .flat_map(|block| block.text.rows())
        .collect::<Vec<_>>()
        .join("\n");
    assert!(main_text.contains("Agents · ✓ 1/1"), "{main_text}");
    assert!(!main_text.contains("First clue"), "{main_text}");
    assert!(!main_text.contains("spruce"), "{main_text}");
    Ok(())
}

// An extra saved-history read can return the same visible rows. Exercise the page admission
// check directly to catch unnecessary retries that a transcript snapshot cannot distinguish.
#[test]
fn committed_notice_retirement_invalidates_each_saved_read_once() -> Result<()> {
    let data = tempfile::tempdir()?;
    let mut store = HistoryStore::open(data.path())?;
    let session = crate::history::test::session("orchard", ".");
    store.save_session(&session)?;
    let session_cache = store.session_cache(&session.id)?;
    let width = WidthProfile::default();
    let capture = |timeline: &SessionTimeline| -> Result<_> {
        timeline
            .history_to_load(&width, None, None)
            .context("initial saved page")?
            .read(&store)
    };
    let mut first = SessionTimeline::new(session.id.clone());
    let mut second = SessionTimeline::new(session.id.clone());
    let first_page = capture(&first)?;
    let second_page = capture(&second)?;

    session_cache.retire_task_notices(vec![(4, "harvest-cancelled".into())])?;
    for (timeline, before_retirement) in [(&mut first, first_page), (&mut second, second_page)] {
        timeline.refresh_task_notices(&session_cache, SessionPhase::Idle, None, false)?;
        let fresh = timeline
            .history_to_load(&width, None, Some(&before_retirement))
            .context("rollback must invalidate the captured page")?
            .read(&store)?;
        timeline.refresh_task_notices(&session_cache, SessionPhase::Idle, None, false)?;
        assert!(
            timeline
                .history_to_load(&width, None, Some(&fresh))
                .is_none()
        );
    }
    Ok(())
}

#[test]
fn hiding_a_prompt_before_live_display_invalidates_the_saved_page() -> Result<()> {
    let data = tempfile::tempdir()?;
    let mut store = HistoryStore::open(data.path())?;
    let mut exchange = crate::history::test::running_exchange("1");
    store.save_session(&crate::history::test::session(&exchange.session_id, "."))?;
    store.save_exchange_opening(&exchange)?;
    let mut timeline = SessionTimeline::new(exchange.session_id.clone());
    let width = WidthProfile::default();
    let page = timeline
        .history_to_load(&width, Some(20), None)
        .context("initial saved page")?
        .read(&store)?;

    crate::history::exchange::stop::stop_and_hide_exchange(&mut store, &mut exchange, 40, &[])?;
    timeline.hide_exchange(&exchange, SessionPhase::Idle, false)?;

    let fresh = timeline
        .history_to_load(&width, Some(20), Some(&page))
        .context("the saved page still includes the hidden prompt")?
        .read(&store)?;
    assert!(
        timeline
            .history_to_load(&width, Some(20), Some(&fresh))
            .is_none()
    );
    Ok(())
}

/// A slow parse of a closed document must not decorate the document that replaced it.
#[tokio::test]
async fn late_syntax_cannot_decorate_a_reopened_document() -> Result<()> {
    use forge_syntax::{
        profile::{Measurement, ProfileSink},
        syntax::SourceAnalysis,
        workers::{AnalysisPool, PoolLimits},
    };
    use std::sync::{Mutex, mpsc};
    use tokio::sync::oneshot;

    // Hold the first parse before its result arrives. Dropping the resume sender releases the
    // worker if an assertion fails.
    struct PauseParse(Mutex<Option<(oneshot::Sender<()>, mpsc::Receiver<()>)>>);
    impl ProfileSink for PauseParse {
        fn enabled(&self) -> bool {
            true
        }

        fn record(&self, measurement: Measurement) {
            if measurement.phase == "syntax.parse"
                && let Some((started, resume)) = self.0.lock().unwrap().take()
            {
                let _ = started.send(());
                let _ = resume.recv();
            }
        }
    }

    let directory = tempfile::tempdir()?;
    let (started, paused) = oneshot::channel();
    let (resume, release) = mpsc::channel();
    let limits = PoolLimits {
        workers: 1,
        jobs: 1,
    };
    let pause = Arc::new(PauseParse(Mutex::new(Some((started, release)))));
    let syntax = SourceAnalysis::new(Arc::new(AnalysisPool::new(limits).with_profiler(pause)));
    let diff = forge_diff::engine::DiffEngine::new(
        Arc::new(forge_diff::cache::AnalysisStore::new(Default::default())),
        syntax.clone(),
        syntax.pool(),
    );
    let repositories = Arc::new(forge_git::store::RepositoryStore::default());

    let answer = "```rust\nfn reap() {}\n```";
    let mut exchange = crate::history::test::running_exchange("harvest");
    let address = crate::session::turn_fixtures::address(&exchange, "harvest");
    exchange.start_turn(address.clone(), 0).unwrap();
    for event in [
        forge_exchange::turn::test_support::message(
            &address,
            "answer",
            Some(forge_provider_api::AgentMessageRole::Response),
            answer,
        ),
        forge_exchange::turn::test_support::message_completed(&address, "answer", answer),
    ] {
        exchange.apply_event(&event, 0).unwrap();
    }
    let completed = crate::session::turn_fixtures::completed_event(
        &address,
        forge_exchange::turn::TurnOutcome::Completed {
            stop_reason: forge_provider_api::turn::TurnEndReason::Normal,
        },
        1,
    );
    let crate::session::provider::HarnessEvent::Native { scope, event, .. } = completed else {
        unreachable!("expected a native turn result");
    };
    exchange.update(&scope, &event, 1, Vec::new()).unwrap();
    exchange
        .finish(crate::session::ExchangeOutcome::Complete, 1)
        .unwrap();
    let entry = TimelineEntry::Exchange {
        id: "harvest".into(),
        created_at_ms: 0,
        agent_summaries: Vec::new(),
        exchange: exchange.into(),
    };
    let document = DocumentId("harvest".into());
    let view = ViewId("harvest-view".into());
    let mut timeline = SessionTimeline::new("session".into());
    timeline.initialize_with_status(vec![entry], None)?;
    timeline.open(document.clone(), view.clone(), WidthProfile::default())?;
    let timeline = Mutex::new(timeline);
    let highlight = || {
        syntax::highlight(
            &timeline,
            &document,
            &syntax,
            None,
            None,
            linked_diff::Reader {
                root: directory.path(),
                workspace: directory.path(),
                repositories: &repositories,
                engine: &diff,
            },
        )
    };
    let decorated = || -> Result<bool> {
        let mut timeline = timeline.lock().unwrap();
        timeline.flush_document()?;
        let snapshot = timeline.snapshot(&document)?;
        Ok(snapshot.block.iter().any(|block| {
            block.text.rows().any(|row| row.contains("fn reap"))
                && block
                    .metadata
                    .visible_decoration
                    .iter()
                    .any(|span| span.capture.ends_with(".rust"))
        }))
    };

    let mut late = std::pin::pin!(highlight());
    tokio::select! {
        arrived = paused => arrived.expect("the first parse starts"),
        result = &mut late => {
            result?;
            panic!("syntax finished before it reached the parse barrier");
        }
    }
    {
        let mut timeline = timeline.lock().unwrap();
        timeline.close(&document)?;
        timeline.open(document.clone(), view, WidthProfile::default())?;
    }
    resume.send(()).expect("the paused parse is waiting");
    late.await?;

    assert!(!decorated()?, "late syntax decorated the replacement");
    highlight().await?;
    assert!(decorated()?, "current syntax did not decorate the document");
    Ok(())
}
