use anyhow::Context;
use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

use super::{write::*, *};

#[test]
fn saved_thought_activity_merges_its_position_without_reading_events() -> Result<()> {
    let mut connection = fixture()?;
    let transaction = connection.transaction()?;
    let owner = TurnOwner {
        exchange_id: 1,
        turn_id: 1,
    };
    let initial_tool = ToolCall {
        item_id: "native-tool".to_owned(),
        kind: ToolKind::CommandExecution,
        title: "Read source".to_owned(),
        command_shell: Some("sh".to_owned()),
        outcome: Some(ToolOutcome::Failed),
        outcome_diagnostic: Some("source moved".to_owned()),
        duration_ms: Some(15),
        output: None,
        file_changes: None,
    };
    let tool_id = write::tool(&transaction, owner, introduction(30), &initial_tool)?;
    let tool_change = FileChanges {
        stream_id: "changes".to_owned(),
        count: Some(FileChangeCount {
            files: 1,
            added_lines: 2,
            deleted_lines: 3,
        }),
    };
    let output = StreamRange {
        stream_id: "empty-output".to_owned(),
        end_byte: 0,
    };
    tool_changes(&transaction, owner, "native-tool", Some(&tool_change))?;
    tool_output(&transaction, owner, "native-tool", Some(&output))?;
    let skill_read = SkillRead {
        tool_call_id: tool_id,
        resource_id: "catalog:skill".to_owned(),
        name: "Review".to_owned(),
        path: "Review.md".to_owned(),
    };
    skill(&transaction, owner, introduction(31), &skill_read)?;
    instruction(&transaction, owner, introduction(8), "AGENTS.md")?;
    let commentary = ExchangeText {
        item_id: "provider-message".to_owned(),
        kind: TextKind::Commentary,
        body: StreamRange {
            stream_id: "commentary".to_owned(),
            end_byte: 4,
        },
    };
    text(&transaction, owner, introduction(25), &commentary)?;
    let steer_id = steer(
        &transaction,
        owner,
        introduction(50),
        &Steer {
            prompt_id: 1,
            unconfirmed: true,
        },
    )?;
    let confirmed_steer = Introduction {
        position: SourcePosition::from_display_parts(30, 0, 58)?,
        display_at_ms: 9,
    };
    confirm_steer(&transaction, owner, steer_id, confirmed_steer)?;

    let compaction_data = Compaction {
        provider_thread_id: "conversation".to_owned(),
        provider_operation_id: "operation".to_owned(),
        started_at_ms: Some(4),
        completed_at_ms: None,
        state: CompactionState::Running,
        manual: true,
        turn_restarted: false,
        context_tokens: None,
        provider_explanation: None,
        detail: None,
        summary: None,
    };
    let compaction_owner = CompactionOwner {
        session_id: "source",
        exchange_id: Some(1),
        turn_id: Some(1),
    };
    let compaction_id = compaction(
        &transaction,
        compaction_owner,
        introduction(10),
        &compaction_data,
    )?;
    let completed = Compaction {
        state: CompactionState::Completed,
        completed_at_ms: Some(12),
        context_tokens: Some(ContextTokens {
            before: 1000,
            after: 400,
        }),
        summary: Some(StreamRange {
            stream_id: "summary".to_owned(),
            end_byte: 5,
        }),
        ..compaction_data
    };
    assert_eq!(
        compaction(&transaction, compaction_owner, introduction(60), &completed)?,
        compaction_id
    );
    let standalone_owner = CompactionOwner {
        session_id: "source",
        exchange_id: None,
        turn_id: None,
    };
    compaction(
        &transaction,
        standalone_owner,
        introduction(70),
        &Compaction {
            provider_operation_id: "later".to_owned(),
            ..completed.clone()
        },
    )?;
    transaction.commit()?;

    connection.authorizer(Some(|context: AuthContext<'_>| {
        if matches!(
            context.action,
            AuthAction::Read {
                table_name: "session_event",
                ..
            }
        ) {
            return Authorization::Deny;
        }
        Authorization::Allow
    }))?;
    let entries = exchange(&connection, 1)?;
    assert_eq!(
        entries
            .iter()
            .map(|row| row.position.introduction_id())
            .collect::<Vec<_>>(),
        [8, 10, 25, 58, 30, 31],
    );
    assert_eq!(entries[1].activity, Activity::Compaction(completed));
    assert_eq!(entries[3].id, steer_id);
    assert_eq!(entries[3].display_at_ms, 9);
    assert_eq!(
        entries[3].activity,
        Activity::Steer(Steer {
            prompt_id: 1,
            unconfirmed: false
        })
    );
    assert_eq!(
        entries[4].activity,
        Activity::Tool(ToolCall {
            output: Some(output),
            file_changes: Some(tool_change),
            ..initial_tool
        })
    );
    assert_eq!(
        super::tool(&connection, 1, "native-tool")?,
        Some(entries[4].clone())
    );
    assert_eq!(entries[5].activity, Activity::Skill(skill_read));
    let standalone = standalone_compactions(&connection, "source")?;
    assert_eq!(standalone.len(), 1);
    assert_eq!(standalone[0].position, SourcePosition::at(70));
    Ok(())
}

#[test]
fn activity_writer_rejects_cross_turn_skill_and_cross_session_prompt() -> Result<()> {
    let mut connection = fixture()?;
    let transaction = connection.transaction()?;
    let other_turn = TurnOwner {
        exchange_id: 2,
        turn_id: 2,
    };
    let tool_id = write::tool(
        &transaction,
        other_turn,
        introduction(30),
        &ToolCall {
            item_id: "native-tool".to_owned(),
            kind: ToolKind::ToolCall,
            title: "Read".to_owned(),
            command_shell: None,
            outcome: None,
            outcome_diagnostic: None,
            duration_ms: None,
            output: None,
            file_changes: None,
        },
    )?;
    let owner = TurnOwner {
        exchange_id: 1,
        turn_id: 1,
    };
    assert!(
        skill(
            &transaction,
            owner,
            introduction(31),
            &SkillRead {
                tool_call_id: tool_id,
                resource_id: "catalog:skill".to_owned(),
                name: "Review".to_owned(),
                path: "Review.md".to_owned(),
            },
        )
        .is_err()
    );
    assert!(
        steer(
            &transaction,
            other_turn,
            introduction(33),
            &Steer {
                prompt_id: 1,
                unconfirmed: false
            },
        )
        .is_err()
    );
    assert!(exchange(&transaction, 1)?.is_empty());
    assert_eq!(exchange(&transaction, 2)?.len(), 1);
    Ok(())
}

#[test]
fn late_steer_confirmation_moves_one_saved_row_and_preserves_the_sent_text() -> Result<()> {
    use super::super::{
        admitted_input, content,
        steering::{AcceptedPrompt, ConfirmedSteering, retain_unconfirmed},
        turn::TurnOwner,
    };
    use crate::{
        exchange::command::InputId,
        provider::{ProviderInput, ThreadOwner, session_execution::AcceptedInputDelivery},
    };
    use forge_provider_api::{InvocationScope, TurnId};

    let mut connection = fixture()?;
    let transaction = connection.transaction()?;
    transaction.execute(
        "INSERT INTO session_event (session_id, exchange_id, turn_id, kind, occurred_at_ms)
         VALUES ('source', 1, 1, 'turn_requested', 1)",
        [],
    )?;
    let scope = InvocationScope {
        thread_id: ThreadOwner::root("source").into(),
        exchange_id: "1".into(),
        turn_id: TurnId::new("1")?,
    };
    let prompt_id = InputId::new("logical-input")?;
    let input = ProviderInput::from_user_text("Edited before dispatch");
    let admission =
        admitted_input::admit_steering(&transaction, &scope, prompt_id.as_str(), 2, &input)?;
    let turn = TurnOwner {
        session_id: "source",
        exchange_id: "1",
        turn_id: "1",
    };
    let observation = crate::storage::event_store::steering::InputObservation {
        turn,
        input_id: prompt_id.as_str(),
        steer_admission_event_id: Some(admission),
    };
    AcceptedPrompt {
        input: observation,
        delivery: AcceptedInputDelivery::Steering,
    }
    .retain(&transaction, 3)?;
    retain_unconfirmed(&transaction, turn, 4)?;
    let unconfirmed = exchange(&transaction, 1)?
        .pop()
        .context("steer is absent")?;
    let confirmation = |time| {
        ConfirmedSteering {
            input: observation,
            dispatch: None,
        }
        .retain(&transaction, time, &input.text())
    };
    let event_id = confirmation(5)?;
    assert_eq!(confirmation(6)?, event_id);
    let remaining = exchange(&transaction, 1)?;
    assert_eq!(remaining.len(), 1);
    let confirmed = &remaining[0];
    assert_eq!(confirmed.id, unconfirmed.id);
    assert_eq!(confirmed.position, SourcePosition::at(event_id));
    let Activity::Steer(steer) = &confirmed.activity else {
        panic!("expected a steer");
    };
    assert!(!steer.unconfirmed);
    let stream_id = format!("prompt:{}", steer.prompt_id);
    assert_eq!(
        content::read_characters(&transaction, &stream_id, 0, usize::MAX)?.content,
        "Edited before dispatch",
    );
    assert!(!transaction.query_row(
        "SELECT recall_eligible FROM prompt WHERE id = ?1",
        [steer.prompt_id],
        |row| row.get::<_, bool>(0),
    )?);
    Ok(())
}

fn introduction(event_id: i64) -> Introduction {
    Introduction {
        position: SourcePosition::at(event_id),
        display_at_ms: event_id,
    }
}

fn fixture() -> Result<Connection> {
    #[expect(
        clippy::disallowed_methods,
        reason = "use the disposable v108 activity schema"
    )]
    let connection = Connection::open_in_memory()?;
    connection.pragma_update(None, "foreign_keys", "ON")?;
    connection.execute_batch(include_str!("../schema_v109.sql"))?;
    connection.execute_batch(
        "INSERT INTO session (id, workspace_path, name, session_type, provider, settings, deleted,
                              created_at_ms, updated_at_ms)
         VALUES ('source', '.', 'Source', 0, 'mock', '{}', 0, 1, 1),
                ('other', '.', 'Other', 0, 'mock', '{}', 0, 1, 1);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind, opening_source_event_id)
         VALUES (1, 'source', 1, 1, 0, 1), (2, 'other', 1, 1, 0, 2);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (1, 1, 'mock', 0, 1), (2, 2, 'mock', 0, 1);
         INSERT INTO prompt (id, session_id, recall_eligible)
         VALUES (1, 'source', 1);",
    )?;
    Ok(connection)
}
