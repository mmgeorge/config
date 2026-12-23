use forge_buffer::width::WidthProfile;
use forge_exchange::turn::test_support::ObserveEvent;
use forge_harness::error::Result;
use forge_harness::session::presentation::projection::{ProjectionSource, project};
use std::collections::HashMap;

#[test]
fn consecutive_reads_and_agent_interactions_collapse_by_kind() -> Result<()> {
    use forge_provider_api::{AgentId, SanitizedMessage, agent::AgentInteraction};

    let mut exchange = forge_exchange::test_support::running_exchange("activity-groups");
    let address = forge_exchange::turn::test_support::address(&exchange, "turn");
    exchange.start_turn(address.clone(), 0)?;
    for (name, at) in [("mason", 1), ("planter", 2)] {
        let target = AgentId::new(name)?;
        exchange.edit(&address.scope)?.apply_agent_interaction(
            &address,
            &target,
            &AgentInteraction {
                thread_id: address.thread_id.clone(),
                turn_id: address.turn_id.clone(),
                sender_label: None,
                target_label: Some(name.into()),
                summary: SanitizedMessage::new(format!("Interacted with {name}")).unwrap(),
                detail: Some("Review the garden layout".into()),
            },
            at,
        )?;
    }
    for (path, at) in [("/one/AGENTS.md", 5), ("/two/AGENTS.md", 6)] {
        let event = forge_exchange::turn::test_support::turn_event(
            &address,
            forge_provider_api::TurnEvent::InstructionRead(forge_provider_api::InstructionRead {
                path: path.into(),
                file_name: "AGENTS.md".into(),
            }),
        );
        assert!(exchange.observe_event(&event, at)?);
    }
    let skills = ["rust", "testing"].map(|name| forge_exchange::SkillRead {
        resource_id: name.into(),
        name: name.into(),
        path: format!("/skills/{name}/SKILL.md"),
        tool_id: "read".into(),
    });
    exchange.edit(&address.scope)?.apply_read(
        &address,
        forge_exchange::ReadEvidence::Skills(&skills),
        7,
        |_, _| -> Result<bool> { Ok(true) },
    )?;

    let mut display = forge_harness::session::presentation::identity::DisplayRegistry::default();
    let projected = project(
        ProjectionSource::Exchange(&exchange),
        &WidthProfile::default(),
        7,
        false,
        &HashMap::new(),
        &HashMap::new(),
        &mut display,
    )?;
    let rows = projected
        .entry
        .block
        .iter()
        .flat_map(|block| block.text.wire_rows())
        .collect::<Vec<_>>();
    let transcript = rows.join("\n");

    assert!(
        transcript.contains("Interacted with 2 agents"),
        "{transcript}"
    );
    for label in ["mason", "planter", "Review the garden layout"] {
        assert!(transcript.contains(label), "{transcript}");
    }
    assert!(transcript.contains("Loaded 2 instructions"), "{transcript}");
    assert_eq!(
        rows.iter()
            .filter(|row| row.contains("Instruction ·"))
            .count(),
        2,
        "the closed group retains both source rows: {transcript}"
    );
    let group_heads = projected
        .entry
        .block
        .iter()
        .filter(|block| {
            block
                .metadata
                .fold
                .iter()
                .any(|fold| fold.id.0.contains(":activity-group:"))
        })
        .collect::<Vec<_>>();
    assert_eq!(group_heads.len(), 3);
    for label in ["Loaded 2 instructions", "Used 2 skills"] {
        let heading = group_heads
            .iter()
            .find(|block| block.text.rows().any(|row| row.contains(label)))
            .expect("missing read group");
        let layout = heading.metadata.layout.as_ref().unwrap();
        assert_eq!(layout.marker.as_ref().unwrap().text, "≡", "{label}");
    }
    assert!(
        group_heads
            .iter()
            .all(|block| block.metadata.fold[0].closed)
    );
    assert_eq!(
        projected
            .action
            .values()
            .filter(|action| matches!(
                action,
                forge_harness::session::presentation::projection::TranscriptAction::File { .. }
            ))
            .count(),
        4
    );
    Ok(())
}
