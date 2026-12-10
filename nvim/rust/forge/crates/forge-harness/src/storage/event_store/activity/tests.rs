use rusqlite::hooks::{AuthAction, AuthContext, Authorization};

use super::*;

#[test]
fn saved_thought_breaks_equal_timestamps_by_row_kind_and_id() -> Result<()> {
    #[expect(
        clippy::disallowed_methods,
        reason = "exercise the disposable entity schema"
    )]
    let connection = Connection::open_in_memory()?;
    connection.pragma_update(None, "foreign_keys", "ON")?;
    connection.execute_batch(include_str!("../schema_v114.sql"))?;
    connection.execute_batch(
        "INSERT INTO session (id, workspace_path, name, session_type, provider, settings,
             deleted, created_at_ms, updated_at_ms)
         VALUES ('source', '.', 'Source', 0, 'mock', '{}', 0, 1, 1);
         INSERT INTO exchange (id, session_id, state, opened_at_ms, opening_kind)
         VALUES (1, 'source', 1, 1, 0);
         INSERT INTO turn (id, exchange_id, provider, state, requested_at_ms)
         VALUES (1, 1, 'mock', 1, 1);
         INSERT INTO tool_call (id, session_id, exchange_id, turn_id, item_id, display_at_ms, kind, title)
         VALUES (3, 'source', 1, 1, 'tool', 10, 0, 'Read source'),
                (2, 'source', 1, 1, 'other', 10, 0, 'Other tool');
         INSERT INTO skill_read (id, exchange_id, turn_id, display_at_ms, tool_call_id, resource_id,
             name, path) VALUES (1, 1, 1, 10, 3, 'catalog:skill', 'Review', 'Review.md');
         INSERT INTO instruction_read (id, exchange_id, turn_id, display_at_ms, path, file_name)
         VALUES (1, 1, 1, 9, 'AGENTS.md', 'AGENTS.md');",
    )?;
    connection.authorizer(Some(|request: AuthContext<'_>| match request.action {
        AuthAction::Read {
            table_name: "session_event",
            ..
        } => Authorization::Deny,
        _ => Authorization::Allow,
    }))?;
    let rows = exchange(&connection, 1)?;
    assert_eq!(
        rows.iter()
            .map(ActivityRow::display_order)
            .collect::<Vec<_>>(),
        [
            DisplayOrder(9, DisplayKind::Instruction, 1),
            DisplayOrder(10, DisplayKind::Tool, 2),
            DisplayOrder(10, DisplayKind::Tool, 3),
            DisplayOrder(10, DisplayKind::Skill, 1),
        ]
    );
    assert!(matches!(&rows[3].activity, Activity::Skill(skill) if skill.tool_call_id == 3));
    Ok(())
}
