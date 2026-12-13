use super::PendingMessage;
use anyhow::Result;

/// Pending inputs must survive a restart under their original, byte-for-byte envelope.
#[test]
fn pending_payload_bytes_preserve_the_separate_prompt_identity() -> Result<()> {
    use forge_exchange::input::{
        InputDraft, InputIntent, InputMessage, InputPurpose, PromptId, ProviderInput,
    };
    use forge_provider_api::forge::AgentMessage;
    let prompt = PromptId::new(9)?;
    let input = ProviderInput::from_user_text("keep").with_authored_prompt_id(Some(prompt));
    let pending = PendingMessage::prepare("id".into(), "parent".into(), &input)?;
    assert_eq!(
        String::from_utf8_lossy(&pending.payload),
        r#"{"provider":{"input":{"turn":{"kind":{"kind":"user_message","input":{"text":"keep"}}}},"source":"input","authored_prompt_id":9}}"#
    );
    assert_eq!(pending.decode()?.into_input_and_source()?.0, input);
    let message = AgentMessage {
        task_id: Some("t".into()),
        sent_at_ms: Some(33),
        from: "child".into(),
        text: String::from("keep").into(),
    };
    let pending = PendingMessage::prepare_managed_message("id".into(), "parent".into(), &message)?;
    assert_eq!(
        String::from_utf8_lossy(&pending.payload),
        r#"{"managed_message":{"task_id":"t","sent_at_ms":33,"from":"child","text":"keep"}}"#
    );
    assert!(
        matches!(pending.decode()?, super::PendingPayload::ManagedMessage(stored) if stored == message)
    );
    for (id, discussion) in [("status_change", false), ("discussion_input", true)] {
        let mut connection = crate::tests::history_database()?;
        crate::tests::seed_session(&connection, "parent")?;
        let transaction = connection.transaction()?;
        let message = InputMessage::queued(InputDraft {
            id: "id".into(),
            text: "keep".into(),
            purpose: InputPurpose::User,
            attachments: vec![],
            config: None,
            intent: InputIntent::Queue,
        });
        super::save_view_input(&transaction, "parent", &message, Some(prompt), discussion)?;
        transaction.commit()?;
        let stored = super::load(&connection, "parent", "id")?.unwrap();
        let expected = r#"{"VIEW":{"message":{"id":"id","revision":0,"text":"keep","purpose":{"kind":"user"},"attachments":[],"config":null,"intent":"queue","delivery":"queued","route":null,"reservation":null,"submission_id":null,"error":null},"authored_prompt_id":9}}"#.replace("VIEW", id);
        assert_eq!(String::from_utf8_lossy(&stored.payload), expected);
        let restored = super::load_view_inputs(&connection, "parent")?;
        assert_eq!(restored.len(), 1);
        assert_eq!(restored[0].text, message.text);
        assert_eq!(restored[0].prompt_id(), Some(prompt));
    }
    Ok(())
}
