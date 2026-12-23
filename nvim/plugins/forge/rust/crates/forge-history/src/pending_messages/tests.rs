use super::{PendingInboxes, PendingMessage};
use crate::Result;
use forge_exchange::input::{PromptId, ProviderInput};

#[test]
fn replacement_rejects_late_delivery_from_the_previous_owner() -> Result<()> {
    let owners = PendingInboxes::default();
    let old = owners.attach("session", Default::default());
    let input = ProviderInput::from_user_text("Run the formatter")
        .with_authored_prompt_id(Some(PromptId::new(9)?));
    let message = || PendingMessage::prepare("format".into(), "session".into(), &input);
    old.publish(message()?);
    let reconnect = owners.owner("session").unwrap();
    assert!(std::sync::Arc::ptr_eq(&old, &reconnect));
    assert_eq!(
        reconnect
            .get("format")
            .unwrap()
            .decode()?
            .into_input_and_source()?
            .0,
        input
    );

    owners.retire("session", &old);
    let replacement = owners.attach("session", Default::default());
    old.publish(message()?);
    assert!(old.is_empty());
    assert!(replacement.is_empty());
    replacement.publish(message()?);
    assert_eq!(replacement.snapshot().len(), 1);
    Ok(())
}
