use forge_provider_api::{
    EventSequence, ObservationFailure, ProviderError, ProviderEvent, ProviderSessionId, ThreadEvent,
};
use forge_provider_bridge::observation::{ObservationState, WatermarkProgress, binding_metadata};
use forge_thread_identity::ThreadOwner;

#[test]
fn later_consumption_skips_rejected_and_unrelated_identity_changes() -> anyhow::Result<()> {
    let owner = ThreadOwner::root("owner");
    let other = ThreadOwner::root("other");
    let mut state = ObservationState::default();
    for (position, source, identity) in [
        (1, &owner, "original"),
        (2, &owner, "rejected"),
        (3, &other, "unrelated"),
    ] {
        let event = ProviderEvent::Thread {
            thread_id: source.thread_id(),
            event: ThreadEvent::IdentityResolved(ProviderSessionId::try_from(identity)?),
        };
        let sequence = EventSequence::new(position);
        state.publish(sequence, binding_metadata(&event, &owner));
        state.mark_forwarded(sequence);
    }
    assert!(state.identity().is_none());
    let second = EventSequence::new(2);
    assert!(state.reject(second)?);
    assert!(!state.reject(second)?);
    assert_eq!(
        state.watermark_progress(second)?,
        Some(WatermarkProgress::Abandoned)
    );
    assert!(state.consume(EventSequence::new(3))?);
    assert_eq!(
        state.identity().map(ProviderSessionId::as_str),
        Some("original")
    );
    assert_eq!(
        state.watermark_progress(second)?,
        Some(WatermarkProgress::Consumed)
    );
    assert!(!state.consume(second)?);
    Ok(())
}

#[test]
fn discarded_child_ranges_wait_for_their_own_predecessors() -> anyhow::Result<()> {
    let mut state = ObservationState::default();
    let [first, second, third, fourth, fifth] = [1, 2, 3, 4, 5].map(EventSequence::new);
    state.publish(first, None);
    state.mark_forwarded(first);
    state.discard_child(second);
    state.discard_child(third);
    state.publish(fourth, None);
    state.mark_forwarded(fourth);
    state.discard_child(fifth);
    assert_eq!(state.published(), fourth);
    assert_eq!(state.forwarded(), fifth);
    assert_eq!(state.watermark_progress(second)?, None);
    state.consume(first)?;
    for position in [second, third] {
        assert_eq!(
            state.watermark_progress(position)?,
            Some(WatermarkProgress::Consumed)
        );
    }
    assert_eq!(state.watermark_progress(fifth)?, None);
    state.reject(fourth)?;
    assert_eq!(
        state.watermark_progress(fifth)?,
        Some(WatermarkProgress::Abandoned)
    );
    Ok(())
}

#[test]
fn closing_the_stream_preserves_the_published_prefix_only() -> anyhow::Result<()> {
    let mut state = ObservationState::default();
    let first = EventSequence::new(1);
    let missing = EventSequence::new(2);
    state.publish(first, None);
    state.mark_forwarded(first);
    state.close();
    assert_eq!(state.watermark_progress(first)?, None);
    assert!(matches!(
        state.watermark_progress(missing),
        Err(ProviderError::Observation(ObservationFailure::Disconnected))
    ));
    for result in [state.consume(missing), state.reject(missing)] {
        assert!(matches!(
            result,
            Err(ProviderError::Observation(ObservationFailure::Protocol))
        ));
    }
    assert_eq!(state.watermark_progress(first)?, None);
    assert!(state.consume(first)?);
    assert_eq!(
        state.watermark_progress(first)?,
        Some(WatermarkProgress::Consumed)
    );
    Ok(())
}
