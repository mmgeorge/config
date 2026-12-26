use forge_provider_api::{
    EventSequence, ExecutionError, ProviderError, ProviderEvent, ProviderSessionId, ThreadEvent,
};
use forge_provider_bindings::binding_events::{BindingEvents, WatermarkProgress, binding_metadata};
use forge_thread_identity::ThreadIdentity;

#[derive(Debug, thiserror::Error)]
enum TestError {
    #[error(transparent)]
    Provider(#[from] ProviderError),
    #[error(transparent)]
    SessionId(#[from] forge_provider_api::ProviderSessionIdError),
}

#[test]
fn delegation_requires_an_observed_item_on_the_parent_turn() {
    use forge_provider_api::{
        BindingId, InvocationScope, ItemEvent, ItemId, ItemStart, ReasoningKind, ReasoningStart,
    };
    use forge_provider_bindings::ownership::OwnershipRegistry;

    let owner = ThreadIdentity::root("orchard");
    let binding = BindingId::new("survey").unwrap();
    let mut registry = OwnershipRegistry::new(binding.clone(), owner.clone());
    let earlier = InvocationScope::new(owner.clone(), "spring");
    let parent = InvocationScope::new(owner, "summer");
    registry.register_turn(earlier.clone()).unwrap();
    registry.register_turn(parent.clone()).unwrap();
    let item = ItemId::new("inspection").unwrap();
    let start = |scope: &InvocationScope| ProviderEvent::Item {
        thread_id: scope.thread_id.clone(),
        turn_id: scope.turn_id.clone(),
        item_id: item.clone(),
        event: ItemEvent::Started(ItemStart::Reasoning(ReasoningStart {
            text: "Inspect the trees".into(),
            kind: ReasoningKind::Full,
        })),
    };
    let delegation = delegated_agent(&parent, item.clone());

    registry.resolve(&binding, &start(&earlier)).unwrap();
    assert!(registry.resolve(&binding, &delegation).is_err());
    registry.resolve(&binding, &start(&parent)).unwrap();
    assert_eq!(
        registry.resolve(&binding, &delegation).unwrap(),
        parent.into()
    );
}

fn delegated_agent(
    parent: &forge_provider_api::InvocationScope,
    item: forge_provider_api::ItemId,
) -> ProviderEvent {
    use forge_provider_api::{
        AgentActiveState, AgentDelegation, AgentDescription, AgentEvent, AgentId,
        AgentLifecycleEvent,
    };

    ProviderEvent::Agent {
        agent_id: AgentId::new("gardener").unwrap(),
        event: AgentEvent::Lifecycle {
            event: AgentLifecycleEvent::Started {
                agent: AgentDescription {
                    model: None,
                    reasoning_effort: None,
                    parent_agent_id: None,
                    delegation: Some(AgentDelegation {
                        parent_thread_id: parent.thread_id.clone(),
                        parent_turn_id: parent.turn_id.clone(),
                        parent_item_id: Some(item),
                    }),
                    thread_id: None,
                    definition: Default::default(),
                    nickname: None,
                    task: None,
                }
                .into(),
                state: AgentActiveState::Running,
            },
        },
    }
}

#[test]
fn later_consumption_skips_rejected_and_unrelated_identity_changes() -> Result<(), TestError> {
    let owner = ThreadIdentity::root("owner");
    let other = ThreadIdentity::root("other");
    let mut state = BindingEvents::default();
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

/// Only unchanged admission or preparation of this input proves it can be sent again.
#[test]
fn input_rejection_requires_matching_send_evidence_and_preserves_the_cause() {
    use FailureDisposition::{Closed, Invalidated, Uncertain, Unchanged};
    use ProviderOperation::{TurnStart, TurnSteer};
    use ProviderPhase::{Admission, Collection, ReadingResult, TransportSetup};
    use forge_provider_api::{
        FailureDisposition, ProviderErrorKind, ProviderOperation, ProviderOperationError,
        ProviderPhase,
    };
    use forge_provider_bindings::input::input_rejection;

    for (operation, phase, disposition, unconsumed) in [
        (TurnStart, Admission, Unchanged, true),
        (TurnStart, TransportSetup, Unchanged, true),
        (TurnStart, ReadingResult, Uncertain, false),
        (TurnStart, Collection, Invalidated, false),
        (TurnStart, Admission, Closed, false),
        (TurnStart, ReadingResult, Unchanged, false),
        (TurnSteer, Admission, Unchanged, false),
    ] {
        let failure = ProviderOperationError::new(operation, ProviderErrorKind::WrongInvocation)
            .at_phase(phase, disposition);
        for message in [None, Some("native input rejected")] {
            let error = ProviderError::from_failure(failure, message.map(str::to_owned));
            let result = input_rejection(TurnStart, error);
            assert_eq!(
                matches!(result, ProviderError::InputNotConsumed(Some(_))),
                unconsumed,
                "{failure:?}"
            );
            assert_eq!(result.primary_failure(), Some(&failure));
            assert_eq!(result.message(), message);
        }
    }
}

#[test]
fn discarded_child_ranges_wait_for_their_own_predecessors() -> Result<(), TestError> {
    let mut state = BindingEvents::default();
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
fn closing_the_stream_preserves_the_published_prefix_only() -> Result<(), TestError> {
    let mut state = BindingEvents::default();
    let first = EventSequence::new(1);
    let missing = EventSequence::new(2);
    state.publish(first, None);
    state.mark_forwarded(first);
    state.close();
    assert_eq!(state.watermark_progress(first)?, None);
    assert!(matches!(
        state.watermark_progress(missing),
        Err(ProviderError::Execution(failure)) if failure == ExecutionError::EventStreamClosed
    ));
    for result in [state.consume(missing), state.reject(missing)] {
        assert!(matches!(
            result,
            Err(ProviderError::Execution(failure)) if failure == ExecutionError::new(forge_provider_api::ExecutionErrorKind::UnpublishedEvent)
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
