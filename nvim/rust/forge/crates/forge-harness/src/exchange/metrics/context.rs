#[cfg(test)]
use crate::exchange::RunningTurn;
pub(crate) use forge_exchange::metrics::context::*;

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn only_the_current_running_turn_accepts_a_measurement() -> anyhow::Result<()> {
        let mut record = crate::storage::test::running_exchange("context-owner");
        let address = crate::turn::test_support::address(&record, "1");
        let other = crate::turn::test_support::address(&record, "2");
        record.start_turn(address.clone(), 0)?;
        assert!(RunningTurn::current(&mut record, &other.scope, &address.thread_id).is_none());
        let foreign = forge_provider_api::ThreadId::new("other")?;
        assert!(RunningTurn::current(&mut record, &address.scope, &foreign).is_none());
        let mut projection = record.clone();
        let mut tracker = ContextGrowth::default();
        let change = RunningTurn::current(&mut record, &address.scope, &address.thread_id)
            .unwrap()
            .observe_context(&mut tracker, ContextObservation::Measured(200))
            .unwrap();
        assert!(projection.project_context(&change));
        assert!(!projection.project_context(&change));
        assert_eq!(projection.context_endpoints(), (None, Some(200)));
        record.cancellation_requested = true;
        assert!(RunningTurn::current(&mut record, &address.scope, &address.thread_id).is_none());
        Ok(())
    }
}
