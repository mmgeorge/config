//! Validate a session's inherited model tuning against a catalog that may answer late.

use super::*;

impl SessionHandle {
    /// Check the session's inherited model, thinking, context, and speed against the provider's
    /// catalog in the background, once per handle, and publish any correction.
    ///
    /// A provider's model list can take tens of seconds on a loaded machine, and opening a
    /// session, which every provider switch waits on, must not depend on it. The catalog query
    /// therefore runs after the open without holding the session state, and a configuration committed
    /// meanwhile wins over the late catalog. Until the catalog answers, the provider binding
    /// validates the inherited values when it opens. A catalog that cannot be read leaves the
    /// values as saved. Admission retries discovery before sending the first prompt.
    pub(super) fn resolve_inherited_model_settings(
        self: &Arc<Self>,
        catalog: Result<crate::session::InheritedModelCatalog>,
    ) {
        let mut slot = self
            .inherited_model_resolution
            .lock()
            .expect("inherited model resolution slot poisoned");
        // Read shutdown under the slot lock so a new task cannot escape cancellation.
        if self.input_stopping.load(Ordering::Acquire) || slot.is_some() {
            return;
        }
        let handle = Arc::downgrade(self);
        *slot = Some(tokio::spawn(async move {
            let Some(started_handle) = handle.upgrade() else {
                return;
            };
            let session_id = started_handle.services.observer.session_id().to_owned();
            // Discovery must not keep a closed session's handle alive.
            drop(started_handle);
            let result = match catalog {
                Ok(catalog) => catalog.run().await,
                Err(error) => Err(error),
            };
            let Some(handle) = handle.upgrade() else {
                return;
            };
            let catalog = match result {
                Ok(catalog) => catalog,
                Err(_) => return,
            };
            let applied =
                Session::apply_startup_catalog(&handle.session, catalog).await;
            let event = match applied {
                Ok(Some(event)) => event,
                Ok(None) => return,
                Err(error) => ProviderNotice::error(
                    format!(
                        "The saved model settings do not match the provider's model list: \
                             {error:#}. Choose a model with /model."
                    ),
                    None,
                )
                .event(session_id.clone()),
            };
            let _ = handle.services.publications.publish(event);
        }));
    }
}
