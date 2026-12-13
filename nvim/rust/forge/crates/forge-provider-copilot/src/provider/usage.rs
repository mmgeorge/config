//! Read usage and token credit details for the requested session.

use crate::error::native_failure;
use forge_provider_api::{OperationContext, ProviderError, ProviderFailureKind, ProviderOperation};
use forge_provider_api::session::BindingId;
use forge_provider_api::usage::{NativeUsageBreakdown, ProviderUsage};
use super::{InterruptedResource, CopilotProvider};

impl CopilotProvider {
    pub(super) async fn read_copilot_usage(
        &self,
        binding: &BindingId,
    ) -> Result<Option<ProviderUsage>, ProviderError> {
        let state = self.binding(binding, ProviderOperation::UsageRead).await?;
        let session = state.session.read().await.clone();
        session.client().ensure_healthy()?;
        crate::operation::check()?;
        crate::usage::read(&session.inner).await
    }

    pub(super) async fn read_usage_breakdown(
        &self,
        context: OperationContext,
        binding: &BindingId,
        target: Option<&forge_provider_api::ProviderSessionId>,
        include_token_credits: bool,
    ) -> Result<Option<NativeUsageBreakdown>, ProviderError> {
        let provider = self.clone();
        let binding = binding.clone();
        let target = target.cloned();
        self.observe(
            &self.operations.usage_breakdown,
            context,
            ProviderOperation::UsageRead,
            (binding.clone(), target.clone(), include_token_credits),
            InterruptedResource::Observe,
            async move {
                let operation = ProviderOperation::UsageRead;
                let state = provider.binding(&binding, operation).await?;
                let session = state.session.read().await.clone();
                let client = session.client();
                client.ensure_healthy()?;
                let id = target
                    .as_ref()
                    .map_or_else(|| session.inner.id().as_ref(), |id| id.as_str());
                let reply = crate::operation::wait(crate::transport::request::call(
                    &client.inner,
                    "session.usage.getMetrics",
                    Some(crate::transport::request::SessionRequest { session_id: id }),
                ))
                .await?;
                let metrics = reply
                    .map_err(|error| {
                        crate::error::sdk_failure(operation, ProviderFailureKind::Runtime, &error)
                    })?
                    .map_err(|_| native_failure(operation, ProviderFailureKind::Runtime))?;
                let mut breakdown = crate::usage::breakdown(metrics);
                if include_token_credits {
                    match crate::usage::token_credits(&client.inner, id).await {
                        Ok(split) => breakdown.token_credits = split,
                        Err(_) => {}
                    }
                }
                Ok(Some(breakdown))
            },
        )
        .await
    }
}
