//! Read usage and token credit details for the requested session.

use super::CopilotProvider;
use crate::error::native_failure;
use forge_provider_api::session::BindingId;
use forge_provider_api::usage::{NativeUsageBreakdown, ProviderUsage};
use forge_provider_api::{OperationContext, ProviderError, ProviderErrorKind, ProviderOperation};
use forge_provider_runtime::running_operation;

impl CopilotProvider {
    pub(super) async fn read_copilot_usage(
        &self,
        binding: &BindingId,
    ) -> Result<Option<ProviderUsage>, ProviderError> {
        let session = self
            .binding(binding, ProviderOperation::UsageRead)?
            .thread(ProviderOperation::UsageRead)?;
        session.client().ensure_healthy()?;
        running_operation::check()?;
        crate::usage::read(&session.sdk_session).await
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
        self.operations
            .run_native(context, ProviderOperation::UsageRead, async move {
                let operation = ProviderOperation::UsageRead;
                let session = provider.binding(&binding, operation)?.thread(operation)?;
                let client = session.client();
                client.ensure_healthy()?;
                let id = target
                    .as_ref()
                    .map_or_else(|| session.sdk_session.id().as_ref(), |id| id.as_str());
                let reply = running_operation::wait(crate::transport::request::call(
                    &client.inner,
                    "session.usage.getMetrics",
                    Some(crate::transport::request::SessionRequest { session_id: id }),
                ))
                .await?;
                let metrics = reply
                    .map_err(|error| {
                        crate::error::sdk_failure(operation, ProviderErrorKind::Runtime, error)
                    })?
                    .map_err(|error| {
                        native_failure(operation, ProviderErrorKind::Runtime).with_source(error)
                    })?;
                let mut breakdown = crate::usage::breakdown(metrics);
                if include_token_credits
                    && let Ok(split) = crate::usage::token_credits(&client.inner, id).await
                {
                    breakdown.token_credits = split
                }
                Ok(Some(breakdown))
            })
            .await
    }
}
