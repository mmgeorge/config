use super::*;
use crate::plan::review_answer::ReviewAnswerScope;
use crate::plan::review_document::PlanReviewQuestion;
use crate::settings::AskModel;
use forge_buffer::block::{BufferBlock, TextPosition, TextRange};
use forge_buffer::identity::{BlockId, DocumentId};
use forge_buffer::markdown::MarkdownRenderer;
use forge_buffer::width::WidthProfile;

/// Capture the source session's model defaults before dispatch to a potentially reused fork.
#[derive(Clone, Eq, PartialEq)]
pub(crate) enum ReviewAnswerModel {
    Inherited {
        selection: AskModel,
        context_window: Option<String>,
    },
    Override(AskModel),
}

/// Active execution clock and tool counts displayed by inline answer cards.
#[derive(Clone, Debug, Eq, PartialEq, serde::Serialize)]
pub(crate) struct CommentAnswerActivity {
    pub(super) elapsed_ms: u64,
    pub(super) running_since_ms: Option<i64>,
    successful_tools: usize,
    total_tools: usize,
}

impl CommentAnswerActivity {
    /// Capture the exchange's active clock and tool counts without reading tool output.
    pub(crate) fn from_exchange(exchange: &crate::exchange::Exchange) -> Self {
        Self {
            elapsed_ms: exchange.duration_ms(),
            running_since_ms: exchange.execution_started_at_ms(),
            successful_tools: exchange.tool_counter.completed,
            total_tools: exchange.tool_counter.total,
        }
    }
}

/// Display settings captured when a review answer enters its forked session.
#[derive(Clone, Debug, serde::Serialize)]
pub struct ReviewAnswerProgress {
    question_id: String,
    model: String,
    model_label: Option<String>,
    effort: String,
    service_tier: crate::provider::ServiceTier,
}

/// Project the thought shown in any live review answer card.
pub(super) fn answer_thought(owner: &str, summary: Option<&str>) -> Result<Option<BufferBlock>> {
    let Some(summary) = summary else {
        return Ok(None);
    };
    let Some(mut rendered) = MarkdownRenderer::styled_sentence(
        BlockId(format!("{owner}:thought")),
        summary,
        &WidthProfile::default(),
    )?
    else {
        return Ok(None);
    };
    let row = rendered
        .block
        .text
        .row(0)
        .expect("styled sentence has one row");
    rendered.block.metadata.thought.push(TextRange {
        start: TextPosition { row: 0, column: 0 },
        end: TextPosition {
            row: 0,
            column: row.len(),
        },
    });
    Ok(Some(rendered.block))
}

impl ReviewAnswerProgress {
    /// Publish the answer settings, current exchange activity, and styled thought preview.
    pub(crate) fn publish(
        &self,
        sink: &forge_protocol::outbound::MessageSender,
        request_id: u64,
        activity: Option<&CommentAnswerActivity>,
        reasoning_summary: Option<&str>,
    ) -> Result<()> {
        let mut payload = serde_json::to_value(self)?;
        if let Some(activity) = activity {
            payload["activity"] = serde_json::to_value(activity)?;
        }
        if let Some(thought) = answer_thought(&self.question_id, reasoning_summary)? {
            payload["thought"] = serde_json::to_value(thought)?;
        }
        sink.send(forge_protocol::message::Message::RequestEvent(
            forge_protocol::message::RequestEvent {
                request_id,
                event:
                    forge_protocol::contract::RequestEventName::SessionActivePlanQuestionAnswerProgress
                        .as_str()
                        .into(),
                payload,
            },
        ))?;
        Ok(())
    }
}

impl HarnessBroker {
    /// Capture admitted review questions without appending an exchange to their source session.
    pub(crate) fn prepare_review_questions(
        &self,
        params: &Value,
    ) -> Result<(DocumentId, Vec<PlanReviewQuestion>, ReviewAnswerModel)> {
        let input: forge_buffer::input::DocumentInput = serde_json::from_value(
            params
                .get("review")
                .cloned()
                .context("plan question requires its review identity")?,
        )?;
        let document = input.document.clone();
        if let Some(annotation) = params.get("draft_annotation") {
            let digest = params
                .get("draft_source_digest")
                .and_then(Value::as_str)
                .context("plan question requires its source digest")?;
            self.plan_review.save_annotations(
                &document,
                digest,
                serde_json::from_value(annotation.clone())?,
            )?;
        }
        let mut questions = self.plan_review.questions(&self.session.id, input)?;
        if let Some(selected) = params.get("question_ids") {
            let selected: Vec<String> = serde_json::from_value(selected.clone())?;
            questions.retain(|question| selected.contains(&question.id));
        }
        let (selection, _) = self.review_model_preferences()?;
        Ok((document, questions, selection))
    }

    fn review_model_preferences(
        &self,
    ) -> Result<(ReviewAnswerModel, crate::settings::SettingsSnapshot)> {
        let preferences = crate::settings::SettingsStore::read_only(&self.data_root)?.get(
            &self.session.workspace,
            &self.session.id,
            &self.session.provider,
        )?;
        let settings = preferences.ask_model()?;
        let model = if settings.model.is_some() {
            ReviewAnswerModel::Override(settings)
        } else {
            ReviewAnswerModel::Inherited {
                selection: settings.resolve(&self.session, &[])?,
                context_window: self.session.context_window.clone(),
            }
        };
        Ok((model, preferences))
    }

    /// Read the source conversation boundary and configuration a standby fork must match.
    pub(crate) fn review_settings(&self) -> Result<(ReviewAnswerModel, Value)> {
        let (model, preferences) = self.review_model_preferences()?;
        let current = self.store.current_exchange_state(&self.session.id)?;
        let source = json!({
            "provider": self.session.provider, "native_session": self.session.provider_session_id,
            "checkpoint": self.session.provider_checkpoint_id,
            "exchange": current.latest.as_ref().map(|exchange| json!([exchange.id, exchange.state, exchange.disposition])),
            "access": self.session.access, "approval": self.session.approval_mode,
            "preferences": preferences.desired, "provider_settings": preferences.provider,
        });
        Ok((model, source))
    }

    /// Resolve the review model and capture its question before owned dispatch.
    pub(crate) fn prepare_review_question(
        &mut self,
        scope: &ReviewAnswerScope,
        selection: &ReviewAnswerModel,
        catalog: &[crate::provider::ProviderModel],
    ) -> Result<(String, ReviewAnswerProgress)> {
        scope.check()?;
        let attachments = crate::attachment::resolve_selections(
            Path::new(&self.session.workspace),
            scope.question.draft.attachments.clone(),
        )?;
        crate::attachment::validate_source_references(&attachments)?;
        self.apply_review_model(selection, catalog)?;
        scope.check()?;
        let progress = ReviewAnswerProgress {
            question_id: scope.question.id.clone(),
            model: self.session.model.clone(),
            model_label: self.session.model_label.clone(),
            effort: self.session.effort.clone(),
            service_tier: self.session.service_tier,
        };
        Ok((scope.question.prompt.clone(), progress))
    }

    /// Apply the same read-only model configuration to a warm binding and an answer turn.
    pub(crate) fn apply_review_model(
        &mut self,
        selection: &ReviewAnswerModel,
        catalog: &[crate::provider::ProviderModel],
    ) -> Result<()> {
        let (selected, context_window) = match selection {
            ReviewAnswerModel::Inherited {
                selection,
                context_window,
            } => (selection.clone(), context_window.clone()),
            ReviewAnswerModel::Override(settings) => {
                (settings.resolve(&self.session, catalog)?, None)
            }
        };
        self.session.context_window = context_window;
        let model = selected.model.context("Ask model is unresolved")?;
        let model_label = crate::session::catalog_model_label(catalog, &model);
        self.session.select_model(model, model_label);
        self.session.effort = selected.effort.unwrap_or_else(|| "default".into());
        self.session.service_tier = selected.service_tier.unwrap_or_default();
        self.session.access.write_access = crate::session::WriteScope::Off;
        self.session.access.writable_directory.clear();
        self.save_session()
    }

    /// Record accepted prompt-cache measurements in the answer session's diagnostic log.
    pub(super) fn record_review_model_usage(
        &self,
        exchange_id: &str,
        mutation: &crate::exchange::UsageMutation,
    ) {
        if self.session.purpose != crate::session::SessionPurpose::PlanReviewAnswer {
            return;
        }
        let (sequence, previous, report) = mutation.record();
        let Some(usage) = report.usage() else {
            return;
        };
        if previous
            .and_then(|report| report.usage().as_ref())
            .is_some_and(|previous| {
                previous.input == usage.input && previous.cached_input == usage.cached_input
            })
        {
            return;
        }
        self.trace.record_info(
            &self.session.id,
            "review.answer.model_usage",
            &json!({
                "exchange_id": exchange_id,
                "turn_id": mutation.address().turn_id,
                "sequence": sequence,
                "input_tokens": usage.input,
                "cached_input_tokens": usage.cached_input,
                "cached": usage.cached_input.map(|tokens| tokens > 0),
                "duration_ms": report.reported_duration_ms(),
            }),
        );
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use forge_buffer::block::BufferBlock;
    use forge_protocol::message::RequestEvent;
    use forge_protocol::outbound::channel;

    #[test]
    fn review_progress_publishes_a_styled_thought_block() -> Result<()> {
        let (sink, mut receiver) = channel();
        let progress = ReviewAnswerProgress {
            question_id: "question".into(),
            model: "model".into(),
            model_label: None,
            effort: "default".into(),
            service_tier: Default::default(),
        };
        progress.publish(
            &sink,
            7,
            None,
            Some("Checking **界** now. More work follows."),
        )?;
        let event: RequestEvent = serde_json::from_slice(receiver.try_recv()?.bytes())?;
        let thought: BufferBlock = serde_json::from_value(event.payload["thought"].clone())?;
        let row = "Checking 界 now.";
        assert_eq!(thought.id, BlockId("question:thought".into()));
        assert_eq!(thought.text.wire_rows(), [row]);
        assert_eq!(
            thought.metadata.thought,
            [TextRange {
                start: TextPosition { row: 0, column: 0 },
                end: TextPosition {
                    row: 0,
                    column: row.len(),
                },
            }]
        );
        assert!(thought.metadata.decoration.iter().any(|decoration| {
            decoration.capture == "@markup.strong.markdown_inline"
                && &row[decoration.range.start.column..decoration.range.end.column] == "界"
        }));

        progress.publish(&sink, 7, None, None)?;
        let event: RequestEvent = serde_json::from_slice(receiver.try_recv()?.bytes())?;
        assert!(event.payload.get("thought").is_none());
        Ok(())
    }
}
