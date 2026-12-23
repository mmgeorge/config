use super::{PlanAnnotationInput, digest, read_optional_review_file, write_bytes_atomically};
use crate::error::{Context, Result, ensure};
use serde::{Deserialize, Serialize};
use std::path::PathBuf;

pub use forge_plan_review::review_annotation::*;
#[derive(Serialize, Deserialize)]
struct SavedAnnotation {
    source_digest: String,
    annotation: Vec<ReviewAnnotation>,
}

pub(crate) struct ReviewAnnotationStore {
    path: PathBuf,
    source_path: PathBuf,
    source_digest: String,
    saved: Option<Vec<u8>>,
    annotation: AnnotationSet,
}

struct AnnotationSet {
    values: Vec<ReviewAnnotation>,
}

impl AnnotationSet {
    fn new(values: Vec<ReviewAnnotation>) -> Result<Self> {
        validate(&values)?;
        Ok(Self { values })
    }
}

impl std::ops::Deref for AnnotationSet {
    type Target = [ReviewAnnotation];

    fn deref(&self) -> &Self::Target {
        &self.values
    }
}

impl ReviewAnnotationStore {
    pub(crate) fn open(source_path: PathBuf, source_digest: String) -> Result<Self> {
        ensure!(
            source_digest.len() == 64 && source_digest.bytes().all(|byte| byte.is_ascii_hexdigit()),
            "invalid saved plan digest"
        );
        let path = source_path
            .parent()
            .context("physical plan parent is missing")?
            .join(format!("annotations-{source_digest}.json"));
        let saved = read_optional_review_file(&path)?;
        let annotation = if let Some(saved) = &saved {
            let decoded: SavedAnnotation = serde_json::from_slice(saved)?;
            ensure!(
                decoded.source_digest == source_digest,
                "saved plan annotation identity changed"
            );
            decoded.annotation
        } else {
            Vec::new()
        };
        Ok(Self {
            path,
            source_path,
            source_digest,
            saved,
            annotation: AnnotationSet::new(annotation)?,
        })
    }

    /// Render what `selected` follows up on: its ancestors, oldest first, with their answers.
    ///
    /// The selected annotation, its siblings, and its own follow-ups stay out. Every caller
    /// states the selected body once after this context, and every saved comment reaches the
    /// revising model once as its own requested change, so a thread entry repeated here would
    /// reach the model twice.
    pub(crate) fn thread_context(&self, selected: &ReviewAnnotation) -> Result<(&str, String)> {
        let by_id = self
            .annotation
            .iter()
            .map(|item| (item.id.as_str(), item))
            .collect::<std::collections::HashMap<_, _>>();
        let selected = by_id
            .get(selected.id.as_str())
            .context("selected annotation is no longer present")?;
        let mut ancestors = Vec::new();
        let mut parent_id = selected.parent_id.as_deref();
        while let Some(id) = parent_id {
            let parent = by_id
                .get(id)
                .context("annotation parent is no longer present")?;
            ancestors.push(*parent);
            parent_id = parent.parent_id.as_deref();
        }
        let root = ancestors.last().unwrap_or(selected).id.as_str();
        let mut context = String::new();
        for item in ancestors.into_iter().rev() {
            context.push_str(&format!("Plan comment:\n{}\n\n", item.source.body));
        }
        Ok((root, context))
    }
}
impl AnnotationSession for ReviewAnnotationStore {
    fn annotation(&self) -> &[ReviewAnnotation] {
        &self.annotation
    }

    /// Rebuild display ranges without collapsing repeated semantic targets.
    fn reanchor(
        &mut self,
        current: &super::PlanNavigationIndex,
    ) -> forge_plan_review::error::Result<()> {
        let mut updated = self.annotation.to_vec();
        for annotation in &mut updated {
            let anchor = annotation
                .anchor
                .as_ref()
                .context("plan comment has no saved semantic anchor")?;
            let start = find_target(current, &anchor.start, annotation.source.start_line)
                .context("comment start is absent or ambiguous in the formatted design")?;
            let end = find_target(current, &anchor.end, annotation.source.end_line)
                .context("comment end is absent or ambiguous in the formatted design")?;
            annotation.source.start_line = start.min(end);
            annotation.source.end_line = start.max(end);
        }
        self.annotation = AnnotationSet::new(updated)?;
        Ok(())
    }

    fn replace(
        &mut self,
        annotation: Vec<ReviewAnnotation>,
    ) -> forge_plan_review::error::Result<()> {
        let annotation = AnnotationSet::new(annotation)?;
        let source = super::review_source::read_source(&self.source_path)?;
        if digest(&source) != self.source_digest {
            return Err(forge_plan_review::PlanReviewError::Rejected(
                "physical plan source changed before saving annotations".into(),
            ));
        }
        if read_optional_review_file(&self.path)? != self.saved {
            return Err(forge_plan_review::PlanReviewError::Rejected(
                "plan annotations changed in another review".into(),
            ));
        }
        let replacement = serde_json::to_vec(&SavedAnnotation {
            source_digest: self.source_digest.clone(),
            annotation: annotation.to_vec(),
        })?;
        write_bytes_atomically(&self.path, &replacement)?;
        self.saved = Some(replacement);
        self.annotation = annotation;
        Ok(())
    }

    /// Capture planner feedback without prefixing generated context to an authored skill selector.
    fn feedback_input(
        &self,
        annotation: &ReviewAnnotation,
    ) -> forge_plan_review::error::Result<PlanAnnotationInput> {
        let mut input = annotation.source.clone();
        input.attachments.clone_from(&annotation.attachments);
        if input.body.trim().is_empty() && !input.attachments.is_empty() {
            input.body = "Inspect the selected sources.".into();
        }
        let review = input
            .review
            .get_or_insert_with(|| forge_plan::PlanReviewComment {
                body: String::new(),
                annotation_id: None,
                thread_id: None,
                messages: Vec::new(),
            });
        review.body.clone_from(&input.body);
        review.annotation_id = Some(annotation.id.clone());
        if annotation.parent_id.is_some() {
            let (_, thread) = self.thread_context(annotation)?;
            if input.attachments.is_empty()
                && matches!(
                    crate::session::provider::parse_user_input(&input.body),
                    forge_provider_api::PromptInput::Text(_)
                )
            {
                input.body = format!(
                    "Conversation context:\n{thread}Requested change:\n{}",
                    input.body
                );
            } else {
                input.thread_context = Some(thread);
            }
        }
        Ok(input)
    }
}

fn validate(annotation: &[ReviewAnnotation]) -> Result<()> {
    let mut identities: std::collections::HashMap<&str, &ReviewAnnotation> =
        std::collections::HashMap::new();
    for annotation in annotation {
        ensure!(
            !annotation.id.is_empty() && !identities.contains_key(annotation.id.as_str()),
            "invalid or duplicate plan annotation identity"
        );
        ensure!(
            annotation.source.start_line > 0
                && annotation.source.end_line >= annotation.source.start_line,
            "invalid plan annotation source range"
        );
        ensure!(
            !annotation.source.body.contains('\0'),
            "plan annotation contains NUL"
        );
        if let Some(parent_id) = &annotation.parent_id {
            let parent = identities
                .get(parent_id.as_str())
                .context("annotation parent must precede its follow-up")?;
            ensure!(
                parent.source.start_line == annotation.source.start_line
                    && parent.source.end_line == annotation.source.end_line,
                "follow-up must retain its parent's source range"
            );
        }
        identities.insert(&annotation.id, annotation);
    }
    Ok(())
}
