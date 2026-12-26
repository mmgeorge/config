use super::file_write::FileReplacement;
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
    pub(super) fn open(source_path: PathBuf, source_digest: String) -> Result<Self> {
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
    pub(super) fn thread_context(&self, selected: &ReviewAnnotation) -> Result<(&str, String)> {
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

    /// Get the file that saves `added` after the comments already in this store.
    pub(super) fn with_added(self, added: Vec<ReviewAnnotation>) -> Result<FileReplacement> {
        let mut merged = self.annotation.to_vec();
        merged.extend(
            added
                .into_iter()
                .filter(|item| !self.annotation.iter().any(|saved| saved.id == item.id)),
        );
        let target = self.encode(&AnnotationSet::new(merged)?)?;
        Ok(FileReplacement {
            path: self.path,
            prior: self.saved,
            target,
        })
    }

    /// Refuse new text or attachments for a comment a prompt already carried. The planner would
    /// never see them, because a sent comment retires with its revision.
    fn reject_sent_edits(
        &self,
        replacement: &[ReviewAnnotation],
    ) -> forge_plan_review::error::Result<()> {
        let mut edited = self
            .annotation
            .iter()
            .filter(|saved| {
                replacement.iter().any(|item| {
                    item.id == saved.id
                        && (item.source.body != saved.source.body
                            || item.attachments != saved.attachments)
                })
            })
            .peekable();
        if edited.peek().is_none() {
            return Ok(());
        }
        let directory = self
            .source_path
            .parent()
            .context("physical plan parent is missing")?;
        let history = super::review_comments::read_history(directory)?;
        if edited.any(|saved| history.contains_comment(&saved.id)) {
            return Err(forge_plan_review::PlanReviewError::Rejected(
                "This comment was already sent. Add a follow-up instead.".into(),
            ));
        }
        Ok(())
    }

    fn encode(&self, annotation: &AnnotationSet) -> serde_json::Result<Vec<u8>> {
        serde_json::to_vec(&SavedAnnotation {
            source_digest: self.source_digest.clone(),
            annotation: annotation.to_vec(),
        })
    }
}
impl AnnotationSession for ReviewAnnotationStore {
    fn annotation(&self) -> &[ReviewAnnotation] {
        &self.annotation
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
        self.reject_sent_edits(&annotation)?;
        let replacement = self.encode(&annotation)?;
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
            if input.attachments.is_empty() {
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
