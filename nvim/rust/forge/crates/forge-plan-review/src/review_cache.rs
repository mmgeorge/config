use super::{PlanDocument, RenderedPlan};
use crate::error::Result;
use std::sync::Mutex;

/// Owns one immutable plan, its matching rendered navigation, and its saved digest.
pub struct PlanReviewRevision(PlanReviewRevisionData);

pub struct PlanReviewRevisionData {
    pub document: PlanDocument,
    pub rendered: RenderedPlan,
    pub saved_digest: String,
}

impl PlanReviewRevision {
    pub fn new(plan_id: &str, document: PlanDocument, rendered: RenderedPlan) -> Result<Self> {
        crate::error::ensure!(
            document.plan_id == plan_id,
            "rendered plan identity changed"
        );
        let checksum = forge_plan::digest_serialized(&document)?;
        Self::from_saved(document, rendered, checksum)
    }

    pub fn from_saved(
        document: PlanDocument,
        mut rendered: RenderedPlan,
        saved_digest: String,
    ) -> Result<Self> {
        crate::error::ensure!(
            rendered.navigation.plan_id == document.plan_id
                && rendered.navigation.plan_version == document.version,
            "rendered plan identity changed"
        );
        super::design_review::append_walkthrough_targets(&document, &mut rendered)?;
        Ok(Self(PlanReviewRevisionData {
            document,
            rendered,
            saved_digest,
        }))
    }

    pub fn into_parts(self) -> (PlanDocument, RenderedPlan, String) {
        (self.0.document, self.0.rendered, self.0.saved_digest)
    }
}

impl std::ops::Deref for PlanReviewRevision {
    type Target = PlanReviewRevisionData;

    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

#[derive(Default)]
/// Retains one validated canonical plan and its rendered revision.
pub struct ReviewCache {
    current: Mutex<Option<CachedReview>>,
}

impl ReviewCache {
    /// Discard derived rendering and validation after filesystem recovery changes the working view.
    pub fn invalidate(&self) -> Result<()> {
        let mut current = self
            .current
            .lock()
            .map_err(|_| crate::error::PlanReviewError::Poisoned("plan cache lock poisoned"))?;
        *current = None;
        Ok(())
    }

    /// Reuses validation only for identical canonical bytes at the requested strength.
    pub fn validate(&self, document: &PlanDocument, submitted: bool) -> Result<()> {
        let checksum = forge_plan::digest_serialized(document)?;
        {
            let current = self
                .current
                .lock()
                .map_err(|_| crate::error::PlanReviewError::Poisoned("plan cache lock poisoned"))?;
            if current
                .as_ref()
                .is_some_and(|entry| entry.checksum == checksum && (!submitted || entry.submitted))
            {
                return Ok(());
            }
        }
        if submitted {
            document.validate_for_submission()?;
        } else {
            document.validate()?;
        }
        let mut current = self
            .current
            .lock()
            .map_err(|_| crate::error::PlanReviewError::Poisoned("plan cache lock poisoned"))?;
        if let Some(entry) = current.as_mut().filter(|entry| entry.checksum == checksum) {
            entry.submitted |= submitted;
        } else {
            *current = Some(CachedReview {
                checksum,
                rendered: None,
                submitted,
            });
        }
        Ok(())
    }

    /// Returns a rendering only when its complete canonical input is unchanged.
    pub fn rendered(&self, document: &PlanDocument) -> Result<Option<RenderedPlan>> {
        let checksum = forge_plan::digest_serialized(document)?;
        let current = self
            .current
            .lock()
            .map_err(|_| crate::error::PlanReviewError::Poisoned("plan cache lock poisoned"))?;
        Ok(current
            .as_ref()
            .filter(|entry| entry.checksum == checksum)
            .and_then(|entry| entry.rendered.clone()))
    }

    /// Publishes a fully validated revision or a checked edit derived from one.
    pub fn remember(&self, revision: &PlanReviewRevision) -> Result<()> {
        let checksum = forge_plan::digest_serialized(&revision.document)?;
        let mut current = self
            .current
            .lock()
            .map_err(|_| crate::error::PlanReviewError::Poisoned("plan cache lock poisoned"))?;
        *current = Some(CachedReview {
            checksum,
            rendered: Some(revision.rendered.clone()),
            submitted: true,
        });
        Ok(())
    }
}

struct CachedReview {
    checksum: String,
    rendered: Option<RenderedPlan>,
    submitted: bool,
}
