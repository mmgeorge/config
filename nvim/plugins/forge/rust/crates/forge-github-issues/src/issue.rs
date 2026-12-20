use crate::error::{Context, Result, ensure};
use forge_buffer::{
    block::{BlockMetadata, BufferBlock, EditableRegion, TextPosition, TextRange},
    document::{BufferDocument, LocalEditPreparation, PreparedLocalEdit},
    editable::{EditAcknowledgement, LocalEdit},
    identity::{BlockId, DocumentId, RegionId, RegionRevision},
    patch::{BufferPatch, BufferSnapshot},
    text::BufferText,
    width::WidthProfile,
};
use forge_github::{
    draft::{IssueDraft, IssueDraftField, IssueDraftSave},
    header::{HeaderEdit, labels_text, parse_assignees, parse_labels},
    model::{GithubRepositoryId, IssueDetail},
    review_mutation::ReviewMutation,
};
use forge_github_review::review::DraftFields;
use serde::Serialize;

use forge_buffer::edit::{
    EditBudget, EditLimits, EditStore, RegionEdit, SaveOutcome, SaveSubmission,
};

mod refresh;
mod view;
pub use view::IssueEffect;

/// Editable issue fields in their physical document order.
pub(crate) const ISSUE_FIELD: [&str; 6] = [
    "title",
    "status",
    "assignees",
    "labels",
    "milestone",
    "body",
];

/// Accepted issue fields and generated metadata share one document revision owner.
/// Captured saves retain their own text while subsequent edits remain independently dirty.
pub struct IssueDocument {
    pub repository: GithubRepositoryId,
    pub number: u64,
    pub node_id: String,
    buffer: BufferDocument,
    edits: EditStore,
    pending: Vec<SaveSubmission>,
    pending_operation: Option<String>,
    budget: EditBudget,
    fresh_required: bool,
    detail: IssueDetail,
    target: std::collections::HashMap<forge_buffer::identity::TargetId, String>,
    width: WidthProfile,
    source_generation: u64,
    views: forge_buffer::view::DocumentViews,
    input: std::collections::HashMap<
        forge_buffer::identity::ViewId,
        forge_buffer::identity::InputSequence,
    >,
}

#[derive(Serialize)]
pub struct IssueEditResult {
    #[serde(flatten)]
    pub acknowledgement: EditAcknowledgement,
    pub patch: BufferPatch,
}

#[derive(Serialize)]
pub struct IssueFieldState {
    pub region: RegionId,
    pub baseline: String,
    pub revision: RegionRevision,
    pub sequence: forge_buffer::identity::EditSequence,
    pub dirty: bool,
    pub uncertain: bool,
    pub conflict: bool,
}

pub struct PreparedIssueEdit<'document> {
    field: forge_buffer::edit::PreparedRegionEdit<'document>,
    buffer: Box<PreparedLocalEdit<'document>>,
    payload: DraftFields,
}
impl PreparedIssueEdit<'_> {
    pub fn take_draft(&mut self) -> DraftFields {
        std::mem::take(&mut self.payload)
    }
    pub fn commit(self) -> IssueEditResult {
        let acknowledgement = self.field.commit();
        let patch = self.buffer.commit().patch;
        IssueEditResult {
            acknowledgement,
            patch,
        }
    }
}

impl IssueDocument {
    /// Check that the current conversation includes this viewer-owned comment.
    pub(crate) fn owns_comment(&self, id: u64) -> bool {
        self.detail
            .comments
            .iter()
            .any(|comment| comment.editable_id == Some(id))
    }

    pub fn new(
        id: DocumentId,
        repository: GithubRepositoryId,
        node_id: String,
        detail: IssueDetail,
        budget: EditBudget,
    ) -> Result<Self> {
        Self::at_width(
            id,
            repository,
            node_id,
            detail,
            budget,
            WidthProfile::default(),
        )
    }

    /// Project the initial issue at the known viewport width before publishing any rows.
    pub(crate) fn at_width(
        id: DocumentId,
        repository: GithubRepositoryId,
        node_id: String,
        detail: IssueDetail,
        budget: EditBudget,
        width: WidthProfile,
    ) -> Result<Self> {
        validate_detail(&repository, &node_id, &detail)?;
        let mut edits = EditStore::new(
            id.clone(),
            EditLimits {
                pending_saves: ISSUE_FIELD.len(),
            },
            budget.clone(),
        )?;
        for (region, value) in observed(&detail)? {
            edits.insert(region, RegionRevision(0), value)?;
        }
        let fields = ISSUE_FIELD
            .into_iter()
            .map(|name| field_block(&edits, name))
            .collect::<Result<Vec<_>>>()?;
        let projection = crate::issue_presentation::project(&detail, fields, &width)?;
        Ok(Self {
            repository,
            number: detail.number,
            node_id,
            buffer: BufferDocument::new(id, projection.block)?,
            edits,
            pending: Vec::new(),
            pending_operation: None,
            budget,
            fresh_required: false,
            detail,
            target: projection.target,
            width,
            source_generation: 0,
            views: Default::default(),
            input: Default::default(),
        })
    }

    fn draft_state(&self) -> Result<IssueDraft> {
        let mut field = std::collections::BTreeMap::new();
        for name in ISSUE_FIELD {
            let region = RegionId(name.into());
            let snapshot = self.edits.snapshot(&region)?;
            field.insert(
                name.to_owned(),
                IssueDraftField {
                    text: snapshot.text.to_owned(),
                    baseline: snapshot.baseline.to_owned(),
                    revision: snapshot.revision.0,
                    sequence: snapshot.sequence.0,
                    remote: snapshot.remote.map(str::to_owned),
                    uncertain: snapshot.uncertain,
                    pending: self
                        .pending
                        .iter()
                        .find(|pending| pending.region() == &region)
                        .map(|pending| IssueDraftSave {
                            revision: pending.revision().0,
                            sequence: pending.sequence().0,
                            text: pending.text().to_owned(),
                        }),
                },
            );
        }
        Ok(IssueDraft {
            version: 2,
            fresh_required: self.fresh_required,
            node_id: self.node_id.clone(),
            operation_id: self.pending_operation.clone(),
            field,
        })
    }
    pub fn draft_payload(&self) -> Result<DraftFields> {
        Ok(DraftFields::for_issue(
            &self.repository,
            self.number,
            self.draft_state()?,
        ))
    }
    pub fn fresh_required(&self) -> bool {
        self.fresh_required
    }
    pub fn resolution_payload(
        &self,
        outcome: SaveOutcome,
        fresh_required: bool,
    ) -> Result<DraftFields> {
        let mut draft = self.settled_draft(outcome)?;
        draft.fresh_required = fresh_required;
        Ok(DraftFields::for_issue(&self.repository, self.number, draft))
    }
    pub fn resolve_pending(&mut self, outcome: SaveOutcome, fresh_required: bool) -> Result<()> {
        let mut pending_is_uncertain = true;
        for pending in &self.pending {
            pending_is_uncertain &= self.edits.snapshot(pending.region())?.uncertain;
        }
        if !pending_is_uncertain {
            self.complete_save(SaveOutcome::Uncertain)?;
        }
        self.recover_save(outcome)?;
        self.fresh_required = fresh_required;
        Ok(())
    }
    pub fn pending_operation(&self) -> Option<&str> {
        self.pending_operation.as_deref()
    }
    pub fn pending_sequence(&self) -> u64 {
        self.pending
            .iter()
            .map(|pending| pending.sequence().0)
            .max()
            .unwrap_or(0)
    }
    pub fn settlement_payload(&self, outcome: SaveOutcome) -> Result<DraftFields> {
        Ok(DraftFields::for_issue(
            &self.repository,
            self.number,
            self.settled_draft(outcome)?,
        ))
    }

    /// Advance only the captured fields before persisting a save or recovery outcome.
    fn settled_draft(&self, outcome: SaveOutcome) -> Result<IssueDraft> {
        let mut draft = self.draft_state()?;
        for pending in &self.pending {
            let field = draft
                .field
                .get_mut(&pending.region().0)
                .context("pending issue field missing")?;
            if outcome == SaveOutcome::Confirmed {
                field.baseline = pending.text().to_owned();
            }
            field.uncertain = outcome == SaveOutcome::Uncertain;
            if outcome != SaveOutcome::Uncertain {
                field.pending = None;
            }
        }
        if outcome != SaveOutcome::Uncertain {
            draft.operation_id = None;
        }
        Ok(draft)
    }
    pub fn restore_draft(&mut self, payload: &DraftFields) -> Result<()> {
        let Some(draft) = payload.issue_document.clone() else {
            return Ok(());
        };
        ensure!(
            payload.repo.as_deref() == Some(self.repository.repository_name().as_str())
                && payload.number == Some(self.number),
            "issue draft belongs to another resource"
        );
        ensure!(
            draft.version == 2
                && draft.node_id == self.node_id
                && draft
                    .field
                    .keys()
                    .all(|name| ISSUE_FIELD.contains(&name.as_str()))
                && ["title", "assignees", "body"]
                    .iter()
                    .all(|name| draft.field.contains_key(*name)),
            "issue draft identity or schema changed"
        );
        ensure!(
            draft
                .operation_id
                .as_ref()
                .is_none_or(|identity| !identity.is_empty()
                    && identity.bytes().all(|byte| byte.is_ascii_graphic())),
            "invalid draft operation identity"
        );
        ensure!(
            draft.operation_id.is_some()
                == draft.field.values().any(|field| field.pending.is_some()),
            "issue draft pending operation is inconsistent"
        );
        ensure!(
            draft
                .field
                .values()
                .all(|field| !field.uncertain || field.pending.is_some()),
            "issue draft uncertainty lacks a pending capture"
        );
        let id = self.edits.document_id().clone();
        let mut edits = EditStore::new(
            id.clone(),
            EditLimits {
                pending_saves: ISSUE_FIELD.len(),
            },
            self.budget.clone(),
        )?;
        let mut pending = Vec::new();
        for name in ISSUE_FIELD {
            let region = RegionId(name.into());
            let observed = self.edits.snapshot(&region)?.text.to_owned();
            // Older drafts only carried title, assignees and body.
            let Some(field) = draft.field.get(name) else {
                edits.insert(region, RegionRevision(0), observed)?;
                continue;
            };
            ensure!(
                field.sequence <= forge_buffer::MAX_COUNTER
                    && (name == "body" || !field.text.contains(['\n', '\r'])),
                "invalid issue draft field"
            );
            ensure!(
                field.pending.is_none() || draft.operation_id.is_some(),
                "pending issue draft lacks operation identity"
            );
            let restored = edits.restore_field(
                region.clone(),
                forge_buffer::edit::FieldRestoration {
                    revision: RegionRevision(field.revision),
                    sequence: forge_buffer::identity::EditSequence(field.sequence),
                    text: field.text.clone(),
                    baseline: field.baseline.clone(),
                    remote: field.remote.clone(),
                    pending: field.pending.as_ref().map(|submitted| {
                        forge_buffer::edit::SaveRestoration {
                            revision: RegionRevision(submitted.revision),
                            sequence: forge_buffer::identity::EditSequence(submitted.sequence),
                            text: submitted.text.clone(),
                            uncertain: true,
                        }
                    }),
                },
            )?;
            if let Some(submission) = restored {
                pending.push(submission);
            }
            if field.pending.is_none() {
                let value = preserve_spelling(name, edits.snapshot(&region)?, observed)?;
                edits.merge(&region, value)?;
            }
        }
        let mut replacement = Vec::new();
        for name in ISSUE_FIELD {
            let index = self
                .buffer
                .block_index(&BlockId(format!("region:{name}")))
                .context("issue field block missing")?;
            replacement.push(forge_buffer::sequence::SequenceEdit {
                range: index..index + 1,
                block: vec![field_block(&edits, name)?],
            });
        }
        self.buffer.edit_many(replacement)?;
        self.edits = edits;
        self.pending = pending;
        self.pending_operation = draft.operation_id;
        self.fresh_required = draft.fresh_required;
        Ok(())
    }
    pub fn recover_save(&mut self, outcome: SaveOutcome) -> Result<()> {
        ensure!(
            outcome != SaveOutcome::Uncertain,
            "uncertain issue recovery requires explicit resolution"
        );
        for pending in &self.pending {
            if outcome == SaveOutcome::Confirmed {
                self.edits
                    .reconcile_save(pending, pending.text().to_owned())?;
            } else {
                self.edits.close_unknown(pending)?;
            }
        }
        self.pending.clear();
        self.pending_operation = None;
        Ok(())
    }

    pub fn snapshot(&self) -> BufferSnapshot {
        self.buffer.snapshot()
    }

    pub fn fields(&self) -> Result<Vec<IssueFieldState>> {
        ISSUE_FIELD
            .iter()
            .map(|name| {
                let region = RegionId((*name).into());
                let field = self.edits.snapshot(&region)?;
                Ok(IssueFieldState {
                    region,
                    baseline: field.baseline.to_owned(),
                    revision: field.revision,
                    sequence: field.sequence,
                    dirty: field.dirty,
                    uncertain: field.uncertain,
                    conflict: field.remote.is_some(),
                })
            })
            .collect()
    }

    /// Validates both replicas before committing one field edit and its incremental patch.
    pub fn edit(&mut self, edit: RegionEdit) -> Result<IssueEditResult> {
        Ok(self.prepare_edit(edit)?.commit())
    }

    pub fn capture_draft(&mut self, capture: Vec<RegionEdit>) -> Result<()> {
        self.capture_fields(capture, &ISSUE_FIELD)
    }

    /// Validate and submit the same fields so unrelated drafts retain their baselines.
    pub(crate) fn capture_save(
        &mut self,
        capture: Vec<RegionEdit>,
        region: Option<&RegionId>,
    ) -> Result<Option<ReviewMutation>> {
        let selected;
        let fields: &[&str] = if let Some(region) = region {
            ensure!(
                matches!(capture.as_slice(), [edit] if &edit.region == region),
                "expected exactly one capture for the selected issue field"
            );
            selected = [region.0.as_str()];
            &selected
        } else {
            &ISSUE_FIELD
        };
        self.capture_fields(capture, fields)?;
        self.begin_field_save(fields)
    }

    fn capture_fields(&mut self, capture: Vec<RegionEdit>, fields: &[&str]) -> Result<()> {
        for edit in &capture {
            ensure!(
                ISSUE_FIELD.contains(&edit.region.0.as_str()),
                "unknown issue field"
            );
            if edit.region.0 != "body" {
                ensure!(
                    !edit.text.contains(['\n', '\r']),
                    "invalid issue scalar field"
                );
            }
        }
        let changed: Vec<_> = capture.iter().map(|edit| edit.region.clone()).collect();
        let captured = self.edits.prepare_capture(capture, &[])?;
        let mut edit = HeaderEdit::issue();
        for &name in fields {
            let field = captured.snapshot(&RegionId(name.into()))?;
            ensure!(
                field.remote.is_none(),
                "issue field {name} has conflicting remote edits"
            );
            if field.dirty {
                edit.set(name, field.baseline, field.text)?;
            }
        }
        let changes = changed
            .iter()
            .map(|region| {
                let block = field_snapshot_block(region.clone(), captured.snapshot(region)?)?;
                let index = self
                    .buffer
                    .block_index(&block.id)
                    .context("issue field is missing")?;
                Ok(forge_buffer::sequence::SequenceEdit {
                    range: index..index + 1,
                    block: vec![block],
                })
            })
            .collect::<Result<Vec<_>>>()?;
        let projection = self.buffer.prepare_edits(changes)?;
        captured.commit();
        if let Some(projection) = projection {
            projection.commit();
        }
        Ok(())
    }

    pub fn prepare_edit(&mut self, edit: RegionEdit) -> Result<PreparedIssueEdit<'_>> {
        let mut draft = self.draft_state()?;
        ensure!(
            ISSUE_FIELD.contains(&edit.region.0.as_str()),
            "unknown issue field"
        );
        if edit.region.0 != "body" {
            ensure!(
                !edit.text.contains(['\n', '\r']),
                "issue scalar field exceeds its single-row bound"
            );
        }
        let prepared = match self.buffer.prepare_local_edit(LocalEdit {
            document: edit.document.clone(),
            region: edit.region.clone(),
            base: edit.base,
            sequence: edit.sequence,
            text: BufferText::from_rows(edit.text.split('\n'))?,
        })? {
            LocalEditPreparation::Prepared(prepared) => prepared,
            LocalEditPreparation::Rejected(failure) => {
                crate::error::bail!("issue document rejected local edit: {failure:?}")
            }
        };
        let region = edit.region.clone();
        let field = self.edits.prepare_accept(edit)?;
        let snapshot = field.snapshot()?;
        let updated = draft
            .field
            .get_mut(&region.0)
            .context("prepared issue field missing")?;
        updated.text = snapshot.text.to_owned();
        updated.baseline = snapshot.baseline.to_owned();
        updated.revision = snapshot.revision.0;
        updated.sequence = snapshot.sequence.0;
        updated.remote = snapshot.remote.map(str::to_owned);
        updated.uncertain = snapshot.uncertain;
        let payload = DraftFields::for_issue(&self.repository, self.number, draft);
        Ok(PreparedIssueEdit {
            field,
            buffer: prepared,
            payload,
        })
    }

    /// Submit one header capture with baseline values for stale checks and membership deltas.
    pub fn begin_save(&mut self) -> Result<Option<ReviewMutation>> {
        self.begin_field_save(&ISSUE_FIELD)
    }

    fn begin_field_save(&mut self, fields: &[&str]) -> Result<Option<ReviewMutation>> {
        ensure!(
            !self.fresh_required,
            "issue requires a fresh observation before saving"
        );
        ensure!(
            self.pending.is_empty(),
            "issue save is pending or requires reconciliation"
        );
        let mut edit = HeaderEdit::issue();
        let mut unchanged = Vec::new();
        for &name in fields {
            let region = RegionId(name.into());
            let field = self.edits.snapshot(&region)?;
            ensure!(
                field.remote.is_none(),
                "issue field {name} has conflicting remote edits"
            );
            if !field.dirty {
                continue;
            }
            if equivalent(name, field.baseline, field.text)? {
                unchanged.push((region, field.text.to_owned()));
                continue;
            }
            edit.set(name, field.baseline, field.text)?;
        }
        for (region, text) in unchanged {
            self.edits.restore_confirmed_baseline(&region, text)?;
        }
        if edit.is_empty() {
            return Ok(None);
        }
        for &field in fields {
            match self.edits.begin_save(&RegionId(field.into())) {
                Ok(Some(submission)) => self.pending.push(submission),
                Ok(None) => {}
                Err(failure) => {
                    for submission in self.pending.drain(..) {
                        self.edits
                            .complete_save(&submission, SaveOutcome::Rejected)?;
                    }
                    return Err(failure.into());
                }
            }
        }
        self.pending_operation = Some(uuid::Uuid::new_v4().to_string());
        Ok(Some(ReviewMutation::HeaderEdit { edit }))
    }

    pub fn complete_save(&mut self, outcome: SaveOutcome) -> Result<()> {
        ensure!(!self.pending.is_empty(), "issue has no captured save");
        for submission in &self.pending {
            self.edits.complete_save(submission, outcome)?;
        }
        if outcome != SaveOutcome::Uncertain {
            self.pending.clear();
            self.pending_operation = None;
        }
        Ok(())
    }
}

fn validate_detail(
    repository: &GithubRepositoryId,
    node_id: &str,
    detail: &IssueDetail,
) -> Result<()> {
    ensure!(
        detail.kind == "issue" && detail.number > 0 && detail.number <= i32::MAX as u64,
        "invalid issue document identity"
    );
    ensure!(
        detail
            .repo
            .eq_ignore_ascii_case(&repository.repository_name()),
        "issue detail belongs to another repository"
    );
    ensure!(
        !node_id.is_empty() && node_id.bytes().all(|byte| byte.is_ascii_graphic()),
        "invalid issue node identity"
    );
    ensure!(!detail.title.contains(['\n', '\r']), "invalid issue title");
    Ok(())
}

fn field_block(edits: &EditStore, name: &str) -> Result<BufferBlock> {
    let region = RegionId(name.into());
    let field = edits.snapshot(&region)?;
    field_snapshot_block(region, field)
}

fn field_snapshot_block(
    region: RegionId,
    field: forge_buffer::edit::FieldSnapshot<'_>,
) -> Result<BufferBlock> {
    if region.0 != "body" {
        return forge_github_review::header::scalar(
            &region,
            field.text,
            field.revision,
            field.sequence,
            true,
        )?
        .context("unknown issue scalar");
    }
    let text = BufferText::from_rows(field.text.split('\n'))?;
    let row = text
        .row_count()
        .checked_sub(1)
        .context("issue field omitted physical row")?;
    let range = TextRange {
        start: TextPosition { row: 0, column: 0 },
        end: TextPosition {
            row,
            column: text.row(row).context("issue field row unavailable")?.len(),
        },
    };
    Ok(BufferBlock {
        id: BlockId(format!("region:{}", region.0)),
        text,
        metadata: BlockMetadata {
            editable_region: vec![EditableRegion {
                id: region,
                revision: field.revision,
                sequence: field.sequence,
                range,
            }],
            ..BlockMetadata::default()
        },
    })
}

/// Present the same wire values on initial open, metadata refresh and draft restoration.
fn observed(detail: &IssueDetail) -> Result<Vec<(RegionId, String)>> {
    let status = if detail.state.eq_ignore_ascii_case("open") {
        "Open"
    } else if detail.state.eq_ignore_ascii_case("closed") {
        "Closed"
    } else {
        crate::error::bail!("unknown issue state {}", detail.state)
    };
    Ok(vec![
        (RegionId("title".into()), detail.title.clone()),
        (RegionId("status".into()), status.to_owned()),
        (
            RegionId("assignees".into()),
            detail
                .assignees
                .iter()
                .map(|login| format!("@{login}"))
                .collect::<Vec<_>>()
                .join(", "),
        ),
        (RegionId("labels".into()), labels_text(&detail.labels)),
        (RegionId("milestone".into()), detail.milestone.clone()),
        (RegionId("body".into()), detail.body.clone()),
    ])
}

/// Preserve authored order and case for semantically identical remote values.
fn preserve_spelling(
    name: &str,
    field: forge_buffer::edit::FieldSnapshot<'_>,
    observed: String,
) -> Result<String> {
    if equivalent(name, field.baseline, &observed)? {
        return Ok(field.baseline.to_owned());
    }
    if field.dirty {
        if equivalent(name, field.text, &observed).unwrap_or(false) {
            return Ok(field.text.to_owned());
        }
        // Preserve the user's membership delta until the write planner merges it with a fresh read.
        if matches!(name, "assignees" | "labels") {
            return Ok(field.baseline.to_owned());
        }
    }
    Ok(observed)
}

/// Compare memberships independent of order and spelling, retaining exact authored prose.
fn equivalent(name: &str, left: &str, right: &str) -> Result<bool> {
    if left == right {
        return Ok(true);
    }
    let (left, right) = match name {
        "status" => return Ok(left.eq_ignore_ascii_case(right)),
        "assignees" => (parse_assignees(left)?, parse_assignees(right)?),
        "labels" => (parse_labels(left)?, parse_labels(right)?),
        _ => return Ok(false),
    };
    let members = |names: Vec<String>| {
        names
            .into_iter()
            .map(|name| name.to_lowercase())
            .collect::<std::collections::BTreeSet<_>>()
    };
    Ok(members(left) == members(right))
}
