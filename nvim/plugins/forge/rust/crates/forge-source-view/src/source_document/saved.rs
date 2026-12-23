use super::{BodyState, SourceDelivery, SourceDocument, SourceDocumentService, SourceOpen};
use crate::error::{Context, Result, ensure};
use forge_buffer::{
    block::BufferBlock,
    document::BufferDocument,
    identity::{DocumentId, TargetId},
    input::DocumentInput,
    patch::BufferPatch,
};
use forge_diff::{engine::DiffEngine, saved_source::SavedDiffSource};
use forge_diff_view::{
    saved_projection::{SavedDiffProjection, SavedDiffTarget, SavedPatchPresentation},
    view::{DiffCapabilities, DiffViewAction, DiffViewOptions, DiffViewState},
};
use forge_syntax::{
    source::{Representation, SourceVersion},
    syntax::SourceAnalysis,
    workers::{AnalysisPool, WorkBudget, WorkPriority},
};
use std::{
    collections::BTreeMap,
    path::PathBuf,
    sync::{Arc, atomic::Ordering},
};

#[path = "pairs.rs"]
mod pairs;

pub(super) struct SavedDocument {
    model: SavedDiffProjection,
    target: BTreeMap<TargetId, SavedDiffTarget>,
    operation: Arc<tokio::sync::Mutex<()>>,
}

enum SavedChange {
    Open,
    Options(DiffViewOptions),
    Demand(Option<String>),
    Section(SavedDiffTarget, bool),
    Gap(String, forge_buffer::block::GapExpansion),
    Replacement(String, usize),
    Extraction(String, usize),
}

enum SavedOpening {
    Prepared {
        original: SourceVersion,
        object: String,
        prepared: Box<(PreparedSaved, BufferDocument)>,
    },
    Raw {
        original: SourceVersion,
        diagnostic: crate::SourceViewError,
    },
}

enum SavedInput {
    Patch(SavedDiffSource),
    Directory(PathBuf, bool),
}

struct PreparedSaved {
    file: Option<String>,
    model: SavedDiffProjection,
    target: BTreeMap<TargetId, SavedDiffTarget>,
    blocks: Vec<BufferBlock>,
}

impl SourceDocumentService {
    pub async fn open_saved_diff(
        &self,
        id: DocumentId,
        title: String,
        source: SavedDiffSource,
    ) -> Result<SourceOpen> {
        self.open_saved(id, title, SavedInput::Patch(source)).await
    }

    /// Open all matching before and after snapshots underneath the selected directory.
    pub async fn open_before_after(
        &self,
        id: DocumentId,
        directory: PathBuf,
        hide_rename_references: bool,
    ) -> Result<SourceOpen> {
        ensure!(
            directory.is_absolute(),
            "comparison directory must be absolute"
        );
        self.open_saved(
            id,
            "Before / After".into(),
            SavedInput::Directory(directory, hide_rename_references),
        )
        .await
    }

    async fn open_saved(
        &self,
        id: DocumentId,
        title: String,
        input: SavedInput,
    ) -> Result<SourceOpen> {
        id.validate()?;
        ensure!(!title.contains(['\0', '\n', '\r']), "invalid source title");
        ensure!(
            !self.closed.load(Ordering::Acquire),
            "source document service is closed"
        );
        let admission = self.admitted.admit(id.clone())?;
        let diff = self.diff.clone();
        let syntax = self.syntax.clone();
        let document_id = id.clone();
        let (sender, receiver) = tokio::sync::oneshot::channel();
        tokio::spawn(async move {
            let prepared = async {
                let patch_fallback = matches!(&input, SavedInput::Patch(_));
                let input_bytes = match &input {
                    SavedInput::Patch(source) => source.text.len(),
                    SavedInput::Directory(..) => 0,
                };
                let (original, model) =
                    saved_worker(syntax.pool(), input_bytes, move || match input {
                        SavedInput::Patch(source) => {
                            let original = SourceVersion::from_shared(
                                source.text.clone(),
                                Representation::Raw,
                            )?;
                            Ok((
                                original,
                                SavedDiffProjection::new(source, SavedPatchPresentation::Raw),
                            ))
                        }
                        SavedInput::Directory(directory, hide_references) => {
                            let model = pairs::load(&directory, hide_references)?;
                            Ok((SourceVersion::empty(Representation::Raw), Ok(model)))
                        }
                    })
                    .await?;
                let model = match model {
                    Ok(model) => model,
                    Err(diagnostic) => {
                        return Ok(SavedOpening::Raw {
                            original,
                            diagnostic: diagnostic.into(),
                        });
                    }
                };
                let (object, model) =
                    saved_worker(syntax.pool(), 0, move || Ok((model.identity(), model))).await?;
                let mut buffer = BufferDocument::new(document_id, Vec::new())?;
                let prepared = prepare_saved(model, SavedChange::Open, diff, syntax)
                    .await
                    .and_then(|mut prepared| {
                        buffer.splice(0..0, std::mem::take(&mut prepared.blocks))?;
                        Ok(prepared)
                    });
                match prepared {
                    Ok(prepared) => Ok::<_, crate::SourceViewError>(SavedOpening::Prepared {
                        original,
                        object,
                        prepared: Box::new((prepared, buffer)),
                    }),
                    Err(failure) if patch_fallback => Ok(SavedOpening::Raw {
                        original,
                        diagnostic: failure,
                    }),
                    Err(failure) => Err(failure),
                }
            }
            .await;
            let _ = sender.send((admission, prepared));
        });
        let (admission, prepared) = receiver.await.context("saved source opening task ended")?;
        let (original, object, prepared, buffer) = match prepared? {
            SavedOpening::Prepared {
                original,
                object,
                prepared,
            } => {
                let (prepared, buffer) = *prepared;
                (original, object, prepared, buffer)
            }
            SavedOpening::Raw {
                original,
                diagnostic,
            } => {
                let mut output = self.adopt_version(
                    id.clone(),
                    title,
                    super::PreparedSource {
                        source: original,
                        syntax: None,
                        syntax_diagnostic: Some(format!("{diagnostic:#}")),
                    },
                    "diff",
                    admission,
                )?;
                self.get(&id)?.lock().await.saved_diagnostic = Some(format!("{diagnostic:#}"));
                output.diff_view = Some(DiffViewOptions::default());
                return Ok(output);
            }
        };
        admission.check()?;
        let more = prepared.model.more();
        let options = prepared.model.options();
        let document = SourceDocument {
            saved: Some(SavedDocument {
                model: prepared.model,
                target: prepared.target,
                operation: Arc::new(tokio::sync::Mutex::new(())),
            }),
            saved_diagnostic: None,
            diff_view: Some(DiffViewState::with_options(
                DiffCapabilities::Source,
                options,
            )),
            buffer,
            source: Some(original),
            syntax: None,
            offset: 0,
            row: 0,
            retained: title.len(),
            state: if more {
                BodyState::Partial
            } else {
                BodyState::Ready
            },
            input: Default::default(),
            _admission: admission,
        };
        let output = SourceOpen {
            diff_view: document.diff_view.as_ref().map(|view| view.committed()),
            snapshot: document.buffer.snapshot(),
            state: document.state.clone(),
            more,
            title,
            object,
            revision: "diff".into(),
            syntax_diagnostic: None,
        };
        let mut documents = self.document.lock().expect("source document lock");
        ensure!(
            !self.closed.load(Ordering::Acquire),
            "source document service closed during open"
        );
        ensure!(
            !documents.contains_key(&id),
            "source document identity is already open"
        );
        documents.insert(id, Arc::new(tokio::sync::Mutex::new(document)));
        Ok(output)
    }

    pub(super) async fn saved_input(
        &self,
        owner: Arc<tokio::sync::Mutex<SourceDocument>>,
        input: DocumentInput,
    ) -> Result<SourceDelivery> {
        let (request, change, operation) = {
            let mut document = owner.lock().await;
            document._admission.check()?;
            ensure!(
                document.buffer.revision() == input.revision,
                "saved source input revision is stale"
            );
            ensure!(
                document
                    .input
                    .get(&input.view)
                    .is_none_or(|previous| input.sequence > *previous),
                "saved source input sequence is stale"
            );
            let block = document
                .buffer
                .block(&input.block)
                .context("saved source input block disappeared")?;
            let row = block
                .text
                .row(input.position.row)
                .context("saved source input row is outside its block")?;
            ensure!(
                input.position.column <= row.len() && row.is_char_boundary(input.position.column),
                "saved source input column is invalid"
            );
            if let Some(target) = &input.target {
                ensure!(
                    block.metadata.target.iter().any(|range| &range.id == target
                        && range.range.start <= input.position
                        && input.position < range.range.end),
                    "saved source target does not match the captured position"
                );
            }
            let saved = document
                .saved
                .as_ref()
                .context("saved source projection disappeared")?;
            let operation = saved.operation.clone();
            let target = block
                .metadata
                .content_node
                .as_ref()
                .and_then(|owner| saved.target.get(&TargetId(owner.0.clone())))
                .or_else(|| {
                    input
                        .target
                        .as_ref()
                        .and_then(|target| saved.target.get(target))
                })
                .cloned();
            let (request, change) = match input.action.as_str() {
                command if DiffViewAction::from_command(command).is_some() => {
                    let request = document
                        .diff_view
                        .as_mut()
                        .context("saved source controls disappeared")?
                        .request(DiffViewAction::from_command(command).expect("matched command"))
                        .map_err(|failure| {
                            crate::error::rejected!("saved source control failed: {failure:?}")
                        })?;
                    (Some(request), SavedChange::Options(request.options))
                }
                action if action.starts_with("source_gap:") => {
                    let gap = forge_diff_view::view::action::gap_request(&input, block)?;
                    let file = saved
                        .target
                        .get(&TargetId(block.id.0.clone()))
                        .context("saved gap owner is missing")?
                        .file
                        .clone();
                    (None, SavedChange::Gap(file, gap))
                }
                "toggle_replacement" | "toggle_extraction" => {
                    let file = target.context("saved row owner is missing")?.file;
                    let line = block
                        .metadata
                        .source_anchor
                        .as_ref()
                        .and_then(|anchor| anchor.after.as_ref())
                        .context("missing revised source line")?
                        .start;
                    let change = if input.action == "toggle_replacement" {
                        ensure!(
                            block.metadata.replacement_target.as_ref() == Some(&block.id),
                            "expected replacement"
                        );
                        SavedChange::Replacement(file, line)
                    } else {
                        ensure!(
                            block.metadata.extraction_target.is_some(),
                            "expected extraction"
                        );
                        SavedChange::Extraction(file, line)
                    };
                    (None, change)
                }
                "source_expand" | "source_collapse" => (
                    None,
                    SavedChange::Section(
                        target.context("saved source section is missing")?,
                        input.action == "source_expand",
                    ),
                ),
                "demand" => match target {
                    Some(target) if target.declaration.is_some() => {
                        (None, SavedChange::Section(target, true))
                    }
                    Some(target) => (None, SavedChange::Demand(Some(target.file))),
                    None => (None, SavedChange::Demand(None)),
                },
                _ => crate::error::bail!("unsupported saved source input"),
            };
            document.input.insert(input.view.clone(), input.sequence);
            (request, change, operation)
        };
        let diff = self.diff.clone();
        let syntax = self.syntax.clone();
        let (sender, receiver) = tokio::sync::oneshot::channel();
        tokio::spawn(async move {
            let _operation = operation.lock().await;
            let result = async {
                let (model, base) = {
                    let document = owner.lock().await;
                    document._admission.check()?;
                    if request.is_some_and(|request| {
                        document
                            .diff_view
                            .as_ref()
                            .is_none_or(|view| view.requested() != request)
                    }) {
                        return Ok(saved_delivery(&document, None));
                    }
                    if request.is_none() {
                        ensure!(
                            document.buffer.revision() == input.revision,
                            "saved source expansion was superseded"
                        );
                    }
                    (
                        document
                            .saved
                            .as_ref()
                            .context("saved source projection disappeared")?
                            .model
                            .clone(),
                        document.buffer.revision(),
                    )
                };
                let prepared = prepare_saved(model, change, diff, syntax).await?;
                let mut document = owner.lock().await;
                document._admission.check()?;
                if request.is_some_and(|request| {
                    document
                        .diff_view
                        .as_ref()
                        .is_none_or(|view| view.requested() != request)
                }) {
                    return Ok(saved_delivery(&document, None));
                }
                ensure!(
                    document.buffer.revision() == base,
                    "saved source changed during projection preparation"
                );
                ensure!(
                    document.saved.is_some(),
                    "saved source projection disappeared"
                );
                let range = if prepared.file.is_some() {
                    let first = prepared.blocks.first().context("missing saved heading")?;
                    let last = prepared.blocks.last().context("missing saved boundary")?;
                    let start = document
                        .buffer
                        .block_index(&first.id)
                        .context("saved heading retired")?;
                    let end = document
                        .buffer
                        .block_index(&last.id)
                        .context("saved boundary retired")?;
                    start..end + 1
                } else {
                    0..document.buffer.block_count()
                };
                let patch = document.buffer.splice(range, prepared.blocks)?;
                if let Some(request) = request {
                    let view = document
                        .diff_view
                        .as_mut()
                        .expect("validated saved controls");
                    assert!(view.commit(request), "validated saved diff request");
                }
                let saved = document.saved.as_mut().expect("validated saved projection");
                saved.model = prepared.model;
                if let Some(file) = prepared.file {
                    saved.target.retain(|_, target| target.file != file);
                    saved.target.extend(prepared.target);
                } else {
                    saved.target = prepared.target;
                }
                let more = saved.model.more();
                document.state = if more {
                    BodyState::Partial
                } else {
                    BodyState::Ready
                };
                Ok(saved_delivery(&document, patch))
            }
            .await;
            if result.is_err()
                && let Some(request) = request
            {
                let mut document = owner.lock().await;
                if let Some(view) = &mut document.diff_view {
                    view.fail(request);
                }
            }
            let _ = sender.send(result);
        });
        receiver
            .await
            .context("saved source preparation task ended")?
    }
}

fn saved_delivery(document: &SourceDocument, patch: Option<BufferPatch>) -> SourceDelivery {
    SourceDelivery {
        diff_view: document.diff_view.as_ref().map(|view| view.committed()),
        patch,
        state: document.state.clone(),
        more: document.state == BodyState::Partial,
    }
}

async fn prepare_saved(
    mut model: SavedDiffProjection,
    change: SavedChange,
    diff: Arc<DiffEngine>,
    syntax: Arc<SourceAnalysis>,
) -> Result<PreparedSaved> {
    let key = match &change {
        SavedChange::Open => model.next_file().map(str::to_owned),
        SavedChange::Options(_)
        | SavedChange::Section(_, false)
        | SavedChange::Gap(..)
        | SavedChange::Replacement(..)
        | SavedChange::Extraction(..) => None,
        SavedChange::Demand(key) => key.clone().or_else(|| model.next_file().map(str::to_owned)),
        SavedChange::Section(target, true) => Some(target.file.clone()),
    };
    let file = match &change {
        SavedChange::Open | SavedChange::Options(_) => None,
        SavedChange::Section(target, _) => Some(target.file.clone()),
        SavedChange::Gap(file, _)
        | SavedChange::Replacement(file, _)
        | SavedChange::Extraction(file, _) => Some(file.clone()),
        SavedChange::Demand(_) => key.clone(),
    };
    let prepared_source = match &key {
        Some(key) => model
            .analyze_file(key, &diff, &syntax, WorkPriority::Foreground)
            .await
            .map_err(|failure| {
                crate::error::rejected!("saved source analysis failed: {failure:?}")
            })?,
        None => None,
    };
    saved_worker(syntax.pool(), 512 * 1024, move || {
        if let Some(analysis) = prepared_source {
            model.install(&analysis.key, analysis.projection, analysis.diagnostic)?;
        }
        let limits = forge_diff_view::view::page_limits();
        match change {
            SavedChange::Options(options) => model = model.into_reconfigured(options, limits)?,
            SavedChange::Open | SavedChange::Demand(_) => {
                if let Some(key) = key {
                    model.demand(&key, limits)?;
                }
            }
            SavedChange::Section(target, expanded) => model.section(&target, expanded, limits)?,
            SavedChange::Gap(file, gap) => model.expand_gap(&file, &gap)?,
            SavedChange::Replacement(file, line) => model.toggle_replacement(&file, line)?,
            SavedChange::Extraction(file, line) => model.toggle_extraction(&file, line)?,
        }
        let frame = match &file {
            Some(key) => model.render_file("saved", key)?,
            None => model.render("saved")?,
        };
        Ok(PreparedSaved {
            file,
            model,
            target: frame.target,
            blocks: frame.block,
        })
    })
    .await
}

async fn saved_worker<Value: Send + 'static>(
    pool: Arc<AnalysisPool>,
    bytes: usize,
    operation: impl FnOnce() -> Result<Value> + Send + 'static,
) -> Result<Value> {
    let permit = pool
        .reserve(WorkPriority::Foreground, WorkBudget::new(bytes, None))
        .map_err(|failure| {
            crate::error::rejected!("saved source projection admission failed: {failure:?}")
        })?;
    let ticket = permit.ticket();
    let (sender, receiver) = tokio::sync::oneshot::channel();
    permit.submit(move |_| {
        let _ = sender.send(operation());
    });
    let result = receiver
        .await
        .context("saved source projection worker ended");
    ticket.completed().await;
    result?
}
