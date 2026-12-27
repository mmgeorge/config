use std::{collections::VecDeque, sync::Arc, time::Instant};

use forge_buffer::identity::{DocumentId, TargetId};
use forge_diff::cache::AnalysisHandle;
use forge_syntax::{
    syntax::{HighlightedSource, ParseRequest},
    workers::WorkPriority,
};

use crate::{
    StatusService,
    document::StatusDocument,
    error::Result,
    protocol::file_target,
    selection::{SelectedSource, SelectionVersion, remember},
};

use super::{StatusUpdate, preserve_identity, replace_body_source};

struct PreparedContext {
    file_id: u64,
    generation: u64,
    analysis: AnalysisHandle,
    old: Option<HighlightedSource>,
    new: Option<HighlightedSource>,
    diagnostic: Vec<String>,
    started: Instant,
}

/// Recompute missing hunk context for loaded bodies after an index preview.
pub(super) fn queue_context(
    service: &StatusService,
    document: &mut StatusDocument,
    selected: &[TargetId],
) {
    for id in selected {
        let file = document.file.get_mut(id).expect("reconciled file");
        if file.context_requested
            || file.body.is_none()
            || (file.old_syntax.is_some() && file.new_syntax.is_some())
        {
            continue;
        }
        let Some(analysis) = file.source_state.analysis().cloned() else {
            continue;
        };
        let source = analysis.source().clone();
        let Some(language) = crate::source::diff_language(&file.record.path, &source) else {
            continue;
        };
        file.context_requested = true;
        let service = service.clone();
        let document = document.id.clone();
        let file_id = file.id;
        let generation = file.generation;
        let old = file.old_syntax.clone();
        let new = file.new_syntax.clone();
        tokio::spawn(async move {
            let started = Instant::now();
            let parse = |source, cached| async {
                if let Some(cached) = cached {
                    (Some(cached), None)
                } else {
                    forge_diff_view::blocks::optional_syntax(
                        &service.syntax,
                        ParseRequest {
                            source,
                            language,
                            priority: WorkPriority::Visible,
                            deadline: None,
                        },
                    )
                    .await
                }
            };
            let ((old, old_diagnostic), (new, new_diagnostic)) = tokio::join!(
                parse(source.old().clone(), old),
                parse(source.new_side().clone(), new)
            );
            let diagnostic = old_diagnostic.into_iter().chain(new_diagnostic).collect();
            let prepared = async {
                let analysis = source
                    .prepare(&service.diff, [old.as_ref(), new.as_ref()])
                    .analyze_one(WorkPriority::Visible)
                    .await
                    .map_err(|error| {
                        crate::StatusError::external("compare Status context diff", error)
                    })?;
                adopt_context(
                    &service,
                    &document,
                    PreparedContext {
                        file_id,
                        generation,
                        analysis,
                        old,
                        new,
                        diagnostic,
                        started,
                    },
                )
                .await
            }
            .await;
            if let Err(error) = prepared
                && let Ok(snapshot) = service.snapshot(&document).await
            {
                let _ = service.mutation.event.send(Arc::new(StatusUpdate {
                    document,
                    published_at: Instant::now(),
                    delta: crate::reconcile::delta(&snapshot, &snapshot),
                    body: Vec::new(),
                    operation_id: 0,
                    phase: "context_failed",
                    origin: None,
                    diagnostic: vec![format!("Hunk context update failed: {error:#}")],
                    elapsed_us: started.elapsed().as_micros(),
                    resync: true,
                }));
            }
        });
    }
}

async fn adopt_context(
    service: &StatusService,
    id: &DocumentId,
    context: PreparedContext,
) -> Result<()> {
    let PreparedContext {
        file_id,
        generation,
        analysis,
        old,
        new,
        diagnostic,
        started,
    } = context;
    let Ok(handle) = service.get(id) else {
        return Ok(());
    };
    let mut document = handle.lock().await;
    if document._admission.check().is_err() {
        return Ok(());
    }
    let target = file_target(file_id);
    let mut before =
        SelectionVersion::capture_files(&document, document.file.get(&target).into_iter());
    before.introduced = Some(Vec::new());
    let mut delta = document.empty_delta();
    let StatusDocument {
        file: files, hunk, ..
    } = &mut *document;
    let std::collections::hash_map::Entry::Occupied(entry) = files.entry(target) else {
        return Ok(());
    };
    let file = entry.get();
    if file.generation != generation
        || file.source_state.analysis().is_none_or(|current| {
            current.source().old().identity() != analysis.source().old().identity()
                || current.source().new_side().identity() != analysis.source().new_side().identity()
        })
    {
        return Ok(());
    }
    let previous = SelectedSource::capture(entry.get(), hunk);
    let (target, mut file) = entry.remove_entry();
    let result = async {
        let limit = file.body.as_ref().map_or(128, |body| {
            body.snapshot()
                .block
                .iter()
                .map(|block| block.text.row_count())
                .sum::<usize>()
                .max(128)
        });
        replace_body_source(&mut document, &mut file, analysis, [old, new])?;
        file.context_requested = true;
        preserve_identity(&mut document, &mut file, &previous, &VecDeque::new())?;
        crate::diff_view::render_source_file(service, &mut document, &target, &mut file, limit)
            .await
    }
    .await;
    document.file.insert(target, file);
    let body_update = result?;
    document.revision = document.revision.next()?;
    remember(&mut document, before);
    delta.next = document.revision;
    delta
        .file
        .push(document.file[&file_target(file_id)].semantic());
    let update = StatusUpdate {
        document: id.clone(),
        published_at: Instant::now(),
        delta,
        body: vec![body_update],
        operation_id: 0,
        phase: "context",
        origin: None,
        diagnostic,
        elapsed_us: started.elapsed().as_micros(),
        resync: false,
    };
    let _ = service.mutation.event.send(Arc::new(update));
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::tests::{fixture, input};
    use forge_diff::source::DocumentPair;
    use forge_syntax::source::SourceVersion;

    fn version(bytes: &[u8]) -> SourceVersion {
        SourceVersion::new(
            bytes.to_vec(),
            forge_syntax::source::Representation::GitCanonical,
        )
        .unwrap()
    }

    #[tokio::test]
    async fn adopted_context_requires_the_file_generation_and_both_sources() {
        let (directory, service, diff, _) = fixture().await;
        let id = DocumentId("adopt-context".into());
        let (snapshot, _) = service
            .open_with_view(id.clone(), directory.path().to_owned(), Default::default())
            .await
            .unwrap();
        let update = service
            .demand(input(&snapshot, "sample.txt", 1, "demand"))
            .await
            .unwrap();
        assert_eq!(update.state, crate::BodyState::Ready);
        let handle = service.get(&id).unwrap();
        let (file_id, generation, analysis, before) = {
            let document = handle.lock().await;
            let file = document
                .file
                .values()
                .find(|file| file.record.path.display_label() == "sample.txt")
                .unwrap();
            (
                file.id,
                file.generation,
                file.source_state.analysis().unwrap().clone(),
                document.snapshot(),
            )
        };
        for (submitted_generation, source, matched) in [
            (generation + 1, analysis.source().clone(), false),
            (
                generation,
                DocumentPair::Both(
                    version(b"previous bytes\n"),
                    analysis.source().new_side().clone(),
                ),
                false,
            ),
            (
                generation,
                DocumentPair::Both(analysis.source().old().clone(), version(b"later bytes\n")),
                false,
            ),
            (generation, analysis.source().clone(), true),
        ] {
            let comparison = source
                .prepare(&diff, [None, None])
                .analyze_one(WorkPriority::Visible)
                .await
                .unwrap();
            adopt_context(
                &service,
                &id,
                PreparedContext {
                    file_id,
                    generation: submitted_generation,
                    analysis: comparison,
                    old: None,
                    new: None,
                    diagnostic: Vec::new(),
                    started: Instant::now(),
                },
            )
            .await
            .unwrap();
            let current = service.snapshot(&id).await.unwrap();
            if matched {
                assert_eq!(current.revision, before.revision.next().unwrap());
            } else {
                assert_eq!(current, before);
            }
        }
    }
}
