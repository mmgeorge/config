use crate::error::{Context, Result, ensure};
use forge_buffer::{identity::DocumentId, patch::BufferPatch};
use forge_diff_view::view::{DiffViewAction, DiffViewOptions};

use super::{
    ReviewSectionKind, ReviewService,
    file::{FileViewChange, file_patch, prepare_file_view},
};

pub(super) struct DiffViewDelivery {
    pub patch: Vec<BufferPatch>,
    pub options: Option<DiffViewOptions>,
}

impl ReviewService {
    pub(super) async fn change_diff_view(
        &self,
        id: &DocumentId,
        action: DiffViewAction,
    ) -> Result<DiffViewDelivery> {
        let owner = self.owner(id)?;
        let pool = self
            .analysis
            .clone()
            .context("review analysis service is unavailable")?;
        let admission = self
            .job_admission
            .clone()
            .try_acquire_owned()
            .context("review diff admission is full")?;
        let request = owner
            .document
            .lock()
            .expect("review document poisoned")
            .diff_view
            .request(action)
            .map_err(|error| ReviewDocumentError::Invalid(format!("review diff control failed: {error:?}")))?;
        let rollback = owner.clone();
        let (sender, receiver) = tokio::sync::oneshot::channel();
        let spawned = self.spawn(async move {
            let _admission = admission;
            let _projection = owner.section_projection.lock().await;
            let result = async {
                loop {
                    let (revision, files, commits) = {
                        let document = owner.document.lock().expect("review document poisoned");
                        if document.diff_view.requested() != request {
                            return Ok(DiffViewDelivery {
                                patch: Vec::new(),
                                options: None,
                            });
                        }
                        if document.diff_view.committed() == request.options {
                            return Ok(DiffViewDelivery {
                                patch: Vec::new(),
                                options: Some(request.options),
                            });
                        }
                        let comparison = document
                            .section
                            .get(&ReviewSectionKind::Overview)
                            .and_then(|section| section.item.first())
                            .and_then(|item| item.comparison.as_ref());
                        (
                            document.section_revision,
                            document
                                .file
                                .values()
                                .filter(|file| comparison == Some(&file.identity))
                                .cloned()
                                .collect::<Vec<_>>(),
                            document.commit_view.clone(),
                        )
                    };
                    let mut prepared = Vec::with_capacity(files.len());
                    for file in files {
                        prepared.push(
                            prepare_file_view(
                                pool.clone(),
                                file,
                                FileViewChange::Options(request.options),
                            )
                            .await?,
                        );
                    }
                    let mut prepared_commit = Vec::with_capacity(commits.len());
                    for (commit, view) in commits {
                        prepared_commit.push((
                            commit,
                            super::commit::prepare_commit_view(pool.clone(), view, request.options)
                                .await?,
                        ));
                    }
                    let mut document = owner.document.lock().expect("review document poisoned");
                    if document.diff_view.requested() != request {
                        return Ok(DiffViewDelivery {
                            patch: Vec::new(),
                            options: None,
                        });
                    }
                    if document.section_revision != revision {
                        continue;
                    }
                    let next_revision = revision
                        .checked_add(1)
                        .context("review section revision exhausted")?;
                    let mut projection = document.projection.clone();
                    let mut patch = Vec::new();
                    for file in &mut prepared {
                        let previous = document
                            .file
                            .get(&file.summary.path)
                            .context("review file disappeared")?;
                        ensure!(
                            previous.identity == file.identity,
                            "review source changed during control preparation"
                        );
                        let split = document
                            .projected_viewed_progress()
                            .is_some_and(|progress| progress.partial(&file.summary.path));
                        if !split
                            && let Some(projection) = projection.as_mut()
                            && let Some(changed) = file_patch(
                                projection,
                                file,
                                previous.rows.published_count,
                                document.mode == crate::review::ReviewMode::Batched,
                            )?
                        {
                            patch.push(changed);
                        }
                    }
                    for (commit, view) in &mut prepared_commit {
                        ensure!(
                            document.commit_view.contains_key(commit),
                            "commit diff disappeared"
                        );
                        if let Some(projection) = projection.as_mut() {
                            patch.extend(super::commit::commit_patches(projection, view)?);
                        }
                    }
                    for (commit, view) in prepared_commit {
                        let document = &mut *document;
                        view.update_targets(
                            document.commit_view.get(&commit),
                            &mut document.projection_target,
                        );
                        document.commit_view.insert(commit, view);
                    }
                    for file in prepared {
                        super::file::publish_file_targets(&mut document, file);
                    }
                    document.projection = projection;
                    document.section_revision = next_revision;
                    ensure!(
                        document.diff_view.commit(request),
                        "review diff request was superseded"
                    );
                    return Ok(DiffViewDelivery {
                        patch,
                        options: Some(request.options),
                    });
                }
            }
            .await;
            if result.is_err() {
                owner
                    .document
                    .lock()
                    .expect("review document poisoned")
                    .diff_view
                    .fail(request);
            }
            let _ = sender.send(result);
        });
        if let Err(failure) = spawned {
            rollback
                .document
                .lock()
                .expect("review document poisoned")
                .diff_view
                .fail(request);
            return Err(failure);
        }
        receiver.await.context("review diff control task ended")?
    }
}
