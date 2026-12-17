use std::sync::Arc;

use crate::error::{Context, Result, ensure};

use crate::{
    RepositoryPath,
    repository::{RepositoryRead, RepositoryState},
    resolve_argument,
    store::RepositoryStore,
};

pub mod call_diff;
pub mod comparison;
pub mod pinned;

#[derive(Clone, Debug)]
pub enum RevisionOrigin {
    Commit(gix::ObjectId),
    Index,
    Object(gix::ObjectId),
}

#[derive(Clone, Debug)]
pub struct ResolvedFile {
    pub origin: RevisionOrigin,
    pub blob: gix::ObjectId,
}

pub async fn resolve_file(
    store: &RepositoryStore,
    repository: Arc<RepositoryState>,
    reference: String,
    path: RepositoryPath,
) -> Result<RepositoryRead<ResolvedFile>> {
    ensure!(
        !reference.is_empty() && !reference.chars().any(char::is_control),
        "invalid revision reference"
    );
    let path_argument = resolve_argument(&path)?;
    let input_bytes = reference.capacity() + path.retained_bytes();
    store
        .read(repository, input_bytes, move |local, cancellation| {
            if let Some(object) = reference.strip_prefix("object:") {
                let blob = gix::ObjectId::from_hex(object.as_bytes())
                    .context("invalid captured blob identity")?;
                return Ok(ResolvedFile {
                    origin: RevisionOrigin::Object(blob),
                    blob,
                });
            }
            local.workdir().context("file revision requires worktree")?;
            cancellation.check()?;
            let commit = if reference == ":0" {
                None
            } else {
                let spec = format!("{reference}^{{commit}}");
                Some(
                    local
                        .rev_parse_single(spec.as_str())
                        .context("revision is unavailable")?
                        .detach(),
                )
            };
            cancellation.check()?;
            let blob = if let Some(commit) = commit {
                revision_tree_entry(&local, commit, &path_argument)?
                    .context("revision file is unavailable")?
                    .oid
            } else {
                let index = local.index_or_empty().context("read revision index")?;
                index
                    .entry_by_path_and_stage(
                        gix::bstr::BStr::new(path.raw()),
                        gix::index::entry::Stage::Unconflicted,
                    )
                    .context("revision file is unavailable")?
                    .id
            };
            cancellation.check()?;
            Ok(ResolvedFile {
                origin: commit.map_or(RevisionOrigin::Index, RevisionOrigin::Commit),
                blob,
            })
        })
        .await
}

fn revision_tree_entry(
    local: &gix::Repository,
    commit: gix::ObjectId,
    path: &std::ffi::OsStr,
) -> Result<Option<gix::objs::tree::Entry>> {
    let tree = local.find_commit(commit)?.tree()?;
    Ok(tree.lookup_entry_by_path(path)?.map(|entry| entry.detach()))
}
