use std::{path::PathBuf, process::Command};

use serde::Deserialize;

use super::{Base, Layout, Removal, write};
use crate::{
    error::{Context, Result, ensure},
    repository::RepositoryState,
    store::RepositoryStore,
    writer::{GitWriteAction, GitWriteService},
};

/// Delete only the local ref selected in the branch picker.
#[derive(Clone, Debug, Deserialize)]
#[serde(deny_unknown_fields)]
pub struct DeleteBranch {
    /// Shared parent captured by the picker.
    pub root: PathBuf,
    /// Invoking checkout.
    pub source: PathBuf,
    /// Exact ref and tip shown to the user.
    pub base: Base,
    /// Unpublished tip approved by the user.
    pub confirmation: Option<String>,
}

impl DeleteBranch {
    /// Ask before deleting a tip not reachable from any remote-tracking branch.
    pub async fn run(self, store: &RepositoryStore, writer: &GitWriteService) -> Result<Removal> {
        let source = self.source.clone();
        if self.confirmation.is_none() {
            let repository = store.open(source.clone()).await?.context("missing checkout")?;
            let request = self.clone();
            let (changes, _) = store
                .reads
                .submit(self.retained_bytes(), move |cancel| {
                    request.published(&repository, &mut || cancel.check())
                })?
                .finish()
                .await?;
            return Ok(Removal::Confirm {
                changes,
                confirmation: self.base.commit,
            });
        }
        write(
            store,
            writer,
            &source,
            GitWriteAction::DeleteBranch(Box::new(self)),
            || format!("delete local branch in {}", source.display()),
        )
        .await?;
        Ok(Removal::Removed)
    }

    /// Account for queued branch data.
    pub(crate) fn retained_bytes(&self) -> usize {
        self.source.capacity()
            + self.root.capacity()
            + self.base.reference.capacity()
            + self.base.commit.capacity()
            + self.confirmation.as_ref().map_or(0, String::capacity)
    }

    /// Recheck the selected tip and consent under shared-ref admission.
    pub(crate) fn prepare(
        &self,
        repository: &RepositoryState,
        command: &mut Command,
        check: &mut dyn FnMut() -> Result<()>,
    ) -> Result<()> {
        let (_, checked_out) = self.published(repository, check)?;
        ensure!(!checked_out, "remove the checkout before deleting the branch");
        ensure!(
            self.confirmation.as_ref() == Some(&self.base.commit),
            "branch has unpushed commits, review it again"
        );
        command.args(["branch", "-D", "--", &self.base.reference["refs/heads/".len()..]]);
        Ok(())
    }

    fn published(
        &self,
        repository: &RepositoryState,
        check: &mut dyn FnMut() -> Result<()>,
    ) -> Result<(Vec<String>, bool)> {
        let name = self.base.reference.strip_prefix("refs/heads/").context("select a local branch")?;
        let layout = Layout::open_checkout(&self.source)?;
        layout.validate_source(&self.root, &self.source)?;
        ensure!(layout.identity == repository.identity, "checkout changed");
        let bases = layout.bases(check)?;
        ensure!(bases.contains(&self.base), "branch changed since selection");
        let checked_out = layout.checkouts(None, check)?.iter()
            .any(|checkout| checkout.branch.as_deref() == Some(name));
        Ok((layout.push_summary(bases, &self.base.commit, check)?, checked_out))
    }
}

impl Layout {
    /// Show the first four commits absent from every remote-tracking branch.
    pub(super) fn push_summary(
        &self,
        bases: Vec<Base>,
        commit: &str,
        check: &mut dyn FnMut() -> Result<()>,
    ) -> Result<Vec<String>> {
        let mut remote = Vec::new();
        for base in bases {
            if base.reference.starts_with("refs/remotes/") {
                remote.push(gix::ObjectId::from_hex(base.commit.as_bytes())?);
            }
        }
        let tip = gix::ObjectId::from_hex(commit.as_bytes())?;
        let mut lines = Vec::new();
        let mut count = 0;
        for entry in self.repository.find_commit(tip)?.ancestors().with_hidden(remote).all()? {
            check()?;
            let id = entry?.id;
            count += 1;
            if count <= 4 {
                let revision = super::CheckoutRevision::read(&self.repository, id, None)?;
                lines.push(format!("  {} {}", &id.to_string()[..7], revision.subject));
            }
        }
        if count == 0 {
            return Ok(vec!["Pushed tip".into()]);
        }
        lines.insert(0, format!("Unpushed commits: {count}"));
        if count > 4 {
            lines.push(format!("  ...and {} more", count - 4));
        }
        Ok(lines)
    }
}
