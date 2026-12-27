//! List local and remote Git branches for revision arguments.

use std::{
    collections::HashMap,
    sync::Arc,
};

use crate::error::{Context, Result, ensure};

use crate::repository::{RepositoryGeneration, RepositoryState};

#[derive(Clone, Copy, Debug, Default, Eq, Ord, PartialEq, PartialOrd)]
pub struct BranchListId(pub u64);

/// One immutable list of NUL-separated arguments, paged across editor requests.
#[derive(Debug)]
pub struct BranchList {
    pub id: BranchListId,
    generation: RepositoryGeneration,
    bytes: Vec<u8>,
    pub count: usize,
}

#[derive(Default)]
pub(crate) struct BranchCache {
    pub(crate) requested: BranchListId,
    pub(crate) current: Option<Arc<BranchList>>,
}

impl BranchList {
    /// Reject branch movements, including changes that keep the same name.
    pub(crate) fn read(
        repository: &gix::Repository,
        id: BranchListId,
        generation: RepositoryGeneration,
        check: &mut dyn FnMut() -> Result<()>,
    ) -> Result<Self> {
        let branches = list_branches(repository, check)?;
        ensure!(
            branches == list_branches(repository, check)?,
            "references changed during branch refresh"
        );
        Self::new(id, generation, &branches)
    }

    fn new(
        id: BranchListId,
        generation: RepositoryGeneration,
        branches: &[Branch],
    ) -> Result<Self> {
        let mut values = Vec::new();
        values
            .try_reserve_exact(branches.len())
            .context("reserve branch names")?;
        for branch in branches {
            let argument = branch.argument();
            ensure!(
                !argument.is_empty()
                    && !branch
                        .reference
                        .iter()
                        .any(|byte| *byte <= b' ' || *byte == 127),
                "invalid branch name"
            );
            values.push(argument);
        }
        values.sort_unstable();
        ensure!(
            !values.windows(2).any(|pair| pair[0] == pair[1]),
            "revision enumeration returned duplicate arguments"
        );
        let count = values.len();
        let length = values
            .iter()
            .try_fold(0usize, |length, value| {
                length.checked_add(value.len())?.checked_add(1)
            })
            .context("revision arguments exceed available address space")?;
        let mut bytes = Vec::new();
        bytes
            .try_reserve_exact(length)
            .context("reserve revision arguments")?;
        for value in values {
            bytes.extend_from_slice(value);
            bytes.push(0);
        }
        Ok(Self {
            id,
            generation,
            count,
            bytes,
        })
    }

    /// Borrow raw bytes from the current generation. A page may split an argument.
    pub fn page(
        &self,
        repository: &RepositoryState,
        offset: usize,
        limit: usize,
    ) -> Result<(&[u8], usize)> {
        ensure!(
            repository.generation() == self.generation,
            "branch list was invalidated"
        );
        let total = self.bytes.len();
        ensure!(
            offset <= total,
            "revision page offset exceeds snapshot size"
        );
        let end = offset + limit.min(total - offset);
        Ok((&self.bytes[offset..end], total))
    }
}

#[derive(Debug, PartialEq, Eq)]
struct Branch {
    reference: Vec<u8>,
    object: gix::ObjectId,
    abbreviated: bool,
}

impl Branch {
    fn argument(&self) -> &[u8] {
        if self.abbreviated {
            abbreviated_name(&self.reference)
        } else {
            self.reference
                .strip_prefix(b"refs/")
                .expect("local or remote branch")
        }
    }
}

fn list_branches(
    repository: &gix::Repository,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<Vec<Branch>> {
    use gix::bstr::ByteSlice;
    check()?;
    let platform = repository.references()?;
    let references = platform.all()?;
    let mut short_counts = HashMap::new();
    let mut branches = Vec::new();
    for reference in references {
        check()?;
        let reference = reference.map_err(|error| crate::GitError::External {
            operation: "enumerate revision reference".into(),
            source: error,
        })?;
        let name = reference.name().as_bstr().as_bytes();
        *short_counts
            .entry(abbreviated_name(name).to_vec())
            .or_insert(0usize) += 1;
        if name.starts_with(b"refs/heads/") || name.starts_with(b"refs/remotes/") {
            branches.push(name.to_vec());
        }
    }
    branches.sort_unstable();
    branches.dedup();
    let mut output = Vec::with_capacity(branches.len());
    for name in branches {
        check()?;
        let abbreviated = short_counts[abbreviated_name(&name)] == 1;
        let object = repository
            .find_reference(gix::bstr::BStr::new(&name))?
            .peel_to_id()?
            .detach();
        ensure!(
            object.kind() == repository.object_hash(),
            "revision object hash format mismatch"
        );
        output.push(Branch {
            reference: name,
            object,
            abbreviated,
        });
    }
    Ok(output)
}

fn abbreviated_name(name: &[u8]) -> &[u8] {
    for prefix in [b"refs/heads/".as_slice(), b"refs/remotes/", b"refs/tags/"] {
        if let Some(short) = name.strip_prefix(prefix) {
            if prefix == b"refs/remotes/" && short.ends_with(b"/HEAD") {
                return &short[..short.len() - b"/HEAD".len()];
            }
            return short;
        }
    }
    name
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::store::RepositoryStore;

    #[tokio::test]
    async fn revision_pages_reassemble_raw_sorted_arguments() -> Result<()> {
        let directory = tempfile::tempdir()?;
        crate::test_support::init_repository(directory.path());
        let repository = RepositoryStore::default()
            .open(directory.path().to_owned())
            .await?
            .context("test repository is missing")?;
        let object = gix::ObjectId::from_hex(b"0000000000000000000000000000000000000000")?;
        let branches = [
            Branch {
                reference: b"refs/heads/feature-\xff".to_vec(),
                object,
                abbreviated: true,
            },
            Branch {
                reference: b"refs/remotes/alpha".to_vec(),
                object,
                abbreviated: true,
            },
            Branch {
                reference: b"refs/remotes/release".to_vec(),
                object,
                abbreviated: false,
            },
        ];
        let snapshot = BranchList::new(BranchListId(1), repository.generation(), &branches)?;
        assert_eq!(snapshot.count, 3);
        let (_, total) = snapshot.page(&repository, 0, 3)?;
        let mut combined = Vec::new();
        for offset in (0..total).step_by(3) {
            combined.extend_from_slice(snapshot.page(&repository, offset, 3)?.0);
        }
        assert_eq!(combined, b"alpha\0feature-\xff\0remotes/release\0");
        assert!(snapshot.page(&repository, total, 3)?.0.is_empty());
        assert!(snapshot.page(&repository, total + 1, 3).is_err());
        repository.invalidate()?;
        assert!(snapshot.page(&repository, 0, 3).is_err());
        Ok(())
    }
}
