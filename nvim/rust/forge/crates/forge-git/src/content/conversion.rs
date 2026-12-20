use std::{
    cell::RefCell,
    collections::BTreeSet,
    io::{self, Write},
    path::{Path, PathBuf},
    sync::Arc,
};

use crate::error::{Context, Result, ensure};
use gix::bstr::ByteSlice;
use gix::{
    attrs::{State, StateRef},
    filter::plumbing::pipeline::convert::ToGitOutcome,
};

use super::ContentUnavailable;
use crate::{
    RepositoryIdentity, RepositoryPath, resolve_argument,
    snapshot::{IndexStamp, read_index_stamp},
};

const ATTRIBUTE_NAMES: [&str; 6] = [
    "crlf",
    "ident",
    "filter",
    "eol",
    "text",
    "working-tree-encoding",
];
const FILTER_ATTRIBUTE: usize = 2;
const ENCODING_ATTRIBUTE: usize = 5;

/// Retains sampled conversion inputs for later verification of cached canonical content.
#[derive(Clone, Debug, Eq, PartialEq)]
pub struct ConversionIdentity {
    pub configuration: gix::ObjectId,
    pub attributes: gix::ObjectId,
    pub index: IndexStamp,
}

pub(super) enum ConversionResult {
    Ready {
        bytes: Vec<u8>,
        identity: Arc<ConversionIdentity>,
    },
    Unavailable(ContentUnavailable),
}

struct DigestWriter {
    hasher: gix::hash::Hasher,
}

const MAX_STAMP_FILE_BYTES: u64 = 64 * 1024;

type FileSnapshot = (PathBuf, Option<Vec<u8>>);

thread_local! {
    static CACHED_SESSION: RefCell<Option<ConversionSessionInner>> = const { RefCell::new(None) };
}

fn read_small_file(path: &Path) -> Option<Option<Vec<u8>>> {
    match std::fs::metadata(path) {
        Ok(metadata) => {
            if !metadata.is_file() || metadata.len() > MAX_STAMP_FILE_BYTES {
                return None;
            }
            std::fs::read(path).ok().map(Some)
        }
        Err(error) if error.kind() == io::ErrorKind::NotFound => Some(None),
        Err(_) => None,
    }
}

fn snapshot_paths(paths: impl IntoIterator<Item = PathBuf>) -> Option<Vec<FileSnapshot>> {
    let unique: BTreeSet<PathBuf> = paths.into_iter().collect();
    let mut snapshots = Vec::with_capacity(unique.len());
    for path in unique {
        let bytes = read_small_file(&path)?;
        snapshots.push((path, bytes));
    }
    Some(snapshots)
}

fn snapshots_unchanged(snapshots: &[FileSnapshot]) -> bool {
    snapshots
        .iter()
        .all(|(path, expected)| read_small_file(path).as_ref() == Some(expected))
}

fn collect_config_paths(local: &gix::Repository, repository: &RepositoryIdentity) -> Vec<PathBuf> {
    let mut paths = vec![
        repository.common_directory.join("config"),
        repository.git_directory.join("config.worktree"),
    ];
    let snapshot = local.config_snapshot();
    for section in snapshot.plumbing().sections() {
        if let Some(path) = section.meta().path.as_deref() {
            paths.push(path.to_path_buf());
        }
    }
    if let Some(Ok(attrs)) = snapshot.path("core.attributesFile").map(|p| p.interpolate(Default::default())) {
        paths.push(attrs);
    }
    paths
}

fn ancestor_attr_paths(repository: &RepositoryIdentity, path: &RepositoryPath) -> Vec<PathBuf> {
    let Some(root) = repository.worktree_root.as_deref() else {
        return Vec::new();
    };
    let mut paths = vec![root.join(".gitattributes")];
    if let Ok(relative) = resolve_argument(path) {
        let mut current = root.to_path_buf();
        let rel_path = Path::new(&relative);
        if let Some(parent) = rel_path.parent() {
            for component in parent.components() {
                current.push(component);
                paths.push(current.join(".gitattributes"));
            }
        }
    }
    paths
}

pub(super) struct ConversionSessionInner {
    git_directory: PathBuf,
    worktree_root: Option<PathBuf>,
    configuration: gix::ObjectId,
    index_stamp: IndexStamp,
    index: gix::worktree::IndexPersistedOrInMemory,
    pipeline: gix::filter::plumbing::Pipeline,
    cache: gix::worktree::Stack,
    info: Option<Vec<u8>>,
    config_snaps: Option<Vec<FileSnapshot>>,
    attr_snaps: Option<Vec<FileSnapshot>>,
    used: Vec<(RepositoryPath, gix::ObjectId)>,
}

pub(super) struct ConversionSession(Option<ConversionSessionInner>);

impl std::ops::Deref for ConversionSession {
    type Target = ConversionSessionInner;

    fn deref(&self) -> &Self::Target {
        self.0.as_ref().expect("active conversion session")
    }
}

impl std::ops::DerefMut for ConversionSession {
    fn deref_mut(&mut self) -> &mut Self::Target {
        self.0.as_mut().expect("active conversion session")
    }
}

impl ConversionSession {
    fn record_attr_paths(&mut self, repository: &RepositoryIdentity, path: &RepositoryPath) {
        let Some(snaps) = &mut self.attr_snaps else {
            return;
        };
        for attr_path in ancestor_attr_paths(repository, path) {
            if snaps.iter().any(|(existing, _)| *existing == attr_path) {
                continue;
            }
            match read_small_file(&attr_path) {
                Some(bytes) => snaps.push((attr_path, bytes)),
                None => {
                    self.attr_snaps = None;
                    return;
                }
            }
        }
    }

    /// Resolve the filter without building a conversion outcome or reading file contents.
    pub(super) fn is_lfs(
        &mut self,
        local: &gix::Repository,
        repository: &RepositoryIdentity,
        path: &RepositoryPath,
        check: &mut dyn FnMut() -> Result<()>,
    ) -> Result<bool> {
        self.record_attr_paths(repository, path);
        let inner = self.0.as_mut().expect("active conversion session");
        let attributes = resolve_attribute_states(
            local,
            repository,
            path,
            &mut inner.cache,
            inner.info.as_deref(),
            check,
        )?;
        inner
            .used
            .push((path.clone(), attribute_digest(&attributes)?));
        Ok(
            matches!(&attributes[FILTER_ATTRIBUTE], State::Value(name) if name.as_ref().as_bstr() == b"lfs".as_bstr()),
        )
    }

    pub(super) fn new(
        local: &mut gix::Repository,
        repository: &RepositoryIdentity,
        check: &mut dyn FnMut() -> Result<()>,
    ) -> Result<Self> {
        check()?;
        let cached = CACHED_SESSION
            .try_with(|slot| slot.try_borrow_mut().ok().and_then(|mut s| s.take()))
            .ok()
            .flatten();
        if let Some(mut inner) = cached {
            let reusable = inner.git_directory == repository.git_directory
                && inner.worktree_root == repository.worktree_root
                && inner.config_snaps.as_deref().is_some_and(snapshots_unchanged)
                && inner.attr_snaps.as_deref().is_some_and(snapshots_unchanged)
                && read_index_stamp(&repository.index, check).ok().as_ref() == Some(&inner.index_stamp)
                && read_info(repository, check).ok().as_ref() == Some(&inner.info)
                && configuration_digest(local).ok() == Some(inner.configuration);
            if reusable {
                inner.used.clear();
                local.objects.ignore_replacements = true;
                return Ok(Self(Some(inner)));
            }
        }
        Self::new_fresh(local, repository, check)
    }

    fn new_fresh(
        local: &mut gix::Repository,
        repository: &RepositoryIdentity,
        check: &mut dyn FnMut() -> Result<()>,
    ) -> Result<Self> {
        reload(local, repository, check)?;
        let configuration = configuration_digest(local)?;
        let index_stamp = read_index_stamp(&repository.index, check)?;
        let config_snaps = snapshot_paths(collect_config_paths(local, repository));
        let attr_snaps = repository
            .worktree_root
            .as_deref()
            .map(|root| snapshot_paths([root.join(".gitattributes")]))
            .unwrap_or(Some(Vec::new()));
        let (wrapper, index) = local
            .filter_pipeline(None)
            .context("prepare canonical conversion")?;
        let (mut pipeline, cache) = wrapper.into_parts();
        pipeline.options_mut().drivers.clear();
        Ok(Self(Some(ConversionSessionInner {
            git_directory: repository.git_directory.clone(),
            worktree_root: repository.worktree_root.clone(),
            configuration,
            index_stamp,
            index,
            pipeline,
            cache,
            info: read_info(repository, check)?,
            config_snaps,
            attr_snaps,
            used: Vec::new(),
        })))
    }

    pub(super) fn verify(
        &self,
        local: &mut gix::Repository,
        repository: &RepositoryIdentity,
        check: &mut dyn FnMut() -> Result<()>,
    ) -> Result<()> {
        check()?;
        if self.config_snaps.as_deref().is_some_and(snapshots_unchanged)
            && self.attr_snaps.as_deref().is_some_and(snapshots_unchanged)
            && self.index_stamp == read_index_stamp(&repository.index, check)?
            && self.info == read_info(repository, check)?
        {
            return check();
        }
        let mut verified = Self::new_fresh(local, repository, check)?;
        if self.configuration != verified.configuration {
            return Err(crate::GitError::ConfigurationChangedDuringCanonicalConversion);
        }
        if self.index_stamp != verified.index_stamp {
            return Err(crate::GitError::IndexChangedDuringCanonicalConversion);
        }
        let verified_inner = verified.0.as_mut().expect("active conversion session");
        for (path, expected) in &self.used {
            check()?;
            let attributes = resolve_attribute_states(
                local,
                repository,
                path,
                &mut verified_inner.cache,
                verified_inner.info.as_deref(),
                check,
            )?;
            if *expected != attribute_digest(&attributes)? {
                return Err(crate::GitError::AttributesChangedDuringCanonicalConversion);
            }
        }
        check()
    }
}

impl Drop for ConversionSession {
    fn drop(&mut self) {
        let Some(mut inner) = self.0.take() else {
            return;
        };
        if inner.config_snaps.is_none() || inner.attr_snaps.is_none() {
            return;
        }
        inner.used.clear();
        let _ = CACHED_SESSION.try_with(|slot| {
            if let Ok(mut slot) = slot.try_borrow_mut()
                && slot.is_none()
            {
                *slot = Some(inner);
            }
        });
    }
}

pub(super) fn convert(
    local: &mut gix::Repository,
    repository: &RepositoryIdentity,
    path: &RepositoryPath,
    bytes: Vec<u8>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<ConversionResult> {
    let mut session = ConversionSession::new(local, repository, check)?;
    let result = session.convert(local, repository, path, bytes, check)?;
    session.verify(local, repository, check)?;
    Ok(result)
}

impl ConversionSession {
    pub(super) fn convert(
        &mut self,
        local: &gix::Repository,
        repository: &RepositoryIdentity,
        path: &RepositoryPath,
        bytes: Vec<u8>,
        check: &mut dyn FnMut() -> Result<()>,
    ) -> Result<ConversionResult> {
        self.record_attr_paths(repository, path);
        let inner = self.0.as_mut().expect("active conversion session");
        let relative = PathBuf::from(resolve_argument(path)?);
        let selection = resolve_attributes(
            local,
            repository,
            path,
            &mut inner.cache,
            inner.info.as_deref(),
            check,
        )?;
        let attribute = &selection.attribute;
        let attributes = attribute_digest(attribute)?;
        inner.used.push((path.clone(), attributes));
        if let State::Value(name) = &attribute[FILTER_ATTRIBUTE]
            && has_external_filter(local, name.as_ref().as_bstr())?
        {
            return Ok(ConversionResult::Unavailable(
                ContentUnavailable::ExternalFilter,
            ));
        }
        if let State::Value(name) = &attribute[ENCODING_ATTRIBUTE] {
            let label = name.as_ref().as_bstr();
            let supported = [b"UTF-8".as_slice(), b"UTF-16LE", b"UTF-16BE"]
                .iter()
                .any(|supported| label.eq_ignore_ascii_case(supported));
            if !supported {
                return Ok(ConversionResult::Unavailable(
                    ContentUnavailable::UnsupportedEncoding(bytes.len()),
                ));
            }
            if !label.eq_ignore_ascii_case(b"UTF-8") {
                ensure!(
                    !bytes.starts_with(&[0xff, 0xfe]) && !bytes.starts_with(&[0xfe, 0xff]),
                    "explicit UTF-16 endianness forbids a byte-order mark"
                );
                let encoding = gix::filter::plumbing::worktree::encoding::for_label(label)?;
                encoding
                    .new_decoder_without_bom_handling()
                    .max_utf8_buffer_length(bytes.len())
                    .context("conversion capacity overflow")?;
            }
        }
        check()?;
        let converted = {
            let index = &inner.index;
            let outcome = inner.pipeline.convert_to_git(
                bytes.as_slice(),
                &relative,
                &mut |_, selected| {
                    // Each resolved selection owns different assignment maps, even at the same size.
                    *selected = selection.outcome.clone();
                },
                &mut |buffer| {
                    let result: Result<Option<()>> = (|| {
                        check()?;
                        let Some(index_entry) = index.entry_by_path(path.raw().as_bstr())
                        else {
                            return Ok(None);
                        };
                        if index_entry.stage() != gix::index::entry::Stage::Unconflicted {
                            return Ok(None);
                        }
                        let header = local.find_header(index_entry.id)?;
                        if header.kind() != gix::objs::Kind::Blob {
                            return Ok(None);
                        }
                        let object = local.find_object(index_entry.id)?;
                        ensure!(
                            object.data.len() as u64 == header.size(),
                            "index conversion source differs from its header"
                        );
                        ensure!(
                            gix::objs::compute_hash(
                                index_entry.id.kind(),
                                object.kind,
                                &object.data
                            )? == index_entry.id,
                            "index conversion source checksum mismatch"
                        );
                        *buffer = object.detach().data;
                        Ok(Some(()))
                    })();
                    result.map_err(Into::into)
                },
            )?;
            match outcome {
                ToGitOutcome::Unchanged(_) => None,
                ToGitOutcome::Buffer(converted) => Some(converted.to_vec()),
                ToGitOutcome::Process(_) => {
                    crate::error::bail!(
                        "canonical conversion unexpectedly selected an external process"
                    )
                }
            }
        };
        let bytes = converted.unwrap_or(bytes);
        let identity = ConversionIdentity {
            configuration: inner.configuration,
            attributes,
            index: inner.index_stamp.clone(),
        };
        Ok(ConversionResult::Ready {
            bytes,
            identity: Arc::new(identity),
        })
    }
}

pub(crate) struct AttributeSelection {
    outcome: gix::attrs::search::Outcome,
    pub(crate) attribute: Vec<State>,
}

pub(crate) fn resolve_attributes(
    local: &gix::Repository,
    repository: &RepositoryIdentity,
    path: &RepositoryPath,
    cache: &mut gix::worktree::Stack,
    info: Option<&[u8]>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<AttributeSelection> {
    let attribute = resolve_attribute_states(local, repository, path, cache, info, check)?;
    attribute_digest(&attribute)?;
    let mut serialized = b"*".to_vec();
    for (name, state) in ATTRIBUTE_NAMES.iter().zip(&attribute) {
        serialized.push(b' ');
        match state {
            State::Unset => serialized.push(b'-'),
            State::Unspecified => serialized.push(b'!'),
            _ => {}
        }
        serialized.extend_from_slice(name.as_bytes());
        if let State::Value(value) = state {
            serialized.push(b'=');
            serialized.extend_from_slice(value.as_ref().as_bstr());
        }
    }
    serialized.push(b'\n');
    let mut collection = gix::attrs::search::MetadataCollection::default();
    let mut resolved = gix::attrs::Search::default();
    resolved.add_patterns_buffer(
        &serialized,
        "<canonical-selection>".into(),
        None,
        &mut collection,
        false,
    );
    let mut selected = gix::attrs::search::Outcome::default();
    selected.initialize_with_selection(&collection, ATTRIBUTE_NAMES);
    resolved.pattern_matching_relative_path(
        b"file".as_bstr(),
        gix::attrs::glob::pattern::Case::Sensitive,
        Some(false),
        &mut selected,
    );
    ensure!(
        selected
            .iter_selected()
            .map(|item| item.assignment.state.to_owned())
            .eq(attribute.iter().cloned()),
        "canonical attribute serialization changed a selected value"
    );
    check()?;
    Ok(AttributeSelection {
        outcome: selected,
        attribute,
    })
}

/// Resolve attribute values without constructing a content-conversion pipeline outcome.
pub(crate) fn resolve_attribute_states(
    local: &gix::Repository,
    repository: &RepositoryIdentity,
    path: &RepositoryPath,
    cache: &mut gix::worktree::Stack,
    info: Option<&[u8]>,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<Vec<State>> {
    let relative = PathBuf::from(resolve_argument(path)?);
    let mut selected = gix::attrs::search::Outcome::default();
    selected.initialize_with_selection(&Default::default(), ATTRIBUTE_NAMES);
    cache
        .at_path(relative.as_path(), None, &local.objects)?
        .matching_attributes(&mut selected);
    let mut attribute = selected
        .iter_selected()
        .map(|item| item.assignment.state.to_owned())
        .collect::<Vec<_>>();
    // gix-worktree 0.56 places info attributes below nested worktree rules.
    // Reapply this highest-priority source with the collected macro definitions.
    let info_path = repository.common_directory.join("info/attributes");
    if let Some(bytes) = info {
        let mut collection = cache.attributes_collection().clone();
        let mut overrides = gix::attrs::Search::default();
        overrides.add_patterns_buffer(bytes, info_path, None, &mut collection, true);
        selected.initialize_with_selection(&collection, ATTRIBUTE_NAMES);
        let case = if local
            .config_snapshot()
            .boolean("core.ignoreCase")
            .unwrap_or(false)
        {
            gix::attrs::glob::pattern::Case::Fold
        } else {
            gix::attrs::glob::pattern::Case::Sensitive
        };
        overrides.pattern_matching_relative_path(
            path.raw().as_bstr(),
            case,
            Some(false),
            &mut selected,
        );
        for (position, item) in selected.iter_selected().enumerate() {
            if item.location.source.is_some() {
                attribute[position] = item.assignment.state.to_owned();
            }
        }
    }
    check()?;
    Ok(attribute)
}

pub(super) fn verify_context(
    local: &mut gix::Repository,
    repository: &RepositoryIdentity,
    path: &RepositoryPath,
    identity: &ConversionIdentity,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<()> {
    reload(local, repository, check)?;
    if identity.configuration != configuration_digest(local)? {
        return Err(crate::GitError::ConfigurationChangedDuringCanonicalConversion);
    }
    if identity.index != read_index_stamp(&repository.index, check)? {
        return Err(crate::GitError::IndexChangedDuringCanonicalConversion);
    }
    let (pipeline, _) = local.filter_pipeline(None)?;
    let (_, mut cache) = pipeline.into_parts();
    let info = read_info(repository, check)?;
    let selection =
        resolve_attributes(local, repository, path, &mut cache, info.as_deref(), check)?;
    let attribute = &selection.attribute;
    if identity.attributes != attribute_digest(attribute)? {
        return Err(crate::GitError::AttributesChangedDuringCanonicalConversion);
    }
    check()
}

pub(crate) fn read_info(
    repository: &RepositoryIdentity,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<Option<Vec<u8>>> {
    match std::fs::File::open(repository.common_directory.join("info/attributes")) {
        Ok(mut file) => {
            let metadata = file.metadata()?;
            ensure!(metadata.is_file(), "info attributes must be a regular file");
            Ok(Some(super::read_exact_content(
                &mut file,
                usize::try_from(metadata.len()).context("attribute length overflow")?,
                check,
            )?))
        }
        Err(error) if error.kind() == io::ErrorKind::NotFound => Ok(None),
        Err(error) => Err(error).context("read canonical info attributes"),
    }
}

fn reload(
    local: &mut gix::Repository,
    repository: &RepositoryIdentity,
    check: &mut dyn FnMut() -> Result<()>,
) -> Result<()> {
    check()?;
    let options = local
        .open_options()
        .clone()
        .strict_config(true)
        .open_path_as_is(true);
    *local = gix::ThreadSafeRepository::open_opts(&repository.git_directory, options)
        .context("refresh canonical conversion configuration")?
        .to_thread_local();
    local.objects.ignore_replacements = true;
    ensure!(
        local.workdir().map(dunce::canonicalize).transpose()? == repository.worktree_root,
        "worktree location changed during canonical conversion"
    );
    ensure!(
        local.index_path() == repository.index,
        "index location changed during canonical conversion"
    );
    check()
}

fn configuration_digest(local: &gix::Repository) -> Result<gix::ObjectId> {
    let mut writer = DigestWriter {
        hasher: gix::hash::hasher(gix::hash::Kind::Sha256),
    };
    local.config_snapshot().plumbing().write_to(&mut writer)?;
    Ok(writer.hasher.try_finalize()?)
}

fn has_external_filter(local: &gix::Repository, name: &gix::bstr::BStr) -> Result<bool> {
    let snapshot = local.config_snapshot();
    for section in snapshot
        .plumbing()
        .sections_by_name("filter")
        .into_iter()
        .flatten()
    {
        if section.header().subsection_name() != Some(name) {
            continue;
        }
        let required = section
            .value("required")
            .map(|value| gix::config::Boolean::try_from(value.as_bstr()).map(bool::from))
            .transpose()?
            .unwrap_or(false);
        if section.value("clean").is_some() || section.value("process").is_some() || required {
            return Ok(true);
        }
    }
    Ok(false)
}

fn attribute_digest(attribute: &[State]) -> Result<gix::ObjectId> {
    ensure!(
        attribute.len() == ATTRIBUTE_NAMES.len(),
        "canonical attribute selection is incomplete"
    );
    let mut writer = DigestWriter {
        hasher: gix::hash::hasher(gix::hash::Kind::Sha256),
    };
    for state in attribute {
        match state.as_ref() {
            StateRef::Set => writer.write_all(&[0])?,
            StateRef::Unset => writer.write_all(&[1])?,
            StateRef::Unspecified => writer.write_all(&[2])?,
            StateRef::Value(value) => {
                writer.write_all(&[3])?;
                writer.write_all(&(value.as_bstr().len() as u64).to_le_bytes())?;
                writer.write_all(value.as_bstr())?;
            }
        }
    }
    Ok(writer.hasher.try_finalize()?)
}

impl Write for DigestWriter {
    fn write(&mut self, bytes: &[u8]) -> io::Result<usize> {
        self.hasher.update(bytes);
        Ok(bytes.len())
    }

    fn flush(&mut self) -> io::Result<()> {
        Ok(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::test_support::{init_repository, set_config, stage};

    #[test]
    fn batch_rejects_changed_inputs_after_multiple_conversions() {
        for change in ["configuration", "attributes", "index"] {
            let fixture = tempfile::tempdir().unwrap();
            let root = fixture.path();
            init_repository(root);
            set_config(root, "core", "autocrlf", "false");
            set_config(root, "core", "safecrlf", "false");
            std::fs::write(root.join(".gitattributes"), "* text\n").unwrap();
            std::fs::write(root.join("first"), b"one\r\n").unwrap();
            std::fs::write(root.join("second"), b"two\r\n").unwrap();
            let (repository, shared) = crate::identity::discover_repository(root).unwrap().unwrap();
            let mut local = shared.to_thread_local();
            let mut session =
                ConversionSession::new(&mut local, &repository, &mut || Ok(())).unwrap();
            for name in ["first", "second"] {
                let path = RepositoryPath::new(name.as_bytes().to_vec()).unwrap();
                let result = session
                    .convert(&local, &repository, &path, b"one\r\n".to_vec(), &mut || {
                        Ok(())
                    })
                    .unwrap();
                let ConversionResult::Ready { bytes, .. } = result else {
                    panic!()
                };
                assert_eq!(bytes, b"one\n");
            }
            session
                .verify(&mut local, &repository, &mut || Ok(()))
                .unwrap();
            match change {
                "configuration" => {
                    set_config(root, "core", "autocrlf", "true");
                }
                "attributes" => {
                    std::fs::write(root.join(".gitattributes"), "first -text\nsecond text\n")
                        .unwrap();
                }
                "index" => {
                    stage(root, &["first"]);
                }
                _ => unreachable!(),
            }
            let error = session
                .verify(&mut local, &repository, &mut || Ok(()))
                .unwrap_err();
            assert!(error.to_string().contains(change), "{error:#}");
        }
    }

    #[test]
    fn changed_configuration_attributes_and_index_reject_conversion_identity() {
        for change in ["configuration", "attributes", "index"] {
            let fixture = tempfile::tempdir().unwrap();
            let root = fixture.path();
            init_repository(root);
            set_config(root, "core", "autocrlf", "false");
            set_config(root, "core", "safecrlf", "false");
            std::fs::write(root.join(".gitattributes"), "file text\n").unwrap();
            std::fs::write(root.join("file"), b"one\r\n").unwrap();
            let (repository, shared) = crate::identity::discover_repository(root).unwrap().unwrap();
            let mut local = shared.to_thread_local();
            let path = RepositoryPath::new(b"file".to_vec()).unwrap();
            let result = convert(
                &mut local,
                &repository,
                &path,
                b"one\r\n".to_vec(),
                &mut || Ok(()),
            )
            .unwrap();
            let ConversionResult::Ready { identity, .. } = result else {
                panic!()
            };
            match change {
                "configuration" => {
                    set_config(root, "core", "autocrlf", "true");
                }
                "attributes" => {
                    std::fs::write(root.join(".gitattributes"), "file -text\n").unwrap()
                }
                "index" => {
                    stage(root, &["file"]);
                }
                _ => unreachable!(),
            }
            let error = verify_context(&mut local, &repository, &path, &identity, &mut || Ok(()))
                .unwrap_err();
            assert!(error.to_string().contains(change), "{error:#}");
        }
    }
}
