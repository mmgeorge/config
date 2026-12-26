use crate::error::{Context, Result, ensure};
use forge_diff::source::DocumentPair;
use forge_diff_view::saved_diff::SavedDiffView;
use forge_syntax::source::{Representation, SourceVersion};
use std::{
    collections::BTreeSet,
    fs,
    path::{Path, PathBuf},
};

pub(super) fn load(root: &Path, hide_rename_references: bool) -> Result<SavedDiffView> {
    let mut directories = vec![PathBuf::new()];
    let mut files = BTreeSet::new();
    while let Some(directory) = directories.pop() {
        let absolute = root.join(&directory);
        for entry in fs::read_dir(&absolute)
            .with_context(|| format!("Could not scan {}", absolute.display()))?
        {
            let entry = entry?;
            let name = entry.file_name();
            if name == ".git" {
                continue;
            }
            let kind = entry.file_type()?;
            let relative = directory.join(name);
            if kind.is_dir() {
                directories.push(relative);
            } else if kind.is_file()
                && relative
                    .file_name()
                    .and_then(|name| name.to_str())
                    .is_some_and(|name| name.contains(".before") || name.contains(".after"))
            {
                files.insert(relative);
            }
        }
    }

    let mut pairs = Vec::new();
    for old in &files {
        let Some(name) = old.file_name().and_then(|name| name.to_str()) else {
            continue;
        };
        let Some((stem, suffix)) = name.rsplit_once(".before") else {
            continue;
        };
        if !suffix.is_empty() && !suffix.starts_with('.') {
            continue;
        }
        let new = old.with_file_name(format!("{stem}.after{suffix}"));
        if !files.contains(&new) {
            continue;
        }
        let path = |relative: &Path| {
            relative
                .components()
                .map(|part| part.as_os_str().to_str())
                .collect::<Option<Vec<_>>>()
                .map(|parts| parts.join("/"))
                .with_context(|| format!("Non-UTF-8 comparison path {}", relative.display()))
        };
        pairs.push((
            path(old)?,
            path(&new)?,
            DocumentPair::Both(read(&root.join(old))?, read(&root.join(&new))?),
        ));
    }
    ensure!(
        !pairs.is_empty(),
        "No before and after pairs under {}",
        root.display()
    );
    Ok(SavedDiffView::from_pairs(pairs, hide_rename_references))
}

fn read(path: &Path) -> Result<SourceVersion> {
    fs::read(path)
        .map_err(crate::SourceViewError::from)
        .and_then(|bytes| SourceVersion::new(bytes, Representation::Raw).map_err(Into::into))
        .with_context(|| format!("Could not read comparison source {}", path.display()))
}
