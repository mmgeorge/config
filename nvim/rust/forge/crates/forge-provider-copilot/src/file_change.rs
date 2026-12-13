use std::fs::OpenOptions;
use std::io::Read;
use std::path::{Path, PathBuf};

use anyhow::{Context, Result, ensure};
use forge_diff::{display::RowKind, patch::UnifiedPatch};
use forge_provider_api::change::{ProviderChangeKind, ProviderChangeSet, ProviderFileChange};

/// Own the temp directory shared by a Copilot process and its file-change decoder.
pub(super) struct SpillDirectory {
    root: PathBuf,
    _directory: tempfile::TempDir,
}

impl SpillDirectory {
    /// Create a private directory with an absolute path for the CLI's temp environment.
    pub(super) fn new() -> std::io::Result<Self> {
        let mut builder = tempfile::Builder::new();
        builder.prefix("forge-copilot-");
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            builder.permissions(std::fs::Permissions::from_mode(0o700));
        }
        let directory = builder.tempdir()?;
        let root = dunce::canonicalize(directory.path())?;
        Ok(Self {
            root,
            _directory: directory,
        })
    }

    /// Set only the child-process variables used by the CLI to locate its temporary directory.
    pub(super) fn environment(&self) -> impl Iterator<Item = (&'static str, &Path)> {
        let names: &[&str] = if cfg!(windows) {
            &["TEMP", "TMP"]
        } else {
            &["TMPDIR"]
        };
        names.iter().copied().map(|name| (name, self.path()))
    }

    /// Get the directory path passed to the CLI.
    pub(super) fn path(&self) -> &Path {
        &self.root
    }

    /// Resolve only a Copilot spill basename directly under this runtime's directory.
    fn spill_path(&self, reported: &Path) -> Result<PathBuf> {
        ensure!(
            reported.parent() == Some(self.path()),
            "Copilot spill is outside its runtime directory"
        );
        let name = reported
            .file_name()
            .and_then(|name| name.to_str())
            .context("Copilot spill is missing its filename")?;
        let (timestamp, id) = name
            .strip_suffix(".txt")
            .and_then(|name| name.split_once("-copilot-tool-output-"))
            .context("invalid Copilot spill filename")?;
        ensure!(
            !timestamp.is_empty()
                && timestamp.bytes().all(|byte| byte.is_ascii_digit())
                && id.len() == 32
                && id.bytes().all(|byte| byte.is_ascii_hexdigit()),
            "invalid Copilot spill filename"
        );
        Ok(self.root.join(name))
    }
}

/// Read a regular spill file without following its final path component through a link.
fn read_spill(path: &Path) -> Result<String> {
    let mut options = OpenOptions::new();
    options.read(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        // A FIFO can block open before it can be rejected by the handle's metadata.
        options.custom_flags(libc::O_NOFOLLOW | libc::O_NONBLOCK);
    }
    #[cfg(windows)]
    {
        use std::os::windows::fs::OpenOptionsExt;
        use windows::Win32::Storage::FileSystem::FILE_FLAG_OPEN_REPARSE_POINT;
        options.custom_flags(FILE_FLAG_OPEN_REPARSE_POINT.0);
    }
    let file = options.open(path)?;
    let metadata = file.metadata()?;
    ensure!(metadata.is_file(), "Copilot spill is not a regular file");
    #[cfg(unix)]
    {
        use std::os::unix::fs::MetadataExt;
        ensure!(metadata.nlink() == 1, "Copilot spill is a hard link");
    }
    #[cfg(windows)]
    {
        use std::os::windows::fs::MetadataExt;
        use windows::Win32::Storage::FileSystem::FILE_ATTRIBUTE_REPARSE_POINT;
        ensure!(
            metadata.file_attributes() & FILE_ATTRIBUTE_REPARSE_POINT.0 == 0,
            "Copilot spill is a reparse point"
        );
    }
    let length = metadata.len();
    let mut text = String::new();
    let bytes_read = file
        .take(length.saturating_add(1))
        .read_to_string(&mut text)?;
    ensure!(
        u64::try_from(bytes_read)? == length,
        "Copilot spill changed size during read"
    );
    Ok(text)
}

/// Normalize a file-tool result, recovering its full diff if Copilot spilled the preview.
pub(super) async fn from_result(
    output: &str,
    workspace: &str,
    spill_directory: Option<&SpillDirectory>,
) -> Result<ProviderChangeSet> {
    let Some((preview, footer)) = output
        .trim_end()
        .rsplit_once("\n\n[Truncated — full output (")
    else {
        return from_output(output, workspace);
    };
    let Some((_, reported)) = footer
        .strip_suffix(']')
        .and_then(|footer| footer.split_once(") temporarily saved to "))
    else {
        return from_output(output, workspace);
    };
    ensure!(
        is_diff(preview.trim_start()),
        "Copilot spill preview is not a diff"
    );
    let spill_path = spill_directory
        .context("Copilot runtime has no private spill directory")?
        .spill_path(Path::new(reported))?;
    let output = tokio::task::spawn_blocking(move || read_spill(&spill_path)).await??;
    let output = strip_ansi_escapes::strip_str(output);
    ensure!(
        output.starts_with(preview) && output.len() > preview.len(),
        "Copilot spill does not match the truncated preview"
    );
    from_output(&output, workspace)
}

/// Validate the prefix Copilot uses for a textual patch.
fn is_diff(source: &str) -> bool {
    source.starts_with("diff --git ") || source.starts_with("--- ")
}

/// Load reported file changes from native tool output without reading workspace files.
fn from_output(output: &str, workspace: &str) -> Result<ProviderChangeSet> {
    let source = output.trim_start();
    if !is_diff(source) {
        return Ok(ProviderChangeSet::default());
    }
    // Copilot uses "create file mode" where Git uses "new file mode".
    // Hunk rows retain their diff prefix and must not be rewritten.
    let normalized;
    let source = if source
        .lines()
        .any(|line| line.starts_with("create file mode "))
    {
        normalized = source
            .split_inclusive('\n')
            .map(|line| {
                line.strip_prefix("create file mode ")
                    .map_or_else(|| line.to_owned(), |mode| format!("new file mode {mode}"))
            })
            .collect::<String>();
        normalized.as_str()
    } else {
        source
    };
    let patch = UnifiedPatch::parse(source).context("decode file-tool result diff")?;
    let file = patch
        .file
        .into_iter()
        .map(|file| {
            // Copilot prefixes its null-device marker as a/dev/null or b/dev/null.
            // Decode it before a real workspace path can become relative dev/null.
            let old_path = file
                .old_path
                .as_deref()
                .filter(|path| *path != "dev/null")
                .map(|path| relative_path(path, workspace));
            let new_path = file
                .new_path
                .as_deref()
                .filter(|path| *path != "dev/null")
                .map(|path| relative_path(path, workspace));
            let path = old_path
                .as_ref()
                .or(new_path.as_ref())
                .context("Copilot file diff has no source path")?
                .clone();
            ensure!(
                file.hunk.iter().all(|hunk| {
                    (old_path.is_some() || hunk.old_lines.is_empty())
                        && (new_path.is_some() || hunk.new_lines.is_empty())
                }),
                "Copilot file diff has source rows for an absent file"
            );
            let kind = match (&old_path, &new_path) {
                (None, _) => ProviderChangeKind::Add,
                (_, None) => ProviderChangeKind::Delete,
                (Some(old), Some(new)) if old != new => ProviderChangeKind::Move,
                _ => ProviderChangeKind::Update,
            };
            let mut hunks = file.hunk;
            // Copilot splits created content on newlines and reports the empty remainder after
            // the final newline as one more added row, which would count a line the file does
            // not have. A sole row stays because a hunk cannot be empty.
            if old_path.is_none()
                && let Some(last) = hunks.last_mut()
                && last.row.len() > 1
                && last.row.last().is_some_and(|row| {
                    row.kind() == RowKind::Added && row.text.is_empty() && !row.no_newline
                })
            {
                let (old_range, trailing) = last
                    .header
                    .strip_prefix("@@ ")
                    .and_then(|ranges| ranges.split_once(" @@"))
                    .and_then(|(ranges, trailing)| {
                        Some((ranges.split_once(' ')?.0.to_owned(), trailing.to_owned()))
                    })
                    .context("Copilot file diff has an unreadable hunk header")?;
                last.row.pop();
                last.new_lines.end -= 1;
                last.header = format!(
                    "@@ {old_range} +{},{} @@{trailing}",
                    last.new_lines.start + 1,
                    last.new_lines.len()
                )
                .into();
            }
            let mut diff = String::new();
            for hunk in hunks {
                diff.push_str(&hunk.header);
                diff.push('\n');
                for row in hunk.row {
                    diff.push(match row.kind() {
                        RowKind::Added => '+',
                        RowKind::Removed => '-',
                        RowKind::Context => ' ',
                    });
                    diff.push_str(row.text);
                    diff.push('\n');
                    if row.no_newline {
                        diff.push_str("\\ No newline at end of file\n");
                    }
                }
            }
            Ok(ProviderFileChange {
                path,
                move_path: if kind == ProviderChangeKind::Move {
                    new_path
                } else {
                    None
                },
                kind,
                diff,
            })
        })
        .collect::<Result<Vec<_>>>()?;
    Ok(ProviderChangeSet::from(file))
}

/// Report a changed path relative to the workspace when inside it, with `/` separators.
fn relative_path(path: &str, workspace: &str) -> String {
    forge_provider_runtime::tool_display::workspace_relative(path, workspace)
        .unwrap_or_else(|| path.replace('\\', "/"))
}

#[cfg(test)]
mod tests {
    use super::*;

    const SPILL_FILENAME: &str =
        "1796081576645-copilot-tool-output-1495a57056aa48fdb64052c7fd79f082.txt";
    const DIFF_PREVIEW: &str =
        "diff --git a/notes.txt b/notes.txt\n--- a/notes.txt\n+++ b/notes.txt\n@@ -0,0 +1 @@";

    /// Add Copilot's truncation footer to the captured diff prefix.
    fn preview_with_spill(path: &Path) -> String {
        format!(
            "{DIFF_PREVIEW}\n\n[Truncated — full output (0.1 KB) temporarily saved to {}]",
            path.display()
        )
    }

    /// Reject a valid diff that did not come from this runtime's spill directory.
    #[tokio::test]
    async fn rejects_external_spill_path() -> Result<()> {
        let directory = SpillDirectory::new()?;
        let other_directory = SpillDirectory::new()?;
        let path = other_directory.path().join(SPILL_FILENAME);
        std::fs::write(&path, format!("{DIFF_PREVIEW}\n+outside\n"))?;
        let error = from_result(&preview_with_spill(&path), "", Some(&directory))
            .await
            .unwrap_err();
        assert_eq!(
            error.to_string(),
            "Copilot spill is outside its runtime directory"
        );
        Ok(())
    }

    /// Reject a spill from a different diff even when the file is in the runtime directory.
    #[tokio::test]
    async fn rejects_mismatched_spill_preview() -> Result<()> {
        let directory = SpillDirectory::new()?;
        let path = directory.path().join(SPILL_FILENAME);
        std::fs::write(
            &path,
            format!("{}\n+unrelated\n", DIFF_PREVIEW.replace("notes", "other")),
        )?;
        let error = from_result(&preview_with_spill(&path), "", Some(&directory))
            .await
            .unwrap_err();
        assert_eq!(
            error.to_string(),
            "Copilot spill does not match the truncated preview"
        );
        Ok(())
    }

    /// Reject links with otherwise valid spill names and contents.
    #[cfg(unix)]
    #[tokio::test]
    async fn rejects_linked_spill_file() -> Result<()> {
        let directory = SpillDirectory::new()?;
        let other_directory = SpillDirectory::new()?;
        let original = other_directory.path().join("original.txt");
        std::fs::write(&original, format!("{DIFF_PREVIEW}\n+outside\n"))?;
        let path = directory.path().join(SPILL_FILENAME);
        std::os::unix::fs::symlink(&original, &path)?;
        let error = from_result(&preview_with_spill(&path), "", Some(&directory))
            .await
            .unwrap_err();
        assert_eq!(
            error
                .downcast_ref::<std::io::Error>()
                .and_then(std::io::Error::raw_os_error),
            Some(libc::ELOOP)
        );
        std::fs::remove_file(&path)?;
        std::fs::hard_link(&original, &path)?;
        let error = from_result(&preview_with_spill(&path), "", Some(&directory))
            .await
            .unwrap_err();
        assert_eq!(error.to_string(), "Copilot spill is a hard link");
        Ok(())
    }

    /// Copilot splits created content on newlines, so content ending in a newline reports one
    /// empty row more than the file has lines.
    #[test]
    fn created_file_omits_the_empty_row_after_its_final_newline() -> Result<()> {
        let workspace = "C:/work/project";
        let output = "\ndiff --git a/C:/work/project/notes/wave.txt b/C:/work/project/notes/wave.txt\ncreate file mode 100644\nindex 0000000..0000000\n--- a/dev/null\n+++ b/C:/work/project/notes/wave.txt\n@@ -1,0 +1,4 @@\n+wave\n+\n+crest\n+\n\n";
        let changes = from_output(output, workspace)?;
        assert_eq!(changes.files().len(), 1);
        let created = &changes.files()[0];
        assert_eq!(created.kind, ProviderChangeKind::Add);
        assert_eq!(created.path, "notes/wave.txt");
        assert_eq!(created.diff, "@@ -1,0 +1,3 @@\n+wave\n+\n+crest\n");
        Ok(())
    }

    /// An existing file's final empty added row is a real blank line, and a created file's only
    /// row is the whole hunk, so neither is removed.
    #[test]
    fn final_empty_rows_outside_multirow_creations_are_preserved() -> Result<()> {
        let updated = "diff --git a/notes/wave.txt b/notes/wave.txt\n--- a/notes/wave.txt\n+++ b/notes/wave.txt\n@@ -1,1 +1,3 @@\n wave\n+crest\n+\n";
        let changes = from_output(updated, "")?;
        assert_eq!(changes.files()[0].kind, ProviderChangeKind::Update);
        assert_eq!(
            changes.files()[0].diff,
            "@@ -1,1 +1,3 @@\n wave\n+crest\n+\n"
        );

        let empty = "diff --git a/notes/empty.txt b/notes/empty.txt\ncreate file mode 100644\n--- a/dev/null\n+++ b/notes/empty.txt\n@@ -1,0 +1,1 @@\n+\n";
        let changes = from_output(empty, "")?;
        assert_eq!(changes.files()[0].kind, ProviderChangeKind::Add);
        assert_eq!(changes.files()[0].diff, "@@ -1,0 +1,1 @@\n+\n");
        Ok(())
    }
}
