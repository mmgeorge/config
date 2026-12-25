use crate::error::{Context, Result, bail, ensure};
use std::collections::HashSet;

use crate::RepositoryPath;

mod analysis;
mod collect;
mod count_cache;
mod stats;
pub use analysis::PreparedAnalysis;
pub use collect::{
    HeadState, IndexFileStamp, IndexStamp, MetadataStamp, PathSnapshot, WorktreeStamp, read_worktree_stamp,
};
pub(crate) use collect::{
    SettlementScope, collect_affected, collect_status, metadata_stamp,
    read_head, read_index_stamp, read_path_stamps,
};
pub(crate) use count_cache::LineStatsCache;
pub(crate) use stats::collect as collect_line_stats;

/// Reports the bounded filesystem and Git phases used to collect a repository snapshot.
#[derive(Clone, Debug, Default, serde::Serialize)]
pub struct SnapshotTiming {
    pub queue_wait_ms: u128,
    pub head_and_index_ms: u128,
    pub initial_status_ms: u128,
    pub initial_metadata_ms: u128,
    pub verification_status_ms: u128,
    pub line_stats_ms: u128,
    #[serde(flatten)]
    pub line_stats_detail: LineStatsTiming,
    pub verification_metadata_ms: u128,
    pub identity_verification_ms: u128,
    pub collection_total_ms: u128,
    pub retry_ms: u128,
    pub retry_reason: Option<String>,
    pub overall_ms: u128,
    pub attempt_count: usize,
}

/// Aggregates line-statistics work without retaining paths or file contents.
#[derive(Clone, Debug, Default, serde::Serialize)]
pub struct LineStatsTiming {
    #[serde(rename = "line_stats_skipped")]
    pub skipped: bool,
    #[serde(rename = "line_stats_eligible_pairs")]
    pub eligible_pairs: usize,
    #[serde(rename = "line_stats_skipped_pairs")]
    pub skipped_pairs: usize,
    #[serde(rename = "line_stats_preparation_us")]
    pub conversion_setup_us: u128,
    #[serde(rename = "line_stats_verification_us")]
    pub verification_us: u128,
    #[serde(rename = "line_stats_source_reads")]
    pub source_reads: usize,
    #[serde(rename = "line_stats_fast_count_pairs")]
    pub fast_count_pairs: usize,
    #[serde(rename = "line_stats_cache_hits")]
    pub cache_hits: usize,
    #[serde(rename = "line_stats_count_cache_hits")]
    pub count_cache_hits: usize,
    #[serde(rename = "line_stats_count_metadata_us")]
    pub count_metadata_us: u128,
    #[serde(rename = "line_stats_cache_retained")]
    pub cache_retained: usize,
    #[serde(rename = "line_stats_cache_skipped")]
    pub cache_skipped: usize,
    #[serde(rename = "line_stats_retained_entries")]
    pub retained_entries: usize,
    #[serde(rename = "line_stats_retained_source_bytes")]
    pub retained_source_bytes: usize,
    #[serde(rename = "line_stats_retained_result_bytes")]
    pub retained_result_bytes: usize,
    #[serde(rename = "line_stats_staged_source_us")]
    pub staged_source_us: u128,
    #[serde(rename = "line_stats_worktree_source_us")]
    pub worktree_source_us: u128,
    #[serde(rename = "line_stats_diff_us")]
    pub diff_us: u128,
    #[serde(rename = "line_stats_compared_pairs")]
    pub compared_pairs: usize,
    #[serde(rename = "line_stats_unchanged_side_pairs")]
    pub unchanged_side_pairs: usize,
    #[serde(rename = "line_stats_source_bytes")]
    pub source_bytes: usize,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ChangeKind {
    Unchanged,
    Modified,
    TypeChanged,
    Added,
    Deleted,
    Renamed,
    Copied,
    Unmerged,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum LineStats {
    Unknown,
    Lfs,
    Exact { added: u64, deleted: u64 },
}

/// Identify the canonical worktree content used to count a header.
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct WorktreeLineCount {
    pub statistics: LineStats,
    /// A null object identifies a missing worktree file.
    pub blob: gix::ObjectId,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub enum ContentClassification {
    Unknown,
    Text,
    Binary,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct ObjectState {
    pub mode: u32,
    pub object: gix::ObjectId,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Relocation {
    pub kind: ChangeKind,
    pub origin: RepositoryPath,
    pub similarity: u8,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub enum PathState {
    Tracked {
        head: ObjectState,
        index: ObjectState,
        relocation: Option<Relocation>,
    },
    Conflict {
        base: ObjectState,
        ours: ObjectState,
        theirs: ObjectState,
    },
    Untracked,
    Ignored,
}

#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct SubmoduleState {
    pub commit_changed: bool,
    pub tracked_changed: bool,
    pub untracked_changed: bool,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct PathRecord {
    pub path: RepositoryPath,
    pub staged: ChangeKind,
    pub unstaged: ChangeKind,
    pub worktree_mode: Option<u32>,
    pub submodule: Option<SubmoduleState>,
    pub state: PathState,
    pub staged_stats: LineStats,
    pub unstaged_stats: LineStats,
    pub content: ContentClassification,
}

impl PathRecord {
    /// Visit both attribute paths when a comparison spans a rename or copy.
    pub fn source_paths(&self) -> impl Iterator<Item = &RepositoryPath> {
        let origin = match &self.state {
            PathState::Tracked {
                relocation: Some(relocation),
                ..
            } => Some(&relocation.origin),
            _ => None,
        };
        std::iter::once(&self.path).chain(origin)
    }

    /// Includes a rename's removed origin, while a copy leaves its origin unaffected.
    pub fn affects(&self, path: &RepositoryPath) -> bool {
        self.path == *path
            || matches!(&self.state, PathState::Tracked {
                relocation: Some(relocation), ..
            } if relocation.kind == ChangeKind::Renamed && relocation.origin == *path)
    }
}

/// Names an untracked or ignored entry as Git lists it in status and `ls-files --others`.
///
/// Git reports a directory it treats as one unit with a trailing slash: an untracked nested
/// repository it does not descend into, or a directory collapsed by the untracked or ignored
/// mode. The record names the directory itself, matching the gix status reader.
pub fn directory_entry_path(raw: &[u8]) -> Result<RepositoryPath> {
    RepositoryPath::new(raw.strip_suffix(b"/").unwrap_or(raw).to_vec())
}

/// Parses NUL-delimited status metadata without decoding repository path bytes as text.
///
/// Reject malformed or truncated records without restricting complete inventory size.
/// Unknown headers are ignored. No partial result escapes after a parse failure.
/// Returned statistics and content classifications remain unknown until content analysis.
pub fn parse_porcelain_v2(input: &[u8], hash: gix::hash::Kind) -> Result<Vec<PathRecord>> {
    if input.is_empty() {
        return Ok(Vec::new());
    }
    ensure!(input.last() == Some(&0), "status is not NUL terminated");
    let mut record = Vec::new();
    let mut seen = HashSet::new();
    let mut segment = input[..input.len() - 1].split(|byte| *byte == 0);
    while let Some(entry) = segment.next() {
        if entry.starts_with(b"# ") {
            continue;
        }
        ensure!(
            entry.len() >= 3 && entry[1] == b' ',
            "invalid status record"
        );
        let kind = entry[0];
        if matches!(kind, b'?' | b'!') {
            ensure!(seen.insert(&entry[2..]), "duplicate status path");
            record.push(PathRecord {
                path: directory_entry_path(&entry[2..])?,
                staged: ChangeKind::Unchanged,
                unstaged: ChangeKind::Unchanged,
                worktree_mode: None,
                submodule: None,
                state: if kind == b'?' {
                    PathState::Untracked
                } else {
                    PathState::Ignored
                },
                staged_stats: LineStats::Unknown,
                unstaged_stats: LineStats::Unknown,
                content: ContentClassification::Unknown,
            });
            continue;
        }
        let field_count = match kind {
            b'1' => 8,
            b'2' => 9,
            b'u' => 10,
            _ => bail!("unsupported status record type"),
        };
        let field = entry[2..]
            .splitn(field_count, |byte| *byte == b' ')
            .collect::<Vec<_>>();
        ensure!(field.len() == field_count, "missing status fields");
        ensure!(seen.insert(field[field_count - 1]), "duplicate status path");
        ensure!(field[0].len() == 2, "invalid status change pair");
        let staged = change_kind(field[0][0])?;
        let unstaged = change_kind(field[0][1])?;
        let submodule = submodule_state(field[1])?;
        let (state, worktree_mode) = if kind == b'u' {
            ensure!(
                matches!(
                    field[0],
                    b"DD" | b"AU" | b"UD" | b"UA" | b"DU" | b"AA" | b"UU"
                ),
                "invalid conflict pair"
            );
            (
                PathState::Conflict {
                    base: parse_object_state(field[2], field[6], hash)?,
                    ours: parse_object_state(field[3], field[7], hash)?,
                    theirs: parse_object_state(field[4], field[8], hash)?,
                },
                parse_mode(field[5])?,
            )
        } else {
            ensure!(
                staged != ChangeKind::Unmerged && unstaged != ChangeKind::Unmerged,
                "conflict requires unmerged record"
            );
            let relocation = if kind == b'2' {
                let score = field[7];
                ensure!(
                    score.len() >= 2 && matches!(score[0], b'R' | b'C'),
                    "invalid relocation score"
                );
                ensure!(
                    score[1..].iter().all(u8::is_ascii_digit),
                    "invalid similarity percentage"
                );
                let similarity = std::str::from_utf8(&score[1..])?.parse::<u8>()?;
                ensure!(similarity <= 100, "similarity exceeds 100");
                let relocation_kind = change_kind(score[0])?;
                ensure!(
                    staged == relocation_kind || unstaged == relocation_kind,
                    "relocation does not match change pair"
                );
                Some(Relocation {
                    kind: relocation_kind,
                    origin: RepositoryPath::new(
                        segment
                            .next()
                            .context("missing relocation origin")?
                            .to_vec(),
                    )?,
                    similarity,
                })
            } else {
                ensure!(
                    !matches!(staged, ChangeKind::Renamed | ChangeKind::Copied)
                        && !matches!(unstaged, ChangeKind::Renamed | ChangeKind::Copied),
                    "relocation requires origin record"
                );
                None
            };
            (
                PathState::Tracked {
                    head: parse_object_state(field[2], field[5], hash)?,
                    index: parse_object_state(field[3], field[6], hash)?,
                    relocation,
                },
                parse_mode(field[4])?,
            )
        };
        record.push(PathRecord {
            path: RepositoryPath::new(field[field_count - 1].to_vec())?,
            staged,
            unstaged,
            worktree_mode: Some(worktree_mode),
            submodule,
            state,
            staged_stats: LineStats::Unknown,
            unstaged_stats: LineStats::Unknown,
            content: ContentClassification::Unknown,
        });
    }
    Ok(record)
}

fn change_kind(value: u8) -> Result<ChangeKind> {
    Ok(match value {
        b'.' => ChangeKind::Unchanged,
        b'M' => ChangeKind::Modified,
        b'T' => ChangeKind::TypeChanged,
        b'A' => ChangeKind::Added,
        b'D' => ChangeKind::Deleted,
        b'R' => ChangeKind::Renamed,
        b'C' => ChangeKind::Copied,
        b'U' => ChangeKind::Unmerged,
        _ => bail!("unsupported status change kind"),
    })
}

fn parse_mode(value: &[u8]) -> Result<u32> {
    ensure!(
        value.len() == 6 && value.iter().all(|byte| matches!(byte, b'0'..=b'7')),
        "invalid Git file mode"
    );
    Ok(u32::from_str_radix(std::str::from_utf8(value)?, 8)?)
}

pub(crate) fn parse_object_state(
    mode_value: &[u8],
    object: &[u8],
    hash: gix::hash::Kind,
) -> Result<ObjectState> {
    let object = gix::ObjectId::from_hex(object)?;
    ensure!(object.kind() == hash, "Git object hash kind mismatch");
    Ok(ObjectState {
        mode: parse_mode(mode_value)?,
        object,
    })
}

fn submodule_state(value: &[u8]) -> Result<Option<SubmoduleState>> {
    if value == b"N..." {
        return Ok(None);
    }
    ensure!(
        value.len() == 4
            && value[0] == b'S'
            && matches!(value[1], b'.' | b'C')
            && matches!(value[2], b'.' | b'M')
            && matches!(value[3], b'.' | b'U'),
        "invalid submodule state"
    );
    Ok(Some(SubmoduleState {
        commit_changed: value[1] == b'C',
        tracked_changed: value[2] == b'M',
        untracked_changed: value[3] == b'U',
    }))
}
