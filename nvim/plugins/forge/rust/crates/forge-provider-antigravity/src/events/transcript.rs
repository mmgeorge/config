use serde::{Deserialize, de::IgnoredAny};
use std::io::{ErrorKind, SeekFrom};
use std::path::{Path, PathBuf};
use tokio::io::{AsyncBufReadExt, AsyncSeekExt, BufReader};

const REPLY_SEPARATOR: &str = "\n\n";

/// Read the CLI's native transcript without reloading its session or reconnecting tools.
pub(crate) struct TranscriptCursor {
    path: PathBuf,
    offset: u64,
}

#[derive(Default, Deserialize)]
#[serde(untagged)]
enum TranscriptContent {
    Text(String),
    #[default]
    Null,
    Other(IgnoredAny),
}

#[derive(Deserialize)]
struct TranscriptEntry<'line> {
    #[serde(rename = "type")]
    kind: &'line str,
    status: &'line str,
    #[serde(default)]
    content: TranscriptContent,
    tool_calls: Option<Vec<IgnoredAny>>,
}

/// Consecutive completed replies separated by user input, with no intervening tool activity.
#[derive(Default)]
pub(crate) struct TranscriptReplies {
    replies: Vec<String>,
    awaiting_reply: bool,
    trailing_error: bool,
    incomplete_record: bool,
}

/// The completed prefix and the remaining replies from one anonymous wire item.
pub(crate) struct TranscriptSplit {
    pub(crate) first: String,
    pub(crate) following: Vec<String>,
    pub(crate) last_completed: bool,
}

/// Locate the full transcript beside the abbreviated log reported to Antigravity hooks.
pub(crate) fn path(profile: &Path, session_id: &str) -> Option<PathBuf> {
    let id = uuid::Uuid::parse_str(session_id).ok()?;
    Some(
        profile
            .join("antigravity-cli/brain")
            .join(id.hyphenated().to_string())
            .join(".system_generated/logs/transcript_full.jsonl"),
    )
}

/// Follow a newly announced child only if it did not already have a transcript.
/// The durable CLI directory itself is a profile link. Reject further redirections.
pub(crate) async fn new_child_log(profile: &Path, session_id: &str) -> Option<PathBuf> {
    let id = uuid::Uuid::parse_str(session_id).ok()?;
    if id.hyphenated().to_string() != session_id {
        return None;
    }
    let root = tokio::fs::canonicalize(profile.join("antigravity-cli"))
        .await
        .ok()?;
    let directory = root.join("brain").join(session_id);
    if tokio::fs::try_exists(&directory).await.ok()? {
        return None;
    }
    Some(directory.join(".system_generated/logs/transcript_full.jsonl"))
}

/// Read a single complete answer after a native terminal event, without attaching to a worker.
pub(crate) async fn child_answer(path: PathBuf) -> Option<String> {
    if tokio::fs::canonicalize(&path).await.ok()? != path {
        return None;
    }
    let cursor = TranscriptCursor { path, offset: 0 };
    // A root reply can be matched against the wire by suffix. With no streamed
    // child reply, require one input and an unambiguous final response instead.
    let mut answer = None;
    let mut prompted = false;
    let complete = cursor
        .read_records(|entry| {
            if entry.status != "DONE" {
                return None;
            }
            let tools = entry.tool_calls.is_some_and(|calls| !calls.is_empty());
            match (entry.kind, entry.content, tools) {
                ("USER_INPUT", TranscriptContent::Text(_), false) if !prompted => prompted = true,
                ("USER_INPUT" | "ERROR_MESSAGE", _, _) => return None,
                ("SYSTEM_MESSAGE", _, false) => {}
                ("PLANNER_RESPONSE", TranscriptContent::Text(text), false) => {
                    if answer.is_some() || text.trim().is_empty() {
                        return None;
                    }
                    answer = Some(text);
                }
                // An intervening tool makes earlier prose commentary.
                _ => answer = None,
            }
            Some(())
        })
        .await?;
    complete.then_some(answer).flatten()
}

impl TranscriptCursor {
    /// Mark the native history visible before this invocation can publish its first input.
    pub(crate) async fn capture(path: &Path) -> Option<Self> {
        let offset = match tokio::fs::metadata(path).await {
            Ok(metadata) if metadata.is_file() => metadata.len(),
            Err(error) if error.kind() == ErrorKind::NotFound => 0,
            _ => return None,
        };
        Some(Self {
            path: path.into(),
            offset,
        })
    }

    /// Read complete appended records and record whether the final line is still being written.
    pub(crate) async fn replies(self) -> Option<TranscriptReplies> {
        let mut history = TranscriptReplies::default();
        let complete = self
            .read_records(|entry| {
                history.record(entry);
                Some(())
            })
            .await?;
        history.incomplete_record = !complete;
        Some(history)
    }

    /// Visit records from the initial input and report whether the last line was complete.
    async fn read_records(
        self,
        mut visit: impl FnMut(TranscriptEntry<'_>) -> Option<()>,
    ) -> Option<bool> {
        let mut file = tokio::fs::File::open(self.path).await.ok()?;
        if !file.metadata().await.ok()?.is_file() {
            return None;
        }
        file.seek(SeekFrom::Start(self.offset)).await.ok()?;
        let mut reader = BufReader::new(file);
        let mut line = Vec::new();
        let mut started = false;
        while reader.read_until(b'\n', &mut line).await.ok()? != 0 {
            if !line.ends_with(b"\n") {
                return started.then_some(false);
            }
            let entry: TranscriptEntry<'_> = serde_json::from_slice(&line).ok()?;
            if !started
                && !matches!(
                    entry,
                    TranscriptEntry {
                        kind: "USER_INPUT",
                        status: "DONE",
                        content: TranscriptContent::Text(_),
                        ..
                    }
                )
            {
                return None;
            }
            started = true;
            visit(entry)?;
            line.clear();
        }
        started.then_some(true)
    }
}

impl TranscriptReplies {
    /// Match complete reply bytes and retain any pending steer response as interrupted text.
    pub(crate) fn split(self, streamed: &str, interrupted: bool) -> Option<TranscriptSplit> {
        if !interrupted && (self.awaiting_reply || self.trailing_error) {
            return None;
        }
        if self.incomplete_record && !(interrupted && self.awaiting_reply) {
            return None;
        }
        let (index, partial) = match self.exact_suffix(streamed) {
            Some(index) => (index, ""),
            None if self.awaiting_reply => self.interrupted_suffix(streamed)?,
            None => return None,
        };
        let last_completed = !interrupted || (self.awaiting_reply && partial.is_empty());
        let mut matched = self.replies.into_iter().skip(index);
        Some(TranscriptSplit {
            first: matched.next()?,
            following: matched
                .chain((!partial.is_empty()).then(|| partial.to_owned()))
                .collect(),
            last_completed,
        })
    }

    /// Identify a suffix of the recorded replies that accounts for the complete wire item.
    fn exact_suffix(&self, streamed: &str) -> Option<usize> {
        // Bundled ACP puts two line feeds between adjacent native replies in its live stream.
        // Walk backward so an already-separate earlier reply is left alone.
        let mut remainder = streamed;
        for (index, reply) in self.replies.iter().enumerate().rev() {
            remainder = remainder.strip_suffix(reply)?;
            if remainder.is_empty() {
                return (index + 1 < self.replies.len() || self.awaiting_reply).then_some(index);
            }
            remainder = remainder.strip_suffix(REPLY_SEPARATOR)?;
        }
        None
    }

    /// Find a unique completed prefix before the pending user's interrupted response.
    fn interrupted_suffix<'wire>(&self, streamed: &'wire str) -> Option<(usize, &'wire str)> {
        let mut candidates = self.replies.iter().enumerate().filter_map(|(index, _)| {
            let partial = self.replies[index..]
                .iter()
                .try_fold(streamed, |wire, reply| {
                    wire.strip_prefix(reply)?.strip_prefix(REPLY_SEPARATOR)
                })?;
            Some((index, partial))
        });
        let candidate = candidates.next()?;
        // An earlier wire boundary may already have separated replies with identical prefixes.
        candidates.next().is_none().then_some(candidate)
    }

    /// Keep only the latest reply sequence whose input boundaries remain known.
    fn record(&mut self, entry: TranscriptEntry<'_>) {
        if self.trailing_error {
            *self = Self::default();
        }
        let has_tool_calls = entry.tool_calls.is_some_and(|calls| !calls.is_empty());
        match (entry.kind, entry.status, entry.content, has_tool_calls) {
            ("USER_INPUT", "DONE", TranscriptContent::Text(_), false) => {
                self.awaiting_reply = true;
            }
            ("PLANNER_RESPONSE", "DONE", TranscriptContent::Text(reply), false) => {
                if reply.is_empty() {
                    return;
                }
                if !self.awaiting_reply {
                    self.replies.clear();
                }
                self.replies.push(reply);
                self.awaiting_reply = false;
            }
            // The CLI appends a diagnostic after the interrupted response in the transcript.
            // Only the invocation's native interruption can explain this trailing record.
            ("ERROR_MESSAGE", "DONE", _, _) => self.trailing_error = true,
            // Resume can write an internal system reminder between the input and the reply.
            ("SYSTEM_MESSAGE", "DONE", _, false)
            | ("PLANNER_RESPONSE", "DONE", TranscriptContent::Null, false) => {}
            _ => *self = Self::default(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::session_fixture_test::transcript_line;
    use std::io::Write;

    /// The root splitter can start over at an input boundary. A child replay must
    /// never assign an answer from a later prompt to the original launch.
    #[tokio::test]
    async fn native_child_rejects_ambiguous_transcript_suffixes() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory
            .path()
            .canonicalize()
            .unwrap()
            .join("transcript.jsonl");
        let prompt = transcript_line("USER_INPUT", "Choose a stone");
        let answer = transcript_line("PLANNER_RESPONSE", "jade");
        for middle in [
            transcript_line("USER_INPUT", "Choose another stone"),
            transcript_line("ERROR_MESSAGE", "catalog offline"),
            transcript_line("PLANNER_RESPONSE", "agate"),
        ] {
            std::fs::write(&path, format!("{prompt}\n{middle}\n{answer}\n")).unwrap();
            assert_eq!(child_answer(path.clone()).await, None);
        }
    }

    /// A cursor excludes prior invocations and preserves a trailing prefix without a known boundary.
    #[tokio::test]
    async fn transcript_uses_only_complete_records_after_the_cursor() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("transcript.jsonl");
        std::fs::write(
            &path,
            format!("{}\n", transcript_line("PLANNER_RESPONSE", "stale")),
        )
        .unwrap();
        let cursor = TranscriptCursor::capture(&path).await.unwrap();
        let mut file = std::fs::OpenOptions::new()
            .append(true)
            .open(&path)
            .unwrap();
        for (kind, content) in [("USER_INPUT", "new"), ("PLANNER_RESPONSE", "reply")] {
            writeln!(file, "{}", transcript_line(kind, content)).unwrap();
        }
        assert!(
            cursor
                .replies()
                .await
                .unwrap()
                .split("stale\n\nreply", false)
                .is_none()
        );

        let cursor = TranscriptCursor::capture(&path).await.unwrap();
        let torn = transcript_line("USER_INPUT", "next");
        file.write_all(&torn.as_bytes()[..torn.len() - 1]).unwrap();
        assert!(cursor.replies().await.is_none());
    }

    /// A torn final line can establish no boundary, even when it ends inside a UTF-8 character.
    #[tokio::test]
    async fn interrupted_split_keeps_the_completed_prefix_before_torn_utf8() {
        let directory = tempfile::tempdir().unwrap();
        let path = directory.path().join("transcript_full.jsonl");
        let completed_cursor = TranscriptCursor::capture(&path).await.unwrap();
        let interrupted_cursor = TranscriptCursor::capture(&path).await.unwrap();
        let mut file = std::fs::File::create(&path).unwrap();
        for (kind, content) in [
            ("USER_INPUT", "original"),
            ("PLANNER_RESPONSE", "完了"),
            ("USER_INPUT", "steer"),
        ] {
            write!(file, "{}\r\n", transcript_line(kind, content)).unwrap();
        }
        let torn = transcript_line("PLANNER_RESPONSE", "継続");
        let end = torn.find('継').unwrap() + 2;
        file.write_all(&torn.as_bytes()[..end]).unwrap();
        let streamed = "完了\n\n継続\n\n…";
        assert!(
            completed_cursor
                .replies()
                .await
                .unwrap()
                .split(streamed, false)
                .is_none()
        );
        let split = interrupted_cursor
            .replies()
            .await
            .unwrap()
            .split(streamed, true)
            .unwrap();
        assert_eq!(split.first, "完了");
        assert_eq!(split.following, ["継続\n\n…"]);
        assert!(!split.last_completed);
    }

    /// Several alternating steers can split the current wire item even if an earlier item is separate.
    #[test]
    fn exact_split_keeps_each_reply_in_a_multi_steer_suffix() {
        let replies = TranscriptReplies {
            replies: ["separate", "first", "second", "third"]
                .map(String::from)
                .to_vec(),
            ..Default::default()
        };
        let split = replies.split("first\n\nsecond\n\nthird", false).unwrap();
        assert_eq!(split.first, "first");
        assert_eq!(split.following, ["second", "third"]);
        assert!(split.last_completed);
    }

    /// Repeated reply text cannot identify where a wire item's unrecorded suffix begins.
    #[test]
    fn interrupted_split_leaves_an_ambiguous_prefix_intact() {
        let replies = TranscriptReplies {
            replies: vec!["same".into(), "same".into()],
            awaiting_reply: true,
            ..Default::default()
        };
        assert!(replies.split("same\n\nsame\n\npartial", true).is_none());
    }
}
