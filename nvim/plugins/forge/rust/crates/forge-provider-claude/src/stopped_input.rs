//! Journal an interrupted Claude invocation and verify repair against its persisted branch.

use forge_provider_api::{
    InvocationScope, ProviderError, ProviderOperationError, ProviderErrorKind, ProviderOperation,
};
use serde::{Deserialize, Serialize};
use std::collections::{HashMap, HashSet};
use std::fs::File;
use std::io::{BufRead, BufReader, Write};
use std::path::{Path, PathBuf};
use uuid::Uuid;

/// Classify persisted repair journal failures and transcript proof failures.
#[derive(Debug, thiserror::Error)]
pub(super) enum StoppedInputError {
    #[error(transparent)]
    Io(#[from] std::io::Error),
    #[error(transparent)]
    Json(#[from] serde_json::Error),
    #[error(transparent)]
    Persist(#[from] tempfile::PersistError),
    #[error(transparent)]
    Uuid(#[from] uuid::Error),
    #[error(transparent)]
    Join(#[from] tokio::task::JoinError),
    #[error("Claude transcript is missing")]
    MissingTranscript,
    #[error("duplicate Claude transcript")]
    DuplicateTranscript,
    #[error("cycle in Claude transcript")]
    TranscriptCycle,
    #[error("missing Claude transcript parent")]
    MissingParent,
    #[error("later Claude input prevents repair")]
    LaterInput,
    #[error("retained Claude boundary is missing")]
    MissingRetainedBoundary,
    #[error("Claude cut crosses the retained boundary")]
    CutCrossesRetainedBoundary,
    #[error("unanswered Claude input lacks a verified cut")]
    UnverifiedCut,
    #[error("Claude branch changed without confirming repair")]
    UnconfirmedBranchChange,
    #[error("Claude refused stopped-input repair: {0}")]
    RepairRefused(String),
    #[error("Claude changed the pending repair boundary")]
    RepairBoundaryChanged,
    #[error("Claude did not save the repaired branch")]
    RepairedBranchNotSaved,
}

#[derive(Clone)]
pub(super) struct StoppedInputRepair {
    record: PathBuf,
    projects: PathBuf,
    session: Uuid,
}

#[derive(Serialize, Deserialize)]
pub(super) struct RepairIntent {
    pub(super) scope: InvocationScope,
    pub(super) inputs: Vec<Uuid>,
    pub(super) retained: Option<Uuid>,
    pub(super) unanswered: bool,
}

pub(super) enum RepairStatus {
    Clean,
    Cut { target: Uuid, last_input: Uuid },
}

#[derive(Deserialize)]
#[serde(rename_all = "camelCase")]
struct Entry {
    #[serde(rename = "type")]
    kind: String,
    uuid: Option<Uuid>,
    parent_uuid: Option<Uuid>,
    leaf_uuid: Option<Uuid>,
    cut_uuid: Option<Uuid>,
    #[serde(default)]
    rewound: bool,
    #[serde(default)]
    is_sidechain: bool,
    #[serde(default, deserialize_with = "crate::transport::wire::optional_field")]
    message: Option<Message>,
    #[serde(default, deserialize_with = "crate::transport::wire::optional_field")]
    attachment: Option<Attachment>,
}

impl Entry {
    /// Get the command a mid-turn `queued_command` attachment absorbed into the running step.
    ///
    /// The CLI records a steer it reads between model steps this way, not as its own user entry.
    fn absorbed_command(&self) -> Option<Uuid> {
        let Attachment::QueuedCommand { source_uuid } = self.attachment.as_ref()?;
        Some(*source_uuid)
    }
}

#[derive(Deserialize)]
#[serde(tag = "type", rename_all = "snake_case")]
enum Attachment {
    QueuedCommand { source_uuid: Uuid },
}

#[derive(Deserialize)]
struct Message {
    content: Content,
}

#[derive(Deserialize)]
#[serde(untagged)]
enum Content {
    Text(String),
    Blocks([crate::transport::wire::content::TextBlock; 1]),
}

struct TranscriptBranch {
    entries: HashMap<Uuid, Entry>,
    /// Main-branch IDs in leaf-to-root order.
    chain: Vec<Uuid>,
    seen: HashSet<Uuid>,
    cut: Option<Uuid>,
}

impl StoppedInputRepair {
    /// Locate the versioned journal and the CLI transcript for one native thread.
    pub(super) fn new(root: &Path, projects: PathBuf, session: &str) -> Option<Self> {
        let session = Uuid::parse_str(session).ok()?;
        Some(Self {
            record: root.join("claude-repair").join(format!("{session}.json")),
            projects,
            session,
        })
    }

    /// Persist stop intent before the CLI receives its interrupt.
    pub(super) fn save(&self, intent: &RepairIntent) -> Result<(), StoppedInputError> {
        let parent = self
            .record
            .parent()
            .expect("repair journal has a directory");
        std::fs::create_dir_all(parent)?;
        let mut temporary = tempfile::NamedTempFile::new_in(parent)?;
        serde_json::to_writer(temporary.as_file_mut(), intent)?;
        temporary.as_file_mut().flush()?;
        temporary.as_file().sync_all()?;
        temporary.persist(&self.record)?;
        Ok(())
    }

    /// Read pending work and retain malformed records for diagnosis.
    pub(super) fn load(&self) -> Result<Option<RepairIntent>, StoppedInputError> {
        match std::fs::File::open(&self.record) {
            Ok(file) => Ok(Some(serde_json::from_reader(file)?)),
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(None),
            Err(error) => Err(error.into()),
        }
    }

    /// Retire a repair after proving its saved effect.
    pub(super) fn clear(&self) -> Result<(), StoppedInputError> {
        match std::fs::remove_file(&self.record) {
            Ok(()) => Ok(()),
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(()),
            Err(error) => Err(error.into()),
        }
    }

    /// Inspect the persisted branch without treating an absent live target as a successful cut.
    pub(super) fn status(&self, intent: &RepairIntent) -> Result<RepairStatus, StoppedInputError> {
        let transcript = self.transcript()?.ok_or(StoppedInputError::MissingTranscript)?;
        read_branch(BufReader::new(transcript), intent)
    }

    /// Verify membership in the persisted main branch through the live checkpoint, when known.
    ///
    /// Pending repair withholds proof until the binding establishes its kept branch.
    pub(super) fn contains_checkpoint(
        &self,
        checkpoint: &str,
        live_checkpoint: Option<&str>,
    ) -> Result<bool, StoppedInputError> {
        let Ok(checkpoint) = Uuid::parse_str(checkpoint) else {
            return Ok(false);
        };
        if self.load()?.is_some() {
            return Ok(false);
        }
        let Some(transcript) = self.transcript()? else {
            return Ok(false);
        };
        let branch = TranscriptBranch::read(BufReader::new(transcript))?;
        let kept = if let Some(live_checkpoint) = live_checkpoint {
            let live_checkpoint = Uuid::parse_str(live_checkpoint)?;
            let Some(position) = branch.chain.iter().position(|id| *id == live_checkpoint) else {
                return Ok(false);
            };
            &branch.chain[position..]
        } else {
            &branch.chain
        };
        Ok(kept.contains(&checkpoint))
    }

    /// Open the sole transcript for this native thread.
    fn transcript(&self) -> Result<Option<File>, StoppedInputError> {
        let projects = match std::fs::read_dir(&self.projects) {
            Ok(projects) => projects,
            Err(error) if error.kind() == std::io::ErrorKind::NotFound => return Ok(None),
            Err(error) => return Err(error.into()),
        };
        let mut transcript = None;
        let filename = format!("{}.jsonl", self.session);
        for project in projects {
            let project = project?;
            if !project.file_type()?.is_dir() {
                continue;
            }
            let path = project.path().join(&filename);
            match File::open(path) {
                Ok(file) => {
                    if transcript.is_some() {
                        return Err(StoppedInputError::DuplicateTranscript);
                    }
                    transcript = Some(file);
                }
                Err(error) if error.kind() == std::io::ErrorKind::NotFound => {}
                Err(error) => return Err(error.into()),
            }
        }
        Ok(transcript)
    }
}

impl TranscriptBranch {
    /// Follow the published main-branch leaf while retaining other entries for repair checks.
    fn read(reader: impl BufRead) -> Result<Self, StoppedInputError> {
        let mut entries = HashMap::new();
        let mut tip = None;
        let mut published_tip = None;
        let mut cut = None;
        for line in reader.lines() {
            let line = line?;
            if line.trim().is_empty() {
                continue;
            }
            let entry: Entry = serde_json::from_str(&line)?;
            if entry.kind == "last-prompt" {
                published_tip = Some(entry.leaf_uuid);
                if entry.rewound {
                    cut = entry.cut_uuid;
                }
            } else if let Some(id) = entry.uuid
                && !entry.is_sidechain
                && matches!(
                    entry.kind.as_str(),
                    "user" | "assistant" | "attachment" | "system"
                )
            {
                tip = Some(id);
                published_tip = None;
                entries.insert(id, entry);
            }
        }
        let mut cursor = published_tip.unwrap_or(tip);
        let mut seen = HashSet::new();
        let mut chain = Vec::new();
        while let Some(id) = cursor {
            if !seen.insert(id) {
                return Err(StoppedInputError::TranscriptCycle);
            }
            let entry = entries.get(&id).ok_or(StoppedInputError::MissingParent)?;
            chain.push(id);
            cursor = entry.parent_uuid;
        }
        Ok(Self {
            entries,
            chain,
            seen,
            cut,
        })
    }
}

/// Admit only a cut of an unanswered owned suffix on the published branch.
fn read_branch(reader: impl BufRead, intent: &RepairIntent) -> Result<RepairStatus, StoppedInputError> {
    let TranscriptBranch {
        entries,
        chain,
        seen,
        cut,
    } = TranscriptBranch::read(reader)?;
    let confirmed_cut = cut.is_some_and(|cut| intent.inputs.contains(&cut));
    let mut candidate = None;
    let mut last_input = None;
    let mut retained_precedes_cut = intent.retained.is_none();
    // A stopped steer the CLI absorbed into the running step after the last model reply.
    let mut absorbed_unanswered = false;
    for id in chain.into_iter().rev() {
        let entry = &entries[&id];
        if intent.retained == Some(id) {
            retained_precedes_cut = true;
        }
        if entry.kind == "assistant" {
            candidate = None;
            last_input = None;
            absorbed_unanswered = false;
        } else if entry
            .absorbed_command()
            .is_some_and(|command| intent.inputs.contains(&command))
        {
            absorbed_unanswered = true;
        } else if entry.kind == "user" && intent.inputs.contains(&id) {
            candidate.get_or_insert((id, retained_precedes_cut && intent.retained != Some(id)));
            last_input = Some(id);
        } else if entry.kind == "user" && !interrupt_marker(entry) && candidate.is_some() {
            return Err(StoppedInputError::LaterInput);
        }
    }
    if !retained_precedes_cut {
        return Err(StoppedInputError::MissingRetainedBoundary);
    }
    if let Some((target, preserves_boundary)) = candidate {
        if !preserves_boundary {
            return Err(StoppedInputError::CutCrossesRetainedBoundary);
        }
        return Ok(RepairStatus::Cut {
            target,
            last_input: last_input.expect("a target establishes the last input"),
        });
    }
    // An absorbed steer belongs to the interrupted step, which the CLI already closed with its
    // interrupt marker; it never became a turn of its own, so there is nothing to cut.
    if intent.unanswered && !confirmed_cut && !absorbed_unanswered {
        return Err(StoppedInputError::UnverifiedCut);
    }
    if !(confirmed_cut
        || intent
            .inputs
            .iter()
            .all(|id| !entries.contains_key(id) || seen.contains(id)))
    {
        return Err(StoppedInputError::UnconfirmedBranchChange);
    }
    Ok(RepairStatus::Clean)
}

/// Detect native interruption evidence without treating a foreign user prompt as part of the cut.
fn interrupt_marker(entry: &Entry) -> bool {
    let Some(message) = &entry.message else {
        return false;
    };
    let text = match &message.content {
        Content::Text(text) => text,
        Content::Blocks([block]) => &block.text,
    };
    text == "[Request interrupted by user]"
}

/// Attach a safe local diagnostic to a recovery failure.
pub(super) fn failure(operation: ProviderOperation, error: StoppedInputError) -> ProviderError {
    ProviderError::from_failure(
        ProviderOperationError::new(operation, ProviderErrorKind::HistoryConflict),
        Some("Claude stopped-input recovery failed".to_owned()),
    )
    .with_source(error)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[derive(Serialize)]
    #[serde(
        tag = "type",
        rename_all = "kebab-case",
        rename_all_fields = "camelCase"
    )]
    enum Record {
        Assistant {
            uuid: Uuid,
            parent_uuid: Option<Uuid>,
        },
        User {
            uuid: Uuid,
            parent_uuid: Option<Uuid>,
            message: Option<Body>,
        },
        Attachment {
            uuid: Uuid,
            parent_uuid: Uuid,
            attachment: Queue,
        },
        LastPrompt {
            leaf_uuid: Uuid,
            rewound: bool,
            cut_uuid: Option<Uuid>,
        },
    }

    #[derive(Serialize)]
    struct Queue {
        #[serde(rename = "type")]
        kind: &'static str,
        source_uuid: Uuid,
    }

    #[derive(Serialize)]
    struct Body {
        content: Marker,
    }

    #[derive(Serialize)]
    #[serde(untagged)]
    enum Marker {
        Text(&'static str),
        Blocks([crate::transport::wire::content::TextBlock; 1]),
    }

    fn transcript_lines(records: &[Record]) -> Result<String, StoppedInputError> {
        Ok(records
            .iter()
            .map(serde_json::to_string)
            .collect::<Result<Vec<_>, _>>()?
            .join("\n"))
    }

    /// Inspect a versioned transcript captured across interrupted recovery and reopen.
    #[test]
    fn stopped_repair_requires_persisted_branch_proof() -> Result<(), StoppedInputError> {
        let fixture = tempfile::tempdir()?;
        let projects = fixture.path().join("projects");
        let project = projects.join("workspace");
        std::fs::create_dir_all(&project)?;
        let session = Uuid::new_v4();
        let retained = Uuid::new_v4();
        let stopped = Uuid::new_v4();
        let journal = StoppedInputRepair::new(fixture.path(), projects, &session.to_string()).unwrap();
        let intent = RepairIntent {
            scope: InvocationScope::new(
                forge_provider_api::testing::root_thread("repair"),
                "exchange",
            ),
            retained: Some(retained),
            inputs: vec![stopped],
            unanswered: true,
        };
        journal.save(&intent)?;
        let path = project.join(format!("{session}.jsonl"));
        let marker = Uuid::new_v4();
        let transcript = transcript_lines(&[
            Record::Assistant {
                uuid: retained,
                parent_uuid: None,
            },
            Record::User {
                uuid: stopped,
                parent_uuid: Some(retained),
                message: None,
            },
            Record::User {
                uuid: marker,
                parent_uuid: Some(stopped),
                message: Some(Body {
                    content: Marker::Text("[Request interrupted by user]"),
                }),
            },
            Record::LastPrompt {
                leaf_uuid: marker,
                rewound: false,
                cut_uuid: None,
            },
        ])?;
        std::fs::write(&path, &transcript)?;
        let reopened = journal.load()?.unwrap();
        assert!(
            matches!(journal.status(&reopened)?, RepairStatus::Cut { target, .. } if target == stopped)
        );
        let foreign = serde_json::to_string(&Record::User {
            uuid: Uuid::new_v4(),
            parent_uuid: Some(marker),
            message: None,
        })?;
        std::fs::write(&path, format!("{transcript}\n{foreign}\n"))?;
        assert!(journal.status(&reopened).is_err());
        let cut = serde_json::to_string(&Record::LastPrompt {
            leaf_uuid: retained,
            rewound: true,
            cut_uuid: Some(stopped),
        })?;
        std::fs::write(&path, format!("{transcript}\n{cut}\n"))?;
        assert!(matches!(journal.status(&reopened)?, RepairStatus::Clean));
        journal.clear()?;
        assert!(journal.load()?.is_none());
        Ok(())
    }

    /// A steer the CLI absorbed into a step that an interrupt then ended needs no cut.
    ///
    /// The model was blocked in a question tool, so the CLI queued the steer and absorbed it as a
    /// `queued_command` attachment only once the interrupt ended the tool. No user entry carries
    /// the steer, so requiring a cut failed the interrupt and every later open of the session.
    #[test]
    fn a_steer_absorbed_into_an_interrupted_step_needs_no_cut() -> Result<(), StoppedInputError> {
        let prompt = Uuid::new_v4();
        let tool_result = Uuid::new_v4();
        let steer = Uuid::new_v4();
        let intent = RepairIntent {
            scope: InvocationScope::new(
                forge_provider_api::testing::root_thread("absorbed"),
                "exchange",
            ),
            retained: Some(tool_result),
            inputs: vec![prompt, steer],
            unanswered: true,
        };
        let reply = Uuid::new_v4();
        let absorbed = Uuid::new_v4();
        let marker = Uuid::new_v4();
        let transcript = transcript_lines(&[
            Record::User {
                uuid: prompt,
                parent_uuid: None,
                message: None,
            },
            Record::Assistant {
                uuid: reply,
                parent_uuid: Some(prompt),
            },
            Record::User {
                uuid: tool_result,
                parent_uuid: Some(reply),
                message: None,
            },
            Record::Attachment {
                uuid: absorbed,
                parent_uuid: tool_result,
                attachment: Queue {
                    kind: "queued_command",
                    source_uuid: steer,
                },
            },
            Record::User {
                uuid: marker,
                parent_uuid: Some(absorbed),
                message: Some(Body {
                    content: Marker::Blocks([crate::transport::wire::content::TextBlock {
                        text: "[Request interrupted by user]".into(),
                    }]),
                }),
            },
            Record::LastPrompt {
                leaf_uuid: marker,
                rewound: false,
                cut_uuid: None,
            },
        ])?;
        assert!(matches!(
            read_branch(transcript.as_bytes(), &intent)?,
            RepairStatus::Clean
        ));
        Ok(())
    }
}
