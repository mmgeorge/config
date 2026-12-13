//! Agent-authored review comments anchored to the declarations a pull request changes.
//!
//! A walkthrough is an ordered list of steps. A Harness session authors it as JSON entries of
//! `path`, `symbol`, `title`, and `comment`, the shape a plan's `docs/walkthrough.json` uses. The
//! host resolves each entry once against the head commit's source and keeps the resolved rows, so
//! a stored walkthrough is valid for exactly that commit and needs no source to show again.

use std::collections::{BTreeMap, HashSet};
use std::path::PathBuf;

use anyhow::{Context, Result, ensure};
use forge_buffer::identity::{DocumentId, TargetId};
use forge_buffer::patch::BufferPatch;
use forge_syntax::syntax::{SourceSymbol, resolve_symbol};
use serde::{Deserialize, Serialize};

use super::ReviewService;
use super::file::RetainedFile;
use crate::review::ReviewDocument;

/// Format of a stored walkthrough. A stored value with another version is discarded.
const VERSION: u32 = 1;

const AUTHORING_RULES: &str = "\
Reply with only a JSON array and no code fence or commentary. Each element is an object with these string fields:
- `path`: one changed file from the list above.
- `symbol`: the qualified name of a declaration the diff changes in that file, such as `Worker::start`. Use an empty string to comment on the file as a whole, which is the only choice for a file without declarations, such as configuration or prose.
- `title`: 3 to 7 plain-text words naming the action and its domain subject.
- `comment`: Markdown shown beside that declaration.

A reviewer steps through the entries in order.
- Open at the top-level entry point, such as a registration, route, command, or public constructor, then follow the runtime path through setup, execution, and failure boundaries.
- Write one entry per distinct decision, on the symbol that owns it. Returning to an earlier file is fine.
- Include non-obvious constraints, capability limits, protocol quirks, and fail-closed checks.
- Skip pass-through wrappers, mechanical parameter plumbing, module declarations, and tests.
- Give each file and symbol at most one entry.

Describe only what the diff changes at that symbol.
- Use an imperative title. In the comment, state how the change works in one or two present-tense sentences without restating the title.
- Add a reason only when a reviewer could not infer it from the diff.
- Name real domain objects in plain English rather than internal enum names or shorthand.
- Use a short lead-in with bullets for several endpoints, rules, or branches.";

/// One entry as a session writes it.
#[derive(Debug, Deserialize)]
#[serde(deny_unknown_fields)]
struct AuthoredComment {
    path: String,
    symbol: String,
    #[serde(default)]
    title: Option<String>,
    comment: String,
}

/// The comparison source that holds a step's rows.
#[derive(Clone, Copy, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum WalkthroughSide {
    /// The merge base, used for a removed file.
    Before,
    /// The head commit.
    After,
}

/// One validated comment and the zero-based source rows its card anchors to.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub struct WalkthroughStep {
    /// Changed file, at its path in the head commit.
    pub path: String,
    /// Qualified declaration name, or empty for a comment on the whole file.
    pub symbol: String,
    /// Plain-text card heading.
    pub title: Option<String>,
    /// Markdown card body.
    pub comment: String,
    /// Source that `anchor`, `first`, and `last` count rows in.
    pub side: WalkthroughSide,
    /// Last row of the declaration's signature. Absent for a whole-file comment.
    pub anchor: Option<usize>,
    /// First row of the declaration, or of the file.
    pub first: usize,
    /// Last row of the declaration, or of the file.
    pub last: usize,
}

/// Steps resolved against one head commit.
#[derive(Clone, Debug, Deserialize, Eq, PartialEq, Serialize)]
#[serde(deny_unknown_fields)]
pub(crate) struct ReviewWalkthrough {
    version: u32,
    head: String,
    step: Vec<WalkthroughStep>,
}

#[derive(Deserialize, Serialize)]
struct WalkthroughDraft {
    walkthrough: ReviewWalkthrough,
}

/// A step with the identity the editor needs to find its file's rows.
#[derive(Debug, Serialize)]
pub struct WalkthroughStepPresentation {
    /// The resolved step.
    #[serde(flatten)]
    pub step: WalkthroughStep,
    /// Block identity prefix shared by every diff row of the step's file.
    pub scope: String,
}

/// The walkthrough of an open pull request as the editor shows it.
#[derive(Debug, Serialize)]
pub struct WalkthroughPresentation {
    /// True when the pull request head moved after the steps were resolved. `step` is then
    /// empty, because the stored rows describe another commit.
    pub stale: bool,
    /// Steps in authored order.
    pub step: Vec<WalkthroughStepPresentation>,
}

/// The request a Harness session receives to author a walkthrough.
#[derive(Debug, Serialize)]
pub struct WalkthroughPrompt {
    /// Head commit the prompt describes. `walkthrough_set` takes it back to reject an answer
    /// written for a commit the pull request has since left.
    pub head: String,
    /// Complete prompt text.
    pub prompt: String,
}

/// Result of storing a walkthrough or revealing one of its steps.
#[derive(Debug, Default, Serialize)]
pub struct ReviewWalkthroughDelivery {
    /// The walkthrough after this operation. Absent when the pull request has none.
    #[serde(skip_serializing_if = "Option::is_none")]
    pub walkthrough: Option<WalkthroughPresentation>,
    /// File rows this operation published, in application order.
    pub patch: Vec<BufferPatch>,
    /// Inline comment anchors for the targets `patch` supplies.
    #[serde(skip_serializing_if = "BTreeMap::is_empty")]
    pub inline_anchor: BTreeMap<TargetId, crate::comments::CommentAnchor>,
    /// Reasons the authored text was rejected. Empty when the walkthrough was stored.
    pub diagnostic: Vec<String>,
}

enum Demand {
    Load,
    Continue,
    Displayed,
}

impl ReviewService {
    /// Get the prompt that asks a Harness session to author this pull request's walkthrough.
    ///
    /// The prompt names the comparison commits and the changed files the document has loaded.
    /// It fails until the overview and file list are available.
    pub fn walkthrough_prompt(
        &self,
        id: &DocumentId,
        directory: PathBuf,
    ) -> Result<WalkthroughPrompt> {
        let owner = self.owner(id)?;
        owner.validate_directory(&directory)?;
        let document = owner.document.lock().expect("review document poisoned");
        let comparison = document
            .comparison()
            .context("Pull request commits are still loading")?;
        let files = document
            .section
            .get(&super::ReviewSectionKind::Files)
            .filter(|section| !section.item.is_empty())
            .context("Pull request files are still loading")?;
        let title = document
            .snapshot()?
            .field
            .into_iter()
            .find(|field| field.region.0 == "title")
            .map(|field| field.text)
            .unwrap_or_default();
        let mut prompt = format!(
            "Write a review walkthrough for pull request {}#{}, \"{}\".\n\n\
             Read the change with `git diff {}...{}` in `{}`. \
             Do not change files, the Git index, or the pull request.\n\nChanged files:\n",
            document.target.repository.repository_name(),
            document.target.number,
            title.trim(),
            comparison.base_commit,
            comparison.head_commit,
            directory.display(),
        );
        for item in &files.item {
            let source = item.source.as_ref();
            let status = source.map_or("changed", |source| source.status.as_str());
            match source.and_then(|source| source.previous_path.as_deref()) {
                Some(previous) => prompt.push_str(&format!(
                    "- `{}` ({status}, previously `{previous}`)\n",
                    item.identity
                )),
                None => prompt.push_str(&format!("- `{}` ({status})\n", item.identity)),
            }
        }
        if !files.complete {
            prompt.push_str("The list is incomplete. Leave other files out of the walkthrough.\n");
        }
        prompt.push('\n');
        prompt.push_str(AUTHORING_RULES);
        Ok(WalkthroughPrompt {
            head: comparison.head_commit.clone(),
            prompt,
        })
    }

    /// Validate authored walkthrough text, resolve its anchors, and store the result.
    ///
    /// Every problem in the text comes back in `diagnostic` and leaves the stored walkthrough
    /// unchanged, so the caller can ask the author to correct it. Resolving a symbol needs the
    /// file's source, so this reads each referenced file that is not yet loaded and returns the
    /// rows it publishes in `patch`, including when the text is rejected.
    pub async fn walkthrough_set(
        &self,
        id: &DocumentId,
        directory: PathBuf,
        head: String,
        text: String,
    ) -> Result<ReviewWalkthroughDelivery> {
        let owner = self.owner(id)?;
        owner.validate_directory(&directory)?;
        let mut delivery = ReviewWalkthroughDelivery::default();
        let authored = match parse(&text) {
            Ok(authored) => authored,
            Err(message) => {
                delivery.diagnostic.push(message);
                return Ok(delivery);
            }
        };

        // Check each path against the published file list before reading any source.
        let unloaded = {
            let document = owner.document.lock().expect("review document poisoned");
            let comparison = document
                .comparison()
                .context("Pull request commits are still loading")?;
            ensure!(
                comparison.head_commit == head,
                "The pull request head changed while the walkthrough was written. Generate it again."
            );
            let mut unloaded = Vec::new();
            for (index, entry) in authored.iter().enumerate() {
                if document.file_source(&entry.path).is_none() {
                    delivery.diagnostic.push(format!(
                        "entry {}: `{}` is not a changed file of this pull request",
                        index + 1,
                        entry.path
                    ));
                } else if document.current_file(&entry.path).is_none()
                    && !unloaded.contains(&entry.path)
                {
                    unloaded.push(entry.path.clone());
                }
            }
            unloaded
        };
        for path in unloaded {
            match self.read_file(id, directory.clone(), path.clone()).await {
                Ok(file) => delivery.patch.extend(file.patch),
                Err(failure) => delivery
                    .diagnostic
                    .push(format!("`{path}` could not be read: {failure:#}")),
            }
        }

        // Resolve every entry, then replace the stored walkthrough only when all of them hold.
        let stored = {
            let mut document = owner.document.lock().expect("review document poisoned");
            // Reading files yields the lock, so the comparison can have moved since the first check.
            ensure!(
                document
                    .comparison()
                    .is_some_and(|comparison| comparison.head_commit == head),
                "The pull request head changed while the walkthrough was written. Generate it again."
            );
            let mut step = Vec::new();
            let mut anchors = HashSet::new();
            for (index, entry) in authored.into_iter().enumerate() {
                let Some(file) = document.current_file(&entry.path) else {
                    continue;
                };
                match resolve(file, entry) {
                    Ok(resolved) => {
                        if anchors.insert((resolved.path.clone(), resolved.symbol.clone())) {
                            step.push(resolved);
                        } else {
                            delivery.diagnostic.push(format!(
                                "entry {}: `{}` already has an entry for {}",
                                index + 1,
                                resolved.path,
                                if resolved.symbol.is_empty() {
                                    "the whole file".into()
                                } else {
                                    format!("`{}`", resolved.symbol)
                                }
                            ));
                        }
                    }
                    Err(message) => delivery
                        .diagnostic
                        .push(format!("entry {}: {message}", index + 1)),
                }
            }
            let stored = if delivery.diagnostic.is_empty() {
                let draft = WalkthroughDraft {
                    walkthrough: ReviewWalkthrough {
                        version: VERSION,
                        head,
                        step,
                    },
                };
                let mut payload = forge_github::draft::DraftFields::new(
                    document.target.repository.repository_name(),
                    document.target.number,
                );
                payload.apply(&draft)?;
                document.walkthrough = Some(draft.walkthrough);
                Some((
                    forge_github::recovery::RecoveryResource {
                        repository: document.target.repository.clone(),
                        kind: forge_github::recovery::RecoveryResourceKind::PullRequest,
                        number: document.target.number,
                    },
                    payload,
                ))
            } else {
                None
            };
            delivery.inline_anchor = patch_anchors(&document, &delivery.patch);
            delivery.walkthrough = document.walkthrough_presentation();
            stored
        };
        if let Some((resource, payload)) = stored
            && self.github.recovery_configured()
        {
            self.github.review_draft_write(resource, payload).await?;
        }
        Ok(delivery)
    }

    /// Publish the diff rows that show one walkthrough step.
    ///
    /// Reads the step's file when it is not loaded, then continues its diff until a row or
    /// heading inside the step's declaration is published or the file has no more rows.
    pub async fn walkthrough_reveal(
        &self,
        id: &DocumentId,
        directory: PathBuf,
        step: usize,
    ) -> Result<ReviewWalkthroughDelivery> {
        let owner = self.owner(id)?;
        owner.validate_directory(&directory)?;
        let step = {
            let document = owner.document.lock().expect("review document poisoned");
            let presentation = document
                .walkthrough_presentation()
                .context("This pull request has no walkthrough")?;
            ensure!(
                !presentation.stale,
                "The walkthrough describes an earlier head commit. Generate it again."
            );
            presentation
                .step
                .into_iter()
                .nth(step)
                .context("Walkthrough step is out of range")?
                .step
        };
        let mut delivery = ReviewWalkthroughDelivery::default();
        loop {
            let demand = {
                let document = owner.document.lock().expect("review document poisoned");
                match document.current_file(&step.path) {
                    None => Demand::Load,
                    Some(file) if displays(file, &step) || !file.summary.more => Demand::Displayed,
                    Some(_) => Demand::Continue,
                }
            };
            let published = match demand {
                Demand::Load => {
                    self.read_file(id, directory.clone(), step.path.clone())
                        .await?
                }
                Demand::Continue => self.read_file_more(id, step.path.clone()).await?,
                Demand::Displayed => break,
            };
            delivery.patch.extend(published.patch);
        }
        let document = owner.document.lock().expect("review document poisoned");
        delivery.inline_anchor = patch_anchors(&document, &delivery.patch);
        delivery.walkthrough = document.walkthrough_presentation();
        Ok(delivery)
    }
}

impl ReviewDocument {
    /// Adopt the walkthrough stored with a review draft.
    ///
    /// A walkthrough is derived state that a session can write again, so a stored value this
    /// build cannot read is dropped rather than failing the pull request open.
    pub(crate) fn restore_walkthrough(&mut self, draft: &forge_github::draft::DraftFields) {
        self.walkthrough = draft
            .project::<WalkthroughDraft>()
            .ok()
            .map(|draft| draft.walkthrough)
            .filter(|walkthrough| walkthrough.version == VERSION);
    }

    /// Get the walkthrough as the editor shows it, once the comparison is known.
    pub(super) fn walkthrough_presentation(&self) -> Option<WalkthroughPresentation> {
        let walkthrough = self.walkthrough.as_ref()?;
        let comparison = self.comparison()?;
        if comparison.head_commit != walkthrough.head {
            return Some(WalkthroughPresentation {
                stale: true,
                step: Vec::new(),
            });
        }
        Some(WalkthroughPresentation {
            stale: false,
            step: walkthrough
                .step
                .iter()
                .map(|step| WalkthroughStepPresentation {
                    scope: super::file::source_prefix(&step.path),
                    step: step.clone(),
                })
                .collect(),
        })
    }

    /// Get a loaded file that still belongs to the published comparison.
    fn current_file(&self, path: &str) -> Option<&RetainedFile> {
        self.file
            .get(path)
            .filter(|file| self.comparison() == Some(&file.identity))
    }
}

/// Decode authored walkthrough text, accepting one surrounding code fence.
fn parse(text: &str) -> Result<Vec<AuthoredComment>, String> {
    let mut text = text.trim();
    if let Some(fenced) = text.strip_prefix("```") {
        text = fenced
            .split_once('\n')
            .map_or("", |(_, body)| body)
            .trim_end()
            .strip_suffix("```")
            .unwrap_or_default()
            .trim();
    }
    let authored: Vec<AuthoredComment> =
        serde_json::from_str(text).map_err(|error| format!("invalid walkthrough JSON: {error}"))?;
    if authored.is_empty() {
        return Err("the walkthrough has no entries".into());
    }
    Ok(authored)
}

/// Resolve one authored entry to rows of its file's source.
fn resolve(file: &RetainedFile, entry: AuthoredComment) -> Result<WalkthroughStep, String> {
    let AuthoredComment {
        path,
        symbol,
        title,
        comment,
    } = entry;
    if comment.trim().is_empty() || comment.contains('\0') {
        return Err("`comment` must contain text and no NUL bytes".into());
    }
    let title = title
        .map(|title| title.trim().to_owned())
        .filter(|title| !title.is_empty());
    if title
        .as_deref()
        .is_some_and(|title| title.contains(['\0', '\n']))
    {
        return Err("`title` must be one line without NUL bytes".into());
    }
    let removed = file.summary.new_blob.is_none();
    let (side, syntax, source) = if removed {
        (
            WalkthroughSide::Before,
            file.old_syntax.as_ref(),
            &file.diff.source().old,
        )
    } else {
        (
            WalkthroughSide::After,
            file.new_syntax.as_ref(),
            &file.diff.source().new,
        )
    };
    let changed = |symbol: &SourceSymbol| {
        file.diff.hunks().iter().any(|hunk| {
            let rows = if removed {
                &hunk.old_lines
            } else {
                &hunk.new_lines
            };
            if rows.is_empty() {
                // This side lost rows at a boundary, which lies inside the declaration only
                // when rows of it remain on both sides of that boundary.
                symbol.first < rows.start && rows.start <= symbol.last
            } else {
                rows.start <= symbol.last && symbol.first < rows.end
            }
        })
    };
    let symbols: Vec<SourceSymbol> = syntax
        .map(|syntax| syntax.symbols())
        .unwrap_or_default()
        .into_iter()
        .filter(changed)
        .collect();
    let symbol = symbol.trim();
    if symbol.is_empty() || symbols.is_empty() {
        return Ok(WalkthroughStep {
            path,
            symbol: String::new(),
            title,
            comment,
            side,
            anchor: None,
            first: 0,
            last: source.text().lines().count().saturating_sub(1),
        });
    }
    let Some(resolved) = resolve_symbol(&symbols, symbol, |symbol| &symbol.name) else {
        let candidates: Vec<_> = symbols.iter().map(|symbol| symbol.name.as_str()).collect();
        return Err(format!(
            "`{symbol}` names no single changed declaration in `{path}`. Changed declarations: {}",
            candidates.join(", ")
        ));
    };
    Ok(WalkthroughStep {
        path,
        symbol: resolved.name.clone(),
        title,
        comment,
        side,
        anchor: Some(resolved.signature_last),
        first: resolved.first,
        last: resolved.last,
    })
}

/// Report whether the file's published blocks include a row or heading inside the step's rows.
fn displays(file: &RetainedFile, step: &WalkthroughStep) -> bool {
    file.source_anchor.iter().any(|anchor| {
        let rows = match step.side {
            WalkthroughSide::Before => anchor.before.as_ref(),
            WalkthroughSide::After => anchor.after.as_ref(),
        };
        rows.is_some_and(|rows| rows.start <= step.last && step.first < rows.end)
    })
}

/// Get the inline comment anchors of every target the patches supply.
fn patch_anchors(
    document: &ReviewDocument,
    patch: &[BufferPatch],
) -> BTreeMap<TargetId, crate::comments::CommentAnchor> {
    document.inline_anchors(
        patch
            .iter()
            .flat_map(|patch| &patch.metadata_edit)
            .flat_map(|edit| &edit.metadata.target)
            .map(|target| &target.id),
    )
}
