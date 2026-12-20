//! Decode the Cargo portion of both standalone and mixed Nextest output.

use std::path::{Path, PathBuf};

use forge_checks::{
    adapter::{AdapterError, validate_path},
    results::{
        Diagnostic, RelatedInformation, Severity, SourcePosition, SourceRange, SuggestedFix,
        TextEdit,
    },
};
use serde::{Deserialize, de::IgnoredAny};

/// A Cargo observation independent of the command that ran the compiler.
#[derive(Debug)]
pub(crate) enum CargoMessage {
    Artifact {
        package_id: String,
        target: String,
        fresh: bool,
        executable: Option<String>,
        filenames: Vec<String>,
    },
    Diagnostic(Diagnostic),
    Finished {
        success: bool,
    },
    Other,
}

// Test failures can carry their own reason. Give the test discriminator priority.
#[derive(Deserialize)]
#[serde(untagged)]
enum Record {
    Nextest {
        #[serde(rename = "type")]
        _kind: IgnoredAny,
    },
    Cargo(CargoRecord),
    Unclassified {
        reason: Option<IgnoredAny>,
    },
}

#[derive(Deserialize)]
#[serde(tag = "reason", rename_all = "kebab-case")]
enum CargoRecord {
    CompilerArtifact {
        package_id: String,
        target: Target,
        fresh: bool,
        executable: Option<String>,
        #[serde(default)]
        filenames: Vec<String>,
    },
    CompilerMessage {
        manifest_path: Option<PathBuf>,
        message: CompilerDiagnostic,
    },
    BuildFinished {
        success: bool,
    },
    #[serde(other)]
    Other,
}

#[derive(Deserialize)]
struct Target {
    name: String,
}

#[derive(Deserialize)]
struct CompilerDiagnostic {
    level: String,
    message: String,
    code: Option<Code>,
    rendered: Option<String>,
    spans: Vec<Span>,
    children: Vec<CompilerDiagnostic>,
}

#[derive(Deserialize)]
struct Code {
    code: String,
}

#[derive(Deserialize)]
struct Span {
    file_name: String,
    is_primary: bool,
    line_start: u32,
    line_end: u32,
    column_start: u32,
    column_end: u32,
    #[serde(default)]
    text: Vec<SourceLine>,
    label: Option<String>,
    suggested_replacement: Option<String>,
    suggestion_applicability: Option<String>,
}

#[derive(Deserialize)]
struct SourceLine {
    text: String,
}

struct SourcePaths<'a> {
    workspace: &'a Path,
    directory: &'a Path,
    package: &'a Path,
}

/// Return None for records owned by the surrounding test protocol.
pub(crate) fn decode(
    line: &str,
    workspace: &Path,
    directory: &Path,
) -> Result<Option<CargoMessage>, AdapterError> {
    let record = serde_json::from_str(line)
        .map_err(|error| AdapterError::protocol_source("invalid Cargo output", error))?;
    let record = match record {
        Record::Nextest { .. } | Record::Unclassified { reason: None } => return Ok(None),
        Record::Unclassified { reason: Some(_) } => {
            return Err(AdapterError::Protocol("malformed Cargo record".into()));
        }
        Record::Cargo(record) => record,
    };
    Ok(Some(match record {
        CargoRecord::CompilerArtifact {
            package_id,
            target,
            fresh,
            executable,
            filenames,
        } => CargoMessage::Artifact {
            package_id,
            target: target.name,
            fresh,
            executable,
            filenames,
        },
        CargoRecord::CompilerMessage {
            manifest_path,
            message,
        } => {
            let manifest = manifest_path.map(|path| directory.join(path));
            let paths = SourcePaths {
                workspace: dunce::simplified(workspace),
                directory: dunce::simplified(directory),
                package: dunce::simplified(
                    manifest
                        .as_deref()
                        .and_then(Path::parent)
                        .unwrap_or(directory),
                ),
            };
            CargoMessage::Diagnostic(message.into_diagnostic(&paths)?)
        }
        CargoRecord::BuildFinished { success } => CargoMessage::Finished { success },
        CargoRecord::Other => CargoMessage::Other,
    }))
}

impl CompilerDiagnostic {
    fn into_diagnostic(self, paths: &SourcePaths<'_>) -> Result<Diagnostic, AdapterError> {
        let severity = match self.level.as_str() {
            "error" | "ice" | "error: internal compiler error" => Severity::Error,
            "warning" => Severity::Warning,
            "help" => Severity::Hint,
            _ => Severity::Info,
        };
        let code = self.code.map(|code| code.code);
        let source = if code
            .as_deref()
            .is_some_and(|code| code.starts_with("clippy::"))
        {
            "clippy"
        } else {
            "rustc"
        };
        let mut diagnostic = Diagnostic {
            severity,
            code,
            source: Some(source.into()),
            message: self.message,
            rendered: self.rendered,
            path: None,
            range: None,
            target: None,
            related: Vec::new(),
            fixes: Vec::new(),
        };
        collect_spans(self.spans, None, paths, &mut diagnostic)?;
        for child in self.children {
            child.attach(paths, &mut diagnostic)?;
        }
        Ok(diagnostic)
    }

    fn attach(
        self,
        paths: &SourcePaths<'_>,
        diagnostic: &mut Diagnostic,
    ) -> Result<(), AdapterError> {
        collect_spans(self.spans, Some(&self.message), paths, diagnostic)?;
        for child in self.children {
            child.attach(paths, diagnostic)?;
        }
        Ok(())
    }
}

fn collect_spans(
    spans: Vec<Span>,
    note: Option<&str>,
    paths: &SourcePaths<'_>,
    diagnostic: &mut Diagnostic,
) -> Result<(), AdapterError> {
    let primary = spans.iter().position(|span| span.is_primary);
    if primary.is_none()
        && let Some(message) = note
    {
        diagnostic.related.push(RelatedInformation {
            message: message.into(),
            path: None,
            range: None,
        });
    }
    let message = note.unwrap_or(&diagnostic.message);
    let mut edits = Vec::new();
    let mut applicability = None;
    let mut complete = true;
    for (index, span) in spans.into_iter().enumerate() {
        let path = paths.resolve(&span.file_name);
        let range = path.as_ref().map(|_| span.range()).transpose()?;
        if let Some(replacement) = span.suggested_replacement {
            if let (Some(path), Some(range)) = (&path, range) {
                if edits.is_empty() {
                    applicability = span.suggestion_applicability;
                } else if applicability != span.suggestion_applicability {
                    applicability = None;
                }
                edits.push(TextEdit {
                    path: path.clone(),
                    range,
                    replacement,
                });
            } else {
                complete = false;
            }
        }
        if Some(index) == primary && note.is_none() {
            diagnostic.path = path;
            diagnostic.range = range;
        } else {
            let label = span.label.filter(|label| !label.is_empty());
            let message = match label {
                Some(label) if Some(index) == primary && label != message => {
                    format!("{message}: {label}")
                }
                Some(label) => label,
                None => message.into(),
            };
            diagnostic.related.push(RelatedInformation {
                message,
                path,
                range,
            });
        }
    }
    // A multipart suggestion is only meaningful if every edit is addressable.
    if complete && !edits.is_empty() {
        diagnostic.fixes.push(SuggestedFix {
            message: message.into(),
            applicability,
            edits,
        });
    }
    Ok(())
}

impl SourcePaths<'_> {
    fn resolve(&self, name: &str) -> Option<String> {
        if name.is_empty() || name.starts_with('<') {
            return None;
        }
        let name = PathBuf::from(name.replace('\\', "/"));
        // rustc also reports paths already relative to Cargo's workspace root.
        let base = if self.directory.starts_with(self.workspace)
            && self
                .package
                .strip_prefix(self.directory)
                .is_ok_and(|prefix| name.starts_with(prefix))
        {
            self.directory
        } else {
            self.package
        };
        let absolute = base.join(name);
        let relative = dunce::simplified(&absolute)
            .strip_prefix(self.workspace)
            .ok()?;
        let path = relative.to_str()?.replace('\\', "/");
        validate_path(&path).ok()?;
        Some(path)
    }
}

impl Span {
    fn range(&self) -> Result<SourceRange, AdapterError> {
        let start = position(self.line_start, self.column_start, self.text.first())?;
        let end = position(self.line_end, self.column_end, self.text.last())?;
        SourceRange::new(start, Some(end))
    }
}

// rustc counts Unicode scalar values. Forge positions use UTF-8 bytes.
fn position(
    line: u32,
    column: u32,
    source: Option<&SourceLine>,
) -> Result<SourcePosition, AdapterError> {
    let Some(source) = source else {
        return SourcePosition::new(line, column);
    };
    let offset = column
        .checked_sub(1)
        .and_then(|index| {
            source
                .text
                .char_indices()
                .map(|(byte, _)| byte)
                .chain(std::iter::once(source.text.len()))
                .nth(index as usize)
        })
        .and_then(|offset| u32::try_from(offset + 1).ok())
        .ok_or_else(|| AdapterError::Protocol("invalid compiler source column".into()))?;
    SourcePosition::new(line, offset)
}

// Driving the public adapter would require launching a Cargo process.
#[cfg(test)]
mod tests;
