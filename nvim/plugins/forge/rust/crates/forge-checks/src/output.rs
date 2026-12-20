use schemars::JsonSchema;
use serde::{Deserialize, Serialize};
/// Display format declared by the adapter for a process's stdout.
#[derive(Clone, Copy, Debug, Default, Eq, Hash, PartialEq)]
pub enum OutputFormat {
    /// Opaque text with no structured preview.
    #[default]
    Text,
    /// One JSON document for the command.
    Json,
    /// One independent JSON value per stdout line.
    Jsonl,
}

/// Select the live bytes to read for an admitted check.
#[derive(Clone, Copy, Debug, Default, Deserialize, JsonSchema, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum OutputStream {
    Stdout,
    Stderr,
    #[default]
    Combined,
}
/// Share live command bytes between the check process and demand readers.
#[derive(Clone, Debug, Default)]
pub struct LiveCheckOutput(Option<std::sync::Arc<std::sync::Mutex<CheckOutput>>>);

#[derive(Default)]
struct CheckOutput {
    stdout: Vec<u8>,
    stderr: Vec<u8>,
    combined: Vec<u8>,
    structured: Vec<u8>,
    format: OutputFormat,
}

impl std::fmt::Debug for CheckOutput {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        formatter
            .debug_struct("CheckOutput")
            .field("stdout_bytes", &self.stdout.len())
            .field("stderr_bytes", &self.stderr.len())
            .field("combined_bytes", &self.combined.len())
            .field("structured_bytes", &self.structured.len())
            .finish()
    }
}

impl LiveCheckOutput {
    /// Open an empty capture that remains readable for the owning session.
    pub fn new() -> Self {
        Self(Some(Default::default()))
    }

    /// Capture stdout and include it in the display stream when requested.
    pub fn stdout(&self, bytes: &[u8], combined: bool) {
        self.adapter_stdout(bytes, combined, OutputFormat::Text);
    }

    /// Also retain structured stdout independently of text from other adapter processes.
    pub fn adapter_stdout(&self, bytes: &[u8], combined: bool, format: OutputFormat) {
        self.append(|output| {
            output.stdout.extend_from_slice(bytes);
            if format != OutputFormat::Text {
                output.structured.extend_from_slice(bytes);
            }
            if combined {
                output.combined.extend_from_slice(bytes);
            }
        });
    }

    /// Capture stderr in its stream and in the combined display stream.
    pub fn stderr(&self, bytes: &[u8]) {
        self.append(|output| {
            output.stderr.extend_from_slice(bytes);
            output.combined.extend_from_slice(bytes);
        });
    }

    /// Capture adapter-provided display text.
    pub fn combined(&self, bytes: &[u8]) {
        self.append(|output| output.combined.extend_from_slice(bytes));
    }

    fn append(&self, collect: impl FnOnce(&mut CheckOutput)) {
        if let Some(output) = &self.0 {
            collect(&mut output.lock().expect("check output lock poisoned"));
        }
    }

    /// Set the adapter's stdout format for this command.
    pub fn set_format(&self, format: OutputFormat) -> bool {
        let Some(output) = &self.0 else { return false };
        let mut output = output.lock().expect("check output lock poisoned");
        if output.format != OutputFormat::Text && output.format != format {
            return false;
        }
        output.format = format;
        true
    }

    /// Get the captured byte count without copying a log.
    pub fn len(&self) -> u64 {
        self.0.as_ref().map_or(0, |output| {
            let output = output.lock().expect("check output lock poisoned");
            output
                .stdout
                .len()
                .saturating_add(output.stderr.len())
                .max(output.combined.len()) as u64
        })
    }

    /// Check whether a capture contains any bytes.
    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// Read one stream for the active session's detail API.
    pub fn read<T>(&self, stream: OutputStream, view: impl FnOnce(&[u8]) -> T) -> Option<T> {
        let output = self.0.as_ref()?.lock().expect("check output lock poisoned");
        Some(view(match stream {
            OutputStream::Stdout => &output.stdout,
            OutputStream::Stderr => &output.stderr,
            OutputStream::Combined => &output.combined,
        }))
    }

    /// Read the display stream and the structured stdout format, when available.
    pub fn display<T>(&self, view: impl FnOnce(OutputFormat, &[u8]) -> T) -> Option<T> {
        let output = self.0.as_ref()?.lock().expect("check output lock poisoned");
        let bytes = if output.structured.is_empty() {
            return Some(view(OutputFormat::Text, &output.combined));
        } else {
            &output.structured
        };
        Some(view(output.format, bytes))
    }

    /// Whether this command still belongs to the session owner's live capture.
    pub fn available(&self) -> bool {
        self.0.is_some()
    }

    pub fn same_capture(&self, other: &Self) -> bool {
        match (&self.0, &other.0) {
            (Some(output), Some(other)) => std::sync::Arc::ptr_eq(output, other),
            (None, None) => true,
            _ => false,
        }
    }
}
