use super::super::contract::{ITEM_LIMIT, validate_path};
use super::super::{AdapterError, RunExit};
use super::common::record_failure;
use forge_checks::results::{
    FormatFileResult, FormatOperation, FormatProgress, FormatResult, FormatStatus,
};
use std::collections::BTreeMap;

/// Collect the outcome of each file a formatter checked or changed.
pub struct FormatSink {
    operation: FormatOperation,
    files: BTreeMap<String, Option<FormatStatus>>,
    planned: bool,
    complete: bool,
    error: Option<String>,
    protocol_error: Option<String>,
    progress_sender: Option<tokio::sync::watch::Sender<FormatProgress>>,
}

impl FormatSink {
    /// Create an empty sink for one formatter run.
    pub fn new(operation: FormatOperation) -> Self {
        Self {
            operation,
            files: BTreeMap::new(),
            planned: false,
            complete: false,
            error: None,
            protocol_error: None,
            progress_sender: None,
        }
    }

    /// Subscribe to progress without sharing mutable file results.
    pub fn progress_subscribe(&mut self) -> tokio::sync::watch::Receiver<FormatProgress> {
        let (sender, receiver) = tokio::sync::watch::channel(self.progress());
        self.progress_sender = Some(sender);
        receiver
    }

    /// Get reported outcomes, with a total only when the files were planned.
    pub fn progress(&self) -> FormatProgress {
        FormatProgress {
            total: self.planned.then_some(self.files.len()),
            reported: self.files.values().flatten().count(),
            unformatted: self
                .files
                .values()
                .flatten()
                .filter(|status| **status == FormatStatus::Unformatted)
                .count(),
        }
    }

    /// Announce the files to process, so an interrupted run shows which ones it missed.
    pub fn plan(&mut self, files: &[String]) -> Result<(), AdapterError> {
        for path in files {
            self.insert(path.clone(), None)?;
        }
        self.planned = true;
        self.publish();
        Ok(())
    }

    /// Record the outcome of one repository file.
    pub fn report(&mut self, path: String, status: FormatStatus) -> Result<(), AdapterError> {
        self.insert(path, Some(status))?;
        self.publish();
        Ok(())
    }

    /// Mark every selected file as processed.
    pub fn complete(&mut self) {
        self.complete = true;
    }

    /// Retain a failure alongside any completed file outcomes.
    pub fn failure(&mut self, error: &AdapterError) {
        record_failure(&mut self.error, &mut self.protocol_error, error);
    }

    /// Compare the reported files with the process exit while retaining interrupted results.
    pub fn finish(mut self, exit: Option<RunExit>, cancelled: bool) -> FormatResult {
        if !cancelled {
            if !self.complete && self.error.is_none() {
                self.protocol_error
                    .get_or_insert_with(|| "format stream is missing complete".into());
            }
            match exit {
                Some(RunExit {
                    success: false,
                    code,
                }) if self.error.is_none() => {
                    self.error = Some(format!("formatter exited unsuccessfully ({code:?})"));
                }
                None if self.error.is_none() => {
                    self.error = Some("formatter did not return an exit status".into());
                }
                Some(_) | None => {}
            }
        }
        FormatResult {
            operation: self.operation,
            files: self
                .files
                .into_iter()
                .map(|(path, status)| FormatFileResult { path, status })
                .collect(),
            error: self.error,
            protocol_error: self.protocol_error,
            exit: exit.and_then(|exit| exit.code),
            cancelled,
        }
    }

    fn insert(&mut self, path: String, status: Option<FormatStatus>) -> Result<(), AdapterError> {
        validate_path(&path)?;
        if !self.files.contains_key(&path) && self.files.len() >= ITEM_LIMIT {
            return Err(AdapterError::Protocol("format file limit exceeded".into()));
        }
        self.files.insert(path, status);
        Ok(())
    }

    fn publish(&self) {
        if let Some(sender) = &self.progress_sender {
            sender.send_replace(self.progress());
        }
    }
}
