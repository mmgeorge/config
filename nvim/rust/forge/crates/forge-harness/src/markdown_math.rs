use std::collections::{HashMap, HashSet};
use std::future::Future;
use std::path::PathBuf;
use std::process::Stdio;
use std::sync::{Arc, Mutex, OnceLock};
use std::time::Duration;

use anyhow::{Context, Result, ensure};
use forge_markdown::markdown::MarkdownFormula;
use futures_util::stream::{FuturesUnordered, StreamExt};
use tokio::io::AsyncWriteExt;
use tokio::process::Command;
use tokio::sync::{OnceCell, Semaphore};

const CONVERSION_SLOTS: usize = 4;
const CONVERSION_TIMEOUT: Duration = Duration::from_secs(30);
type Conversion = Arc<OnceCell<Option<String>>>;

/// Shares UTF-8 conversion results for one host.
///
/// A document owner retains its source and width generation and decides whether a
/// result still applies. If the caller running a conversion cancels, Forge stops
/// its converter process and another waiter can take ownership.
pub struct MarkdownMath {
    command: OnceLock<ConverterCommand>,
    conversions: Mutex<HashMap<String, Conversion>>,
    slots: Semaphore,
}

struct ConverterCommand {
    executable: PathBuf,
    arguments: Vec<String>,
}

impl Default for MarkdownMath {
    fn default() -> Self {
        Self {
            command: OnceLock::new(),
            conversions: Mutex::new(HashMap::new()),
            slots: Semaphore::new(CONVERSION_SLOTS),
        }
    }
}

impl MarkdownMath {
    /// Install the editor's fixed converter argv for this host's lifetime.
    ///
    /// The executable must be absolute. Formulas are always piped to stdin.
    pub fn configure(&self, command: Vec<String>) -> Result<()> {
        ensure!(
            command.iter().all(|argument| !argument.contains('\0')),
            "Markdown math converter arguments contain NUL"
        );
        let mut command = command.into_iter();
        let executable = command
            .next()
            .map(PathBuf::from)
            .filter(|path| path.is_absolute())
            .context("Markdown math converter requires an absolute executable path")?;
        self.command
            .set(ConverterCommand {
                executable,
                arguments: command.collect(),
            })
            .map_err(|_| anyhow::anyhow!("Markdown math converter already configured"))
    }

    /// Get whether every nonempty formula already has a settled conversion.
    pub fn is_settled(&self, formulas: &[MarkdownFormula]) -> bool {
        if self.command.get().is_none() {
            return true;
        }
        let conversions = self
            .conversions
            .lock()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        formulas.iter().all(|formula| {
            let expression = formula.expression.trim();
            expression.is_empty()
                || conversions
                    .get(expression)
                    .is_some_and(|cell| cell.get().is_some())
        })
    }

    /// Resolve formulae using the shared converter and cache.
    ///
    /// Missing, empty, and failed conversions are absent from the result so
    /// the renderer can retain their authored text.
    pub async fn resolve(&self, formulas: &[MarkdownFormula]) -> HashMap<String, String> {
        let Some(command) = self.command.get() else {
            return HashMap::new();
        };
        self.resolve_with(formulas, |expression| run(command, expression))
            .await
    }

    async fn resolve_with<'source, Convert, Output>(
        &self,
        formulas: &'source [MarkdownFormula],
        convert: Convert,
    ) -> HashMap<String, String>
    where
        Convert: Fn(&'source str) -> Output,
        Output: Future<Output = Result<String>>,
    {
        let mut pending = FuturesUnordered::new();
        let mut seen = HashSet::new();
        for formula in formulas {
            let expression = formula.expression.as_str();
            if seen.insert(expression) && !expression.trim().is_empty() {
                let convert = &convert;
                pending.push(async move {
                    let key = expression.trim();
                    let converted = self.convert(key, || convert(key)).await?;
                    Some((expression.to_owned(), converted))
                });
            }
        }
        let mut output = HashMap::new();
        while let Some(result) = pending.next().await {
            if let Some((expression, converted)) = result {
                output.insert(expression, converted);
            }
        }
        output
    }

    async fn convert<Output>(
        &self,
        expression: &str,
        convert: impl FnOnce() -> Output,
    ) -> Option<String>
    where
        Output: Future<Output = Result<String>>,
    {
        let conversion = {
            let mut conversions = self
                .conversions
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner);
            match conversions.get(expression) {
                Some(conversion) => Arc::clone(conversion),
                None => Arc::clone(conversions.entry(expression.to_owned()).or_default()),
            }
        };
        conversion
            .get_or_init(|| async {
                let _permit = self.slots.acquire().await.ok()?;
                match tokio::time::timeout(CONVERSION_TIMEOUT, convert()).await {
                    Ok(Ok(converted)) => Some(converted),
                    Ok(Err(error)) => {
                        tracing::warn!(%error, "Markdown math conversion failed");
                        None
                    }
                    Err(error) => {
                        tracing::warn!(%error, "Markdown math conversion timed out");
                        None
                    }
                }
            })
            .await
            .clone()
    }
}

async fn run(command: &ConverterCommand, expression: &str) -> Result<String> {
    let mut process = Command::new(&command.executable);
    #[cfg(windows)]
    process.creation_flags(windows::Win32::System::Threading::CREATE_NO_WINDOW.0);
    let mut child = process
        .args(&command.arguments)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .kill_on_drop(true)
        .spawn()
        .context("spawn Markdown math converter")?;
    let mut input = child
        .stdin
        .take()
        .context("open Markdown math converter stdin")?;
    let (written, output) = tokio::join!(
        async move { input.write_all(expression.as_bytes()).await },
        child.wait_with_output()
    );
    let output = output.context("read Markdown math converter output")?;
    ensure!(
        output.status.success(),
        "converter exited with {}: {}",
        output.status,
        String::from_utf8_lossy(&output.stderr).trim()
    );
    written.context("write Markdown math converter input")?;
    let converted = String::from_utf8(output.stdout).context("converter output is not UTF-8")?;
    let converted = converted.replace("\r\n", "\n");
    let converted = converted.trim_end_matches('\n');
    ensure!(
        !converted.trim().is_empty() && !converted.contains(['\r', '\0']),
        "converter produced empty or invalid Markdown text"
    );
    Ok(converted.to_owned())
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::atomic::{AtomicUsize, Ordering};

    #[tokio::test]
    async fn formula_consumers_share_success_and_readable_failure() {
        let cache = MarkdownMath::default();
        let calls = AtomicUsize::new(0);
        let convert = |expression: &str| {
            let failure = expression == "unavailable";
            let calls = &calls;
            async move {
                calls.fetch_add(1, Ordering::Relaxed);
                tokio::task::yield_now().await;
                if failure {
                    anyhow::bail!("converter unavailable");
                }
                Ok("λ".to_owned())
            }
        };
        let formulas = ["lambda", " lambda ", "unavailable"].map(|expression| MarkdownFormula {
            expression: expression.to_owned(),
            source: 0..expression.len(),
            display: false,
        });
        let (left, right) = tokio::join!(
            cache.resolve_with(&formulas, &convert),
            cache.resolve_with(&formulas, &convert),
        );
        let expected = HashMap::from([
            ("lambda".to_owned(), "λ".to_owned()),
            (" lambda ".to_owned(), "λ".to_owned()),
        ]);
        assert_eq!(left, expected);
        assert_eq!(right, expected);
        assert_eq!(cache.resolve_with(&formulas, &convert).await, expected);
        assert_eq!(calls.load(Ordering::Relaxed), 2);
    }
}
