use {
  crate::{error::{MarkdownError, Result}, markdown::MarkdownFormula},
  futures_util::stream::{FuturesUnordered, StreamExt},
  std::{
    collections::{HashMap, HashSet},
    future::Future,
    io,
    path::{Path, PathBuf},
    process::{ExitStatus, Stdio},
    sync::{Arc, Mutex, OnceLock},
    time::Duration,
  },
  tokio::{
    io::AsyncWriteExt,
    process::Command,
    sync::{OnceCell, Semaphore},
  },
};

const CONVERSION_SLOTS: usize = 4;
const CONVERSION_TIMEOUT: Duration = Duration::from_secs(30);
type Conversion = Arc<OnceCell<Option<String>>>;

/// Shares UTF-8 conversion results for one host.
///
/// A document owner retains its source and width generation and decides whether
/// a result still applies. If the caller running a conversion cancels, Forge
/// stops its converter process and another waiter can take ownership.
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
  /// Check the converter arguments without starting a process.
  pub fn validate_command(command: &[String]) -> Result<()> {
    if command.iter().any(|argument| argument.contains('\0')) {
      return Err(MarkdownError::Rejected("Markdown math converter arguments contain NUL".into()));
    }
    if !command.first().is_some_and(|path| Path::new(path).is_absolute()) {
      return Err(MarkdownError::Rejected(
        "Markdown math converter requires an absolute executable path".into(),
      ));
    }
    Ok(())
  }

  /// Install the fixed converter command. Formulas are piped to stdin.
  pub fn configure(&self, command: Vec<String>) -> Result<()> {
    Self::validate_command(&command)?;
    let mut command = command.into_iter();
    let executable = PathBuf::from(command.next().expect("validated converter executable"));
    self
      .command
      .set(ConverterCommand {
        executable,
        arguments: command.collect(),
      })
      .map_err(|_| MarkdownError::Rejected("Markdown math converter already configured".into()))
  }

  /// Get whether every nonempty formula already has a settled conversion.
  pub(crate) fn is_settled(&self, formulas: &[MarkdownFormula]) -> bool {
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
    let Some(command) = self.command.get()
    else {
      return HashMap::new();
    };
    self
      .resolve_with(formulas, |expression| run(command, expression))
      .await
  }

  async fn resolve_with<'source, Convert, Output>(
    &self,
    formulas: &'source [MarkdownFormula],
    convert: Convert,
  ) -> HashMap<String, String>
  where
    Convert: Fn(&'source str) -> Output,
    Output: Future<Output = std::result::Result<String, ConverterError>>,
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
    Output: Future<Output = std::result::Result<String, ConverterError>>,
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
          Ok(Err(_)) | Err(_) => None,
        }
      })
      .await
      .clone()
  }
}

#[derive(Debug, thiserror::Error)]
enum ConverterError {
  #[error("{operation}: {source}")]
  Io { operation: &'static str, source: io::Error },
  #[error("open Markdown math converter stdin")]
  MissingInput,
  #[error("converter exited with {status}: {stderr}")]
  Exit { status: ExitStatus, stderr: String },
  #[error("converter output is not UTF-8: {0}")]
  Encoding(#[from] std::string::FromUtf8Error),
  #[error("converter produced empty or invalid Markdown text")]
  InvalidText,
}

async fn run(
  command: &ConverterCommand,
  expression: &str,
) -> std::result::Result<String, ConverterError> {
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
    .map_err(|source| ConverterError::Io { operation: "spawn Markdown math converter", source })?;
  let mut input = child.stdin.take().ok_or(ConverterError::MissingInput)?;
  let (written, output) = tokio::join!(
    async move { input.write_all(expression.as_bytes()).await },
    child.wait_with_output()
  );
  let output = output.map_err(|source| ConverterError::Io {
    operation: "read Markdown math converter output",
    source,
  })?;
  if !output.status.success() {
    return Err(ConverterError::Exit {
      status: output.status,
      stderr: String::from_utf8_lossy(&output.stderr).trim().to_owned(),
    });
  }
  written.map_err(|source| ConverterError::Io {
    operation: "write Markdown math converter input",
    source,
  })?;
  let converted = String::from_utf8(output.stdout)?;
  let converted = converted.replace("\r\n", "\n");
  let converted = converted.trim_end_matches('\n');
  if converted.trim().is_empty() || converted.contains(['\r', '\0']) {
    return Err(ConverterError::InvalidText);
  }
  Ok(converted.to_owned())
}

#[cfg(test)]
mod tests {
  use {
    super::*,
    std::sync::atomic::{AtomicUsize, Ordering},
  };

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
          return Err(ConverterError::InvalidText);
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
