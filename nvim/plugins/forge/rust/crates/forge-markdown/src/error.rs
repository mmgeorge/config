/// Result of a Markdown operation.
pub(crate) type Result<T> = std::result::Result<T, MarkdownError>;

/// Failure to render, style, or configure Markdown.
#[derive(Debug, thiserror::Error)]
pub enum MarkdownError {
  /// The request violates the Markdown operation's contract.
  #[error("{0}")]
  Rejected(String),
  /// The document violates a buffer contract.
  #[error(transparent)]
  Contract(#[from] forge_buffer::ContractError),
  /// The input cannot be represented as syntax source.
  #[error(transparent)]
  Source(#[from] forge_syntax::source::SourceError),
  /// Markdown source syntax analysis failed.
  #[error("Markdown source style analysis failed: {0}")]
  SourceStyleSyntax(#[source] forge_syntax::syntax::SyntaxError),
  /// The workspace read or progress delivery failed.
  #[error(transparent)]
  Io(#[from] std::io::Error),
  /// The progress event could not be encoded.
  #[error(transparent)]
  Json(#[from] serde_json::Error),
}
