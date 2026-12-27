use {
  super::reply,
  crate::error::{Context, Result},
  base64::{Engine, engine::general_purpose::STANDARD},
  forge_buffer::identity::DocumentId,
  forge_protocol::message::Request,
  serde::Deserialize,
  std::path::PathBuf,
};

pub(crate) enum Route {
  TextInitialize,
  EditorPreferences,
  HarperSettings,
  TextCorrect,
  RepositorySourceDocument,
}

#[derive(Deserialize)]
#[serde(tag = "operation", rename_all = "snake_case", deny_unknown_fields)]
enum SourceRequest {
  BeforeAfter {
    document: DocumentId,
    directory: PathBuf,
    #[serde(default)]
    hide_rename_references: bool,
  },
  Open {
    document: DocumentId,
    workspace: PathBuf,
    revision: String,
    path: String,
  },
  Demand {
    input: forge_buffer::input::DocumentInput,
  },
  Snapshot {
    document: DocumentId,
  },
  CloseView {
    document: DocumentId,
    view: forge_buffer::identity::ViewId,
  },
  Close {
    document: DocumentId,
  },
}

pub(super) async fn route(
  operation: Route,
  text: &forge_spelling::TextCorrectionService,
  sources: &forge_source_view::source_document::SourceDocumentService,
  mut request: Request,
) -> Result<reply::Payload> {
  match operation {
    Route::TextInitialize => {
      let params: forge_spelling::contract::InitializeRequest = request.take_params()?;
      let result = text.initialize(params).await?;
      reply::encode(result)
    },
    Route::EditorPreferences => {
      #[derive(serde::Deserialize)]
      struct Request {
        paths: Vec<std::path::PathBuf>,
      }
      let params: Request = request.take_params()?;
      let result = tokio::task::spawn_blocking(move || {
        forge_harness::settings::PortableSettings::editor_preferences(params.paths)
      })
      .await??;
      reply::encode(result)
    },
    Route::HarperSettings => {
      let params: forge_harness::harper_settings::Request = request.take_params()?;
      let result = tokio::task::spawn_blocking(move || params.apply()).await??;
      reply::encode(result)
    },
    Route::TextCorrect => {
      let params: forge_spelling::contract::CorrectRequest = request.take_params()?;
      let result = text.correct(params).await?;
      reply::encode(result)
    },
    Route::RepositorySourceDocument => {
      let params: SourceRequest = request.take_params()?;
      match params {
        SourceRequest::BeforeAfter {
          document,
          directory,
          hide_rename_references,
        } => reply::encode(
          sources
            .open_before_after(document, directory, hide_rename_references)
            .await?,
        ),
        SourceRequest::Open {
          document,
          workspace,
          revision,
          path,
        } => {
          let path = STANDARD
            .decode(path)
            .context("source path is not valid base64")?;
          reply::encode(sources.open(document, workspace, revision, path).await?)
        },
        SourceRequest::Demand { input } => {
          reply::encode(sources.demand(input).await?)
        },
        SourceRequest::Snapshot { document } => {
          reply::encode(sources.snapshot_state(&document).await?)
        },
        SourceRequest::CloseView { document, view } => {
          sources.close_view(&document, &view).await?;
          reply::encode(reply::Closed { closed: true })
        },
        SourceRequest::Close { document } => reply::encode(reply::Closed {
          closed: sources.close_collected(&document).await,
        }),
      }
    },
  }
}
