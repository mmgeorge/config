//! Render Mermaid diagrams and manage jobs for one editor connection.

use {
  crate::{
    HostError,
    error::{Context, Result},
  },
  base64::{Engine, engine::general_purpose::STANDARD},
  forge_protocol::{Commands, Handler, RpcRequest},
  merman::{
    MermaidEngine, OperationControl, ParseOptions, PngRequest, RenderOutput, Renderer,
    SourcePresentationConfig, SvgRequest,
    svg::export::{NativeFontOptions, RasterFitBox, RasterOptions},
  },
  serde::{Deserialize, Serialize},
  std::{
    collections::{HashMap, hash_map::Entry},
    num::NonZeroU32,
    sync::{Arc, Mutex},
  },
  tiny_skia::{Color, Pixmap, PixmapPaint, Transform},
  tokio::sync::Notify,
};

/// Track diagram jobs for one editor connection.
#[derive(Default)]
pub(crate) struct DiagramRenderer {
  jobs: Arc<DiagramJobs>,
}

impl DiagramRenderer {
  /// Close render admission, cancel outstanding jobs, and wait for their
  /// workers to finish.
  pub(crate) async fn shutdown(&self) -> Result<()> {
    let drained = self.jobs.drained.notified();
    {
      let mut state = self.jobs.state.lock().expect("diagram jobs lock poisoned");
      state.closed = true;
      if state.active.is_empty() {
        return Ok(());
      }
      for control in state.active.values() {
        control.cancel();
      }
    }
    tokio::time::timeout(crate::SHUTDOWN_DEADLINE, drained).await.context("wait for cancelled diagram renders")
  }

  /// Register a render in wire order so cancellation can reach it before the
  /// worker starts.
  fn prepare(&self, params: RenderRequest) -> Result<DiagramRender> {
    let grid = params.grid.map(InlineGrid::new).transpose()?;
    let mut state = self.jobs.state.lock().expect("diagram jobs lock poisoned");
    if state.closed {
      return Err(crate::HostError::Rejected("Diagram rendering is closed".into()));
    }
    let Entry::Vacant(entry) = state.active.entry(params.id)
    else {
      return Err(crate::HostError::Rejected("Diagram render ID is already in use".into()));
    };
    let control = OperationControl::new();
    entry.insert(control.clone());
    Ok(DiagramRender {
      source: params.source,
      grid,
      job: RenderJob {
        id: params.id,
        control,
        jobs: Arc::clone(&self.jobs),
      },
    })
  }

  /// Request cancellation of the matching render, if it still owns work.
  fn cancel(&self, params: CancelRequest) -> Cancelled {
    let state = self.jobs.state.lock().expect("diagram jobs lock poisoned");
    if let Some(control) = state.active.get(&params.id) {
      control.cancel();
    }
    Cancelled {}
  }
}

impl Commands<HostError> for DiagramRenderer {
  fn register(self: Arc<Self>, mut add: impl FnMut(&'static str, Handler<HostError>)) {
    let renderer = Arc::clone(&self);
    add(RenderRequest::METHOD, Box::new(move |context, mut request| {
      let render = renderer.prepare(request.take_params()?)?;
      Ok(Box::pin(async move {
        let result = render.render().await?;
        context.reply(result).await?;
        Ok(())
      }))
    }));
    add("plan.diagram.cancel", Box::new(move |context, mut request| {
      let params = request.take_params()?;
      let renderer = Arc::clone(&self);
      Ok(Box::pin(async move {
        context.reply(renderer.cancel(params)).await?;
        Ok(())
      }))
    }));
  }
}

/// Mermaid source and optional terminal grid for a single render.
#[derive(Deserialize, Serialize)]
pub struct RenderRequest {
  pub id: u64,
  pub source: String,
  pub grid: Option<GridRequest>,
}

impl RpcRequest for RenderRequest {
  type Response = RenderResult;

  const METHOD: &'static str = "plan.diagram.render";
}

/// Identity of the render to cancel.
#[derive(Deserialize)]
struct CancelRequest {
  id: u64,
}

#[derive(Serialize)]
struct Cancelled {}

/// A complete PNG encoded for the JSON connection.
#[derive(Serialize, Deserialize)]
pub struct RenderResult {
  pub png_base64: String,
}

/// Own an admitted render until the blocking worker finishes.
struct DiagramRender {
  job: RenderJob,
  source: String,
  grid: Option<InlineGrid>,
}

impl DiagramRender {
  /// Render the PNG on a blocking worker.
  async fn render(self) -> Result<RenderResult> {
    tokio::task::spawn_blocking(move || {
      let DiagramRender { job, source, grid } = self;
      let png = render_png(&source, grid, &job.control)?;
      checkpoint(&job.control)?;
      let png_base64 = STANDARD.encode(png);
      checkpoint(&job.control)?;
      Ok(RenderResult { png_base64 })
    })
    .await
    .context("Join plan diagram renderer")?
  }
}

#[derive(Default)]
struct DiagramJobs {
  state: Mutex<JobState>,
  drained: Notify,
}

#[derive(Default)]
struct JobState {
  closed: bool,
  active: HashMap<u64, OperationControl>,
}

struct RenderJob {
  id: u64,
  control: OperationControl,
  jobs: Arc<DiagramJobs>,
}

impl Drop for RenderJob {
  fn drop(&mut self) {
    let mut state = self.jobs.state.lock().expect("diagram jobs lock poisoned");
    state.active.remove(&self.id);
    if state.active.is_empty() {
      self.jobs.drained.notify_waiters();
    }
  }
}

/// Bound inline output to the editor's terminal cell grid.
#[derive(Deserialize, Serialize)]
pub struct GridRequest {
  pub cell_width: NonZeroU32,
  pub cell_height: NonZeroU32,
  pub max_columns: NonZeroU32,
}

struct InlineGrid {
  cell_width: NonZeroU32,
  cell_height: NonZeroU32,
  max_width: u32,
}

impl InlineGrid {
  fn new(request: GridRequest) -> Result<Self> {
    let GridRequest {
      cell_width,
      cell_height,
      max_columns,
    } = request;
    let max_width = cell_width
      .get()
      .checked_mul(max_columns.get())
      .context("Inline width overflow")?;
    Ok(Self {
      cell_width,
      cell_height,
      max_width,
    })
  }
}

fn render_png(
  source: &str,
  grid: Option<InlineGrid>,
  control: &OperationControl,
) -> Result<Vec<u8>> {
  checkpoint(control)?;
  let request = png_request(grid.as_ref(), control)?;
  let renderer = Renderer::new()
    .with_presentation_engine(MermaidEngine::new().with_site_config(diagram_theme()?))
    .with_parse_options(ParseOptions::strict());
  let RenderOutput::Png(Some(image)) = renderer
    .render(merman::RenderRequest::png(source, control.clone(), request))
    .map_err(|source| crate::HostError::External {
      operation: "Render Mermaid plan flow",
      source: Box::new(source),
    })?
  else {
    return Err(crate::HostError::Rejected("Expected a Mermaid plan flow".into()));
  };
  checkpoint(control)?;
  let plan = image.plan();
  match grid {
    Some(grid) => align_to_grid(image.into_bytes(), plan.width_px, plan.height_px, &grid),
    None => Ok(image.into_bytes()),
  }
}

fn png_request(grid: Option<&InlineGrid>, control: &OperationControl) -> Result<PngRequest> {
  let fonts = NativeFontOptions::default()
    .with_system_fonts(true)
    .load(control)
    .map_err(|source| crate::HostError::External {
      operation: "Load fonts for the plan diagram",
      source: Box::new(source),
    })?;
  let environment = merman::svg::SvgEnvironment::deterministic()
    .with_native_font_context(fonts)
    .map_err(|source| crate::HostError::External {
      operation: "Configure fonts for the plan diagram",
      source: Box::new(source),
    })?;
  Ok(PngRequest {
    svg: SvgRequest {
      environment,
      ..SvgRequest::default()
    },
    options: RasterOptions {
      matte: Some("#000000".into()),
      fit_to: grid.map(|grid| RasterFitBox::width(grid.max_width)),
      ..RasterOptions::default()
    },
  })
}

fn checkpoint(control: &OperationControl) -> Result<()> {
  control
    .checkpoint()
    .map_err(|source| crate::HostError::External {
      operation: "Render Mermaid plan flow",
      source: Box::new(source),
    })
}

/// Translate the editor palette at Merman's site configuration boundary.
fn diagram_theme() -> Result<SourcePresentationConfig> {
  #[derive(Serialize)]
  #[serde(rename_all = "camelCase")]
  struct Theme {
    theme: &'static str,
    font_family: &'static str,
    theme_variables: Palette,
  }

  #[derive(Serialize)]
  #[serde(rename_all = "camelCase")]
  struct Palette {
    background: &'static str,
    primary_color: &'static str,
    primary_border_color: &'static str,
    primary_text_color: &'static str,
    line_color: &'static str,
    secondary_color: &'static str,
    tertiary_color: &'static str,
    actor_bkg: &'static str,
    actor_border: &'static str,
    actor_text_color: &'static str,
    signal_color: &'static str,
    signal_text_color: &'static str,
    note_bkg_color: &'static str,
    note_text_color: &'static str,
  }

  let theme = Theme {
    theme: "dark",
    font_family: "Arial, Helvetica, sans-serif",
    theme_variables: Palette {
      background: "#000000",
      primary_color: "#171717",
      primary_border_color: "#737373",
      primary_text_color: "#eeeeee",
      line_color: "#a3a3a3",
      secondary_color: "#202020",
      tertiary_color: "#101010",
      actor_bkg: "#171717",
      actor_border: "#737373",
      actor_text_color: "#eeeeee",
      signal_color: "#a3a3a3",
      signal_text_color: "#eeeeee",
      note_bkg_color: "#202020",
      note_text_color: "#eeeeee",
    },
  };
  Ok(SourcePresentationConfig::from_value(serde_json::to_value(theme)?))
}

fn align_to_grid(png: Vec<u8>, width: u32, height: u32, grid: &InlineGrid) -> Result<Vec<u8>> {
  let padded_width = width
    .checked_next_multiple_of(grid.cell_width.get())
    .context("Padded width overflow")?;
  let padded_height = height
    .checked_next_multiple_of(grid.cell_height.get())
    .context("Padded height overflow")?;
  if (padded_width, padded_height) == (width, height) {
    return Ok(png);
  }

  let image = Pixmap::decode_png(&png).map_err(|source| crate::HostError::External {
    operation: "Decode diagram PNG for padding",
    source: Box::new(source),
  })?;
  let mut canvas = Pixmap::new(padded_width, padded_height).context("Allocate padded diagram")?;
  canvas.fill(Color::BLACK);
  canvas.draw_pixmap(0, 0, image.as_ref(), &PixmapPaint::default(), Transform::identity(), None);
  canvas
    .encode_png()
    .map_err(|source| crate::HostError::External {
      operation: "Encode padded diagram PNG",
      source: Box::new(source),
    })
}

#[cfg(test)]
mod tests {
  use super::*;

  #[tokio::test]
  async fn cancellation_reaches_admitted_render_before_worker_starts() -> Result<()> {
    let renderer = DiagramRenderer::default();
    let render = renderer.prepare(RenderRequest {
      id: 7,
      source: "invalid diagram".into(),
      grid: None,
    })?;
    renderer.cancel(CancelRequest { id: 7 });
    let failure = render
      .render()
      .await
      .err()
      .context("Expected cancellation")?;
    let crate::HostError::External { source, .. } = failure
    else {
      panic!("Expected cooperative cancellation, got {failure}");
    };
    assert!(source.is::<merman::OperationCancelled>());
    renderer.shutdown().await
  }

  #[tokio::test(start_paused = true)]
  async fn shutdown_reports_a_render_that_never_releases_its_job() -> Result<()> {
    let renderer = DiagramRenderer::default();
    let render = renderer.prepare(RenderRequest { id: 9, source: String::new(), grid: None })?;
    let error = renderer.shutdown().await.unwrap_err();
    assert!(matches!(error.kind(), crate::HostError::Elapsed(_)));
    drop(render);
    renderer.shutdown().await
  }

  #[test]
  fn inline_padding_preserves_pixels() -> std::result::Result<(), Box<dyn std::error::Error>> {
    let grid = InlineGrid::new(GridRequest {
      cell_width: 12.try_into()?,
      cell_height: 24.try_into()?,
      max_columns: 2.try_into()?,
    })?;
    let mut image = Pixmap::new(17, 25).context("Create test diagram")?;
    image.fill(Color::from_rgba8(163, 163, 163, 255));
    let png = align_to_grid(image.encode_png()?, image.width(), image.height(), &grid)?;
    let padded = Pixmap::decode_png(&png)?;
    assert_eq!((padded.width(), padded.height()), (24, 48));
    assert_eq!(padded.pixel(16, 24), image.pixel(16, 24));
    let black = Some(Color::BLACK.premultiply().to_color_u8());
    assert_eq!(padded.pixel(17, 24), black);
    assert_eq!(padded.pixel(16, 25), black);
    assert_eq!(align_to_grid(png.clone(), 24, 48, &grid)?, png);
    Ok(())
  }
}
