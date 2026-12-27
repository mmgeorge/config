use std::io::{Read, Write};
use std::num::NonZeroU32;

use forge_host::{Context, Result};
use merman::{
    MermaidEngine, OperationControl, ParseOptions, PngRequest, RenderOutput, RenderRequest,
    Renderer, SourcePresentationConfig, SvgRequest,
    svg::export::{NativeFontOptions, RasterFitBox, RasterOptions},
};
use serde::Serialize;
use tiny_skia::{Color, Pixmap, PixmapPaint, Transform};

#[derive(clap::Args)]
pub struct RenderPlanFlow {
    /// Terminal cell width in pixels for an inline render.
    #[arg(long, requires_all = ["cell_height", "max_columns"])]
    cell_width: Option<NonZeroU32>,
    /// Terminal cell height in pixels for an inline render.
    #[arg(long, requires = "cell_width")]
    cell_height: Option<NonZeroU32>,
    /// Available text columns for an inline render.
    #[arg(long, requires = "cell_width")]
    max_columns: Option<NonZeroU32>,
}

struct InlineGrid {
    cell_width: NonZeroU32,
    cell_height: NonZeroU32,
    max_width: u32,
}

impl InlineGrid {
    fn new(width: NonZeroU32, height: NonZeroU32, columns: NonZeroU32) -> Result<Self> {
        let max_width = width
            .get()
            .checked_mul(columns.get())
            .context("Inline width overflow")?;
        Ok(Self {
            cell_width: width,
            cell_height: height,
            max_width,
        })
    }
}

/// Render a plan from stdin as a PNG on stdout, optionally aligned to terminal cells.
pub(super) fn render(options: RenderPlanFlow) -> Result<()> {
    let grid = match (options.cell_width, options.cell_height, options.max_columns) {
        (Some(width), Some(height), Some(columns)) => Some(InlineGrid::new(width, height, columns)?),
        (None, None, None) => None,
        _ => {
            return Err(forge_host::HostError::Rejected(
                "An inline diagram requires cell width, cell height, and columns".into(),
            ));
        }
    };
    write(std::io::stdin().lock(), std::io::stdout().lock(), grid)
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
    Ok(SourcePresentationConfig::from_value(serde_json::to_value(
        theme,
    )?))
}

/// Render one UTF-8 Mermaid flow and write a complete PNG after rendering succeeds.
fn write(
    mut input: impl Read,
    mut output: impl Write,
    grid: Option<InlineGrid>,
) -> Result<()> {
    let mut source = String::new();
    input.read_to_string(&mut source)?;
    let control = OperationControl::new();
    let fonts = NativeFontOptions::default()
        .with_system_fonts(true)
        .load(&control)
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
    let config = diagram_theme()?;
    let renderer = Renderer::new()
        .with_presentation_engine(MermaidEngine::new().with_site_config(config))
        .with_parse_options(ParseOptions::strict());
    let request = PngRequest {
        svg: SvgRequest {
            environment,
            ..SvgRequest::default()
        },
        options: RasterOptions {
            matte: Some("#000000".into()),
            fit_to: grid
                .as_ref()
                .map(|grid| RasterFitBox::width(grid.max_width)),
            ..RasterOptions::default()
        },
    };
    let RenderOutput::Png(Some(image)) = renderer
        .render(RenderRequest::png(&source, control, request))
        .map_err(|source| crate::HostError::External {
            operation: "Render Mermaid plan flow",
            source: Box::new(source),
        })?
    else {
        return Err(crate::HostError::Rejected(
            "Expected a Mermaid plan flow".into(),
        ));
    };
    let plan = image.plan();
    let png = match grid {
        Some(grid) => align_to_grid(image.into_bytes(), plan.width_px, plan.height_px, &grid)?,
        None => image.into_bytes(),
    };
    output.write_all(&png).context("Write plan flow PNG")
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
    canvas.draw_pixmap(
        0,
        0,
        image.as_ref(),
        &PixmapPaint::default(),
        Transform::identity(),
        None,
    );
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

    #[test]
    fn inline_padding_preserves_pixels() -> std::result::Result<(), Box<dyn std::error::Error>> {
        let grid = InlineGrid::new(12.try_into()?, 24.try_into()?, 2.try_into()?)?;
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
