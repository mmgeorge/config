use std::io::{Read, Write};

use anyhow::{Context, Result};
use merman::{
    MermaidEngine, OperationControl, ParseOptions, PngRequest, RenderOutput, RenderRequest,
    Renderer, SourcePresentationConfig, SvgRequest,
    svg::export::{NativeFontOptions, RasterOptions},
};
use serde_json::json;

/// Render one UTF-8 Mermaid flow and write a complete PNG after rendering succeeds.
pub(super) fn write(mut input: impl Read, mut output: impl Write) -> Result<()> {
    let mut source = String::new();
    input.read_to_string(&mut source)?;
    let control = OperationControl::new();
    let fonts = NativeFontOptions::default()
        .with_system_fonts(true)
        .load(&control)
        .context("Load fonts for the plan diagram")?;
    let environment =
        merman::svg::SvgEnvironment::deterministic().with_native_font_context(fonts)?;
    let config = SourcePresentationConfig::from_value(json!({
        "theme": "dark",
        "fontFamily": "Arial, Helvetica, sans-serif",
        "themeVariables": {
            "background": "#000000",
            "primaryColor": "#171717",
            "primaryBorderColor": "#737373",
            "primaryTextColor": "#eeeeee",
            "lineColor": "#a3a3a3",
            "secondaryColor": "#202020",
            "tertiaryColor": "#101010",
            "actorBkg": "#171717",
            "actorBorder": "#737373",
            "actorTextColor": "#eeeeee",
            "signalColor": "#a3a3a3",
            "signalTextColor": "#eeeeee",
            "noteBkgColor": "#202020",
            "noteTextColor": "#eeeeee"
        }
    }));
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
            ..RasterOptions::default()
        },
    };
    let RenderOutput::Png(Some(image)) = renderer
        .render(RenderRequest::png(&source, control, request))
        .context("Render Mermaid plan flow")?
    else {
        anyhow::bail!("Expected a Mermaid plan flow");
    };
    output
        .write_all(image.bytes())
        .context("Write plan flow PNG")
}
