use super::ControlToolRegistry;
use super::mcp::{CallResult, Empty, Initialization, Response, Tools};
use anyhow::{Context, Result};
use serde::{Deserialize, Serialize};
use serde_json::Value;
use tokio::io::{AsyncBufRead, AsyncWrite, AsyncWriteExt, BufReader};

/// Unknown methods and malformed call parameters retain the standalone endpoint's empty defaults.
#[derive(Deserialize, Default)]
#[serde(untagged)]
enum OptionalField<T> {
    Supplied(T),
    #[default]
    #[serde(skip)]
    Missing,
    Unsupported(serde::de::IgnoredAny),
}

impl<T: Default> OptionalField<T> {
    fn into_value(self) -> T {
        match self {
            Self::Supplied(value) => value,
            Self::Missing | Self::Unsupported(_) => T::default(),
        }
    }
}

/// The caller owns the JSON-RPC identity and the tool-specific argument shape.
#[derive(Deserialize, Default)]
#[serde(default)]
struct Request {
    id: Value,
    method: OptionalField<String>,
    params: OptionalField<CallParams>,
}

#[derive(Deserialize, Default)]
#[serde(default)]
struct CallParams {
    name: OptionalField<String>,
    arguments: Value,
}

/// Preserve the method-specific payload until the complete response is encoded.
#[derive(Serialize)]
#[serde(untagged)]
enum Payload<'a> {
    Initialization(Initialization),
    Tools(Tools<'a>),
    Call(CallResult<CallEcho<'a>>),
    Empty(Empty),
}

/// Borrow the standalone endpoint's echoed arguments without cloning their JSON tree.
#[derive(Serialize)]
struct CallEcho<'a> {
    tool: &'a str,
    arguments: &'a Value,
}

/// Run the Harness control-tool MCP server over JSONL stdio.
pub async fn run_stdio() -> Result<()> {
    serve(
        BufReader::new(forge_protocol::input::ThreadInput::new(std::io::stdin())?),
        tokio::io::stdout(),
    )
    .await
}

/// Process complete MCP frames and encode each response once at the output boundary.
async fn serve(
    input: impl AsyncBufRead + Unpin,
    mut output: impl AsyncWrite + Unpin,
) -> Result<()> {
    let definitions = ControlToolRegistry.definition_list();
    let mut input = forge_protocol::frame::JsonLineReader::new(input);
    let mut encoded = Vec::new();
    while let Some(line) = input.next_frame().await? {
        let request: Request =
            crate::codec::from_slice(&line).context("decode Harness control MCP request")?;
        let params = request.params.into_value();
        let tool = params.name.into_value();
        let result = match request.method.into_value().as_str() {
            "initialize" => Payload::Initialization(Initialization::new(env!("CARGO_PKG_VERSION"))),
            "tools/list" => Payload::Tools(Tools {
                tools: &definitions,
            }),
            "tools/call" => Payload::Call(CallResult::structured(CallEcho {
                tool: &tool,
                arguments: &params.arguments,
            })?),
            "notifications/initialized" => continue,
            _ => Payload::Empty(Empty {}),
        };
        // Publish only complete frames; a serialization failure must not leave a partial response.
        encoded.clear();
        crate::codec::to_writer(&mut encoded, &Response::success(&request.id, result))?;
        encoded.push(b'\n');
        output.write_all(&encoded).await?;
        output.flush().await?;
    }
    Ok(())
}
