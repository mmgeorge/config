//! Decode Harness requests and bind them to their originating connection.

use {
  super::{CommandIdentity, request_queue::RequestTurn},
  crate::{error::Result, protocol::{RuntimeMethod, input::ApplyInput}},
  forge_protocol::{message::Request, outbound::MessageSender},
};

/// An incoming Harness request with its output channel and place in arrival order.
pub struct RuntimeMessage {
  pub(super) session_id: Option<String>,
  pub(super) request: RuntimeRequest,
  pub(super) turn: Option<RequestTurn>,
  pub(super) sender: MessageSender,
}

pub(super) enum RuntimeRequest {
  Input(InputRequest),
  Question(QuestionRequest),
  Preview(u64, serde_json::Result<crate::protocol::session::SessionPreviewRequest>),
  Transcript(u64, serde_json::Result<crate::protocol::history::TranscriptRequest>),
  Host { method: RuntimeMethod, request: Request },
  Active { method: RuntimeMethod, request: Request },
}

impl RuntimeRequest {
  pub(super) fn decode(method: RuntimeMethod, mut request: Request) -> Self {
    match method {
      RuntimeMethod::SessionInputApply => Self::Input(InputRequest::decode(request)),
      RuntimeMethod::SessionQuestionAnswerBatch | RuntimeMethod::SessionQuestionAnswer => {
        let payload = QuestionPayload::decode(method, &mut request);
        Self::Question(QuestionRequest { method, request, payload })
      },
      // A supplied command identity, including null, requires normal command validation.
      RuntimeMethod::SessionPreview if request.params.get("_command").is_none() => {
        Self::Preview(request.id, request.take_params())
      },
      RuntimeMethod::SessionTranscriptGet if request.params.get("_command").is_none() => {
        Self::Transcript(request.id, request.take_params())
      },
      _ if method != RuntimeMethod::SessionStop && forge_protocol::contract::method_policy(&request.method)
        .is_some_and(|policy| policy.session_access == forge_protocol::method_policy::SessionAccess::Required) => {
        Self::Active { method, request }
      },
      _ => Self::Host { method, request },
    }
  }
}

pub(super) struct InputRequest {
  pub(super) id: u64,
  pub(super) command: serde_json::Result<Option<CommandIdentity>>,
  pub(super) input: serde_json::Result<ApplyInput>,
}

impl InputRequest {
  fn decode(mut request: Request) -> Self {
    let command = request.take_command::<CommandIdentity>();
    let input = (|| {
      if let Ok(Some(identity)) = &command {
        request.supply_operation_id(&identity.id)?;
      }
      request.take_params()
    })();
    Self { id: request.id, command, input }
  }
}

pub(super) struct QuestionRequest {
  pub(super) method: RuntimeMethod,
  pub(super) request: Request,
  pub(super) payload: Result<Option<QuestionPayload>>,
}

/// Decode user answers at the protocol boundary. Batch receipts belong to the
/// whole answer set.
pub(super) enum QuestionPayload {
  Command(crate::session::questions::QuestionCommand),
  Batch(crate::session::questions::QuestionBatch),
}

impl QuestionPayload {
  fn decode(method: RuntimeMethod, request: &mut Request) -> Result<Option<Self>> {
    match method {
      RuntimeMethod::SessionQuestionAnswerBatch => Ok(Some(Self::Batch(request.take_params()?))),
      RuntimeMethod::SessionQuestionAnswer if request.params.get("command").is_some() => {
        let answer: crate::protocol::question::Answer = request.decode_params()?;
        Ok(Some(Self::Command(answer.command)))
      },
      _ => Ok(None),
    }
  }
}
