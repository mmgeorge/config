//! Shared stdio framing for a real host using the production RPC types.
use forge::rpc::{HostInitialize, ShutdownResult};
use forge_harness::protocol::session::InitializeSession;
use forge_harness::session::provider::{ProviderId, ProviderLaunch};
use forge_harness::session::{InitializeRequest, SessionInfo};
use forge_protocol::{
    RpcRequest,
    credit::Consumption,
    message::{Request, Response},
};
use serde::{Deserialize, Serialize, de::DeserializeOwned};
use std::path::Path;

/// Launch the host packaged with the current test run, including relocated archives.
pub(crate) fn executable() -> std::ffi::OsString {
    std::env::var_os("NEXTEST_BIN_EXE_forge").expect("nextest supplies the Forge executable")
}

/// Route a request to its session without adding that identity to the parameters.
#[derive(Serialize)]
pub(crate) struct Envelope<'session> {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub session_id: Option<&'session str>,
    #[serde(flatten)]
    pub request: Request,
}

pub(crate) use forge_protocol::HostRequest;

pub(crate) fn routed(id: u64, session_id: Option<&str>, request: impl HostRequest) -> Envelope<'_> {
    Envelope {
        session_id,
        request: Request::new(id, request.method(), request).unwrap(),
    }
}

/// Acknowledge exactly the consumed prefix, including each line terminator.
pub(crate) fn credit(bytes: usize, frames: usize) -> Request {
    Consumption {
        bytes: bytes.try_into().unwrap(),
        frames: frames.try_into().unwrap(),
    }
    .into_request(0)
    .unwrap()
}

/// Require a successful typed result while retaining host diagnostics on failure.
pub(crate) fn result<T: DeserializeOwned>(response: &Response) -> T {
    response
        .decode_result()
        .unwrap()
        .unwrap_or_else(|| panic!("unexpected RPC failure: {response:?}"))
}

/// Negotiate the protocol version embedded in the host.
pub(crate) fn host_initialize() -> HostInitialize {
    HostInitialize {
        protocol_version: forge::WIRE_VERSION,
        ..HostInitialize::default()
    }
}

/// Start an isolated session with the built-in mock provider.
pub(crate) fn initialize(workspace: &Path, data_root: &Path, client_id: &str) -> InitializeSession {
    InitializeSession {
        services_only: false,
        use_saved_provider: false,
        attachment: None,
        initialize: InitializeRequest {
            workspace: workspace.to_str().unwrap().into(),
            data_root: data_root.to_str().unwrap().into(),
            client_id: client_id.into(),
            source_locations: Default::default(),
            provider: ProviderLaunch {
                kind: ProviderId::new("mock").unwrap(),
                command: vec!["mock".into()],
            },
            provider_launch_by_provider: Default::default(),
            model: "default".into(),
            effort: "medium".into(),
            goal_max_turns: 20,
            config_dir: None,
            permission_file: None,
            session_id: None,
            new_session_name: None,
        },
    }
}

/// Conversation opened by session initialization, absent for service-only initialization.
#[derive(Deserialize)]
pub(crate) struct SessionOpening {
    pub session: Option<SessionInfo>,
}

/// Stop the host after collecting its active work.
#[derive(Serialize)]
pub(crate) struct Shutdown {}

impl RpcRequest for Shutdown {
    const METHOD: &'static str = "host.shutdown";
    type Response = ShutdownResult;
}
