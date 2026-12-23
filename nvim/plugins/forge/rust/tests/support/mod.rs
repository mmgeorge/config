//! Shared stdio framing for a real host using the production RPC types.
use forge::rpc::InitializeSession;
use forge_harness::session::provider::{ProviderId, ProviderLaunch};
use forge_harness::session::state::InitializeRequest;
use forge_protocol::{
    RpcRequest,
    credit::Consumption,
    message::{Request, Response},
};
use serde::{Serialize, de::DeserializeOwned};
use std::path::Path;

/// Launch the host packaged with the current test run, including relocated archives.
pub fn executable() -> std::ffi::OsString {
    std::env::var_os("NEXTEST_BIN_EXE_forge").expect("nextest supplies the Forge executable")
}

/// Route a request to its session without adding that identity to the parameters.
#[derive(Serialize)]
pub struct Envelope<'session> {
    #[serde(skip_serializing_if = "Option::is_none")]
    session_id: Option<&'session str>,
    #[serde(flatten)]
    pub request: Request,
}

pub use forge_protocol::HostRequest;

pub fn routed(id: u64, session_id: Option<&str>, request: impl HostRequest) -> Envelope<'_> {
    Envelope {
        session_id,
        request: Request::new(id, request.method(), request).unwrap(),
    }
}

/// Acknowledge exactly the consumed prefix, including each line terminator.
pub fn credit(bytes: usize, frames: usize) -> Request {
    Consumption {
        bytes: bytes.try_into().unwrap(),
        frames: frames.try_into().unwrap(),
    }
    .into_request(0)
    .unwrap()
}

/// Require a successful typed result while retaining host diagnostics on failure.
pub fn result<T: DeserializeOwned>(response: &Response) -> T {
    response
        .decode_result()
        .unwrap()
        .unwrap_or_else(|| panic!("unexpected RPC failure: {response:?}"))
}

/// Start an isolated session with the built-in mock provider.
pub fn initialize(workspace: &Path, data_root: &Path, client_id: &str) -> InitializeSession {
    InitializeSession {
        services_only: false,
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
            background: false,
            config_dir: None,
            permission_file: None,
            session_id: None,
            new_session_name: None,
        },
    }
}
