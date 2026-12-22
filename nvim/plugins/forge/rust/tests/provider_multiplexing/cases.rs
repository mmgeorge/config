//! Exercise process sharing through the real host and scripted native peers.
use super::{BrokerProcess, initialize, initialize_repository, result, routed, serial_test};
use forge::rpc::{SessionOpening, Shutdown, ShutdownResult};
use forge_harness::{
    protocol::{
        history::{TranscriptRequest, TranscriptResponse},
        input::{GetState, SubmitPrompt},
        session::{NewSessionRequest, SessionSnapshot, StopSession, StoppedSession},
    },
    provider::{ProviderId, ProviderLaunch},
};
use std::{
    path::{Path, PathBuf},
    time::{Duration, Instant},
};

#[test]
fn codex_close_keeps_sibling_turn_on_same_process() {
    assert_isolated_close("codex");
}

#[test]
fn copilot_close_keeps_sibling_turn_on_same_process() {
    assert_isolated_close("copilot");
}

#[test]
fn codex_process_loss_resumes_both_sessions_on_one_replacement() {
    assert_shared_replacement("codex");
}

#[test]
fn copilot_process_loss_resumes_both_sessions_on_one_replacement() {
    assert_shared_replacement("copilot");
}

fn assert_isolated_close(provider: &str) {
    let _serial = serial_test();
    let mut pair = SessionPair::open(provider);
    pair.assert_shared_process();
    pair.submit(3, Side::Orchard, "FORGE_SMOKE_PROMPT_HELD");
    pair.observe(|events| events.iter().any(|event| event.event == "turn"));
    pair.submit(4, Side::Nursery, "FORGE_SMOKE_PROMPT");
    pair.wait_for_replies(Side::Nursery, 1);

    pair.host
        .request(routed(5, Some(&pair.nursery), StopSession {}));
    let stopped: StoppedSession = result(&pair.host.read_response(5));
    assert_eq!(stopped.stopped, pair.nursery);
    pair.wait_for_replies(Side::Orchard, 1);

    let events = pair.events();
    let arrivals: Vec<_> = events
        .iter()
        .filter(|event| event.event == "open")
        .collect();
    let close = events.iter().find(|event| event.event == "close").unwrap();
    let turn = events.iter().find(|event| event.event == "turn").unwrap();
    assert_eq!(arrivals.len(), 2, "{events:?}");
    assert_eq!(close.process, turn.process);
    assert_ne!(close.session, turn.session);
    assert!(
        events
            .iter()
            .any(|event| event.event == "turn" && event.session == close.session),
        "{events:?}"
    );
    pair.shutdown();
}

fn assert_shared_replacement(provider: &str) {
    let _serial = serial_test();
    let mut pair = SessionPair::open(provider);
    pair.assert_shared_process();
    pair.submit(3, Side::Nursery, "FORGE_SMOKE_PROMPT");
    pair.wait_for_replies(Side::Nursery, 1);
    pair.submit(4, Side::Orchard, "FORGE_SMOKE_PROMPT");
    pair.wait_for_replies(Side::Orchard, 1);

    pair.submit(5, Side::Nursery, "FORGE_SMOKE_PROMPT_CRASH");
    pair.observe(|events| {
        events
            .iter()
            .filter(|event| event.event == "resume")
            .count()
            >= 2
    });
    let events = pair.events();
    let originals: Vec<_> = events
        .iter()
        .filter(|event| event.event == "open")
        .collect();
    let resumed: Vec<_> = events
        .iter()
        .filter(|event| event.event == "resume")
        .collect();
    assert_eq!(originals.len(), 2, "{events:?}");
    assert_eq!(resumed.len(), 2, "{events:?}");
    assert_eq!(resumed[0].process, resumed[1].process, "{events:?}");
    assert_ne!(resumed[0].process, originals[0].process, "{events:?}");
    assert_ne!(resumed[0].session, resumed[1].session, "{events:?}");
    assert!(
        resumed.iter().all(|event| {
            originals
                .iter()
                .any(|original| original.session == event.session)
        }),
        "{events:?}"
    );

    pair.submit(6, Side::Orchard, "FORGE_SMOKE_PROMPT");
    pair.wait_for_replies(Side::Orchard, 2);
    let events = pair.events();
    assert_eq!(
        events.iter().filter(|event| event.event == "crash").count(),
        1,
        "{events:?}"
    );
    pair.shutdown();
}

enum Side {
    Nursery,
    Orchard,
}

struct SessionPair {
    host: BrokerProcess,
    nursery: String,
    orchard: String,
    reply: String,
    state: tempfile::TempDir,
}

#[derive(Debug, serde::Deserialize)]
struct PeerEvent {
    event: String,
    session: String,
    process: u32,
}

impl SessionPair {
    fn open(provider: &str) -> Self {
        let state = tempfile::tempdir().unwrap();
        let workspace = state.path().join("workspace");
        std::fs::create_dir(&workspace).unwrap();
        initialize_repository(&workspace);
        let mut initialize = initialize(
            &workspace,
            &state.path().join("data"),
            "provider-multiplexing",
        );
        let config = state.path().join("config");
        std::fs::create_dir(&config).unwrap();
        initialize.initialize.config_dir = Some(config.to_str().unwrap().into());
        initialize.initialize.effort = "default".into();
        let peer = install_peer(provider, state.path());
        let trace = state.path().join("peer.jsonl");
        initialize.initialize.provider = ProviderLaunch {
            kind: ProviderId::new(provider).unwrap(),
            command: vec![
                node_executable().to_str().unwrap().to_owned(),
                peer.to_str().unwrap().to_owned(),
                "--forge-peer-trace".into(),
                trace.to_str().unwrap().to_owned(),
            ],
        };
        let mut host = BrokerProcess::start();
        host.request(routed(1, None, initialize));
        let opened: SessionOpening = result(&host.read_response(1));
        let nursery = opened.session.unwrap().id;
        host.request(routed(
            2,
            Some(&nursery),
            NewSessionRequest {
                name: Some("Orchard".into()),
                ..Default::default()
            },
        ));
        let created: SessionSnapshot = result(&host.read_response(2));
        Self {
            host,
            nursery,
            orchard: created.session.id,
            reply: format!("FORGE_SMOKE_REPLY_{provider}"),
            state,
        }
    }

    fn assert_shared_process(&mut self) {
        self.observe(|events| events.iter().filter(|event| event.event == "open").count() >= 2);
        let events = self.events();
        let opened: Vec<_> = events
            .iter()
            .filter(|event| event.event == "open")
            .collect();
        assert_eq!(opened.len(), 2, "{events:?}");
        assert_eq!(opened[0].process, opened[1].process, "{events:?}");
        assert_ne!(opened[0].session, opened[1].session, "{events:?}");
    }

    fn submit(&mut self, request_id: u64, side: Side, prompt: &str) {
        let session = side.session(&self.nursery, &self.orchard);
        self.host
            .request(routed(request_id, Some(session), SubmitPrompt::new(prompt)));
        let response = self.host.read_response(request_id);
        assert!(response.is_success(), "{response:?}");
    }

    fn wait_for_replies(&mut self, side: Side, expected: usize) {
        let session = side.session(&self.nursery, &self.orchard);
        let deadline = Instant::now() + Duration::from_secs(4);
        loop {
            let query_id = self.host.next_query_id;
            self.host.next_query_id += 1;
            self.host.request(routed(
                query_id,
                Some(session),
                TranscriptRequest::default(),
            ));
            let transcript: TranscriptResponse = result(&self.host.read_response(query_id));
            let replies = transcript
                .snapshot
                .block
                .iter()
                .flat_map(|block| block.text.rows())
                .filter(|row| row.contains(&self.reply))
                .count();
            if replies == expected {
                return;
            }
            assert!(
                Instant::now() < deadline,
                "expected {expected} replies to {session}, saw {replies}"
            );
        }
    }

    fn events(&self) -> Vec<PeerEvent> {
        super::read_optional_log(&self.state.path().join("peer.jsonl"))
            .split_inclusive('\n')
            .filter(|line| line.ends_with('\n'))
            .map(|line| serde_json::from_str(line).unwrap())
            .collect()
    }

    fn observe(&mut self, condition: impl Fn(&[PeerEvent]) -> bool) {
        let deadline = Instant::now() + Duration::from_secs(4);
        loop {
            let events = self.events();
            if condition(&events) {
                return;
            }
            assert!(
                Instant::now() < deadline,
                "native observation missing: {events:?}\nprovider notices: {:?}\n{}",
                self.host.provider_notices,
                self.host_trace()
            );
            let query_id = self.host.next_query_id;
            self.host.next_query_id += 1;
            self.host
                .request(routed(query_id, Some(&self.orchard), GetState {}));
            self.host.read_response(query_id);
            std::thread::sleep(Duration::from_millis(5));
        }
    }

    fn shutdown(mut self) {
        self.host.request(routed(7, None, Shutdown {}));
        let stopped: ShutdownResult = result(&self.host.read_response(7));
        assert!(stopped.shutdown);
        assert!(self.host.child.wait().unwrap().success());
    }

    fn host_trace(&self) -> String {
        let root = forge_harness::storage::state::directory(&self.state.path().join("data"));
        let trace = super::read_optional_log(&root.join("harness-trace.jsonl"));
        let recent = trace.lines().rev().take(12).collect::<Vec<_>>();
        recent.into_iter().rev().collect::<Vec<_>>().join("\n")
    }
}

impl Side {
    fn session<'a>(&self, nursery: &'a str, orchard: &'a str) -> &'a str {
        match self {
            Self::Nursery => nursery,
            Self::Orchard => orchard,
        }
    }
}

fn install_peer(provider: &str, directory: &Path) -> PathBuf {
    let peer = match provider {
        "codex" => include_str!("../../../tests/fixtures/provider_smoke/codex.cjs"),
        "copilot" => include_str!("../../../tests/fixtures/provider_smoke/copilot.cjs"),
        _ => panic!("no multiplexing peer for {provider}"),
    };
    let script = directory.join(format!("{provider}.cjs"));
    std::fs::write(&script, peer).unwrap();
    std::fs::write(
        directory.join("conversation.cjs"),
        include_str!("../../../tests/fixtures/provider_smoke/conversation.cjs"),
    )
    .unwrap();
    script
}

fn node_executable() -> PathBuf {
    let path = std::env::var_os("PATH").expect("PATH must include Node.js");
    let executable = format!("node{}", std::env::consts::EXE_SUFFIX);
    std::env::split_paths(&path)
        .map(|entry| entry.join(&executable))
        .find(|candidate| candidate.is_file())
        .expect("provider multiplexing tests require Node.js")
}
