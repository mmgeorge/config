//! An LSP rename writes files only after the same approval a provider edit needs.
use forge_harness::error::{Context, Result};
use forge_harness::protocol::approval::{ApprovalAnswer, PermissionApprovalRequest, Resolve};
use forge_harness::protocol::lsp::Respond;
use forge_harness::protocol::session::NewSessionRequest;
use forge_provider_api::PromptRequest;
use forge_provider_api::host_tools::{ToolCall, ToolCallId, ToolReply};
use forge_provider_api::turn::{TurnEndReason, TurnOutcome};
use forge_test::SessionFixture;
use forge_test::provider::{HeldTurn, held_provider};
use serde::{Deserialize, Serialize};
use tokio::task::JoinHandle;

const BEFORE: &str = "fn subtotal() {}\n";
const AFTER: &str = "fn net_total() {}\n";
const FILES: [&str; 2] = ["invoice.rs", "ledger.rs"];

/// Workspace writes that ask first, as a saved `ask` rule makes every file edit do.
const ASK_BEFORE_EDITS: &str =
    "[permission.read]\n\"*\" = \"allow\"\n\n[permission.edit]\n\"*\" = \"ask\"\n";

#[derive(Serialize)]
struct RenameFunction {
    workspace: Workspace,
    path: &'static str,
    line: u32,
    column: u32,
    new_name: &'static str,
}

#[derive(Serialize)]
struct Workspace {
    path: &'static str,
    language: &'static str,
}

#[derive(Serialize)]
struct Prepared {
    operations: Vec<TextEdit>,
}

#[derive(Serialize)]
struct TextEdit {
    kind: &'static str,
    path: String,
    before: String,
    after: String,
    edits: u32,
}

#[derive(Deserialize)]
struct EditorCallback {
    id: String,
}

#[derive(Deserialize)]
struct Review {
    kind: String,
    data: PermissionApprovalRequest,
}

/// One turn that called the rename tool, with two workspace files for the rename to change.
struct RenameTurn {
    test: SessionFixture,
    turn: HeldTurn,
    turns: tokio::sync::mpsc::UnboundedReceiver<HeldTurn>,
    reply: JoinHandle<std::result::Result<ToolReply, forge_provider_api::ProviderError>>,
}

impl RenameTurn {
    async fn start(rules: Option<&str>) -> Result<Self> {
        let state = forge_test::TestState::new()?;
        for file in FILES {
            std::fs::write(state.path().join(file), BEFORE)?;
        }
        if let Some(rules) = rules {
            std::fs::create_dir_all(state.path().join("data"))?;
            std::fs::write(state.path().join("data/permissions.toml"), rules)?;
        }
        let providers = forge_test::provider::MockProvider::default();
        let (native, mut turns) = held_provider(crate::descriptor());
        providers.session(crate::with_models(native));
        let mut test = SessionFixture::builder()
            .state(state)
            .provider(providers)
            .open()
            .await?;
        test.submit("Rename the subtotal function").await?;
        let turn = turns.recv().await.context("missing rename turn")?;
        let reply = tokio::spawn(call_rename(turn.request.clone()));
        Ok(Self {
            test,
            turn,
            turns,
            reply,
        })
    }

    /// Answer the editor's preparation request with one edit per file.
    async fn prepare(&mut self, before: &str, after: &str) -> Result<()> {
        let EditorCallback { id } = self
            .test
            .client
            .wait_for_event::<EditorCallback>(|event, _| event == "lsp.mutation")
            .await?;
        let operations = FILES
            .map(|file| TextEdit {
                kind: "text",
                path: self.path(file),
                before: before.into(),
                after: after.into(),
                edits: 1,
            })
            .into();
        let prepared = Respond {
            id,
            result: Prepared { operations },
            failure: None,
        };
        let session = self.test.session.clone();
        self.test.client.rpc(Some(&session), prepared).await?;
        Ok(())
    }

    async fn approval(&mut self) -> Result<PermissionApprovalRequest> {
        let review = self
            .test
            .client
            .wait_for_event::<Review>(|_, update| update.kind == "approval_requested")
            .await?;
        Ok(review.data)
    }

    /// Give every file in the prompt the same answer.
    async fn answer(&mut self, request: PermissionApprovalRequest, choice: &str) -> Result<()> {
        let resolve = Resolve {
            approval_id: request.request_id.into(),
            answer_list: request
                .targets
                .iter()
                .map(|target| ApprovalAnswer {
                    item_id: target.target_id.as_str().into(),
                    choice_id: choice.into(),
                })
                .collect(),
        };
        let session = self.test.session.clone();
        self.test.client.rpc(Some(&session), resolve).await?;
        Ok(())
    }

    /// Get the path as the approval prompt names it.
    fn path(&self, file: &str) -> String {
        let root = self.test.state.path().canonicalize();
        let path = root.expect("fixture workspace exists").join(file);
        path.to_string_lossy()
            .trim_start_matches(r"\\?\")
            .to_owned()
    }

    fn contents(&self) -> Result<Vec<String>> {
        FILES
            .iter()
            .map(|file| Ok(std::fs::read_to_string(self.test.state.path().join(file))?))
            .collect()
    }

    async fn finish(self) -> Result<()> {
        self.turn.finish(TurnOutcome::Completed {
            stop_reason: TurnEndReason::Normal,
        })?;
        self.test.shutdown().await
    }
}

async fn call_rename(
    request: PromptRequest,
) -> std::result::Result<ToolReply, forge_provider_api::ProviderError> {
    let call = ToolCall::new(
        ToolCallId::new("rename-subtotal").expect("call identity is nonempty"),
        "lsp_rename_symbol",
        RenameFunction {
            workspace: Workspace {
                path: ".",
                language: "rust",
            },
            path: "ledger.rs",
            line: 1,
            column: 4,
            new_name: "net_total",
        },
    )
    .expect("rename arguments serialize");
    request.provider_tools.call(&request.scope, call).await
}

/// The prepared edits carry both versions of each file, so a large rename exceeds one output frame.
#[tokio::test]
async fn a_large_rename_the_rules_allow_is_applied_without_asking() -> Result<()> {
    let before = "fn subtotal() {}\n// Größe in Metern\n".repeat(20_000);
    let after = before.replace("subtotal", "net_total");
    assert!(before.len() > 512 * 1024);
    let mut rename = RenameTurn::start(None).await?;
    for file in FILES {
        std::fs::write(rename.test.state.path().join(file), &before)?;
    }
    rename.prepare(&before, &after).await?;
    let reply = (&mut rename.reply).await??;
    assert!(!reply.is_failure(), "{}", reply.text);
    assert!(rename.contents()?.iter().all(|contents| *contents == after));
    rename.finish().await
}

#[tokio::test]
async fn an_ask_rule_shows_every_file_before_the_rename_is_applied() -> Result<()> {
    let mut rename = RenameTurn::start(Some(ASK_BEFORE_EDITS)).await?;
    rename.prepare(BEFORE, AFTER).await?;
    let request = rename.approval().await?;
    let paths = FILES.map(|file| rename.path(file));
    let shown: Vec<_> = request
        .targets
        .iter()
        .map(|target| target.detail.clone())
        .collect();
    assert_eq!(shown, paths);
    let reason = request
        .reason
        .as_ref()
        .context("the prompt has no reason")?;
    for text in ["LSP rename", "net_total", &paths[0], &paths[1]] {
        assert!(reason.as_str().contains(text), "{text}: {reason}");
    }
    assert_eq!(rename.contents()?, [BEFORE, BEFORE]);

    rename.answer(request, "allow_once").await?;
    let reply = (&mut rename.reply).await??;
    assert!(!reply.is_failure(), "{}", reply.text);
    assert_eq!(rename.contents()?, [AFTER, AFTER]);
    rename.finish().await
}

#[tokio::test]
async fn a_pending_rename_returns_busy_to_another_session_on_the_same_editor() -> Result<()> {
    let mut rename = RenameTurn::start(Some(ASK_BEFORE_EDITS)).await?;
    rename.prepare(BEFORE, AFTER).await?;
    let approval = rename.approval().await?;
    let other = rename
        .test
        .client
        .rpc(Some(&rename.test.session), NewSessionRequest::default())
        .await?
        .session
        .id;
    rename
        .test
        .client
        .submit(&other, "rename", "Rename the subtotal function")
        .await?;
    let turn = rename.turns.recv().await.context("missing second turn")?;
    let reply = call_rename(turn.request.clone()).await?;
    turn.finish(crate::fixtures::normal_turn_outcome())?;
    assert!(
        reply.is_failure() && reply.text.contains("busy:"),
        "{}",
        reply.text
    );
    assert_eq!(rename.contents()?, [BEFORE, BEFORE]);
    rename.answer(approval, "allow_once").await?;
    let reply = (&mut rename.reply).await??;
    assert!(!reply.is_failure(), "{}", reply.text);
    assert_eq!(rename.contents()?, [AFTER, AFTER]);
    rename.finish().await
}

#[tokio::test]
async fn a_rejected_rename_changes_nothing() -> Result<()> {
    let mut rename = RenameTurn::start(Some(ASK_BEFORE_EDITS)).await?;
    rename.prepare(BEFORE, AFTER).await?;
    let request = rename.approval().await?;
    rename.answer(request, "deny_once").await?;
    assert!((&mut rename.reply).await??.is_failure());
    assert_eq!(rename.contents()?, [BEFORE, BEFORE]);
    rename.finish().await
}

#[tokio::test]
async fn stopping_the_turn_cancels_a_rename_awaiting_approval() -> Result<()> {
    let mut rename = RenameTurn::start(Some(ASK_BEFORE_EDITS)).await?;
    rename.prepare(BEFORE, AFTER).await?;
    rename.approval().await?;
    let session = rename.test.session.clone();
    rename.test.client.cancel_turn(&session).await?;
    let reply = (&mut rename.reply).await?;
    assert!(!reply.is_ok_and(|reply| !reply.is_failure()));
    assert_eq!(rename.contents()?, [BEFORE, BEFORE]);
    rename.test.shutdown().await
}

/// An approval covers only the edit the user reviewed.
#[tokio::test]
async fn a_file_changed_during_the_approval_refuses_the_whole_rename() -> Result<()> {
    let mut rename = RenameTurn::start(Some(ASK_BEFORE_EDITS)).await?;
    rename.prepare(BEFORE, AFTER).await?;
    let request = rename.approval().await?;
    let edited = "fn subtotal() {}\nfn shipping() {}\n";
    std::fs::write(rename.test.state.path().join("ledger.rs"), edited)?;
    rename.answer(request, "allow_once").await?;
    let reply = (&mut rename.reply).await??;
    assert!(reply.is_failure());
    assert!(reply.text.contains("source_changed"), "{}", reply.text);
    assert_eq!(rename.contents()?, [BEFORE, edited]);
    rename.finish().await
}

#[tokio::test]
async fn planning_refuses_a_rename() -> Result<()> {
    let providers = forge_test::provider::MockProvider::default();
    let (native, mut turns) = held_provider(crate::descriptor());
    providers.session(crate::with_models(native));
    let mut test = SessionFixture::builder().provider(providers).open().await?;
    let ledger = test.state.path().join("ledger.rs");
    std::fs::write(&ledger, BEFORE)?;
    test.client
        .rpc(
            Some(&test.session),
            forge_test::protocol::task::TaskCommand::plan("plan", "Rename the subtotal function"),
        )
        .await?;
    let turn = turns.recv().await.context("planning never started")?;
    let offers = |name: &str| turn.request.tools.iter().any(|tool| tool.name == name);
    assert!(offers("lsp_context"));
    assert!(!offers("lsp_rename_symbol"));
    assert!(call_rename(turn.request.clone()).await.is_err());
    assert_eq!(std::fs::read_to_string(&ledger)?, BEFORE);
    test.client.cancel_turn(&test.session).await?;
    test.shutdown().await
}
