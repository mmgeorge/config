use {
  super::{StatusContextOutcome, StatusContextReply, StatusContextRequest},
  crate::{StatusService, error::Result},
  forge_git::{rpc::write::receipt, worktree},
};

/// Execute a context operation against the Status repository store.
pub(crate) async fn context(
  status: &StatusService,
  request: StatusContextRequest,
) -> Result<StatusContextOutcome> {
  let reply = match request {
    StatusContextRequest::WorktreeBranches { workspace } => {
      StatusContextReply::Worktrees(worktree::branches(&status.store, workspace).await?)
    },
    StatusContextRequest::WorktreeList { workspace } => {
      StatusContextReply::Worktrees(worktree::list(&status.store, workspace).await?)
    },
    StatusContextRequest::WorktreeCreate(create) => {
      StatusContextReply::Checkout(create.run(&status.store).await?)
    },
    StatusContextRequest::BranchDelete(delete) => {
      StatusContextReply::Removal(delete.run(&status.store).await?)
    },
    StatusContextRequest::WorktreeRemove(remove) => {
      StatusContextReply::Removal(remove.run(&status.store).await?)
    },
    StatusContextRequest::WorktreeCopy(copy) => {
      StatusContextReply::Checkout(copy.run(&status.store).await?)
    },
    StatusContextRequest::WorktreeVerify {
      workspace,
      root,
      source,
      checkout,
    } => StatusContextReply::Checkout(
      worktree::verify(&status.store, workspace, root, source, checkout).await?,
    ),
    StatusContextRequest::Action { input } => {
      StatusContextReply::Action(status.context_action(input).await?)
    },
    StatusContextRequest::Issues { input, text } => {
      let ticket = status.context_issues(input, &text).await?;
      let outcome = ticket.finish().await?;
      StatusContextReply::Receipt(receipt(&outcome))
    },
    StatusContextRequest::CommitMessage {
      document,
      workspace,
      oid,
    } => {
      let title = format!("Commit {oid}");
      let mut text = status.context_commit_message(workspace, oid).await?;
      text.push_str("\n\n");
      return Ok(StatusContextOutcome::Text {
        document,
        title,
        contents: text.into_bytes(),
      });
    },
    StatusContextRequest::AboutMessage { document, text } => {
      return Ok(StatusContextOutcome::Text {
        document,
        title: "About".into(),
        contents: text.into_bytes(),
      });
    },
  };
  Ok(StatusContextOutcome::Reply(reply))
}
