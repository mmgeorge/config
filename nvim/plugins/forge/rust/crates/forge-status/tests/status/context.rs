use forge_git::test_support::{
    add_detached_worktree, commit_index, init_repository, set_config, set_identity, set_reference,
};

use super::{OpenStatus, status_service};
use forge_buffer::identity::{DocumentId, TargetId};
use forge_status::StatusService;
use forge_status::context::{ContextAction, MergeContext, StatusContext};
use forge_status::error::Result;
use std::path::Path;

/// Refresh a status document and take the repository context it publishes.
async fn refreshed_context(
    service: &StatusService,
    document: &DocumentId,
) -> Result<StatusContext> {
    let delta = service.refresh(document).await?.expect("changed status");
    Ok(delta.context.expect("changed context"))
}

async fn open_status(service: &StatusService, name: &str, worktree: &Path) -> Result<DocumentId> {
    let document = DocumentId(name.into());
    service.open(document.clone(), worktree.to_owned()).await?;
    Ok(document)
}

#[tokio::test]
async fn head_and_tracking_subjects_align_by_reference_display_width() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    init_repository(root);
    set_identity(root);
    let oid = commit_index(root, "fix: align");
    set_config(
        root,
        r#"remote "origin""#,
        "url",
        "https://example.invalid/repo",
    );
    set_config(
        root,
        r#"remote "origin""#,
        "fetch",
        "+refs/heads/*:refs/remotes/origin/*",
    );
    set_config(root, r#"branch "main""#, "remote", "origin");
    set_config(root, r#"branch "main""#, "merge", "refs/heads/界");
    let (service, _, _) = status_service();
    let document = open_status(&service, "tracking", root).await?;
    set_reference(root, "refs/remotes/origin/界", oid);
    let context = refreshed_context(&service, &document).await?;
    let head = context.head.unwrap();
    let upstream = context.upstream.unwrap();
    let short = &head.oid[..7];
    let text = |reference: &forge_status::context::StatusReference| {
        reference
            .summary
            .iter()
            .map(|part| part.text.as_str())
            .collect::<String>()
    };
    assert_eq!(text(&head), format!("{short} main      fix: align"));
    assert_eq!(text(&upstream), format!("{short} origin/界 fix: align"));
    assert_eq!(upstream.summary[2].capture, "ForgeStatusRemote");
    Ok(())
}

#[tokio::test]
async fn merge_preview_belongs_to_the_linked_worktree_until_merge_head_disappears() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    init_repository(root);
    set_identity(root);
    let commit = commit_index(root, "initial");
    let linked = root.join("linked");
    add_detached_worktree(root, &linked, commit);
    let admin = gix::open(&linked)
        .map_err(forge_git::GitError::from)?
        .git_dir()
        .to_owned();
    let (service, _, _) = status_service();
    let main = open_status(&service, "main", root).await?;
    let document = open_status(&service, "linked", &linked).await?;
    std::fs::write(root.join(".git/MERGE_MSG"), "unrelated main-worktree draft")?;
    std::fs::write(admin.join("MERGE_HEAD"), format!("{commit}\n"))?;
    std::fs::create_dir(root.join(".forge"))?;
    std::fs::write(root.join(".forge/config.toml"), "issues = [1]\n")?;
    assert!(refreshed_context(&service, &main).await?.merge.is_none());
    assert_eq!(
        refreshed_context(&service, &document).await?.merge,
        Some(MergeContext {
            message_path: admin.join("MERGE_MSG"),
            subject: None
        })
    );
    std::fs::write(
        admin.join("MERGE_MSG"),
        "\r\n# comment\r\nMerge topic\r\n\r\nBody\r\n# Conflicts:\r\n#\tfile\r\n",
    )?;
    assert_eq!(
        refreshed_context(&service, &document).await?.merge,
        Some(MergeContext {
            message_path: admin.join("MERGE_MSG"),
            subject: Some("Merge topic".into())
        })
    );
    std::fs::remove_file(admin.join("MERGE_HEAD"))?;
    assert!(
        refreshed_context(&service, &document)
            .await?
            .merge
            .is_none()
    );
    Ok(())
}

#[tokio::test]
async fn context_preserves_exact_commit_targets_and_repository_config() -> Result<()> {
    let directory = tempfile::tempdir()?;
    init_repository(directory.path());
    set_identity(directory.path());
    commit_index(directory.path(), "feat: exact subject");
    let (service, _, _) = status_service();
    let document = open_status(&service, "context", directory.path()).await?;
    let source = b"issues = [12, 3, 3] # tracked\n[worktree]\nbranch_prefix = 'work/'\n";
    std::fs::create_dir(directory.path().join(".forge"))?;
    std::fs::write(directory.path().join(".forge/config.toml"), source)?;
    let context = refreshed_context(&service, &document).await?;
    assert_eq!(context.issues, vec![3, 12]);
    assert_eq!(context.config_source.as_deref(), Some(source.as_slice()));
    let Some(ContextAction::Commit { oid }) =
        context.action(&TargetId("status:context:head".into()))
    else {
        panic!("missing exact commit action")
    };
    assert_eq!(oid, context.head.as_ref().unwrap().oid);
    assert_ne!(oid, "HEAD");
    assert_eq!(
        service
            .context_commit_message(directory.path().to_owned(), oid)
            .await?,
        "feat: exact subject"
    );
    assert!(
        service
            .context_commit_message(directory.path().to_owned(), "HEAD".into())
            .await
            .is_err()
    );
    assert!(matches!(
        context.action(&TargetId(format!(
            "status:context:recent:{}",
            context.recent[0].oid
        ))),
        Some(ContextAction::Commit { .. })
    ));
    assert!(context.action(&TargetId("unknown".into())).is_none());
    assert_eq!(
        context.issues_replacement("Issues: #9 #4 #9")?,
        b"issues = [4, 9] # tracked\n[worktree]\nbranch_prefix = 'work/'\n"
    );
    Ok(())
}
