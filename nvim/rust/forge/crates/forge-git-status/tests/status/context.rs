use forge_git::test_support::{add_detached_worktree, commit_index, init_repository, set_identity};

use forge_git_status::error::Result;
use forge_buffer::identity::TargetId;
use forge_git::store::RepositoryStore;
use forge_git_status::context::{ContextAction, MergeContext, StatusContextService};
use std::sync::Arc;

#[tokio::test]
async fn merge_preview_belongs_to_the_linked_worktree_until_merge_head_disappears() -> Result<()> {
    let directory = tempfile::tempdir()?;
    let root = directory.path();
    init_repository(root);
    set_identity(root);
    let commit = commit_index(root, "initial");
    let linked = root.join("linked");
    add_detached_worktree(root, &linked, commit);
    let admin = gix::open(&linked).map_err(forge_git::GitError::from)?.git_dir().to_owned();
    std::fs::write(root.join(".git/MERGE_MSG"), "unrelated main-worktree draft")?;
    std::fs::write(admin.join("MERGE_HEAD"), format!("{commit}\n"))?;
    let service = StatusContextService::new(Arc::new(RepositoryStore::default()));
    assert!(service.collect(root.to_owned()).await?.merge.is_none());
    assert_eq!(
        service.collect(linked.clone()).await?.merge,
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
        service.collect(linked.clone()).await?.merge,
        Some(MergeContext {
            message_path: admin.join("MERGE_MSG"),
            subject: Some("Merge topic".into())
        })
    );
    std::fs::remove_file(admin.join("MERGE_HEAD"))?;
    assert!(service.collect(linked).await?.merge.is_none());
    Ok(())
}

#[tokio::test]
async fn context_preserves_exact_commit_targets_and_repository_config() -> Result<()> {
    let directory = tempfile::tempdir()?;
    init_repository(directory.path());
    set_identity(directory.path());
    commit_index(directory.path(), "feat: exact subject");
    #[derive(serde::Serialize, serde::Deserialize)]
    struct Config<Issues> {
        issues: Issues,
        branch_prefix: String,
        preserved: Preserved,
    }
    #[derive(serde::Serialize, serde::Deserialize)]
    struct Preserved {
        enabled: bool,
    }
    let source = serde_json::to_vec(&Config {
        issues: ("12", 3, 3, 0),
        branch_prefix: "work/".into(),
        preserved: Preserved { enabled: true },
    })?;
    std::fs::write(directory.path().join(".forge.json"), &source)?;
    let service = StatusContextService::new(Arc::new(RepositoryStore::default()));
    let context = service.collect(directory.path().to_owned()).await?;
    assert_eq!(context.issues, vec![3, 12]);
    assert_eq!(context.branch_prefix.as_deref(), Some("work/"));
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
            .commit_message(directory.path().to_owned(), oid)
            .await?,
        "feat: exact subject"
    );
    assert!(
        service
            .commit_message(directory.path().to_owned(), "HEAD".into())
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
    let replacement: Config<Vec<u64>> =
        serde_json::from_slice(&context.issues_replacement("Issues: #9 #4 #9")?)?;
    assert_eq!(replacement.issues, [4, 9]);
    assert!(replacement.preserved.enabled);
    assert_eq!(replacement.branch_prefix, "work/");
    Ok(())
}
