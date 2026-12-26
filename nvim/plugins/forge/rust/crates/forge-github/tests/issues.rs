use std::fs;
use std::time::Duration;

use forge_github::error::Result;
use forge_github::issue_store::{IssueFilter, IssueSearch, IssueStore};
use forge_github::lease::RepositoryLease;
use forge_github::model::SyncScope;
use forge_github::model::{
    IssueMetadata, IssueProject, IssueRecord, PageInput, ProjectValue, ProjectValueKind,
};
use rusqlite::Connection;

fn orchard(number: u64, title: &str) -> IssueRecord {
    IssueRecord {
        number,
        repo: "farm/trees".into(),
        title: title.into(),
        state: "OPEN".into(),
        url: format!("https://github.com/farm/trees/issues/{number}"),
        body: Some("Harvest season".into()),
        labels: vec![],
        created_at: None,
        updated_at: Some("2026-01-01T00:00:00Z".into()),
        metadata: Some(IssueMetadata {
            node_id: format!("tree{number}"),
            ..Default::default()
        }),
    }
}

#[test]
fn title_search_reaches_later_pages_without_matching_descriptions() -> Result<()> {
    let root = tempfile::tempdir()?;
    let store = IssueStore::new(
        root.path().join("issues.sqlite"),
        "farm/trees",
        Duration::ZERO,
    )?;
    let mut issues: Vec<_> = (1..=100)
        .map(|number| orchard(number, "Cherry trees"))
        .collect();
    issues.push(orchard(101, "Pear harvest"));
    store.upsert_page(
        SyncScope::Open,
        PageInput {
            issues,
            ..Default::default()
        },
    )?;
    let first = store.search(IssueSearch::default())?;
    assert!(first.more && first.issues.len() == 100);
    let next = store.search(IssueSearch {
        offset: 100,
        ..Default::default()
    })?;
    assert!(!next.more && next.issues[0].number == 101);
    for query in ["harv", "pea har", "prhv"] {
        let page = store.search(IssueSearch {
            query: query.into(),
            ..Default::default()
        })?;
        assert_eq!(page.issues.len(), 1);
        assert_eq!(page.issues[0].number, 101);
    }
    #[expect(
        clippy::disallowed_methods,
        reason = "inspect the fixture issue search index independently of the cache reader"
    )]
    let db = Connection::open(root.path().join("issues.sqlite"))?;
    let hits: u64 = db.query_row(
        "SELECT count(*) FROM issue_search WHERE issue_search MATCH 'body:season'",
        [],
        |row| row.get(0),
    )?;
    assert_eq!(hits, 101);
    Ok(())
}

#[test]
fn filters_require_the_same_project_membership() -> Result<()> {
    let root = tempfile::tempdir()?;
    let store = IssueStore::new(
        root.path().join("issues.sqlite"),
        "farm/trees",
        Duration::ZERO,
    )?;
    let mut issue = orchard(8, "Fruit");
    let fields = issue.metadata.as_mut().unwrap();
    for (number, weight) in [(4, 3.0), (5, 8.0)] {
        fields.memberships.push(IssueProject {
            item_id: format!("item{number}"),
            project_id: format!("plot{number}"),
            owner: "Orchard".into(),
            number,
            title: "Plot".into(),
            fields: vec![ProjectValue {
                id: "mass".into(),
                name: "Weight".into(),
                kind: ProjectValueKind::Number(weight),
            }],
        });
    }
    store.upsert_page(
        SyncScope::Open,
        PageInput {
            issues: vec![issue],
            ..Default::default()
        },
    )?;
    for (project, count) in [("orchard/4", 0), ("orchard/5", 1)] {
        let filters = vec![vec![
            IssueFilter {
                field: "project".into(),
                value: project.into(),
            },
            IssueFilter {
                field: "weight".into(),
                value: ">=6".into(),
            },
        ]];
        assert_eq!(
            store
                .search(IssueSearch {
                    filters,
                    ..Default::default()
                })?
                .issues
                .len(),
            count
        );
    }
    Ok(())
}

#[test]
fn open_issues_carry_titles_and_labels_and_omit_closed_issues() -> Result<()> {
    let root = tempfile::tempdir()?;
    let store = IssueStore::new(
        root.path().join("issues.sqlite"),
        "farm/trees",
        Duration::ZERO,
    )?;
    assert!(store.open_issues()?.is_empty());
    let mut labeled = orchard(3, "Prune apple trees");
    labeled.updated_at = Some("2026-01-02T00:00:00Z".into());
    labeled.labels = ["winter", "tools"]
        .map(|name| serde_json::from_value(serde_json::json!({ "name": name })).unwrap())
        .into();
    let mut closed = orchard(5, "Water seedlings");
    closed.state = "CLOSED".into();
    store.upsert_page(
        SyncScope::Open,
        PageInput {
            issues: vec![orchard(1, "Pick pears"), labeled, closed],
            ..Default::default()
        },
    )?;
    // The editor matches suggestions against exactly these fields.
    let issues = store.open_issues()?;
    assert_eq!(
        serde_json::to_value(&issues)?,
        serde_json::json!([
            {"number": 3, "title": "Prune apple trees", "labels": "tools winter"},
            {"number": 1, "title": "Pick pears", "labels": null},
        ])
    );
    Ok(())
}

#[test]
fn deletion_requires_exclusive_ownership_and_preserves_unrelated_data() -> Result<()> {
    let root = tempfile::tempdir()?;
    let directory = root.path().join("repo");
    let database_path = directory.join("issues/issues.sqlite");
    let store = IssueStore::new(database_path.clone(), "owner/repo", Duration::ZERO)?;
    store.read_state()?;
    fs::write(directory.join("review.json"), "retained until deletion")?;
    let unrelated = root.path().join("unrelated");
    fs::write(&unrelated, "preserved")?;
    let operation = RepositoryLease::operation(&directory)?;
    assert!(
        store
            .delete_repository_cache()
            .unwrap_err()
            .to_string()
            .contains("Busy")
    );
    assert!(database_path.exists());
    drop(operation);
    let deletion = RepositoryLease::deletion(&directory)?;
    assert!(store.read_state().unwrap_err().to_string().contains("Busy"));
    assert!(store.delete_repository_cache().is_err());
    drop(deletion);
    fs::create_dir(directory.join("issues/sync.lock"))?;
    assert!(
        store
            .delete_repository_cache()
            .unwrap_err()
            .to_string()
            .contains("Busy")
    );
    assert!(database_path.exists());
    assert!(directory.join("review.json").exists());
    fs::remove_dir(directory.join("issues/sync.lock"))?;
    assert!(store.delete_repository_cache()?);
    assert!(!directory.exists());
    assert_eq!(fs::read_to_string(unrelated)?, "preserved");
    assert!(!store.delete_repository_cache()?);
    assert!(store.open_issues()?.is_empty());
    Ok(())
}
