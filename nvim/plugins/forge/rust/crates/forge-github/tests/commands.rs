use {
  forge_github::{Github, GithubViewError},
  forge_protocol::{Commands, RequestContext, message::Request, outbound},
  std::sync::Arc,
};

#[tokio::test]
async fn issue_project_edit_only_reports_not_started_for_apply() {
  let pool = Arc::new(forge_syntax::workers::AnalysisPool::new(
    forge_syntax::workers::PoolLimits { workers: 1, jobs: 1 },
  ));
  let repositories = Arc::new(forge_git::store::RepositoryStore::default());
  let syntax = forge_syntax::syntax::SourceAnalysis::new(pool.clone());
  let diff = forge_diff::engine::DiffEngine::new(
    repositories.analysis.clone(), syntax.clone(), pool.clone(),
  );
  let github = Arc::new(Github::new("gh".into(), None, repositories, diff, syntax, pool).unwrap());
  let mut handlers = std::collections::BTreeMap::new();
  Commands::<Box<dyn std::error::Error + Send + Sync>>::register(github, |name, handler| {
    assert!(handlers.insert(name, handler).is_none(), "duplicate handler for {name}");
  });
  let expected: std::collections::BTreeSet<_> = forge_protocol::contract::METHODS.iter()
    .map(|(name, _)| *name)
    .filter(|name| name.starts_with("github."))
    .collect();
  assert_eq!(handlers.keys().copied().collect::<std::collections::BTreeSet<_>>(), expected);
  let document = &handlers["github.issue.document"];
  for mode in ["apply", "reconcile"] {
    let (sender, _receiver) = outbound::channel();
    let request = Request {
      id: 1,
      method: "github.issue.document".into(),
      session_id: None,
      params: serde_json::json!({
        "operation": "project_change",
        "repository": { "hostname": "github.com", "owner": "orchard", "name": "calendar" },
        "number": 0,
        "mode": mode,
        "change": { "action": "add", "content_id": "ISSUE_A", "project_id": "PROJECT_A" },
      }),
    };
    let failure = document(RequestContext::new(request.id, None, sender), request)
      .unwrap()
      .await
      .unwrap_err()
      .downcast::<GithubViewError>()
      .unwrap();
    assert_eq!(failure.to_string(), "invalid GitHub resource number");
    if mode == "apply" {
      assert!(matches!(*failure, GithubViewError::ProjectChangeNotStarted(_)));
    }
    else {
      assert!(matches!(*failure, GithubViewError::Github(_)));
    }
  }
}
