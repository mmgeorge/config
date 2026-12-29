use {
  crate::{error::Result, services::Services},
  forge_protocol::{
    contract, message::Request,
    outbound::{self, Message},
  },
  serde_json::{Value, json},
  std::collections::BTreeSet,
};

#[tokio::test]
async fn every_wire_method_has_one_owner() -> Result<()> {
  let services = Services::new(Default::default())?;
  let (sender, _output) = outbound::channel();
  let services = services.connect(&sender);
  let router = services.router();
  let mut registered = router.handlers.keys().copied().collect::<BTreeSet<_>>();
  assert!(registered.insert("host.initialize"));
  assert!(registered.insert("host.transport.consumed"));
  let contract = contract::METHODS.iter().map(|(name, _)| *name).collect::<BTreeSet<_>>();
  assert_eq!(registered, contract);
  services.shutdown().await
}

#[tokio::test]
async fn status_text_opens_in_the_shared_source_registry() -> Result<()> {
  let (sender, mut output) = outbound::channel();
  let services = Services::new(Default::default())?.connect(&sender);
  let router = services.router();
  let open = Request::new(1, "repository.status.context", json!({
    "operation": "about_message", "document": "catalog", "text": "Winter plants"
  }))?;
  router.dispatch(open, &sender)?.await;
  let opened = reply(&mut output, 1).await;
  assert_eq!(opened["snapshot"]["document"], "catalog");

  for (id, operation) in [(2, "snapshot"), (3, "close")] {
    let request = Request::new(id, "repository.source.document", json!({
      "operation": operation, "document": "catalog"
    }))?;
    router.dispatch(request, &sender)?.await;
    let result = reply(&mut output, id).await;
    if operation == "snapshot" {
      assert_eq!(result["document"], "catalog");
      assert_eq!(result["revision"], opened["snapshot"]["revision"]);
    }
    else {
      assert_eq!(result["closed"], true);
    }
  }
  services.shutdown().await
}

#[tokio::test]
async fn status_rejects_unknown_fields_and_reports_open_progress_before_the_snapshot() -> Result<()> {
  let root = tempfile::tempdir()?;
  forge_git::test_support::init_repository(root.path());
  let (sender, mut output) = outbound::channel();
  let services = Services::new(Default::default())?.connect(&sender);
  let router = services.router();
  let method = "repository.status.document";
  let invalid = Request::new(1, method, json!({
    "operation": "close", "document": "garden", "extra": true
  }))?;
  let Err(error) = router.dispatch(invalid, &sender) else { panic!("unexpected field accepted") };
  assert!(error.to_string().contains("extra"), "{error}");
  let open = Request::new(2, method, json!({
    "operation": "open", "document": "garden", "workspace": root.path()
  }))?;
  router.dispatch(open, &sender)?.await;
  let Some((Message::RequestEvent(progress), _)) = output.recv().await else {
    panic!("missing open progress")
  };
  assert_eq!(progress.request_id, 2);
  assert_eq!(reply(&mut output, 2).await["document"], "garden");
  let close = Request::new(3, method, json!({"operation": "close", "document": "garden"}))?;
  router.dispatch(close, &sender)?.await;
  assert_eq!(reply(&mut output, 3).await["closed"], true);
  services.shutdown().await
}

#[tokio::test]
async fn preview_release_retires_only_the_selected_generation() -> Result<()> {
  let (sender, mut output) = outbound::channel();
  let services = Services::new(Default::default())?.connect(&sender);
  let router = services.router();
  let method = "markdown.preview";
  let render = |generation, pages, base: Option<u64>| json!({
    "id": "planting", "generation": generation,
    "width": forge_buffer::width::WidthProfile::default(),
    "source": format!("```suggestion 2-2\n{}```", "plant()\n".repeat(260)),
    "suggestion": { "request": "```lua garden.lua#L2-L2\nsow()\n```", "pages": pages, "base": base }
  });
  for generation in [1, 2] {
    router.dispatch(Request::new(generation, method, render(generation, 1, None))?, &sender)?.await;
    assert_eq!(reply(&mut output, generation).await["generation"], generation);
  }
  let release = json!({ "id": "planting", "release_generation": 1 });
  router.dispatch(Request::new(3, method, release)?, &sender)?.await;
  assert_eq!(reply(&mut output, 3).await, Value::Null);
  router.dispatch(Request::new(4, method, render(3, 2, Some(1)))?, &sender)?.await;
  let Some((Message::Response(response), _)) = output.recv().await else {
    panic!("missing retired preview rejection")
  };
  assert_eq!(response.id, 4);
  assert!(response.error().is_some());
  router.dispatch(Request::new(5, method, render(4, 2, Some(2)))?, &sender)?.await;
  assert_eq!(reply(&mut output, 5).await["generation"], 4);
  services.shutdown().await
}

async fn reply(output: &mut outbound::Receiver, id: u64) -> Value {
  let Some((Message::Response(response), _)) = output.recv().await else {
    panic!("missing reply for {id}")
  };
  assert_eq!(response.id, id);
  response.decode_result().unwrap().unwrap_or_else(|| panic!("{:?}", response.error()))
}
