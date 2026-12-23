use forge_github::model::GithubRepositoryId;
use forge_github::queue::{
    RemoteCompletion, RemoteIntent, RemoteQueue, RemoteResource, RemoteScope,
};
use forge_github::remote::ProjectChange;
use serde::Serialize;

#[derive(Serialize)]
struct FieldEdit<'a, Value> {
    content_id: &'a str,
    project_id: &'a str,
    item_id: &'a str,
    field_id: &'a str,
    action: &'a str,
    kind: &'a str,
    value: Value,
}

fn field_change(
    action: &str,
    kind: &str,
    value: impl Serialize,
) -> serde_json::Result<ProjectChange> {
    let request = FieldEdit {
        content_id: "issue",
        project_id: "project",
        item_id: "item",
        field_id: "field",
        action,
        kind,
        value,
    };
    serde_json::from_slice(&serde_json::to_vec(&request)?)
}

#[test]
fn invalid_project_values_cannot_be_dispatched_as_null_or_normalized_dates() {
    for input in ["NaN", "inf", "1e999", ""] {
        assert!(field_change("set", "number", input).is_err());
    }
    assert!(field_change("set", "number", "-0.75").is_ok());
    assert!(field_change("set", "text", "NaN").is_ok());
    for input in [
        "1900-02-29",
        "2026-04-31",
        "2026-12-00",
        "2026-12-1",
        "2026-1é-10",
    ] {
        assert!(field_change("set", "date", input).is_err());
    }
    assert!(field_change("set", "date", "2000-02-29").is_ok());
}

#[test]
fn malformed_picker_values_cannot_clear_fields_or_remove_membership() {
    assert!(field_change("set", "iteration", " ").is_err());
    assert!(field_change("set", "single_select", "").is_err());
    assert!(field_change("set", "assignees", "login").is_err());
    assert!(field_change("clear", "text", "retain").is_err());
    assert!(field_change("remove", "single_select", "selected").is_err());
}

#[test]
fn multi_select_requires_distinct_option_ids_without_scalar_coercion() {
    let choices = ["needs-triage", "urgent"];
    assert!(field_change("set", "multi_select", choices).is_ok());
    assert!(field_change("set", "single_select", choices).is_err());
    assert!(field_change("set", "multi_select", "needs-triage,urgent").is_err());
    assert!(field_change("set", "multi_select", ["urgent", "urgent"]).is_err());
    assert!(field_change("set", "multi_select", ["urgent", " "]).is_err());
    assert!(field_change("set", "multi_select", Vec::<&str>::new()).is_err());
}
#[tokio::test]
async fn project_uncertainty_clears_only_after_matching_scope_reconciliation()
-> forge_github::error::Result<()> {
    let queue = RemoteQueue::default();
    let issue = catalog_issue()?;
    let weight = catalog_field("weight");
    let color = catalog_field("color");
    let mut writer = queue
        .enqueue_scoped(issue.clone(), weight.clone(), RemoteIntent::Mutation, 0)?
        .ready()
        .await?;
    writer.begin_mutation()?;
    drop(writer);

    queue
        .enqueue_scoped(issue.clone(), color, RemoteIntent::Reconcile, 0)?
        .ready()
        .await?
        .complete(RemoteCompletion::Reconciled)?;
    assert!(
        queue
            .enqueue_scoped(issue.clone(), weight.clone(), RemoteIntent::Mutation, 0)
            .is_err()
    );

    queue
        .enqueue_scoped(issue.clone(), weight.clone(), RemoteIntent::Reconcile, 0)?
        .ready()
        .await?
        .complete(RemoteCompletion::Reconciled)?;
    queue
        .enqueue_scoped(issue, weight, RemoteIntent::Mutation, 0)?
        .ready()
        .await?;
    Ok(())
}

#[tokio::test]
async fn project_refresh_recovers_an_uncertain_write_after_the_document_closes()
-> forge_github::error::Result<()> {
    use std::future::Future;
    use std::task::{Context, Poll, Waker};

    let queue = RemoteQueue::default();
    let issue = catalog_issue()?;
    let field = catalog_field("notes");
    let mut writer = queue
        .enqueue_scoped(issue.clone(), field.clone(), RemoteIntent::Mutation, 0)?
        .ready()
        .await?;
    let refresh = queue.enqueue_scoped(
        issue.clone(),
        RemoteScope::ProjectRefresh,
        RemoteIntent::Reconcile,
        0,
    )?;
    let mut refresh = std::pin::pin!(refresh.ready());
    assert!(matches!(
        refresh
            .as_mut()
            .poll(&mut Context::from_waker(Waker::noop())),
        Poll::Pending
    ));
    writer.begin_mutation()?;
    drop(writer);
    drop(refresh.await?);
    assert!(
        queue
            .enqueue_scoped(issue.clone(), field.clone(), RemoteIntent::Mutation, 0)
            .is_err()
    );

    queue
        .enqueue_scoped(issue.clone(), field.clone(), RemoteIntent::Reconcile, 0)?
        .ready()
        .await?
        .complete(RemoteCompletion::Reconciled)?;
    queue
        .enqueue_scoped(issue, field, RemoteIntent::Mutation, 0)?
        .ready()
        .await?;
    Ok(())
}

fn catalog_issue() -> forge_github::error::Result<RemoteResource> {
    RemoteResource::new(
        GithubRepositoryId::new("github.com", "garden", "seed-catalog")?,
        17,
    )
}

fn catalog_field(field: &str) -> RemoteScope {
    RemoteScope::Project {
        project: "seed-catalog".into(),
        field: Some(field.into()),
    }
}
