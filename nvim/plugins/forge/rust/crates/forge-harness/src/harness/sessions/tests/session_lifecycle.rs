//! Recovering a session whose deletion fails partway.
use super::bootstrap::{initialize, service};
use super::response_for;
use crate::protocol::session::{DeleteSession, DeletedSession};
use forge_protocol::RpcRequest;
use std::time::Duration;

/// A provider finishing startup after shutdown cannot schedule a settings correction.
#[tokio::test]
async fn shutdown_rejects_late_model_discovery() -> crate::error::Result<()> {
    let fixture = tempfile::tempdir()?;
    let service = service();
    service
        .open_session(1, initialize(&fixture, "mock"))
        .await?;
    let registry = service.registry().await?;
    let handle = registry.resolve(registry.initial_session_id()).await?;

    let catalog = handle
        .session
        .lock()
        .await
        .inherited_model_catalog()?
        .expect("the opening session still needs its model list");
    service.shutdown(Duration::from_secs(5)).await?;
    handle.resolve_inherited_model_settings(Ok(catalog));
    assert!(handle.inherited_model_resolution.lock().unwrap().is_none());
    Ok(())
}

/// A deletion that fails after it stopped the target's input evicts that handle, so the
/// session answers requests again and a retried deletion succeeds.
#[tokio::test]
async fn failed_deletion_evicts_the_stopping_session()
-> std::result::Result<(), Box<dyn std::error::Error>> {
    let fixture = tempfile::tempdir()?;
    let service = service();
    service
        .open_session(1, initialize(&fixture, "mock"))
        .await?;
    let registry = service.registry().await?;
    let source = registry.initial_session_id().to_owned();
    let (sink, mut output) = forge_protocol::outbound::channel();
    let create = crate::protocol::session::NewSessionRequest {
        name: Some("deletion target".into()),
        ..Default::default()
    };
    service
        .handle_request(Some(source.clone()), create.into_request(4)?, &sink)
        .await?;
    let target = response_for(&mut output, 4)
        .await?
        .decode_result::<crate::protocol::session::SessionSnapshot>()?
        .expect("expected new session")
        .session
        .id;
    let handle = registry.resolve(&target).await?;
    // A session loop that ended in a panic fails deletion after its input is marked stopping.
    let failed_loop = tokio::spawn(async { panic!("fixture session failure") });
    while !failed_loop.is_finished() {
        tokio::task::yield_now().await;
    }
    let running_loop = handle.session_task.lock().await.replace(failed_loop);
    let running_loop = running_loop.expect("an open session runs its loop");
    running_loop.abort();
    let _ = running_loop.await;
    drop(handle);

    let delete = |id| {
        DeleteSession {
            session_id: target.clone(),
        }
        .into_request(id)
    };
    let error = service
        .handle_request(Some(source.clone()), delete(2)?, &sink)
        .await
        .expect_err("the failed session loop fails deletion");
    assert!(
        format!("{error:#}").contains("session loop failed during shutdown"),
        "{error:#}"
    );
    assert!(
        registry.get(&target).await.is_none(),
        "a stopping handle must not keep answering for its session"
    );

    service
        .handle_request(Some(source.clone()), delete(3)?, &sink)
        .await?;
    let reply = response_for(&mut output, 3).await?;
    let result: DeletedSession = reply
        .decode_result()?
        .expect("expected successful deletion");
    assert_eq!(result.deleted, target);
    service.shutdown(Duration::from_secs(5)).await?;
    Ok(())
}
