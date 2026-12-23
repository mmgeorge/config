//! Session ownership, fork boundaries, and rollback through the public service.
use super::{Client, initialize, service, settled};
use forge_harness::error::{Context, Result};
use forge_harness::{
    protocol::{
        input::GetInput,
        session::{ForkSession, ListSessions, RenameSession, ResumeSession, SessionSnapshot},
    },
    session::{ExchangeState, HistoryDisposition},
};
use std::time::Duration;

#[tokio::test]
async fn startup_and_resume_keep_the_session_already_opened_by_services() -> Result<()> {
    let fixture = tempfile::tempdir()?;
    let earlier = service();
    let opened = earlier.open_session(1, initialize(&fixture)?).await?;
    let initial = opened
        .decode_result::<SessionSnapshot>()?
        .context("first open failed")?;
    let session = initial.session.id.as_str();
    earlier.sessions.shutdown(Duration::from_secs(5)).await?;

    let host = service();
    let services = host.initialize_services(1, initialize(&fixture)?).await?;
    assert!(services.error().is_none(), "{services:?}");
    let mut client = Client::new(&host);
    let resume = ResumeSession {
        session_id: session.into(),
    };
    let owned = client.rpc(Some(session), resume.clone()).await?;
    let epoch = owned.runtime_epoch;
    let opened = host.open_session(2, initialize(&fixture)?).await?;
    let snapshot = opened
        .decode_result::<SessionSnapshot>()?
        .context("could not adopt session")?;
    assert_eq!(snapshot.session.id, session);
    assert_eq!(snapshot.runtime_epoch, epoch);
    let resumed = client.rpc(Some(session), resume).await?;
    assert_eq!(resumed.runtime_epoch, epoch);
    host.sessions.shutdown(Duration::from_secs(5)).await
}

#[tokio::test]
async fn an_empty_source_leaves_no_saved_fork() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let session = test.session.as_str();
    assert!(
        test.client
            .rpc(Some(session), ForkSession::default())
            .await
            .is_err()
    );
    assert_eq!(test.store.list_session(None)?.len(), 1);
    test.shutdown().await
}

#[tokio::test]
async fn regular_and_aside_forks_can_run_during_the_first_turn() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let source = test.session.as_str();
    let hold = test.client.hold_turn(source).await?;
    for aside in [false, true] {
        let request = ForkSession {
            aside,
            ..ForkSession::default()
        };
        let child = test
            .client
            .rpc(Some(source), request)
            .await?
            .snapshot
            .session;
        assert!(child.provider_session_id.is_some());
        assert_eq!(
            child.aside.map(|origin| origin.session_id).as_deref(),
            aside.then_some(source)
        );
        test.client
            .provider(&child.id)
            .respond("The pear is ripe")
            .await?;
        test.client
            .submit(&child.id, "orchard", "Check the pear")
            .await?;
        assert_eq!(
            settled(&test.store, &child.id, 1).await?[0].state(),
            ExchangeState::Complete
        );
    }
    assert_eq!(
        test.store.list_exchange(source)?[0].state(),
        ExchangeState::Running
    );
    test.client.release(source, &hold).await?;
    assert_eq!(
        settled(&test.store, source, 1).await?[0].state(),
        ExchangeState::Complete
    );
    test.shutdown().await
}

#[tokio::test]
async fn an_aside_opening_can_replace_its_inherited_name() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    test.chat("Catalog the seed stock").await?;
    let source = test.session.as_str();
    test.client
        .rpc(Some(source), RenameSession::new(source, "SeedStock"))
        .await?;
    let fork = ForkSession {
        aside: true,
        ..ForkSession::default()
    };
    let aside = test.client.rpc(Some(source), fork).await?.snapshot.session;
    assert_eq!(aside.name, "SeedStock");

    test.client
        .provider(&aside.id)
        .respond("Store the seeds in a cool, dry place.")
        .await?;
    test.client
        .submit(&aside.id, "storage", "How should we store the seeds?")
        .await?;
    let exchanges = settled(&test.store, &aside.id, 1).await?;
    let mut generated = RenameSession::new(&aside.id, "SeedStorage");
    generated.expected_name = Some(aside.name);
    generated.opening_exchange_id = Some(exchanges[0].id.clone());
    let renamed = test.client.rpc(Some(&aside.id), generated).await?;
    assert_eq!(renamed.name, "SeedStorage");
    test.shutdown().await
}

#[tokio::test]
async fn undo_releases_automatic_names_and_preserves_chosen_names() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let client = &mut test.client;
    let session = test.session.as_str();
    let store = &test.store;
    let name = || -> Result<String> {
        Ok(store
            .load_session(session)?
            .context("session missing")?
            .name)
    };
    for (index, prompt) in ["First name", "Name the session again"]
        .into_iter()
        .enumerate()
    {
        client
            .submit(session, &format!("input-{index}"), prompt)
            .await?;
        let exchanges = settled(store, session, index + 1).await?;
        let exchange = &exchanges[index].id;
        assert!(name()?.is_empty());
        let mut generated = RenameSession::new(session, "FirstTopic");
        generated.opening_exchange_id = Some(exchange.clone());
        client.rpc(Some(session), generated).await?;
        assert_eq!(name()?, "FirstTopic");
        if index == 1 {
            client
                .rpc(Some(session), RenameSession::new(session, "FirstTopic"))
                .await?;
        }
        undo(client, session, exchange, exchange).await?;
        assert_eq!(name()?, if index == 0 { "" } else { "FirstTopic" });
    }
    test.shutdown().await
}

#[tokio::test]
async fn a_late_title_cannot_name_a_replacement_opening() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let first = test.chat("First prompt").await?;
    undo(&mut test.client, &test.session, &first.id, &first.id).await?;
    test.chat("Different prompt").await?;
    let mut stale = RenameSession::new(&test.session, "FirstTopic");
    stale.opening_exchange_id = Some(first.id);
    assert!(test.client.rpc(Some(&test.session), stale).await.is_err());
    assert!(
        test.client
            .state(&test.session)
            .await?
            .session
            .name
            .is_empty()
    );
    test.shutdown().await
}

#[tokio::test]
async fn stop_requires_an_explicit_resume_and_keeps_queued_text_in_recall_only() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    let client = &mut test.client;
    let session = test.session.as_str();
    let store = &test.store;
    client.hold_turn(session).await?;
    let queue = client.queue(session, "queued", "Keep this queued").await?;
    assert!(queue.messages.iter().any(|input| input.id == "queued"));
    let stopped = client
        .rpc(
            Some(session),
            forge_harness::protocol::session::StopSession {},
        )
        .await?;
    assert_eq!(stopped.stopped, session);
    let old_epoch = stopped.runtime_epoch.as_str();
    let exchanges = store.list_exchange(session)?;
    assert_eq!(exchanges.len(), 1);
    assert_eq!(exchanges[0].state(), ExchangeState::Cancelled);
    client
        .state(session)
        .await
        .expect_err("a late read must not reopen a stopped session");
    let listed = client.rpc(None, ListSessions::all()).await?;
    let saved = listed
        .iter()
        .find(|item| item.listed.session.id == session)
        .context("stopped session missing")?;
    assert!(!saved.active);
    assert_eq!(
        client
            .rpc(
                Some(session),
                forge_harness::protocol::session::StopSession {}
            )
            .await?,
        stopped
    );
    let resumed = client
        .rpc(
            Some(session),
            ResumeSession {
                session_id: session.into(),
            },
        )
        .await?;
    assert_ne!(resumed.runtime_epoch, old_epoch);
    let queue = client.rpc(Some(session), GetInput {}).await?;
    assert!(queue.messages.is_empty());
    assert!(
        store
            .list_prompt_history()?
            .iter()
            .any(|prompt| prompt.text == "Keep this queued")
    );
    test.shutdown().await
}

#[tokio::test]
async fn conversation_undo_can_target_the_running_turn_or_its_predecessor() -> Result<()> {
    for target in [0, 1] {
        let mut test = forge_test::SessionFixture::builder().open().await?;
        test.chat("A settled exchange").await?;
        let client = &mut test.client;
        let session = test.session.as_str();
        let store = &test.store;
        client.hold_turn(session).await?;
        client
            .rpc(
                Some(session),
                forge_harness::protocol::rollback::RecoveryStatus {},
            )
            .await?;
        let listed = client
            .rpc(
                Some(session),
                forge_harness::protocol::history::ListExchanges {},
            )
            .await?;
        assert_eq!(listed[1].state, ExchangeState::Running);
        let selected = &listed[target].id;
        let running = &listed[1].id;
        undo(client, session, selected, running).await?;
        let exchanges = store.list_exchange(session)?;
        assert_eq!(exchanges[1].state(), ExchangeState::Cancelled);
        assert_eq!(
            exchanges[target].disposition(),
            HistoryDisposition::RolledBack
        );
        if target == 1 {
            assert_eq!(exchanges[0].disposition(), HistoryDisposition::Current);
        }
        test.shutdown().await?;
    }
    Ok(())
}

#[tokio::test]
async fn continue_without_a_workflow_rejects_the_latest_exchange() -> Result<()> {
    let mut test = forge_test::SessionFixture::builder().open().await?;
    test.chat("An ordinary prompt").await?;
    let session = &test.session;
    let store = &test.store;
    let result = test
        .client
        .rpc_response(
            Some(session),
            forge_harness::protocol::question::ContinueQuestion {
                operation_id: Some("untargeted".into()),
                ..Default::default()
            },
        )
        .await;
    let message = match result {
        Ok(response) => response
            .error()
            .context("continuation unexpectedly succeeded")?
            .message
            .clone(),
        Err(error) => format!("{error:#}"),
    };
    assert!(
        message.contains("Continue requires a question target or a plan awaiting review"),
        "{message}"
    );
    assert_eq!(store.list_exchange(session)?.len(), 1);
    test.shutdown().await
}

pub(super) async fn undo(
    client: &mut Client,
    session: &str,
    selected: &str,
    latest: &str,
) -> Result<()> {
    let request =
        forge_harness::protocol::rollback::Undo::new(format!("undo-{selected}"), selected, latest);
    let response = client.rpc(Some(session), request).await?;
    assert!(response.restored);
    Ok(())
}
