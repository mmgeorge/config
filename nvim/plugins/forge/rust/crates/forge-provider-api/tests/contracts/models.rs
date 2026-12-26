use forge_provider_api::{
    ProviderError, ProviderErrorKind, ProviderOperation, registration::SharedModels,
};

#[tokio::test]
async fn concurrent_catalog_readers_share_a_failure_and_the_next_read_retries() {
    let models = SharedModels::<u32>::default();
    let (release, wait) = tokio::sync::oneshot::channel();
    let first = models.get_or_load(async {
        wait.await.unwrap();
        Err(ProviderError::failure(
            ProviderOperation::ModelList,
            ProviderErrorKind::Initialization,
        ))
    });
    let second = models.get_or_load(async { panic!("duplicate discovery") });
    let (first, second, ()) =
        tokio::join!(biased; first, second, async { release.send(()).unwrap() });
    assert!(first.is_err() && second.is_err());
    models.get_or_load(async { Ok(Vec::new()) }).await.unwrap();
    models
        .get_or_load(async { panic!("lost successful discovery") })
        .await
        .unwrap();
}

#[tokio::test]
async fn account_change_during_discovery_reloads_before_returning_models() {
    let models = SharedModels::default();
    let reads = std::sync::atomic::AtomicUsize::new(0);
    let result = models
        .get_or_read(|| async {
            if reads.fetch_add(1, std::sync::atomic::Ordering::Relaxed) == 0 {
                models.invalidate();
                Ok(vec!["previous"])
            } else {
                Ok(vec!["current"])
            }
        })
        .await
        .unwrap();
    assert_eq!(result, ["current"]);
}

#[tokio::test]
async fn invalidation_during_discovery_protects_the_new_generation() {
    let models = SharedModels::<u32>::default();
    let old = models.get_or_load(async {
        models.invalidate();
        models.seed(Vec::new());
        Err(ProviderError::failure(
            ProviderOperation::ModelList,
            ProviderErrorKind::Initialization,
        ))
    });
    assert!(old.await.is_err());
    models
        .get_or_load(async { panic!("stale failure removed new catalog") })
        .await
        .unwrap();
}
