use std::time::Duration;

use forge_syntax::workers::{
    Admission, AnalysisPool, JobError, JobRequest, JobWaiter, PoolLimits, PoolShutdown, SharedJobs,
    WorkBudget, WorkPriority, WorkStop,
};
use std::sync::{Arc, Mutex, mpsc};

#[tokio::test]
async fn panicking_work_releases_its_slot_and_preserves_the_dedicated_worker() {
    let pool = AnalysisPool::new(PoolLimits {
        workers: 1,
        jobs: 2,
    });
    pool.submit(WorkPriority::Foreground, WorkBudget::new(None), |_| {
        panic!("injected native analysis failure");
    })
    .unwrap();
    let (output, received) = tokio::sync::oneshot::channel();
    pool.submit(WorkPriority::Foreground, WorkBudget::new(None), move |_| {
        output.send(()).unwrap();
    })
    .unwrap();
    received.await.unwrap();
    assert_eq!(
        pool.shutdown(Duration::from_secs(1)).await,
        PoolShutdown::default()
    );
}

#[tokio::test]
async fn run_returns_after_its_worker_releases_the_slot() {
    let pool = AnalysisPool::new(PoolLimits {
        workers: 1,
        jobs: 1,
    });
    // One admitted job at a time means each call fails unless the previous one released its slot.
    assert_eq!(
        pool.run(WorkPriority::Foreground, || 7).await.unwrap(),
        Ok(7)
    );
    let panicked = pool
        .run(WorkPriority::Foreground, || -> u8 {
            panic!("injected failure")
        })
        .await
        .unwrap();
    assert!(panicked.is_err());
    assert_eq!(
        pool.run(WorkPriority::Foreground, || 8).await.unwrap(),
        Ok(8)
    );
}

type Jobs = Arc<SharedJobs<u8, u32, JobError>>;

fn request(priority: WorkPriority) -> JobRequest {
    JobRequest {
        priority,
        retain: false,
        budget: WorkBudget::new(None),
    }
}

/// Admit a job that reports when it starts and then holds its worker until released.
async fn held_job(jobs: &Jobs) -> (JobWaiter<u32, JobError>, JobRequest, mpsc::Sender<()>) {
    let (entered, started) = mpsc::channel();
    let (release, held) = mpsc::channel::<()>();
    let held = Arc::new(Mutex::new(held));
    let request = request(WorkPriority::Visible);
    let work = move |_: &WorkBudget| {
        entered.send(()).unwrap();
        let _ = held.lock().unwrap().recv();
        Ok(7)
    };
    let admission = jobs.admit(&1, &request, || None, work, |_, _| 0).await;
    let Ok(Admission::Started(waiter)) = admission else {
        panic!("an idle pool starts the first job")
    };
    started.recv().unwrap();
    (waiter, request, release)
}

async fn join(jobs: &Jobs) -> JobWaiter<u32, JobError> {
    let request = request(WorkPriority::Visible);
    let work =
        |_: &WorkBudget| -> Result<u32, JobError> { panic!("the running job owns this key") };
    let admission = jobs.admit(&1, &request, || None, work, |_, _| 0).await;
    let Ok(Admission::Joined(waiter)) = admission else {
        panic!("the running job accepts another waiter")
    };
    waiter
}

fn shared_jobs(workers: usize, jobs: usize) -> Jobs {
    SharedJobs::new(Arc::new(AnalysisPool::new(PoolLimits { workers, jobs })))
}

#[tokio::test]
async fn shared_job_survives_one_waiter_and_stops_with_the_last() {
    let jobs = shared_jobs(1, 1);
    let (first, request, release) = held_job(&jobs).await;
    let second = join(&jobs).await;
    drop(first);
    assert_eq!(request.budget.check(), Ok(()));
    release.send(()).unwrap();
    assert_eq!(second.result().await, Ok(7));

    let (first, request, release) = held_job(&jobs).await;
    let second = join(&jobs).await;
    drop(first);
    drop(second);
    assert_eq!(request.budget.check(), Err(WorkStop::Cancelled));
    release.send(()).unwrap();
    jobs.finished().await;
}

#[tokio::test]
async fn aborting_shared_jobs_wakes_waiters_before_the_worker_returns() {
    let jobs = shared_jobs(1, 1);
    let (first, request, release) = held_job(&jobs).await;
    let second = join(&jobs).await;
    jobs.abort();
    assert_eq!(second.result().await, Err(JobError::Closed));
    assert_eq!(first.result().await, Err(JobError::Closed));
    assert_eq!(request.budget.check(), Err(WorkStop::Cancelled));
    assert_eq!(jobs.active(), 1);
    release.send(()).unwrap();
    jobs.finished().await;
}

#[tokio::test]
async fn a_full_pool_delays_a_new_key_until_capacity_returns() {
    let jobs = shared_jobs(1, 1);
    let (first, _, release) = held_job(&jobs).await;
    let request = request(WorkPriority::Visible);
    let mut waiting = Box::pin(jobs.admit(&2, &request, || None, |_: &WorkBudget| Ok(9), |_, _| 0));
    tokio::select! {
        biased;
        _ = &mut waiting => panic!("the only slot is held"),
        _ = std::future::ready(()) => {}
    }
    release.send(()).unwrap();
    assert_eq!(first.result().await, Ok(7));
    let Ok(Admission::Started(second)) = waiting.await else {
        panic!("released capacity admits the waiting key")
    };
    assert_eq!(second.result().await, Ok(9));
}
