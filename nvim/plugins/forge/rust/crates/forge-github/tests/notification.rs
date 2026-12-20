use forge_github::model::GithubRepositoryId;
use forge_github::notification::{NOTIFICATION_PAGE_SIZE, NotificationReadRequest, decode_page};
use serde::Serialize;

#[derive(Serialize)]
struct Thread {
    id: String,
    repository: Repository,
    subject: Subject,
    reason: &'static str,
    updated_at: &'static str,
    unread: bool,
}

#[derive(Serialize)]
struct Repository {
    full_name: &'static str,
}

#[derive(Serialize)]
struct Subject {
    title: &'static str,
    r#type: &'static str,
    url: String,
}

fn request(archived: bool) -> NotificationReadRequest {
    NotificationReadRequest {
        repository: GithubRepositoryId::new("github.com", "owner", "repo").unwrap(),
        archived,
        cursor: None,
    }
}

fn thread(id: u64, kind: &'static str, route: &str) -> Thread {
    let issue = kind == "Issue";
    Thread {
        id: id.to_string(),
        repository: Repository {
            full_name: "Owner/Repo",
        },
        subject: Subject {
            title: if issue {
                "Fix cursor position"
            } else {
                "Review this change"
            },
            r#type: kind,
            url: format!("https://api.github.com/repos/Owner/Repo/{route}"),
        },
        reason: if issue { "mention" } else { "review_requested" },
        updated_at: "2026-09-07T00:00:00Z",
        unread: issue,
    }
}

#[test]
fn repository_notification_page_preserves_thread_identity_and_subject_links() {
    let request = request(false);
    assert_eq!(
        request.endpoint(),
        "repos/owner/repo/notifications?all=true&is_done=false&participating=true&per_page=100&page=1"
    );
    let threads = [
        thread(9_007_199_254_740_993, "Issue", "issues/7"),
        thread(12, "Discussion", "discussions/8"),
        thread(13, "PullRequest", "pulls/9"),
    ];
    let page = decode_page(&serde_json::to_vec(&threads).unwrap(), &request).unwrap();
    assert_eq!(page.record.len(), 2);
    assert_eq!(page.record[0].id, "9007199254740993");
    assert_eq!(
        page.record[1].browser_url,
        "https://github.com/owner/repo/pull/9"
    );
    forge_test_support::protocol::assert_matches_recording("notification.json", &page);
}

#[test]
fn archived_page_of_excluded_threads_advances_to_a_numbered_pr() {
    let mut request = request(true);
    let threads: Vec<_> = (1..=NOTIFICATION_PAGE_SIZE)
        .map(|id| thread(id.try_into().unwrap(), "Release", "releases/3"))
        .collect();
    let page = decode_page(&serde_json::to_vec(&threads).unwrap(), &request).unwrap();
    assert!(page.record.is_empty() && !page.complete);
    request.cursor = page.next_cursor.and_then(std::num::NonZeroU32::new);
    assert_eq!(
        request.endpoint(),
        "repos/owner/repo/notifications?all=true&is_done=true&participating=true&per_page=100&page=2"
    );
    let next = serde_json::to_vec(&[thread(15, "PullRequest", "issues/42")]).unwrap();
    let page = decode_page(&next, &request).unwrap();
    assert!(page.complete);
    assert_eq!(
        page.record[0].browser_url,
        "https://github.com/owner/repo/pull/42"
    );
}

#[test]
fn repository_notification_page_rejects_another_repository() {
    let mut item = thread(7, "Issue", "issues/7");
    item.repository.full_name = "owner/other";
    let bytes = serde_json::to_vec(&[item]).unwrap();
    assert!(decode_page(&bytes, &request(false)).is_err());
}
