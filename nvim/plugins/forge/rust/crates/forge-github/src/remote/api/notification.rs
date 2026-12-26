use std::{future::Future, num::NonZeroU64, pin::Pin};

use reqwest::Method;

use super::{ApiRequest, GithubClient, remote_result};
use crate::model::GithubRepositoryId;
use crate::notification::{
    GithubNotificationRemote, NotificationChange, NotificationPage, NotificationReadRequest,
    decode_page,
};
use crate::remote::{RemoteError, RemoteFailureKind};

#[derive(serde::Deserialize)]
struct Conversation {
    number: u64,
    comments: u64,
}

#[derive(serde::Deserialize)]
struct Thread {
    repository: ThreadRepository,
}

#[derive(serde::Deserialize)]
struct ThreadRepository {
    full_name: String,
}

impl GithubNotificationRemote for GithubClient {
    fn notification_count(
        &self,
        repository: GithubRepositoryId,
        number: NonZeroU64,
    ) -> Pin<Box<dyn Future<Output = Result<u64, RemoteError>> + Send + '_>> {
        Box::pin(async move {
            let request = ApiRequest::get(
                repository.hostname(),
                format!("repos/{}/issues/{number}", repository.repository_name()),
            );
            remote_result(
                self.send(request, |response| {
                    let conversation: Conversation = response.into_json()?;
                    if conversation.number != number.get() {
                        return Err(super::review_mutation::invalid(
                            "GitHub returned a different issue number",
                        ));
                    }
                    Ok(conversation.comments)
                })
                .await,
            )
        })
    }

    fn notification_page(
        &self,
        request: NotificationReadRequest,
    ) -> Pin<Box<dyn Future<Output = Result<NotificationPage, RemoteError>> + Send + '_>> {
        Box::pin(async move {
            let api_request = ApiRequest::get(request.repository.hostname(), request.endpoint());
            remote_result(
                self.send(api_request, move |response| {
                    decode_page(&response.into_success()?, &request).map_err(|failure| {
                        RemoteError {
                            kind: RemoteFailureKind::InvalidResponse,
                            message: failure.to_string(),
                            source: Some(std::sync::Arc::new(failure)),
                        }
                    })
                })
                .await,
            )
        })
    }

    fn change_notification(
        &self,
        repository: GithubRepositoryId,
        thread: u64,
        change: NotificationChange,
    ) -> Pin<Box<dyn Future<Output = Result<(), RemoteError>> + Send + '_>> {
        Box::pin(self.change_notification_at(repository, thread, change))
    }
}

impl GithubClient {
    async fn change_notification_at(
        &self,
        repository: GithubRepositoryId,
        thread: u64,
        change: NotificationChange,
    ) -> Result<(), RemoteError> {
        let route = format!("notifications/threads/{thread}");
        let hostname = repository.hostname();
        let current: Thread = remote_result(
            self.send(ApiRequest::get(hostname, route.as_str()), |response| {
                response.into_json()
            })
            .await,
        )?;
        if !current
            .repository
            .full_name
            .eq_ignore_ascii_case(&repository.repository_name())
        {
            return Err(super::review_mutation::invalid(
                "notification belongs to another repository",
            ));
        }
        let (route, method) = match change {
            NotificationChange::Read => (route, Method::PATCH),
            NotificationChange::Done => (route, Method::DELETE),
            NotificationChange::Unsubscribe => (format!("{route}/subscription"), Method::DELETE),
        };
        let request = ApiRequest::get(hostname, route).with_method(method);
        remote_result(
            self.send(request, |response| response.into_success().map(|_| ()))
                .await,
        )
    }
}
