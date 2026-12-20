use std::{future::Future, num::NonZeroU64, pin::Pin};

use super::{ApiRequest, GithubClient, remote_result};
use crate::model::GithubRepositoryId;
use crate::notification::{
    GithubNotificationRemote, NotificationPage, NotificationReadRequest, decode_page,
};
use crate::remote::{RemoteFailure, RemoteFailureKind};

#[derive(serde::Deserialize)]
struct Conversation {
    number: u64,
    comments: u64,
}

impl GithubNotificationRemote for GithubClient {
    fn notification_count(
        &self,
        repository: GithubRepositoryId,
        number: NonZeroU64,
    ) -> Pin<Box<dyn Future<Output = Result<u64, RemoteFailure>> + Send + '_>> {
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
    ) -> Pin<Box<dyn Future<Output = Result<NotificationPage, RemoteFailure>> + Send + '_>> {
        Box::pin(async move {
            let api_request = ApiRequest::get(request.repository.hostname(), request.endpoint());
            remote_result(
                self.send(api_request, move |response| {
                    decode_page(&response.into_success()?, &request).map_err(|failure| {
                        RemoteFailure {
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
}
