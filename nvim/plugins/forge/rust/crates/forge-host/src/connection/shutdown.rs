use super::*;

impl Connection {
    pub(super) async fn shutdown<Input: AsyncRead + Unpin>(
        &mut self,
        connection: &mut ConnectionDrain<Input>,
        ending: Result<Option<Arc<RequestTrace>>>,
    ) -> Result<()> {
        let mut failure = Vec::new();
        let request = match ending {
            Ok(request) => request,
            Err(error) => {
                failure.push(error);
                connection.input.input_open = false;
                None
            }
        };
        let deadline = Instant::now() + SHUTDOWN_DEADLINE;
        // A native reader can outlive request cancellation. The connection must still return a
        // terminal shutdown response and release stdio within its global deadline.
        let shutdown = timeout(SHUTDOWN_DEADLINE, self.services.shutdown());
        tokio::pin!(shutdown);
        let mut feature_done = false;
        let mut subscription_done = false;
        let mut subscription = None;
        // Set when the connection deadline cancels unfinished requests; expiry then ends shutdown
        // even when cancelled work or the terminal response never settles.
        let mut request_abort_deadline = None;
        loop {
            let requests_empty = self.requests.is_empty();
            if feature_done && requests_empty && !subscription_done && subscription.is_none() {
                subscription = self.status.finish();
                subscription_done = subscription.is_none();
            }
            if feature_done
                && requests_empty
                && subscription_done
                && connection.input.rejections.is_empty()
                && let Some(sink) = connection.sink.take()
                && let Some(request) = &request
                && connection.writer.is_some()
            {
                let request_id = request.request_id;
                let response = if failure.is_empty() {
                    match Response::success(request_id, ShutdownResult { shutdown: true }) {
                        Ok(response) => response,
                        Err(error) => {
                            failure.push(error.into());
                            Response::failure(
                                request_id,
                                "shutdown_incomplete",
                                render_failures(&failure),
                            )
                        }
                    }
                } else {
                    Response::failure(request_id, "shutdown_incomplete", render_failures(&failure))
                };
                if let Err(error) = sink
                    .for_request(request.clone())
                    .send_terminal_response(response)
                {
                    failure.push(error.into());
                }
            }
            if feature_done && requests_empty && subscription_done && connection.writer.is_none() {
                break;
            }
            tokio::select! {
                result = &mut shutdown, if !feature_done => {
                    feature_done = true;
                    match result {
                        Ok(Ok(())) => {}
                        Ok(Err(error)) => failure.push(error),
                        Err(error) => failure.push(crate::HostError::from(error)
                            .context("Forge runtime shutdown deadline expired")),
                    }
                }
                joined = self.requests.join_next(), if !requests_empty => {
                    if let Some(Err(error)) = joined.map(|completion| completion.and_then(RequestCompletion::into_result)) {
                        failure.push(error);
                    }
                }
                admitted = connection.input.rejections.next_admission(connection.sink.as_ref()) => {
                    match admitted {
                        Ok(()) => connection.input.rejections.admitted(),
                        Err(error) => {
                            failure.push(crate::HostError::from(error).context("Forge request rejection was not delivered"));
                            connection.input.rejections.clear();
                        }
                    }
                }
                result = pending_task(&mut subscription) => {
                    subscription.take();
                    subscription_done = true;
                    match result {
                        Ok(Ok(())) => {}
                        Ok(Err(error)) => failure.push(error.context("Forge status subscription failed")),
                        Err(error) => failure.push(crate::HostError::from(error).context("Forge status subscription task failed")),
                    }
                }
                result = pending_task(&mut connection.writer) => {
                    connection.writer.take();
                    match result {
                        Ok(Ok(())) => {},
                        Ok(Err(error)) => failure.push(error),
                        Err(error) => failure.push(crate::HostError::from(error).context("Forge writer task failed")),
                    }
                }
                line = connection.input.input.next_frame(), if connection.input.input_open => {
                    match line {
                        Ok(Some(line)) => {
                            let result = grant_credit(&connection.input.credit, &line);
                            if let Err(error) = result {
                                failure.push(error);
                                connection.input.input_open = false;
                            }
                        }
                        Ok(None) => connection.input.input_open = false,
                        Err(error) => {
                            failure.push(error.into());
                            connection.input.input_open = false;
                        }
                    }
                }
                _ = tokio::time::sleep_until(request_abort_deadline.unwrap_or(deadline)) => {
                    if request_abort_deadline.is_some() {
                        let pending = self.requests.pending_ids();
                        failure.push(crate::HostError::Rejected(format!("Forge connection did not settle within its cancellation deadline, unfinished request IDs: {pending:?}, terminal response sent: {}", connection.sink.is_none())));
                        break;
                    }
                    if request.is_none() {
                        failure.push(crate::HostError::Deadline {
                            operation: "Forge connection shutdown before output drained after input EOF",
                        });
                        break;
                    }
                    request_abort_deadline = Some(Instant::now() + REQUEST_ABORT_DEADLINE);
                    if !requests_empty {
                        let pending = self.requests.pending_ids();
                        failure.push(crate::HostError::Deadline {
                            operation: "Forge connection shutdown",
                        }.context(format!("cancelling unfinished request IDs: {pending:?}, feature shutdown complete: {feature_done}")));
                        self.requests.abort_all();
                    }
                }
            }
        }
        if let Some(task) = self.status.finish() {
            subscription = Some(task);
        }
        if let Some(task) = subscription {
            task.abort();
            match task.await {
                Ok(Ok(())) => {}
                Ok(Err(error)) => failure.push(error.context("Forge status subscription failed")),
                Err(error) if error.is_cancelled() => {}
                Err(error) => failure.push(
                    crate::HostError::from(error).context("Forge status subscription task failed"),
                ),
            }
        }
        connection.sink.take();
        connection.input.credit.close();
        if let Some(stop) = connection.writer_stop.take() {
            let _ = stop.send(());
        }
        if let Some(mut writer) = connection.writer.take() {
            match timeout(WRITER_STOP_DEADLINE, &mut writer).await {
                Ok(Ok(Ok(()))) => {}
                Ok(Ok(Err(error))) => failure.push(error),
                Ok(Err(error)) => failure.push(
                    crate::HostError::from(error)
                        .context("Forge writer task failed during shutdown"),
                ),
                Err(error) => {
                    writer.abort();
                    failure.push(
                        crate::HostError::from(error)
                            .context("Forge writer did not stop within its cancellation deadline"),
                    );
                }
            }
        }
        if let Some(error) = crate::HostError::combine_all(failure) {
            return Err(error);
        }
        Ok(())
    }
}

async fn pending_task<Task: Future + Unpin>(task: &mut Option<Task>) -> Task::Output {
    match task {
        Some(task) => task.await,
        None => std::future::pending().await,
    }
}

fn render_failures(failures: &[crate::HostError]) -> String {
    failures
        .iter()
        .map(crate::HostError::diagnostic_message)
        .collect::<Vec<_>>()
        .join("\n")
}
