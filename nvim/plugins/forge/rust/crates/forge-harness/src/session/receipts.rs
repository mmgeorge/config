//! Remember in-flight request IDs and replay the original response on retry.

use std::{
    collections::HashMap,
    sync::{Arc, Mutex},
};

use crate::error::{Context, Result, ensure};
use forge_protocol::message::{Request, Response};
use serde::{Deserialize, Serialize};

/// Identifies one immutable client intent within a host lifetime.
#[derive(Clone, Debug, Deserialize, Serialize)]
#[serde(deny_unknown_fields)]
pub struct CommandIdentity {
    pub id: String,
    pub runtime_epoch: Option<String>,
}

struct CommandRecord {
    attempt: uuid::Uuid,
    request: Request,
    response: Option<Response>,
    running: bool,
}

#[derive(Serialize)]
#[serde(tag = "state", rename_all = "snake_case")]
enum CommandReceiptStatus<'receipt> {
    NotAdmitted,
    Running { response: () },
    OutcomeUnknown { response: () },
    Completed { response: &'receipt Response },
}

/// Retain attempts and replies for requests outside the exchange journal.
pub(crate) struct RequestReceipts {
    record: Mutex<HashMap<String, CommandRecord>>,
}

pub(crate) enum CommandAdmission {
    Execute(CommandLease),
    Recorded(Response),
    Pending,
}

pub(crate) struct CommandLease {
    pub(crate) attempt: uuid::Uuid,
    receipts: Arc<RequestReceipts>,
    id: String,
}

impl RequestReceipts {
    pub(crate) fn new() -> Arc<Self> {
        Arc::new(Self {
            record: Mutex::new(HashMap::new()),
        })
    }

    /// Admit an intent or pair its completed receipt with the incoming request ID.
    pub(crate) fn admit(
        self: &Arc<Self>,
        identity: &CommandIdentity,
        request: &Request,
    ) -> Result<CommandAdmission> {
        ensure!(!identity.id.is_empty(), "command identity is empty");
        let mut record = self
            .record
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("command receipt lock poisoned"))?;
        if let Some(existing) = record.get(&identity.id) {
            ensure!(
                existing.request.method == request.method
                    && existing.request.params == request.params,
                "command identity was reused for a different intent"
            );
            if existing
                .response
                .as_ref()
                .and_then(Response::error)
                .is_none_or(|error| error.code != "not_admitted")
            {
                return Ok(match &existing.response {
                    Some(response) => CommandAdmission::Recorded(response.for_request(request.id)),
                    None => CommandAdmission::Pending,
                });
            }
        }
        let attempt = uuid::Uuid::new_v4();
        record.insert(
            identity.id.clone(),
            CommandRecord {
                attempt,
                request: request.clone(),
                response: None,
                running: true,
            },
        );
        Ok(CommandAdmission::Execute(CommandLease {
            attempt,
            receipts: self.clone(),
            id: identity.id.clone(),
        }))
    }

    pub(crate) fn complete(
        &self,
        id: &str,
        attempt: uuid::Uuid,
        response: &Response,
    ) -> Result<()> {
        let mut record = self
            .record
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("command receipt lock poisoned"))?;
        let entry = record.get_mut(id).context("command receipt is missing")?;
        if entry.attempt != attempt {
            return Ok(());
        }
        if entry.response.is_none() {
            entry.response = Some(response.clone());
        }
        Ok(())
    }

    /// Encode the caller's status response directly from the original receipt.
    pub(crate) fn status_response(&self, id: &str, request_id: u64) -> Result<Response> {
        let record = self
            .record
            .lock()
            .map_err(|_| crate::error::HarnessError::Poisoned("command receipt lock poisoned"))?;
        let Some(entry) = record.get(id) else {
            return Ok(Response::success(
                request_id,
                CommandReceiptStatus::NotAdmitted,
            )?);
        };
        let status = match (&entry.response, entry.running) {
            (Some(response), _) => CommandReceiptStatus::Completed { response },
            (None, true) => CommandReceiptStatus::Running { response: () },
            (None, false) => CommandReceiptStatus::OutcomeUnknown { response: () },
        };
        Ok(Response::success(request_id, status)?)
    }
}

impl Drop for CommandLease {
    fn drop(&mut self) {
        if let Ok(mut record) = self.receipts.record.lock()
            && let Some(entry) = record.get_mut(&self.id)
            && entry.attempt == self.attempt
        {
            entry.running = false;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[derive(Serialize, Deserialize)]
    struct Conflict<'a> {
        holder: &'a str,
    }

    #[derive(Deserialize)]
    #[serde(tag = "state", rename_all = "snake_case")]
    enum Receipt {
        Running,
        Completed { response: Response },
    }

    #[test]
    fn replay_rebinds_the_first_response_of_the_current_attempt() -> Result<()> {
        let receipts = RequestReceipts::new();
        let identity = CommandIdentity {
            id: "apply".into(),
            runtime_epoch: None,
        };
        let mut request = Request::new(1, "session.example", ())?;
        let CommandAdmission::Execute(first) = receipts.admit(&identity, &request)? else {
            panic!("fresh command must execute");
        };
        let rejected = Response::failure(1, "not_admitted", "retry");
        receipts.complete(&identity.id, first.attempt, &rejected)?;

        request.id = 2;
        let CommandAdmission::Execute(retry) = receipts.admit(&identity, &request)? else {
            panic!("a locally rejected command can retry");
        };
        receipts.complete(&identity.id, first.attempt, &Response::success(1, ())?)?;
        let status = receipts.status_response(&identity.id, 3)?;
        assert!(matches!(
            status.decode_result::<Receipt>()?.unwrap(),
            Receipt::Running
        ));

        let failure =
            Response::failure_with_details(2, "conflict", "lease held", Conflict { holder: "a" })?;
        receipts.complete(&identity.id, retry.attempt, &failure)?;
        receipts.complete(&identity.id, retry.attempt, &Response::success(2, ())?)?;

        request.id = 4;
        let CommandAdmission::Recorded(replay) = receipts.admit(&identity, &request)? else {
            panic!("completed command must replay");
        };
        assert_eq!(replay.id, 4);
        let status = receipts.status_response(&identity.id, 5)?;
        let Receipt::Completed { response } = status.decode_result::<Receipt>()?.unwrap() else {
            panic!("completed command must retain its receipt")
        };
        assert_eq!(response.id, 2);
        for response in [&replay, &response] {
            let error = response.error().context("missing conflict")?;
            assert_eq!(error.code, "conflict");
            assert_eq!(error.message, "lease held");
            assert_eq!(
                error
                    .details::<Conflict>()?
                    .context("missing lease holder")?
                    .holder,
                "a"
            );
        }
        Ok(())
    }
}
