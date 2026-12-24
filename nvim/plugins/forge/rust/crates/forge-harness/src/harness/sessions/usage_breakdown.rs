use std::collections::{BTreeMap, BTreeSet, btree_map::Entry};
use std::sync::Arc;

use crate::error::{Context, Result, ensure};
use forge_protocol::message::{Request, Response};
use forge_protocol::outbound::MessageSender;
use forge_provider_api::ProviderSessionId;
use forge_provider_api::usage::{CreditSubtotal, NativeUsageBreakdown};
use futures_util::{StreamExt, stream};
use serde::{Deserialize, Serialize};

use super::SessionHandle;

use crate::history::{HistoryStore, ReadStore, ReportedTokenAmount, TokenAmount};

use crate::protocol::history::{UsageBreakdown as Query, UsageView as View};

type Counts = [(Option<u128>, bool); 6];

#[derive(Default)]
struct Usage {
    tokens: [TokenAmount; 6],
    credits: CreditSubtotal,
    credit_sources: usize,
    cache_writes: TokenAmount,
    token_credits: Option<[f64; 2]>,
    has_tokens: bool,
}

impl Usage {
    fn add_tokens(&mut self, counts: Counts) {
        self.has_tokens = true;
        for (total, count) in self.tokens.iter_mut().zip(counts) {
            total.add(count);
        }
    }

    fn add_credits(&mut self, credits: CreditSubtotal) {
        self.credits.complete =
            (self.credit_sources == 0 || self.credits.complete) && credits.complete;
        if let Some(amount) = credits.amount {
            self.credits.amount = Some(self.credits.amount.unwrap_or_default() + amount);
        }
        self.credit_sources += 1;
    }

    fn add_native(&mut self, native: &NativeUsageBreakdown) {
        self.add_credits(native.credits.clone());
        self.cache_writes.add((
            native.cache_writes.map(u128::from),
            native.cache_writes.is_none(),
        ));
        if let Some(amounts) = native.token_credits {
            for (total, amount) in self
                .token_credits
                .get_or_insert([0.0; 2])
                .iter_mut()
                .zip(amounts)
            {
                *total += amount;
            }
        }
    }

    fn row(self, name: String) -> Row {
        Row {
            name,
            tokens: self.tokens.map(TokenAmount::reported),
            credits: self.credits,
            cache_writes: self.cache_writes.reported(),
        }
    }
}

#[derive(Serialize, Deserialize)]
pub struct Row {
    pub name: String,
    tokens: [ReportedTokenAmount; 6],
    credits: CreditSubtotal,
    cache_writes: ReportedTokenAmount,
}

#[derive(Serialize, Deserialize)]
pub struct Report {
    pub total: Row,
    main: Row,
    subagents: Row,
    rows: Vec<Row>,
    pub notices: Vec<String>,
    token_credits: Option<[f64; 3]>,
}

#[derive(Default)]
struct SessionUsage {
    profile: Option<String>,
    copilot: bool,
    native_id: Option<String>,
    forked: bool,
    models: BTreeSet<Option<String>>,
    has_turns: bool,
}

#[derive(Default)]
struct Breakdown {
    total: Usage,
    main: Usage,
    subagents: Usage,
    profiles: BTreeMap<String, Usage>,
    models: BTreeMap<Option<String>, Usage>,
    sessions: BTreeMap<String, SessionUsage>,
}

impl Breakdown {
    fn add_tokens(
        &mut self,
        session_id: &str,
        profile: Option<&str>,
        model: Option<&str>,
        counts: Counts,
    ) {
        self.total.add_tokens(counts);
        if let Some(profile) = profile {
            self.subagents.add_tokens(counts);
            self.profiles
                .entry(profile.to_owned())
                .or_default()
                .add_tokens(counts);
        } else {
            self.main.add_tokens(counts);
        }
        if let Some(session_usage) = self.sessions.get_mut(session_id) {
            session_usage.models.insert(model.map(str::to_owned));
        }
        self.models
            .entry(model.map(str::to_owned))
            .or_default()
            .add_tokens(counts);
    }

    fn add_native(
        &mut self,
        view: View,
        mut session_usage: SessionUsage,
        native: NativeUsageBreakdown,
    ) {
        self.total.add_native(&native);
        if let Some(profile) = session_usage.profile {
            self.subagents.add_native(&native);
            self.profiles
                .entry(profile)
                .or_default()
                .add_native(&native);
        } else {
            self.main.add_native(&native);
        }
        if matches!(view, View::Model) {
            if let Some(amount) = native.credits.amount {
                let attributed: f64 = native
                    .models
                    .values()
                    .filter_map(|credit| credit.amount)
                    .sum();
                if amount > attributed + 1e-9 {
                    session_usage.models.insert(None);
                }
            }
            session_usage.models.extend(native.models.keys().cloned().map(Some));
            for model in session_usage.models {
                let credits = match model.as_ref() {
                    Some(model) => native.models.get(model).cloned().unwrap_or_default(),
                    None => {
                        let attributed: f64 = native
                            .models
                            .values()
                            .filter_map(|credit| credit.amount)
                            .sum();
                        CreditSubtotal {
                            amount: native
                                .credits
                                .amount
                                .filter(|amount| *amount >= attributed)
                                .map(|amount| amount - attributed),
                            complete: native.credits.complete,
                        }
                    }
                };
                let usage = self.models.entry(model).or_default();
                if usage.credit_sources == 0 && !usage.has_tokens {
                    usage.add_tokens([(None, true); 6]);
                }
                usage.add_credits(credits);
            }
        }
    }

    fn report(self, view: View, notices: Vec<String>) -> Report {
        let token_credits = self
            .total
            .token_credits
            .zip(self.total.credits.amount)
            .and_then(|([input, output], total)| {
                (input + output <= total + 1e-9).then_some([
                    input,
                    output,
                    (total - input - output).max(0.0),
                ])
            });
        let rows = match view {
            View::Profile => self
                .profiles
                .into_iter()
                .map(|(name, usage)| usage.row(name))
                .collect(),
            View::Model => self
                .models
                .into_iter()
                .map(|(key, mut usage)| {
                    if !self.total.credits.complete {
                        usage.credits.complete = false;
                    }
                    usage.row(key.unwrap_or_else(|| "Unattributed".into()))
                })
                .collect(),
            View::Overview | View::TokenType => Vec::new(),
        };
        Report {
            total: self.total.row("Total".into()),
            main: self.main.row("main".into()),
            subagents: self.subagents.row("Subagents".into()),
            rows,
            notices,
            token_credits,
        }
    }
}

/// Read committed token breakdowns without accessing the live provider binding.
pub(super) async fn saved(
    data_root: std::path::PathBuf,
    session_id: String,
    Query { view }: Query,
) -> Result<Report> {
    tokio::task::spawn_blocking(move || {
        let history = ReadStore::current(&data_root)?;
        let usage = read_usage(&history, &session_id, view)?;
        Ok::<_, crate::error::HarnessError>(usage.report(view, Vec::new()))
    })
    .await?
}

/// Read native billing and attribute it alongside committed token counts for the same view.
pub(super) async fn respond_billing(
    handle: &SessionHandle,
    session_id: String,
    request: Request,
    sink: &MessageSender,
) -> Result<()> {
    let Query { view } = request.decode_params()?;
    let provider = handle.provider_handle();
    let catalog = handle.services.provider.catalog.read().await.clone();
    let binding = provider.query_context(&catalog).await?;
    let data_root = handle.services.observer.data_root.clone();
    let mut usage = tokio::task::spawn_blocking(move || -> Result<Breakdown> {
        let history = ReadStore::current(&data_root)?;
        history.read_snapshot(|| {
            let mut usage = read_usage(&history, &session_id, view)?;
            if let Entry::Vacant(entry) = usage.sessions.entry(session_id) {
                let session = history
                    .load_session(entry.key())?
                    .context("usage session is missing")?;
                let forked = history.has_inherited_history(entry.key())?;
                entry.insert(SessionUsage {
                    copilot: session.provider == "copilot",
                    forked,
                    native_id: session.provider_session_id,
                    ..SessionUsage::default()
                });
            }
            Ok(usage)
        })
    })
    .await??;

    // The provider's aggregate cannot subtract inherited usage or identify a replaced binding.
    let mut seen = BTreeSet::new();
    let mut sessions: Vec<_> = std::mem::take(&mut usage.sessions).into_values().collect();
    sessions.sort_by_key(|session_usage| session_usage.profile.is_some());
    let jobs = sessions
        .into_iter()
        .map(|session_usage| {
            let target = session_usage
                .native_id
                .as_deref()
                .and_then(|id| ProviderSessionId::try_from(id).ok());
            let duplicate = target
                .as_ref()
                .is_some_and(|id| !seen.insert(id.as_str().to_owned()));
            let can_read = session_usage.copilot
                && !session_usage.forked
                && !duplicate
                && (session_usage.profile.is_none() || target.is_some());
            (session_usage, target, can_read)
        })
        .collect::<Vec<_>>();
    let mut readings = stream::iter(jobs)
        .map(|(session_usage, target, can_read)| {
            let provider = &provider;
            let catalog = &catalog;
            async move {
                let result = if can_read {
                    let target = if session_usage.profile.is_some() {
                        target.as_ref()
                    } else {
                        None
                    };
                    provider
                        .usage_breakdown(catalog, target, matches!(view, View::TokenType))
                        .await
                } else {
                    Ok(None)
                };
                (session_usage, result)
            }
        })
        .buffered(4);
    let mut unavailable = false;
    while let Some((session_usage, result)) = readings.next().await {
        let native = match result {
            Ok(Some(native)) => native,
            Ok(None) if !session_usage.has_turns => continue,
            Ok(None) => {
                unavailable |= session_usage.copilot;
                NativeUsageBreakdown::default()
            }
            Err(_) => {
                unavailable = true;
                NativeUsageBreakdown::default()
            }
        };
        usage.add_native(view, session_usage, native);
    }
    let current_catalog = handle.services.provider.catalog.read().await.clone();
    ensure!(
        Arc::ptr_eq(&provider, &handle.provider_handle())
            && catalog.provider_session_id == current_catalog.provider_session_id
            && provider.query_context(&current_catalog).await? == binding,
        "Provider changed while reading usage"
    );
    let notices = if unavailable {
        vec!["Copilot did not provide attributable credits for every session.".into()]
    } else {
        Vec::new()
    };
    sink.send_response(Response::success(request.id, usage.report(view, notices))?)
        .await?;
    Ok(())
}

fn read_usage(history: &HistoryStore, session_id: &str, view: View) -> Result<Breakdown> {
    let mut usage = Breakdown::default();
    history.usage_turns(session_id, matches!(view, View::Model), |turn| {
        usage
            .sessions
            .entry(turn.session_id.to_owned())
            .or_insert_with(|| SessionUsage {
                profile: turn.profile.clone(),
                copilot: turn.provider == "copilot",
                native_id: turn.native_id,
                forked: turn.forked,
                models: BTreeSet::new(),
                has_turns: true,
            });
        usage.add_tokens(
            turn.session_id,
            turn.profile.as_deref(),
            turn.model.as_deref(),
            turn.breakdown,
        );
        Ok(())
    })?;
    Ok(usage)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn usage_breakdown_matches_editor_recording() {
        fn counts(input: u128, output: u128) -> Counts {
            [input, output, input / 2, output / 2, input, input / 2]
                .map(|value| (Some(value), false))
        }
        fn native(amount: f64, model: &str, split: [f64; 2]) -> NativeUsageBreakdown {
            let credits = CreditSubtotal {
                amount: Some(amount),
                complete: true,
            };
            NativeUsageBreakdown {
                models: BTreeMap::from([(model.into(), credits.clone())]),
                credits,
                cache_writes: Some(10),
                token_credits: Some(split),
            }
        }
        fn report(view: View) -> Report {
            let mut usage = Breakdown::default();
            for (id, profile, model, tokens, amount, split) in [
                (
                    "root",
                    None,
                    "model-a",
                    counts(300, 200),
                    24.10,
                    [6.0, 17.0],
                ),
                (
                    "child-a",
                    Some("explore"),
                    "model-a",
                    counts(80, 40),
                    6.0,
                    [1.5, 4.0],
                ),
                (
                    "child-b",
                    Some("explore"),
                    "model-b",
                    counts(120, 60),
                    6.24,
                    [1.58, 4.44],
                ),
            ] {
                usage.sessions.insert(
                    id.into(),
                    SessionUsage {
                        profile: profile.map(str::to_owned),
                        ..SessionUsage::default()
                    },
                );
                usage.add_tokens(id, profile, Some(model), tokens);
                let session_usage = usage.sessions.remove(id).unwrap();
                usage.add_native(view, session_usage, native(amount, model, split));
            }
            usage.report(view, vec![])
        }
        #[derive(Serialize)]
        struct Reports {
            model: Report,
            profile: Report,
            token_type: Report,
        }
        let profile = report(View::Profile);
        assert_eq!(profile.rows.len(), 1);
        assert_eq!(profile.rows[0].name, "explore");
        assert_eq!(profile.rows[0].credits.amount, Some(12.24));
        forge_test_support::protocol::assert_matches_recording(
            "session-usage-breakdown.json",
            &Reports {
                model: report(View::Model),
                profile,
                token_type: report(View::TokenType),
            },
        );
    }
}
