use super::*;

pub(super) struct Handshake {
    pub(super) bytes: Vec<u8>,
    pub(super) trace: Arc<RequestTrace>,
    pub(super) exit_log: Option<std::path::PathBuf>,
}

impl Connection {
    pub(super) async fn initialize<Input: AsyncRead + Unpin, Output: AsyncWrite + Unpin>(
        &mut self,
        input: &mut JsonLineReader<BufReader<Input>>,
        output: &mut Output,
    ) -> Result<Option<Handshake>> {
        let initialize_line = input
            .next_frame()
            .await?
            .context("Forge client closed before initialize")?;
        let initialize: IncomingRequest = forge_protocol::codec::from_slice(&initialize_line)
            .context("decode Forge initialize request")?;
        ensure!(
            initialize.request.method == "host.initialize",
            "first Forge request must initialize the host"
        );
        let initialize_trace = request_trace(&initialize);
        let initialize_id = initialize_trace.request_id;
        log_request(&initialize, initialize_line.len());
        let mut exit_log = None;
        let response = match self.handshake_response(initialize)? {
            Err(response) => response,
            Ok(options) => {
                exit_log = options.status_exit_log.clone();
                match self.configure_services(options).await {
                    Ok(cache) => Response::success(
                        initialize_id,
                        Initialized {
                            protocol_version: crate::WIRE_VERSION,
                            provider_registry: self.provider_registry(),
                            git_config_cache: cache,
                        },
                    )?,
                    Err(error) => Response::failure(
                        initialize_id,
                        "invalid_request",
                        error.diagnostic_message(),
                    ),
                }
            }
        };
        if response.error().is_some() {
            let error_code = response
                .error()
                .map_or_else(|| "unknown".to_owned(), |error| error.code.clone());
            tracing::error!(
                target: "forge::record",
                event_name = "ipc.request.failed",
                direction = "outgoing",
                request_id = initialize_id,
                method = %initialize_trace.method,
                session_id = initialize_trace.session_id.as_deref().unwrap_or("global"),
                error_code,
            );
            let bytes = outbound::encode(
                &Message::Response(response),
                forge_protocol::MAX_FRAME_BYTES,
            )?;
            let written = async {
                output.write_all(&bytes).await?;
                output
                    .flush()
                    .await
                    .context("flush Forge handshake rejection")
            }
            .await;
            log_response(
                initialize_id,
                Some(&initialize_trace),
                Some(&error_code),
                false,
                bytes.len(),
                written.is_ok(),
            );
            written?;
            return Ok(None);
        }
        let handshake = outbound::encode(
            &Message::Response(response),
            forge_protocol::MAX_FRAME_BYTES,
        )?;
        Ok(Some(Handshake {
            bytes: handshake,
            trace: initialize_trace,
            exit_log,
        }))
    }

    async fn configure_services(&self, options: HostInitialize) -> Result<Option<CacheStatus>> {
        if let Some(directory) = options.recovery_directory {
            self.services.github.configure_recovery(directory)?;
        }
        if let Some(directory) = options.status_ignored_directory {
            self.services
                .status
                .configure_ignored_directory(directory)?;
        }
        let Some(path) = options.git_config_cache_path else {
            return Ok(None);
        };
        let configured: Result<&'static str> = async {
            self.services
                .repositories
                .reads
                .submit(path.as_os_str().len(), move |_| {
                    forge_git::config_location::configure(&path)
                })
                .map_err(forge_git::GitError::from)?
                .finish()
                .await
                .map_err(crate::HostError::from)
        }
        .await;
        let cache = match configured {
            Ok(state) => CacheStatus {
                state: state.into(),
                warning: None,
            },
            Err(error) => CacheStatus {
                state: "error".into(),
                warning: Some(format!("Git configuration location cache: {error:#}")),
            },
        };
        Ok(Some(cache))
    }

    fn provider_registry(&self) -> serde_json::Value {
        let providers = self.services.harness.sessions.providers;
        serde_json::json!({
            "default_provider": providers.default_id(),
            "providers": providers.descriptors(),
        })
    }

    /// Validate the handshake and configure host-scoped services before admitting requests.
    fn configure(&mut self, mut initialize: HostInitialize) -> Result<HostInitialize> {
        ensure!(
            initialize.protocol_version == crate::WIRE_VERSION,
            "Forge wire version mismatch"
        );
        if let Some(path) = &initialize.git_config_cache_path {
            ensure!(
                path.is_absolute(),
                "Git configuration cache must be an absolute path"
            );
        }
        if let Some(directory) = &initialize.recovery_directory {
            ensure!(
                directory.is_absolute(),
                "GitHub recovery directory must be an absolute path"
            );
        }
        if let Some(directory) = &initialize.status_ignored_directory {
            ensure!(
                directory.is_absolute(),
                "Status ignored directory must be an absolute path"
            );
        }
        if let Some(path) = &initialize.status_exit_log {
            ensure!(
                path.is_absolute(),
                "Status exit log must be an absolute path"
            );
        }
        if let Some(level) = initialize.log_level {
            let _ = self.services.harness.sessions.default_log_level.set(level);
        }
        if let Some(command) = initialize.math_converter.take() {
            self.services.markdown_math.configure(command)?;
        }
        self.status = StatusSubscription::Idle {
            delivery_timing: initialize.status_delivery_timing,
        };
        Ok(initialize)
    }
    fn handshake_response(
        &mut self,
        envelope: IncomingRequest,
    ) -> Result<std::result::Result<HostInitialize, Response>> {
        let id = envelope.request.id;
        let invalid = |error: crate::HostError| {
            Err(Response::failure(
                id,
                "invalid_request",
                error.diagnostic_message(),
            ))
        };
        if let Err(error) = envelope.validate_context() {
            return Ok(invalid(error));
        }
        // Reject older clients before validating the current host's configuration fields.
        #[derive(Deserialize)]
        struct Version {
            protocol_version: u32,
        }
        if !envelope
            .request
            .decode_params::<Version>()
            .is_ok_and(|version| version.protocol_version == crate::WIRE_VERSION)
        {
            return Ok(Err(Response::failure_with_details(
                id,
                "protocol_mismatch",
                "Forge client and host wire versions differ. Rebuild Forge and restart the client.",
                VersionMismatch {
                    expected_version: crate::WIRE_VERSION,
                },
            )?));
        }
        let options = match envelope
            .request
            .decode_params()
            .context("decode Forge host handshake")
            .and_then(|initialize| self.configure(initialize))
        {
            Ok(options) => options,
            Err(error) => return Ok(invalid(error)),
        };
        Ok(Ok(options))
    }
}
