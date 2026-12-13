# Owner test review

I checked each surviving case against the service router, native fixture callbacks and owner transaction boundaries. The original cases folded into public workflows are listed in `owners.tsv`. None of those consolidations targets a surviving private case.

## Cancellation and owner failure

The following boundaries require control over the owner before or after a provider callback.

- `stop_revokes_task_creation_while_control_is_held` stops a journaled goal before it acquires the control permit. A provider hold would occur after the goal became active and miss revocation of the queued operation.
- `write_scope_restart_does_not_wait_for_check_collection` leaves an independent check receiver unresolved while changing policy. Public check selection cannot leave a check running without starting a real process.
- `write_scope_leaves_old_policy_on_commit_failure` aborts precisely the access update on the owner connection. A provider configuration refusal tests a different point and cannot catch premature publication of uncommitted authority.
- `exit_during_input_preparation_keeps_the_unsent_prompt_queued` closes the owner while the input waits on generation access. A refusal at provider dispatch would already have a foreground and take a different recovery path.
- `editor_exit_that_outlives_the_host_reopens_cancelled` aborts cleanup after durable cancellation and reopens history. Service shutdown normally joins cleanup, hiding a mistaken recovery classification.
- `owner_permanent_storage_failure_releases_waiters_and_retains_cleanup` denies rollback with a duplicate and another command already waiting. Public adapters can stall cleanup, but cannot inject the scoped rollback failure or verify all three waiters receive uncommitted outcomes.

## Delivery and steering

Four timing boundaries justify private coverage across five tests.

- `committed_question_reply_steers_past_a_paused_followup_without_a_queue_copy` requires an active steering lane alongside a suspended user queue. Public Stop retires the lane, and a fresh ordinary submission resumes the queue.
- `stop_preserves_committed_question_reply_for_the_next_native_turn` withholds control after the answer commits and before delivery. A provider gate would already have received the answer.
- `document_projects_admitted_inputs_while_the_exchange_owner_is_busy` checks steer and follow-up projection while the broker lock is held and history reads are denied. A slow adapter cannot establish either condition.
- `steering_interrupt_is_noop_after_echo_and_successor_start` and `steering_interrupt_is_noop_after_echo_on_the_same_turn` replay captured selections against two different invalidation boundaries. The former protects a successor exchange. The latter protects a newly admitted steer on the original turn. Public interrupts always capture a fresh selection.

I challenged `steering_interrupt_resumes_when_the_old_turn_echoes_every_steer` because the echo follows native cancellation and the provider can control the order. It now runs in `owners::steering` through the public router and checks that the successor receives no duplicate input.
