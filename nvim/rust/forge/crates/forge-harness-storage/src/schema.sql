CREATE TABLE "session" (
    id TEXT NOT NULL PRIMARY KEY,
    workspace_path TEXT NOT NULL,
    name TEXT NOT NULL,
    session_type INTEGER NOT NULL CHECK(typeof(session_type) = 'integer' AND session_type >= 0),
    parent_id TEXT REFERENCES session(id),
    task TEXT,
    provider TEXT NOT NULL,
    provider_thread_id TEXT,
    settings TEXT NOT NULL,
    deleted INTEGER NOT NULL CHECK(deleted IN (0, 1)),
    created_at_ms INTEGER NOT NULL,
    updated_at_ms INTEGER NOT NULL,
    question_revision INTEGER NOT NULL DEFAULT 0 CHECK(question_revision >= 0),
    configuration_operation_json TEXT,
    provider_resume_json TEXT,
    auto_compaction_attempt_turn_id INTEGER REFERENCES turn(id) ON DELETE SET NULL,
    repository_id TEXT,
    source_turn_id INTEGER REFERENCES turn(id),
    CHECK(session_type <> 4),
    CHECK(session_type NOT IN (1, 5) OR parent_id IS NOT NULL)
);

CREATE TABLE thread (
    fork_session_id TEXT NOT NULL PRIMARY KEY REFERENCES session(id) ON DELETE CASCADE,
    source_kind TEXT NOT NULL CHECK(source_kind IN ('status', 'plan_review', 'pull_request')),
    source_scope TEXT NOT NULL CHECK(length(source_scope) > 0),
    source_anchor TEXT NOT NULL CHECK(json_valid(source_anchor) AND json_type(source_anchor) = 'object'),
    opening_input_id TEXT NOT NULL CHECK(length(opening_input_id) > 0)
);

CREATE INDEX thread_source ON thread(source_kind, source_scope);

CREATE TABLE "exchange" (
    id INTEGER NOT NULL PRIMARY KEY AUTOINCREMENT,
    session_id TEXT NOT NULL REFERENCES session(id),
    state INTEGER NOT NULL CHECK(typeof(state) = 'integer' AND state >= 0),
    opened_at_ms INTEGER NOT NULL,
    closed_at_ms INTEGER,
    observed_elapsed_ms INTEGER NOT NULL DEFAULT 0 CHECK(observed_elapsed_ms >= 0),
    close_cause TEXT,
    close_diagnostic TEXT,
    close_intent_json TEXT,
    check_owner TEXT,
    check_setup TEXT CHECK(check_setup IN ('discovery', 'reviewed')),
    baseline_checkpoint_id TEXT REFERENCES checkpoint(id),
    closing_checkpoint_id TEXT REFERENCES checkpoint(id),
    opening_kind INTEGER NOT NULL CHECK(typeof(opening_kind) = 'integer' AND opening_kind >= 0),
    opening_prompt_id INTEGER,
    opening_input_id TEXT,
    opening_stream_id TEXT,
    opening_text TEXT,
    opening_text_end_byte INTEGER CHECK(opening_text_end_byte IS NULL OR opening_text_end_byte >= 0),
    opening_access_label TEXT,
    opening_approval_mode TEXT,
    opening_generated_input_json TEXT,
    opening_task_kind INTEGER CHECK(opening_task_kind IS NULL OR (typeof(opening_task_kind) = 'integer' AND opening_task_kind >= 0)),
    opening_task_title TEXT,
    opening_task_json TEXT,
    usage_baseline_json TEXT NOT NULL DEFAULT '[]',
    opening_question_set_id TEXT,
    opening_answer_count INTEGER CHECK(opening_answer_count >= 0),
    opening_question_id TEXT REFERENCES question(id) DEFERRABLE INITIALLY DEFERRED,
    question_elicitation_json TEXT,
    question_elicitation_task_id TEXT,
    history_disposition INTEGER NOT NULL DEFAULT 0 CHECK(typeof(history_disposition) = 'integer' AND history_disposition >= 0),
    rolled_back_at_ms INTEGER,
    retracted_at_ms INTEGER,
    workspace_path TEXT NOT NULL,
    repository_id TEXT,
    UNIQUE(session_id, id),
    FOREIGN KEY(session_id, opening_prompt_id) REFERENCES prompt(session_id, id) DEFERRABLE INITIALLY DEFERRED,
    FOREIGN KEY(id) REFERENCES exchange_summary(exchange_id) DEFERRABLE INITIALLY DEFERRED,
    CHECK(opening_kind <> 1),
    CHECK(opening_kind <> 2 OR (opening_task_kind IS NOT NULL AND opening_task_title IS NOT NULL)),
    CHECK(opening_kind <> 3 OR opening_task_title IS NOT NULL)
);

CREATE TABLE "turn" (
    id INTEGER NOT NULL PRIMARY KEY AUTOINCREMENT,
    exchange_id INTEGER NOT NULL REFERENCES exchange(id),
    agent_id TEXT,
    agent_address_json TEXT,
    agent_effects_json TEXT,
    agent_completion_json TEXT,
    native_turn_id TEXT,
    estimated_model_active_ms INTEGER NOT NULL DEFAULT 0 CHECK(typeof(estimated_model_active_ms) = 'integer' AND estimated_model_active_ms >= 0),
    native_model_active_ms INTEGER CHECK(native_model_active_ms IS NULL OR (typeof(native_model_active_ms) = 'integer' AND native_model_active_ms >= 0)),
    provider TEXT NOT NULL,
    authored_prompt_id INTEGER REFERENCES prompt(id),
    admitted_input_id TEXT,
    requested_service_tier TEXT CHECK(requested_service_tier IN ('default', 'fast', 'ultrafast')),
    model_id TEXT,
    reasoning_effort TEXT,
    state INTEGER NOT NULL CHECK(typeof(state) = 'integer' AND state >= 0),
    requested_at_ms INTEGER NOT NULL,
    started_at_ms INTEGER,
    access_label TEXT,
    finished_at_ms INTEGER,
    native_completed_at_ms INTEGER,
    native_completion_digest BLOB CHECK(native_completion_digest IS NULL OR
        (typeof(native_completion_digest) = 'blob' AND length(native_completion_digest) = 32)),
    observed_duration_ms INTEGER CHECK(observed_duration_ms IS NULL OR (typeof(observed_duration_ms) = 'integer' AND observed_duration_ms >= 0)),
    reported_duration_ms INTEGER CHECK(reported_duration_ms IS NULL OR (typeof(reported_duration_ms) = 'integer' AND reported_duration_ms >= 0)),
    reasoning_duration_ms INTEGER CHECK(reasoning_duration_ms IS NULL OR (typeof(reasoning_duration_ms) = 'integer' AND reasoning_duration_ms >= 0)),
    input_tokens INTEGER CHECK(input_tokens IS NULL OR (typeof(input_tokens) = 'integer' AND input_tokens >= 0)),
    cached_input_tokens INTEGER CHECK(cached_input_tokens IS NULL OR (typeof(cached_input_tokens) = 'integer' AND cached_input_tokens >= 0)),
    output_tokens INTEGER CHECK(output_tokens IS NULL OR (typeof(output_tokens) = 'integer' AND output_tokens >= 0)),
    reasoning_tokens INTEGER CHECK(reasoning_tokens IS NULL OR (typeof(reasoning_tokens) = 'integer' AND reasoning_tokens >= 0)),
    credits_used INTEGER CHECK(credits_used IS NULL OR (typeof(credits_used) = 'integer' AND credits_used >= 0)),
    usage_reports_json TEXT NOT NULL DEFAULT '{}',
    usage_breakdown_json TEXT,
    usage_completion_position INTEGER CHECK(usage_completion_position IS NULL OR usage_completion_position >= 0),
    usage_completion_duration_ms INTEGER CHECK(usage_completion_duration_ms IS NULL OR usage_completion_duration_ms >= 0),
    provider_boundary_id TEXT,
    interruption_cause TEXT,
    completion_reason TEXT,
    failure_json TEXT,
    resolved_model_json TEXT,
    diagnostics_json TEXT NOT NULL DEFAULT '[]',
    context_before INTEGER CHECK(context_before IS NULL OR (typeof(context_before) = 'integer' AND context_before >= 0)),
    context_after INTEGER CHECK(context_after IS NULL OR (typeof(context_after) = 'integer' AND context_after >= 0)),
    context_compacted INTEGER CHECK(context_compacted IS NULL OR (typeof(context_compacted) = 'integer' AND context_compacted >= 0)),
    UNIQUE(exchange_id, id),
    FOREIGN KEY(exchange_id, agent_id) REFERENCES agent(exchange_id, id),
    CHECK(state NOT IN (2, 3, 4) OR finished_at_ms IS NOT NULL),
    CHECK((native_completed_at_ms IS NULL) = (native_completion_digest IS NULL))
);

CREATE TABLE "exchange_summary" (
    exchange_id INTEGER NOT NULL PRIMARY KEY REFERENCES exchange(id) ON DELETE CASCADE,
    estimated_model_active_ms INTEGER NOT NULL DEFAULT 0 CHECK(typeof(estimated_model_active_ms) = 'integer' AND estimated_model_active_ms >= 0),
    native_model_active_ms INTEGER CHECK(native_model_active_ms IS NULL OR (typeof(native_model_active_ms) = 'integer' AND native_model_active_ms >= 0)),
    exchange_elapsed_ms INTEGER CHECK(exchange_elapsed_ms IS NULL OR (typeof(exchange_elapsed_ms) = 'integer' AND exchange_elapsed_ms >= 0)),
    opening_text_end_byte INTEGER CHECK(opening_text_end_byte IS NULL OR (typeof(opening_text_end_byte) = 'integer' AND opening_text_end_byte >= 0)),
    opening_access_label TEXT,
    thinking_has_detail INTEGER NOT NULL DEFAULT 0 CHECK(thinking_has_detail IN (0, 1)),
    response_stream_id TEXT,
    response_text_end_byte INTEGER CHECK(response_text_end_byte IS NULL OR (typeof(response_text_end_byte) = 'integer' AND response_text_end_byte >= 0)),
    response_at_ms INTEGER,
    response_token_output_count INTEGER CHECK(response_token_output_count IS NULL OR (typeof(response_token_output_count) = 'integer' AND response_token_output_count >= 0)),
    response_duration_ms INTEGER CHECK(response_duration_ms IS NULL OR (typeof(response_duration_ms) = 'integer' AND response_duration_ms >= 0)),
    response_timing_complete INTEGER CHECK(response_timing_complete IN (0, 1)),
    tool_count INTEGER NOT NULL DEFAULT 0 CHECK(typeof(tool_count) = 'integer' AND tool_count >= 0),
    tool_success_count INTEGER NOT NULL DEFAULT 0 CHECK(typeof(tool_success_count) = 'integer' AND tool_success_count >= 0),
    tool_failure_count INTEGER NOT NULL DEFAULT 0 CHECK(typeof(tool_failure_count) = 'integer' AND tool_failure_count >= 0),
    tool_denial_count INTEGER NOT NULL DEFAULT 0 CHECK(typeof(tool_denial_count) = 'integer' AND tool_denial_count >= 0),
    tool_duration_ms INTEGER CHECK(tool_duration_ms IS NULL OR (typeof(tool_duration_ms) = 'integer' AND tool_duration_ms >= 0)),
    token_input_count INTEGER CHECK(token_input_count IS NULL OR (typeof(token_input_count) = 'integer' AND token_input_count >= 0)),
    token_cached_input_count INTEGER CHECK(token_cached_input_count IS NULL OR (typeof(token_cached_input_count) = 'integer' AND token_cached_input_count >= 0)),
    token_output_count INTEGER CHECK(token_output_count IS NULL OR (typeof(token_output_count) = 'integer' AND token_output_count >= 0)),
    credits_used INTEGER CHECK(credits_used IS NULL OR (typeof(credits_used) = 'integer' AND credits_used >= 0)),
    file_changed_count INTEGER CHECK(file_changed_count IS NULL OR (typeof(file_changed_count) = 'integer' AND file_changed_count >= 0)),
    file_added_line_count INTEGER CHECK(file_added_line_count IS NULL OR (typeof(file_added_line_count) = 'integer' AND file_added_line_count >= 0)),
    file_deleted_line_count INTEGER CHECK(file_deleted_line_count IS NULL OR (typeof(file_deleted_line_count) = 'integer' AND file_deleted_line_count >= 0)),
    file_provider_changed_count INTEGER CHECK(file_provider_changed_count IS NULL OR (typeof(file_provider_changed_count) = 'integer' AND file_provider_changed_count >= 0)),
    file_edits_unavailable_reason INTEGER CHECK(file_edits_unavailable_reason IS NULL OR (typeof(file_edits_unavailable_reason) = 'integer' AND file_edits_unavailable_reason >= 0)),
    file_edits_diagnostic TEXT,
    check_latest_state INTEGER CHECK(check_latest_state IS NULL OR (typeof(check_latest_state) = 'integer' AND check_latest_state >= 0)),
    check_latest_diagnostic TEXT,
    check_has_detail INTEGER NOT NULL DEFAULT 0 CHECK(check_has_detail IN (0, 1)),
    check_duration_ms INTEGER CHECK(check_duration_ms IS NULL OR (typeof(check_duration_ms) = 'integer' AND check_duration_ms >= 0)),
    check_run_count INTEGER NOT NULL DEFAULT 0 CHECK(typeof(check_run_count) = 'integer' AND check_run_count >= 0),
    check_definition_count INTEGER NOT NULL DEFAULT 0 CHECK(typeof(check_definition_count) = 'integer' AND check_definition_count >= 0),
    check_definition_passed_count INTEGER NOT NULL DEFAULT 0 CHECK(typeof(check_definition_passed_count) = 'integer' AND check_definition_passed_count >= 0),
    check_case_count INTEGER NOT NULL DEFAULT 0 CHECK(typeof(check_case_count) = 'integer' AND check_case_count >= 0),
    check_case_passed_count INTEGER NOT NULL DEFAULT 0 CHECK(typeof(check_case_passed_count) = 'integer' AND check_case_passed_count >= 0),
    response_text TEXT,
    has_plan_edits INTEGER NOT NULL DEFAULT 0 CHECK(has_plan_edits IN (0, 1)),
    question_answered_count INTEGER NOT NULL DEFAULT 0 CHECK(question_answered_count >= 0),
    question_pending_count INTEGER NOT NULL DEFAULT 0 CHECK(question_pending_count >= 0),
    question_withdrawn_count INTEGER NOT NULL DEFAULT 0 CHECK(question_withdrawn_count >= 0),
    question_moved_count INTEGER NOT NULL DEFAULT 0 CHECK(question_moved_count >= 0),
    agent_closed_count INTEGER CHECK(agent_closed_count >= 0),
    agent_incomplete_count INTEGER CHECK(agent_incomplete_count >= 0),
    agent_revision INTEGER NOT NULL DEFAULT 0 CHECK(agent_revision >= 0),
    context_before INTEGER CHECK(context_before IS NULL OR (typeof(context_before) = 'integer' AND context_before >= 0)),
    context_after INTEGER CHECK(context_after IS NULL OR (typeof(context_after) = 'integer' AND context_after >= 0)),
    context_compacted INTEGER CHECK(context_compacted IS NULL OR (typeof(context_compacted) = 'integer' AND context_compacted >= 0)),
    agent_completed_count INTEGER,
    agent_failed_count INTEGER,
    agent_cancelled_count INTEGER,
    agent_interrupted_count INTEGER,
    agent_elapsed_ms INTEGER,
    agent_tool_count INTEGER,
    agent_tool_success_count INTEGER,
    agent_tool_denial_count INTEGER,
    agent_tool_duration_ms INTEGER,
    agent_token_input_count INTEGER,
    agent_token_cached_input_count INTEGER,
    agent_token_output_count INTEGER,
    agent_file_changed_count INTEGER,
    edit_file_count INTEGER,
    edit_added_line_count INTEGER,
    edit_deleted_line_count INTEGER,
    edit_object_id TEXT,
    edit_comparison TEXT,
    CHECK((response_stream_id IS NULL) = (response_text_end_byte IS NULL) AND
          (response_stream_id IS NULL) = (response_at_ms IS NULL))
);

CREATE TABLE "check" (
    id TEXT NOT NULL PRIMARY KEY,
    exchange_id INTEGER NOT NULL REFERENCES exchange(id),
    name TEXT NOT NULL,
    state INTEGER NOT NULL CHECK(typeof(state) = 'integer' AND state >= 0),
    admitted_at_ms INTEGER NOT NULL,
    started_at_ms INTEGER,
    collected_at_ms INTEGER,
    finished_at_ms INTEGER,
    exit_code INTEGER,
    result_facts_json TEXT,
    result_artifact_id INTEGER REFERENCES artifact(id)
);

CREATE TABLE plan (
    id TEXT NOT NULL PRIMARY KEY,
    session_id TEXT NOT NULL REFERENCES session(id),
    title TEXT NOT NULL,
    state INTEGER NOT NULL CHECK(typeof(state) = 'integer' AND state >= 0),
    draft_revision INTEGER NOT NULL,
    submitted_revision INTEGER,
    accepted_revision INTEGER,
    runtime_json TEXT NOT NULL DEFAULT '{}',
    frozen_revisions_json TEXT NOT NULL DEFAULT '{}'
);

CREATE TABLE prompt (
    id INTEGER NOT NULL PRIMARY KEY AUTOINCREMENT,
    recall_eligible INTEGER NOT NULL CHECK(recall_eligible IN (0, 1)),
    session_id TEXT NOT NULL REFERENCES session(id),
    authored_stream_id TEXT,
    authored_text TEXT,
    authored_text_end_byte INTEGER CHECK(authored_text_end_byte IS NULL OR authored_text_end_byte >= 0),
    UNIQUE(session_id, id),
    CHECK((authored_stream_id IS NULL) = (authored_text_end_byte IS NULL))
);

CREATE TABLE attachment (
    prompt_id INTEGER NOT NULL REFERENCES prompt(id) ON DELETE CASCADE,
    ordinal INTEGER NOT NULL CHECK(typeof(ordinal) = 'integer' AND ordinal >= 0),
    path TEXT NOT NULL CHECK(length(path) > 0),
    PRIMARY KEY(prompt_id, ordinal)
);

CREATE TABLE artifact (
    id INTEGER PRIMARY KEY,
    storage_kind TEXT NOT NULL,
    object_key TEXT NOT NULL,
    byte_length INTEGER NOT NULL CHECK(byte_length >= 0)
);

CREATE TABLE artifact_reference (
    owner_kind TEXT NOT NULL,
    owner_id TEXT NOT NULL,
    role TEXT NOT NULL,
    ordinal INTEGER NOT NULL CHECK(ordinal >= 0),
    artifact_id INTEGER NOT NULL REFERENCES artifact(id),
    details TEXT,
    host_exchange_id INTEGER,
    host_turn_id INTEGER,
    PRIMARY KEY(owner_kind, owner_id, role, ordinal),
    FOREIGN KEY(host_exchange_id, host_turn_id) REFERENCES turn(exchange_id, id) ON DELETE CASCADE,
    CHECK((host_exchange_id IS NULL) = (host_turn_id IS NULL))
);

CREATE TABLE checkpoint (
    id TEXT NOT NULL PRIMARY KEY,
    manifest_artifact_id INTEGER NOT NULL REFERENCES artifact(id)
);

CREATE TABLE tool_call (
    id INTEGER NOT NULL PRIMARY KEY AUTOINCREMENT,
    session_id TEXT NOT NULL,
    exchange_id INTEGER NOT NULL,
    turn_id INTEGER NOT NULL,
    item_id TEXT NOT NULL,
    display_at_ms INTEGER NOT NULL,
    kind INTEGER NOT NULL CHECK(typeof(kind) = 'integer' AND kind >= 0),
    title TEXT NOT NULL,
    command_shell TEXT,
    started_at_ms INTEGER,
    completed_at_ms INTEGER,
    started_active_ms INTEGER CHECK(started_active_ms IS NULL OR started_active_ms >= 0),
    completed_active_ms INTEGER CHECK(completed_active_ms IS NULL OR completed_active_ms >= 0),
    interruption_cause TEXT,
    background INTEGER NOT NULL DEFAULT 0 CHECK(background IN (0, 1)),
    execution_json TEXT,
    native_outcome_json TEXT,
    input_text TEXT,
    outcome INTEGER CHECK(outcome IS NULL OR (typeof(outcome) = 'integer' AND outcome >= 0)),
    outcome_diagnostic TEXT,
    duration_ms INTEGER CHECK(duration_ms IS NULL OR (typeof(duration_ms) = 'integer' AND duration_ms >= 0)),
    file_changes_json TEXT,
    file_paths_json TEXT,
    file_changed_count INTEGER CHECK(file_changed_count IS NULL OR (typeof(file_changed_count) = 'integer' AND file_changed_count >= 0)),
    file_added_line_count INTEGER CHECK(file_added_line_count IS NULL OR (typeof(file_added_line_count) = 'integer' AND file_added_line_count >= 0)),
    file_deleted_line_count INTEGER CHECK(file_deleted_line_count IS NULL OR (typeof(file_deleted_line_count) = 'integer' AND file_deleted_line_count >= 0)),
    FOREIGN KEY(session_id, exchange_id) REFERENCES exchange(session_id, id),
    FOREIGN KEY(exchange_id, turn_id) REFERENCES turn(exchange_id, id),
    UNIQUE(turn_id, item_id),
    UNIQUE(exchange_id, id),
    CHECK((file_changed_count IS NULL) = (file_added_line_count IS NULL) AND
          (file_changed_count IS NULL) = (file_deleted_line_count IS NULL) AND
          (file_changed_count IS NULL OR file_changes_json IS NOT NULL))
);

CREATE TABLE skill_read (
    id INTEGER NOT NULL PRIMARY KEY AUTOINCREMENT,
    exchange_id INTEGER NOT NULL,
    turn_id INTEGER NOT NULL,
    display_at_ms INTEGER NOT NULL,
    tool_call_id INTEGER NOT NULL REFERENCES tool_call(id),
    resource_id TEXT NOT NULL,
    name TEXT NOT NULL,
    path TEXT NOT NULL,
    FOREIGN KEY(exchange_id, turn_id) REFERENCES turn(exchange_id, id)
);

CREATE TABLE instruction_read (
    id INTEGER NOT NULL PRIMARY KEY AUTOINCREMENT,
    exchange_id INTEGER NOT NULL,
    turn_id INTEGER NOT NULL,
    display_at_ms INTEGER NOT NULL,
    path TEXT NOT NULL,
    file_name TEXT NOT NULL,
    FOREIGN KEY(exchange_id, turn_id) REFERENCES turn(exchange_id, id)
);

CREATE TABLE exchange_text (
    id INTEGER NOT NULL PRIMARY KEY AUTOINCREMENT,
    exchange_id INTEGER NOT NULL,
    turn_id INTEGER NOT NULL,
    item_id TEXT NOT NULL,
    native_item_id TEXT NOT NULL,
    display_at_ms INTEGER NOT NULL,
    kind INTEGER CHECK(kind IS NULL OR (typeof(kind) = 'integer' AND kind >= 0)),
    content_json TEXT NOT NULL,
    pending_check_ids_json TEXT NOT NULL,
    state INTEGER NOT NULL CHECK(state IN (0, 1, 2)),
    finished_at_ms INTEGER,
    stream_id TEXT NOT NULL,
    body TEXT,
    text_end_byte INTEGER NOT NULL CHECK(typeof(text_end_byte) = 'integer' AND text_end_byte >= 0),
    FOREIGN KEY(exchange_id, turn_id) REFERENCES turn(exchange_id, id),
    UNIQUE(turn_id, item_id),
    UNIQUE(turn_id, native_item_id),
    CHECK((state = 0) = (finished_at_ms IS NULL))
);

CREATE TABLE steer (
    id INTEGER NOT NULL PRIMARY KEY AUTOINCREMENT,
    session_id TEXT NOT NULL,
    exchange_id INTEGER NOT NULL,
    turn_id INTEGER NOT NULL,
    prompt_id INTEGER NOT NULL,
    input_id TEXT NOT NULL,
    submission_id TEXT,
    display_at_ms INTEGER NOT NULL,
    FOREIGN KEY(session_id, exchange_id) REFERENCES exchange(session_id, id),
    FOREIGN KEY(session_id, prompt_id) REFERENCES prompt(session_id, id),
    FOREIGN KEY(exchange_id, turn_id) REFERENCES turn(exchange_id, id),
    UNIQUE(exchange_id, input_id),
    UNIQUE(submission_id, input_id)
);

CREATE TABLE compaction (
    id INTEGER NOT NULL PRIMARY KEY AUTOINCREMENT,
    session_id TEXT NOT NULL REFERENCES session(id),
    exchange_id INTEGER,
    turn_id INTEGER,
    item_id TEXT NOT NULL,
    provider_thread_id TEXT NOT NULL,
    provider_operation_id TEXT NOT NULL,
    display_at_ms INTEGER NOT NULL,
    observed_at_ms INTEGER NOT NULL,
    result_json TEXT NOT NULL,
    visible INTEGER NOT NULL DEFAULT 1 CHECK(visible IN (0, 1)),
    started_at_ms INTEGER,
    completed_at_ms INTEGER,
    state INTEGER NOT NULL CHECK(typeof(state) = 'integer' AND state >= 0),
    manual INTEGER NOT NULL CHECK(manual IN (0, 1)),
    turn_restarted INTEGER NOT NULL CHECK(turn_restarted IN (0, 1)),
    context_tokens_before INTEGER CHECK(context_tokens_before IS NULL OR (typeof(context_tokens_before) = 'integer' AND context_tokens_before >= 0)),
    context_tokens_after INTEGER CHECK(context_tokens_after IS NULL OR (typeof(context_tokens_after) = 'integer' AND context_tokens_after >= 0)),
    provider_explanation TEXT,
    detail_stream_id TEXT,
    detail_text TEXT,
    detail_end_byte INTEGER CHECK(detail_end_byte IS NULL OR (typeof(detail_end_byte) = 'integer' AND detail_end_byte >= 0)),
    summary_stream_id TEXT,
    summary_text TEXT,
    summary_end_byte INTEGER CHECK(summary_end_byte IS NULL OR (typeof(summary_end_byte) = 'integer' AND summary_end_byte >= 0)),
    FOREIGN KEY(session_id, exchange_id) REFERENCES exchange(session_id, id),
    FOREIGN KEY(exchange_id, turn_id) REFERENCES turn(exchange_id, id),
    CHECK(turn_id IS NULL OR exchange_id IS NOT NULL),
    UNIQUE(session_id, provider_thread_id, provider_operation_id),
    UNIQUE(session_id, item_id),
    CHECK((context_tokens_before IS NULL) = (context_tokens_after IS NULL)),
    CHECK((detail_stream_id IS NULL) = (detail_end_byte IS NULL)),
    CHECK((summary_stream_id IS NULL) = (summary_end_byte IS NULL))
);

CREATE TABLE notice (
    id INTEGER NOT NULL PRIMARY KEY AUTOINCREMENT,
    session_id TEXT NOT NULL REFERENCES session(id),
    exchange_id INTEGER,
    turn_id INTEGER,
    display_at_ms INTEGER NOT NULL,
    kind INTEGER NOT NULL CHECK(typeof(kind) = 'integer' AND kind >= 0),
    heading TEXT NOT NULL,
    body_stream_id TEXT,
    body_text TEXT,
    body_end_byte INTEGER CHECK(body_end_byte IS NULL OR (typeof(body_end_byte) = 'integer' AND body_end_byte >= 0)),
    path TEXT,
    plan_id TEXT REFERENCES plan(id),
    plan_revision INTEGER CHECK(plan_revision IS NULL OR (typeof(plan_revision) = 'integer' AND plan_revision >= 0)),
    artifact_id INTEGER REFERENCES artifact(id),
    tool_item_id TEXT,
    item_id TEXT,
    detail_json TEXT,
    projected_detail_json TEXT,
    retired_at_ms INTEGER,
    FOREIGN KEY(session_id, exchange_id) REFERENCES exchange(session_id, id),
    FOREIGN KEY(exchange_id, turn_id) REFERENCES turn(exchange_id, id),
    FOREIGN KEY(turn_id, tool_item_id) REFERENCES tool_call(turn_id, item_id),
    CHECK(turn_id IS NULL OR exchange_id IS NOT NULL),
    CHECK((body_stream_id IS NULL) = (body_end_byte IS NULL)),
    CHECK(kind <> 9 OR path IS NOT NULL),
    CHECK(kind NOT BETWEEN 10 AND 14 OR (plan_id IS NOT NULL AND plan_revision IS NOT NULL)),
    CHECK(kind NOT IN (15, 16) OR artifact_id IS NOT NULL)
);

CREATE TABLE question (
    id TEXT NOT NULL PRIMARY KEY,
    exchange_id INTEGER NOT NULL REFERENCES exchange(id),
    asking_tool_call_id INTEGER,
    asking_turn_id INTEGER REFERENCES turn(id),
    asking_item_id TEXT,
    plan_id TEXT REFERENCES plan(id),
    task_id TEXT,
    task_phase TEXT,
    delivery INTEGER,
    previous_content_json TEXT NOT NULL DEFAULT '[]',
    answer_feedback TEXT,
    question_set_id TEXT NOT NULL,
    ordinal INTEGER NOT NULL CHECK(typeof(ordinal) = 'integer' AND ordinal >= 0),
    display_at_ms INTEGER NOT NULL,
    revision INTEGER NOT NULL CHECK(typeof(revision) = 'integer' AND revision >= 0),
    header TEXT NOT NULL,
    stream_id TEXT NOT NULL,
    body TEXT,
    text_end_byte INTEGER NOT NULL CHECK(typeof(text_end_byte) = 'integer' AND text_end_byte >= 0),
    requirement INTEGER NOT NULL CHECK(typeof(requirement) = 'integer' AND requirement >= 0),
    allow_freeform INTEGER NOT NULL CHECK(allow_freeform IN (0, 1)),
    state INTEGER NOT NULL CHECK(typeof(state) = 'integer' AND state >= 0),
    resolution_source INTEGER CHECK(resolution_source IS NULL OR (typeof(resolution_source) = 'integer' AND resolution_source >= 0)),
    selected_option_id TEXT,
    answer_message_id TEXT,
    resolution_reason TEXT,
    UNIQUE(exchange_id, question_set_id, ordinal),
    FOREIGN KEY(exchange_id, asking_tool_call_id) REFERENCES tool_call(exchange_id, id),
    FOREIGN KEY(id, selected_option_id) REFERENCES question_option(question_id, id)
        DEFERRABLE INITIALLY DEFERRED,
    FOREIGN KEY(id, answer_message_id) REFERENCES question_message(question_id, id)
        DEFERRABLE INITIALLY DEFERRED
);

CREATE TABLE question_option (
    id TEXT NOT NULL,
    question_id TEXT NOT NULL REFERENCES question(id),
    ordinal INTEGER NOT NULL CHECK(typeof(ordinal) = 'integer' AND ordinal >= 0),
    label TEXT NOT NULL,
    description TEXT NOT NULL,
    recommended INTEGER NOT NULL CHECK(recommended IN (0, 1)),
    PRIMARY KEY(question_id, id),
    UNIQUE(question_id, ordinal)
);

CREATE TABLE question_message (
    id TEXT NOT NULL,
    question_id TEXT NOT NULL REFERENCES question(id),
    exchange_id INTEGER REFERENCES exchange(id),
    display_at_ms INTEGER NOT NULL,
    question_revision INTEGER NOT NULL DEFAULT 1 CHECK(question_revision >= 0),
    tool_observed INTEGER NOT NULL DEFAULT 0 CHECK(tool_observed IN (0, 1)),
    kind INTEGER NOT NULL CHECK(typeof(kind) = 'integer' AND kind >= 0),
    stream_id TEXT NOT NULL,
    body TEXT,
    text_end_byte INTEGER NOT NULL CHECK(typeof(text_end_byte) = 'integer' AND text_end_byte >= 0),
    reply_to_id TEXT,
    PRIMARY KEY(question_id, id),
    FOREIGN KEY(question_id, reply_to_id) REFERENCES question_message(question_id, id)
);

CREATE TABLE agent (
  exchange_id INTEGER NOT NULL REFERENCES exchange(id) ON DELETE CASCADE,
  id TEXT NOT NULL, parent_id TEXT, origin_turn_id INTEGER NOT NULL,
  invocation_key TEXT NOT NULL, native_id TEXT NOT NULL, native_thread_id TEXT,
  identity_json TEXT NOT NULL, ancillary_json TEXT,
  nickname TEXT, definition TEXT, task TEXT, model_id TEXT, reasoning_effort TEXT, service_tier TEXT,
  state TEXT NOT NULL CHECK (state IN ('active','completed','failed','cancelled','interrupted','closed','incomplete')),
  started_at_ms INTEGER NOT NULL, finished_at_ms INTEGER, failure_json TEXT,
  tool_count INTEGER, tool_success_count INTEGER, tool_denial_count INTEGER, tool_duration_ms INTEGER,
  input_tokens INTEGER, cached_input_tokens INTEGER, output_tokens INTEGER, file_changed_count INTEGER, file_added_line_count INTEGER, file_deleted_line_count INTEGER,
  PRIMARY KEY (exchange_id, id),
  UNIQUE (exchange_id, invocation_key, native_id),
  FOREIGN KEY (exchange_id, origin_turn_id) REFERENCES turn(exchange_id, id) DEFERRABLE INITIALLY DEFERRED,
  FOREIGN KEY (exchange_id, parent_id) REFERENCES agent(exchange_id, id) DEFERRABLE INITIALLY DEFERRED,
  CHECK (parent_id IS NULL OR parent_id <> id)
);

CREATE TABLE question_operation (
    session_id TEXT NOT NULL REFERENCES session(id) ON DELETE CASCADE,
    operation_id TEXT NOT NULL,
    request_digest TEXT NOT NULL,
    committed_revision INTEGER NOT NULL CHECK(committed_revision >= 0),
    PRIMARY KEY(session_id, operation_id)
) STRICT;

CREATE TABLE command_receipt (
    session_id TEXT NOT NULL REFERENCES session(id) ON DELETE CASCADE,
    command_id TEXT NOT NULL,
    task_id TEXT,
    request_json TEXT NOT NULL,
    state TEXT NOT NULL CHECK(state IN ('pending', 'committed', 'rejected')),
    result_json TEXT,
    error TEXT,
    acceptance_key TEXT,
    PRIMARY KEY(session_id, command_id)
) STRICT;

CREATE TABLE plan_execution (
    id TEXT NOT NULL PRIMARY KEY,
    plan_id TEXT NOT NULL REFERENCES plan(id) ON DELETE CASCADE,
    state TEXT NOT NULL,
    created_at_ms INTEGER NOT NULL,
    completed_at_ms INTEGER,
    baseline_checkpoint_id TEXT REFERENCES checkpoint(id),
    observed_checkpoint_id TEXT REFERENCES checkpoint(id),
    record_json TEXT NOT NULL,
    evidence_json TEXT NOT NULL DEFAULT '{}'
) STRICT;

CREATE INDEX session_workspace_activity ON session(workspace_path, updated_at_ms DESC)
    WHERE deleted = 0;
CREATE INDEX session_parent ON session(parent_id) WHERE parent_id IS NOT NULL;
CREATE INDEX session_deleted ON session(id) WHERE deleted = 1;
CREATE INDEX exchange_session_state ON exchange(session_id, state);

CREATE INDEX check_exchange_state ON "check"(exchange_id, state);
CREATE INDEX plan_session ON plan(session_id);
CREATE INDEX artifact_reference_artifact ON artifact_reference(artifact_id);
CREATE INDEX checkpoint_manifest ON checkpoint(manifest_artifact_id);

CREATE INDEX exchange_session_opening ON exchange(session_id, opened_at_ms, id);
CREATE INDEX exchange_inline_opening ON exchange(session_id, opening_input_id, opened_at_ms, id)
    WHERE history_disposition = 0 AND retracted_at_ms IS NULL;
CREATE INDEX exchange_status_change_source ON exchange(
    json_extract(opening_generated_input_json, '$.context.source.workspace'),
    json_extract(opening_generated_input_json, '$.context.source.base'),
    opened_at_ms, id
) WHERE CASE WHEN json_valid(opening_generated_input_json)
    THEN json_extract(opening_generated_input_json, '$.kind') END = 'status_change';
CREATE INDEX exchange_opening_prompt ON exchange(session_id, opening_prompt_id, opened_at_ms, id)
    WHERE opening_prompt_id IS NOT NULL;
CREATE INDEX session_source_turn ON session(source_turn_id);
CREATE INDEX agent_exchange_order ON agent(exchange_id, started_at_ms, id);
CREATE UNIQUE INDEX native_agent_turn ON turn(exchange_id, agent_id, native_turn_id) WHERE agent_id IS NOT NULL;
CREATE INDEX turn_agent ON turn(exchange_id, agent_id, id);
CREATE INDEX turn_exchange_request ON turn(exchange_id, requested_at_ms, id) WHERE agent_id IS NULL;
CREATE INDEX tool_call_exchange_position ON tool_call(exchange_id, display_at_ms, id);
CREATE INDEX skill_read_exchange_position ON skill_read(exchange_id, display_at_ms, id);
CREATE INDEX instruction_read_exchange_position ON instruction_read(exchange_id, display_at_ms, id);
CREATE UNIQUE INDEX skill_read_turn_resource ON skill_read(turn_id, resource_id);
CREATE UNIQUE INDEX instruction_read_turn_path ON instruction_read(turn_id, path);
CREATE INDEX exchange_text_exchange_position ON exchange_text(exchange_id, display_at_ms, id);
CREATE INDEX exchange_text_exchange_state ON exchange_text(exchange_id, state, id);
CREATE INDEX steer_exchange_position ON steer(exchange_id, display_at_ms, id);
CREATE INDEX compaction_exchange_position ON compaction(exchange_id, display_at_ms, id);
CREATE INDEX compaction_session_position ON compaction(session_id, display_at_ms, id)
    WHERE exchange_id IS NULL;
CREATE INDEX notice_exchange_position ON notice(exchange_id, display_at_ms, id)
    WHERE exchange_id IS NOT NULL AND retired_at_ms IS NULL;
CREATE INDEX notice_session_position ON notice(session_id, display_at_ms, id)
    WHERE exchange_id IS NULL AND retired_at_ms IS NULL;
CREATE UNIQUE INDEX notice_session_item ON notice(session_id, item_id) WHERE item_id IS NOT NULL;
CREATE INDEX notice_plan_revision ON notice(session_id, plan_id, plan_revision, kind, display_at_ms, id)
    WHERE plan_id IS NOT NULL;
CREATE INDEX question_set ON question(question_set_id, exchange_id, ordinal);
CREATE INDEX question_exchange_state ON question(exchange_id, state, id);
CREATE INDEX question_asking_tool ON question(exchange_id, asking_turn_id, asking_item_id)
    WHERE asking_turn_id IS NOT NULL;
CREATE INDEX question_task_state ON question(task_id, state, id) WHERE task_id IS NOT NULL;
CREATE INDEX turn_exchange_state ON turn(exchange_id, state, id);
CREATE INDEX turn_native_address ON turn(native_turn_id, id DESC) WHERE native_turn_id IS NOT NULL;
CREATE INDEX tool_call_exchange_outcome ON tool_call(exchange_id, outcome, id);
CREATE INDEX tool_call_background_owner ON tool_call(session_id, id)
    WHERE background = 1 AND outcome IS NULL;
CREATE INDEX compaction_exchange_state ON compaction(exchange_id, state, id) WHERE exchange_id IS NOT NULL;
CREATE INDEX compaction_session_thread_position ON compaction(session_id, provider_thread_id, display_at_ms, id)
    WHERE exchange_id IS NULL;
CREATE INDEX question_message_display ON question_message(question_id, display_at_ms, id);
CREATE INDEX question_message_opening ON question_message(exchange_id, kind, question_id)
    WHERE exchange_id IS NOT NULL;
CREATE INDEX check_exchange_admission ON "check"(exchange_id, admitted_at_ms, id);
CREATE INDEX check_result_artifact ON "check"(result_artifact_id) WHERE result_artifact_id IS NOT NULL;
CREATE INDEX prompt_recall ON prompt(id) WHERE recall_eligible = 1;

CREATE UNIQUE INDEX command_receipt_committed_acceptance ON command_receipt(session_id, acceptance_key)
    WHERE state = 'committed' AND acceptance_key IS NOT NULL;
CREATE INDEX command_receipt_pending ON command_receipt(session_id, command_id) WHERE state = 'pending';
CREATE INDEX plan_execution_plan_created ON plan_execution(plan_id, created_at_ms, id);


-- Resolve stable transcript body identities to their owning rows.
CREATE VIEW saved_body AS
    SELECT opening_stream_id AS body_id, opening_text AS body FROM exchange WHERE opening_text IS NOT NULL
    UNION ALL SELECT authored_stream_id, authored_text FROM prompt WHERE authored_text IS NOT NULL
    UNION ALL SELECT stream_id, body FROM exchange_text WHERE body IS NOT NULL
    UNION ALL SELECT response_stream_id, response_text FROM exchange_summary WHERE response_text IS NOT NULL
    UNION ALL SELECT detail_stream_id, detail_text FROM compaction WHERE detail_text IS NOT NULL
    UNION ALL SELECT summary_stream_id, summary_text FROM compaction WHERE summary_text IS NOT NULL
    UNION ALL SELECT body_stream_id, body_text FROM notice WHERE body_text IS NOT NULL
    UNION ALL SELECT stream_id, body FROM question WHERE body IS NOT NULL
    UNION ALL SELECT stream_id, body FROM question_message WHERE body IS NOT NULL;
CREATE INDEX exchange_opening_body ON exchange(opening_stream_id) WHERE opening_text IS NOT NULL;
CREATE INDEX prompt_authored_body ON prompt(authored_stream_id) WHERE authored_text IS NOT NULL;
CREATE INDEX response_body ON exchange_summary(response_stream_id) WHERE response_text IS NOT NULL;
CREATE INDEX message_body ON exchange_text(stream_id) WHERE body IS NOT NULL;
CREATE INDEX compaction_detail_body ON compaction(detail_stream_id) WHERE detail_text IS NOT NULL;
CREATE INDEX compaction_summary_body ON compaction(summary_stream_id) WHERE summary_text IS NOT NULL;
CREATE INDEX notice_body ON notice(body_stream_id) WHERE body_text IS NOT NULL;
CREATE INDEX question_body ON question(stream_id) WHERE body IS NOT NULL;
CREATE INDEX question_message_body ON question_message(stream_id) WHERE body IS NOT NULL;
