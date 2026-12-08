-- Forge history schema for state version 109.
-- Display source positions are stored ordering values. Only operational event
-- anchors reference session_event through a foreign key.

CREATE TABLE session (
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
    CHECK(session_type NOT IN (1, 3, 4, 5) OR parent_id IS NOT NULL)
);

CREATE TABLE session_recovery (
    session_id TEXT NOT NULL REFERENCES session(id) ON DELETE CASCADE,
    item_id TEXT NOT NULL,
    payload TEXT NOT NULL,
    turn_id INTEGER REFERENCES turn(id) ON DELETE SET NULL,
    PRIMARY KEY (session_id, item_id)
) STRICT;

CREATE TABLE fork (
    session_id TEXT NOT NULL PRIMARY KEY REFERENCES session(id) ON DELETE CASCADE,
    state INTEGER NOT NULL CHECK(typeof(state) = 'integer' AND state >= 0),
    source_turn_id INTEGER REFERENCES turn(id),
    provider_session_id TEXT,
    provider_checkpoint_id TEXT,
    error TEXT
);

CREATE TABLE exchange (
    id INTEGER NOT NULL PRIMARY KEY AUTOINCREMENT,
    session_id TEXT NOT NULL REFERENCES session(id),
    state INTEGER NOT NULL CHECK(typeof(state) = 'integer' AND state >= 0),
    opened_at_ms INTEGER NOT NULL,
    opening_source_event_id INTEGER,
    closed_at_ms INTEGER,
    opening_kind INTEGER NOT NULL CHECK(typeof(opening_kind) = 'integer' AND opening_kind >= 0),
    opening_prompt_id INTEGER REFERENCES prompt(id) DEFERRABLE INITIALLY DEFERRED,
    opening_input_id TEXT,
    opening_stream_id TEXT,
    opening_task_kind INTEGER CHECK(opening_task_kind IS NULL OR (typeof(opening_task_kind) = 'integer' AND opening_task_kind >= 0)),
    opening_task_title TEXT,
    assigning_exchange_id INTEGER REFERENCES exchange(id) DEFERRABLE INITIALLY DEFERRED,
    opening_question_id TEXT REFERENCES question(id) DEFERRABLE INITIALLY DEFERRED,
    history_disposition INTEGER NOT NULL DEFAULT 0 CHECK(typeof(history_disposition) = 'integer' AND history_disposition >= 0),
    retracted_at_ms INTEGER,
    UNIQUE(session_id, id),
    CHECK(opening_kind <> 1 OR assigning_exchange_id IS NOT NULL),
    CHECK(opening_kind <> 2 OR (opening_task_kind IS NOT NULL AND opening_task_title IS NOT NULL)),
    CHECK(opening_kind <> 3 OR opening_task_title IS NOT NULL)
);

CREATE TABLE turn (
    id INTEGER NOT NULL PRIMARY KEY AUTOINCREMENT,
    exchange_id INTEGER NOT NULL REFERENCES exchange(id),
    native_turn_id TEXT,
    provider TEXT NOT NULL,
    model_id TEXT,
    reasoning_effort TEXT,
    state INTEGER NOT NULL CHECK(typeof(state) = 'integer' AND state >= 0),
    requested_at_ms INTEGER NOT NULL,
    started_at_ms INTEGER,
    finished_at_ms INTEGER,
    observed_duration_ms INTEGER CHECK(observed_duration_ms IS NULL OR (typeof(observed_duration_ms) = 'integer' AND observed_duration_ms >= 0)),
    reported_duration_ms INTEGER CHECK(reported_duration_ms IS NULL OR (typeof(reported_duration_ms) = 'integer' AND reported_duration_ms >= 0)),
    reasoning_duration_ms INTEGER CHECK(reasoning_duration_ms IS NULL OR (typeof(reasoning_duration_ms) = 'integer' AND reasoning_duration_ms >= 0)),
    input_tokens INTEGER CHECK(input_tokens IS NULL OR (typeof(input_tokens) = 'integer' AND input_tokens >= 0)),
    cached_input_tokens INTEGER CHECK(cached_input_tokens IS NULL OR (typeof(cached_input_tokens) = 'integer' AND cached_input_tokens >= 0)),
    output_tokens INTEGER CHECK(output_tokens IS NULL OR (typeof(output_tokens) = 'integer' AND output_tokens >= 0)),
    reasoning_tokens INTEGER CHECK(reasoning_tokens IS NULL OR (typeof(reasoning_tokens) = 'integer' AND reasoning_tokens >= 0)),
    credits_used INTEGER CHECK(credits_used IS NULL OR (typeof(credits_used) = 'integer' AND credits_used >= 0)),
    timeline_snapshot_artifact_id INTEGER REFERENCES artifact(id),
    UNIQUE(exchange_id, id),
    CHECK(state NOT IN (2, 3, 4) OR finished_at_ms IS NOT NULL)
);

CREATE TABLE session_event (
    event_id INTEGER NOT NULL PRIMARY KEY AUTOINCREMENT,
    session_id TEXT NOT NULL REFERENCES session(id),
    exchange_id INTEGER,
    turn_id INTEGER,
    item_id TEXT,
    kind TEXT NOT NULL,
    occurred_at_ms INTEGER NOT NULL,
    details TEXT,
    source_event_id INTEGER REFERENCES session_event(event_id) DEFERRABLE INITIALLY DEFERRED,
    source_relative_position INTEGER NOT NULL DEFAULT 1 CHECK(typeof(source_relative_position) = 'integer' AND source_relative_position >= 0),
    stream_id TEXT,
    FOREIGN KEY(session_id, exchange_id) REFERENCES exchange(session_id, id),
    FOREIGN KEY(exchange_id, turn_id) REFERENCES turn(exchange_id, id),
    CHECK(turn_id IS NULL OR exchange_id IS NOT NULL)
);

CREATE TABLE exchange_summary (
    exchange_id INTEGER NOT NULL PRIMARY KEY REFERENCES exchange(id) ON DELETE CASCADE,
    exchange_outcome INTEGER NOT NULL CHECK(typeof(exchange_outcome) = 'integer' AND exchange_outcome >= 0),
    exchange_elapsed_ms INTEGER CHECK(exchange_elapsed_ms IS NULL OR (typeof(exchange_elapsed_ms) = 'integer' AND exchange_elapsed_ms >= 0)),
    opening_text_end_byte INTEGER CHECK(opening_text_end_byte IS NULL OR (typeof(opening_text_end_byte) = 'integer' AND opening_text_end_byte >= 0)),
    opening_access_label TEXT,
    thinking_has_detail INTEGER NOT NULL CHECK(thinking_has_detail IN (0, 1)),
    response_stream_id TEXT,
    response_text_end_byte INTEGER CHECK(response_text_end_byte IS NULL OR (typeof(response_text_end_byte) = 'integer' AND response_text_end_byte >= 0)),
    response_at_ms INTEGER,
    response_source_event_id INTEGER,
    response_token_output_count INTEGER CHECK(response_token_output_count IS NULL OR (typeof(response_token_output_count) = 'integer' AND response_token_output_count >= 0)),
    response_duration_ms INTEGER CHECK(response_duration_ms IS NULL OR (typeof(response_duration_ms) = 'integer' AND response_duration_ms >= 0)),
    response_timing_complete INTEGER CHECK(response_timing_complete IN (0, 1)),
    tool_count INTEGER NOT NULL CHECK(typeof(tool_count) = 'integer' AND tool_count >= 0),
    tool_success_count INTEGER NOT NULL CHECK(typeof(tool_success_count) = 'integer' AND tool_success_count >= 0),
    tool_failure_count INTEGER NOT NULL CHECK(typeof(tool_failure_count) = 'integer' AND tool_failure_count >= 0),
    tool_denial_count INTEGER NOT NULL CHECK(typeof(tool_denial_count) = 'integer' AND tool_denial_count >= 0),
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
    file_checkpoint_before_id TEXT REFERENCES checkpoint(id),
    file_checkpoint_after_id TEXT REFERENCES checkpoint(id),
    check_latest_state INTEGER CHECK(check_latest_state IS NULL OR (typeof(check_latest_state) = 'integer' AND check_latest_state >= 0)),
    check_latest_diagnostic TEXT,
    check_has_detail INTEGER NOT NULL CHECK(check_has_detail IN (0, 1)),
    check_duration_ms INTEGER CHECK(check_duration_ms IS NULL OR (typeof(check_duration_ms) = 'integer' AND check_duration_ms >= 0)),
    check_run_count INTEGER NOT NULL CHECK(typeof(check_run_count) = 'integer' AND check_run_count >= 0),
    check_definition_count INTEGER NOT NULL CHECK(typeof(check_definition_count) = 'integer' AND check_definition_count >= 0),
    check_definition_passed_count INTEGER NOT NULL CHECK(typeof(check_definition_passed_count) = 'integer' AND check_definition_passed_count >= 0),
    check_case_count INTEGER NOT NULL CHECK(typeof(check_case_count) = 'integer' AND check_case_count >= 0),
    check_case_passed_count INTEGER NOT NULL CHECK(typeof(check_case_passed_count) = 'integer' AND check_case_passed_count >= 0),
    agent_count INTEGER NOT NULL CHECK(typeof(agent_count) = 'integer' AND agent_count >= 0),
    agent_completed_count INTEGER NOT NULL CHECK(typeof(agent_completed_count) = 'integer' AND agent_completed_count >= 0),
    agent_elapsed_ms INTEGER CHECK(agent_elapsed_ms IS NULL OR (typeof(agent_elapsed_ms) = 'integer' AND agent_elapsed_ms >= 0)),
    agent_tool_count INTEGER NOT NULL CHECK(typeof(agent_tool_count) = 'integer' AND agent_tool_count >= 0),
    agent_tool_success_count INTEGER NOT NULL CHECK(typeof(agent_tool_success_count) = 'integer' AND agent_tool_success_count >= 0),
    agent_tool_denial_count INTEGER NOT NULL CHECK(typeof(agent_tool_denial_count) = 'integer' AND agent_tool_denial_count >= 0),
    agent_tool_duration_ms INTEGER CHECK(agent_tool_duration_ms IS NULL OR (typeof(agent_tool_duration_ms) = 'integer' AND agent_tool_duration_ms >= 0)),
    agent_token_input_count INTEGER CHECK(agent_token_input_count IS NULL OR (typeof(agent_token_input_count) = 'integer' AND agent_token_input_count >= 0)),
    agent_token_cached_input_count INTEGER CHECK(agent_token_cached_input_count IS NULL OR (typeof(agent_token_cached_input_count) = 'integer' AND agent_token_cached_input_count >= 0)),
    agent_token_output_count INTEGER CHECK(agent_token_output_count IS NULL OR (typeof(agent_token_output_count) = 'integer' AND agent_token_output_count >= 0)),
    checklist_id INTEGER,
    checklist_name TEXT,
    checklist_item_count INTEGER NOT NULL CHECK(typeof(checklist_item_count) = 'integer' AND checklist_item_count >= 0),
    checklist_completed_count INTEGER NOT NULL CHECK(typeof(checklist_completed_count) = 'integer' AND checklist_completed_count >= 0),
    checklist_superseded_count INTEGER NOT NULL CHECK(typeof(checklist_superseded_count) = 'integer' AND checklist_superseded_count >= 0),
    timeline_has_notices INTEGER NOT NULL CHECK(timeline_has_notices IN (0, 1)),
    FOREIGN KEY(exchange_id, checklist_id) REFERENCES checklist(exchange_id, id),
    CHECK((response_stream_id IS NULL) = (response_text_end_byte IS NULL) AND
          (response_stream_id IS NULL) = (response_at_ms IS NULL) AND
          (response_stream_id IS NULL) = (response_source_event_id IS NULL)),
    CHECK((file_checkpoint_before_id IS NULL) = (file_checkpoint_after_id IS NULL))
);

CREATE TABLE content_chunk (
    stream_id TEXT NOT NULL,
    byte_offset INTEGER NOT NULL CHECK(byte_offset >= 0),
    character_offset INTEGER NOT NULL CHECK(character_offset >= 0),
    bytes BLOB NOT NULL CHECK(typeof(bytes) = 'blob' AND length(bytes) > 0),
    PRIMARY KEY(stream_id, byte_offset)
);

CREATE TABLE "check" (
    id TEXT NOT NULL PRIMARY KEY,
    exchange_id INTEGER NOT NULL REFERENCES exchange(id),
    name TEXT NOT NULL,
    state INTEGER NOT NULL CHECK(typeof(state) = 'integer' AND state >= 0),
    admitted_at_ms INTEGER NOT NULL,
    finished_at_ms INTEGER,
    result_artifact_id INTEGER REFERENCES artifact(id)
);

CREATE TABLE plan (
    id TEXT NOT NULL PRIMARY KEY,
    session_id TEXT NOT NULL REFERENCES session(id),
    title TEXT NOT NULL,
    state INTEGER NOT NULL CHECK(typeof(state) = 'integer' AND state >= 0),
    draft_revision INTEGER NOT NULL,
    submitted_revision INTEGER,
    accepted_revision INTEGER
);

CREATE TABLE prompt (
    id INTEGER NOT NULL PRIMARY KEY AUTOINCREMENT,
    recall_eligible INTEGER NOT NULL CHECK(recall_eligible IN (0, 1)),
    session_id TEXT NOT NULL REFERENCES session(id)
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
    PRIMARY KEY(owner_kind, owner_id, role, ordinal)
);

CREATE TABLE checkpoint (
    id TEXT NOT NULL PRIMARY KEY,
    manifest_artifact_id INTEGER NOT NULL REFERENCES artifact(id)
);

CREATE TABLE tool_call (
    id INTEGER NOT NULL PRIMARY KEY AUTOINCREMENT,
    exchange_id INTEGER NOT NULL,
    turn_id INTEGER NOT NULL,
    item_id TEXT NOT NULL,
    display_at_ms INTEGER NOT NULL,
    kind INTEGER NOT NULL CHECK(typeof(kind) = 'integer' AND kind >= 0),
    title TEXT NOT NULL,
    command_shell TEXT,
    outcome INTEGER CHECK(outcome IS NULL OR (typeof(outcome) = 'integer' AND outcome >= 0)),
    outcome_diagnostic TEXT,
    duration_ms INTEGER CHECK(duration_ms IS NULL OR (typeof(duration_ms) = 'integer' AND duration_ms >= 0)),
    output_stream_id TEXT,
    output_end_byte INTEGER CHECK(output_end_byte IS NULL OR (typeof(output_end_byte) = 'integer' AND output_end_byte >= 0)),
    file_changes_stream_id TEXT,
    file_changed_count INTEGER CHECK(file_changed_count IS NULL OR (typeof(file_changed_count) = 'integer' AND file_changed_count >= 0)),
    file_added_line_count INTEGER CHECK(file_added_line_count IS NULL OR (typeof(file_added_line_count) = 'integer' AND file_added_line_count >= 0)),
    file_deleted_line_count INTEGER CHECK(file_deleted_line_count IS NULL OR (typeof(file_deleted_line_count) = 'integer' AND file_deleted_line_count >= 0)),
    source_event_id INTEGER NOT NULL,
    source_relative_position INTEGER NOT NULL CHECK(typeof(source_relative_position) = 'integer' AND source_relative_position >= 0),
    introduction_event_id INTEGER NOT NULL,
    FOREIGN KEY(exchange_id, turn_id) REFERENCES turn(exchange_id, id),
    UNIQUE(turn_id, item_id),
    UNIQUE(exchange_id, id),
    CHECK((output_stream_id IS NULL) = (output_end_byte IS NULL)),
    CHECK((file_changed_count IS NULL) = (file_added_line_count IS NULL) AND
          (file_changed_count IS NULL) = (file_deleted_line_count IS NULL) AND
          (file_changed_count IS NULL OR file_changes_stream_id IS NOT NULL))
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
    source_event_id INTEGER NOT NULL,
    source_relative_position INTEGER NOT NULL CHECK(typeof(source_relative_position) = 'integer' AND source_relative_position >= 0),
    introduction_event_id INTEGER NOT NULL,
    FOREIGN KEY(exchange_id, turn_id) REFERENCES turn(exchange_id, id)
);

CREATE TABLE instruction_read (
    id INTEGER NOT NULL PRIMARY KEY AUTOINCREMENT,
    exchange_id INTEGER NOT NULL,
    turn_id INTEGER NOT NULL,
    display_at_ms INTEGER NOT NULL,
    path TEXT NOT NULL,
    source_event_id INTEGER NOT NULL,
    source_relative_position INTEGER NOT NULL CHECK(typeof(source_relative_position) = 'integer' AND source_relative_position >= 0),
    introduction_event_id INTEGER NOT NULL,
    FOREIGN KEY(exchange_id, turn_id) REFERENCES turn(exchange_id, id)
);

CREATE TABLE exchange_text (
    id INTEGER NOT NULL PRIMARY KEY AUTOINCREMENT,
    exchange_id INTEGER NOT NULL,
    turn_id INTEGER NOT NULL,
    item_id TEXT NOT NULL,
    display_at_ms INTEGER NOT NULL,
    kind INTEGER NOT NULL CHECK(typeof(kind) = 'integer' AND kind >= 0),
    stream_id TEXT NOT NULL,
    text_end_byte INTEGER NOT NULL CHECK(typeof(text_end_byte) = 'integer' AND text_end_byte >= 0),
    source_event_id INTEGER NOT NULL,
    source_relative_position INTEGER NOT NULL CHECK(typeof(source_relative_position) = 'integer' AND source_relative_position >= 0),
    introduction_event_id INTEGER NOT NULL,
    FOREIGN KEY(exchange_id, turn_id) REFERENCES turn(exchange_id, id),
    UNIQUE(turn_id, item_id)
);

CREATE TABLE steer (
    id INTEGER NOT NULL PRIMARY KEY AUTOINCREMENT,
    exchange_id INTEGER NOT NULL,
    turn_id INTEGER NOT NULL,
    prompt_id INTEGER NOT NULL REFERENCES prompt(id),
    display_at_ms INTEGER NOT NULL,
    unconfirmed INTEGER NOT NULL CHECK(unconfirmed IN (0, 1)),
    source_event_id INTEGER NOT NULL,
    source_relative_position INTEGER NOT NULL CHECK(typeof(source_relative_position) = 'integer' AND source_relative_position >= 0),
    introduction_event_id INTEGER NOT NULL,
    FOREIGN KEY(exchange_id, turn_id) REFERENCES turn(exchange_id, id)
);

CREATE TABLE compaction (
    id INTEGER NOT NULL PRIMARY KEY AUTOINCREMENT,
    session_id TEXT NOT NULL REFERENCES session(id),
    exchange_id INTEGER,
    turn_id INTEGER,
    provider_thread_id TEXT NOT NULL,
    provider_operation_id TEXT NOT NULL,
    display_at_ms INTEGER NOT NULL,
    started_at_ms INTEGER,
    completed_at_ms INTEGER,
    state INTEGER NOT NULL CHECK(typeof(state) = 'integer' AND state >= 0),
    manual INTEGER NOT NULL CHECK(manual IN (0, 1)),
    turn_restarted INTEGER NOT NULL CHECK(turn_restarted IN (0, 1)),
    context_tokens_before INTEGER CHECK(context_tokens_before IS NULL OR (typeof(context_tokens_before) = 'integer' AND context_tokens_before >= 0)),
    context_tokens_after INTEGER CHECK(context_tokens_after IS NULL OR (typeof(context_tokens_after) = 'integer' AND context_tokens_after >= 0)),
    provider_explanation TEXT,
    detail_stream_id TEXT,
    detail_end_byte INTEGER CHECK(detail_end_byte IS NULL OR (typeof(detail_end_byte) = 'integer' AND detail_end_byte >= 0)),
    summary_stream_id TEXT,
    summary_end_byte INTEGER CHECK(summary_end_byte IS NULL OR (typeof(summary_end_byte) = 'integer' AND summary_end_byte >= 0)),
    source_event_id INTEGER NOT NULL,
    source_relative_position INTEGER NOT NULL CHECK(typeof(source_relative_position) = 'integer' AND source_relative_position >= 0),
    introduction_event_id INTEGER NOT NULL,
    FOREIGN KEY(session_id, exchange_id) REFERENCES exchange(session_id, id),
    FOREIGN KEY(exchange_id, turn_id) REFERENCES turn(exchange_id, id),
    CHECK(turn_id IS NULL OR exchange_id IS NOT NULL),
    UNIQUE(session_id, provider_thread_id, provider_operation_id),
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
    body_end_byte INTEGER CHECK(body_end_byte IS NULL OR (typeof(body_end_byte) = 'integer' AND body_end_byte >= 0)),
    path TEXT,
    plan_id TEXT REFERENCES plan(id),
    plan_revision INTEGER CHECK(plan_revision IS NULL OR (typeof(plan_revision) = 'integer' AND plan_revision >= 0)),
    artifact_id INTEGER REFERENCES artifact(id),
    retired_at_ms INTEGER,
    source_event_id INTEGER NOT NULL,
    source_relative_position INTEGER NOT NULL CHECK(typeof(source_relative_position) = 'integer' AND source_relative_position >= 0),
    introduction_event_id INTEGER NOT NULL,
    FOREIGN KEY(session_id, exchange_id) REFERENCES exchange(session_id, id),
    FOREIGN KEY(exchange_id, turn_id) REFERENCES turn(exchange_id, id),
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
    question_set_id TEXT NOT NULL,
    ordinal INTEGER NOT NULL CHECK(typeof(ordinal) = 'integer' AND ordinal >= 0),
    display_at_ms INTEGER NOT NULL,
    revision INTEGER NOT NULL CHECK(typeof(revision) = 'integer' AND revision >= 0),
    header TEXT NOT NULL,
    stream_id TEXT NOT NULL,
    text_end_byte INTEGER NOT NULL CHECK(typeof(text_end_byte) = 'integer' AND text_end_byte >= 0),
    requirement INTEGER NOT NULL CHECK(typeof(requirement) = 'integer' AND requirement >= 0),
    allow_freeform INTEGER NOT NULL CHECK(allow_freeform IN (0, 1)),
    state INTEGER NOT NULL CHECK(typeof(state) = 'integer' AND state >= 0),
    resolution_source INTEGER CHECK(resolution_source IS NULL OR (typeof(resolution_source) = 'integer' AND resolution_source >= 0)),
    selected_option_id TEXT,
    answer_message_id TEXT,
    resolution_reason TEXT,
    source_event_id INTEGER NOT NULL,
    source_relative_position INTEGER NOT NULL CHECK(typeof(source_relative_position) = 'integer' AND source_relative_position >= 0),
    introduction_event_id INTEGER NOT NULL,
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
    kind INTEGER NOT NULL CHECK(typeof(kind) = 'integer' AND kind >= 0),
    stream_id TEXT NOT NULL,
    text_end_byte INTEGER NOT NULL CHECK(typeof(text_end_byte) = 'integer' AND text_end_byte >= 0),
    reply_to_id TEXT,
    PRIMARY KEY(question_id, id),
    FOREIGN KEY(question_id, reply_to_id) REFERENCES question_message(question_id, id)
);

CREATE TABLE checklist (
    id INTEGER NOT NULL PRIMARY KEY AUTOINCREMENT,
    exchange_id INTEGER NOT NULL REFERENCES exchange(id),
    name TEXT,
    UNIQUE(exchange_id, id)
);

CREATE TABLE checklist_item (
    checklist_id INTEGER NOT NULL REFERENCES checklist(id),
    item_id TEXT NOT NULL,
    ordinal INTEGER NOT NULL CHECK(typeof(ordinal) = 'integer' AND ordinal >= 0),
    title TEXT NOT NULL,
    state INTEGER NOT NULL CHECK(typeof(state) = 'integer' AND state >= 0),
    PRIMARY KEY(checklist_id, item_id),
    UNIQUE(checklist_id, ordinal)
);

CREATE TABLE subagent (
    session_id TEXT NOT NULL PRIMARY KEY REFERENCES session(id),
    profile TEXT NOT NULL,
    model_id TEXT NOT NULL,
    service_tier INTEGER NOT NULL CHECK(typeof(service_tier) = 'integer' AND service_tier >= 0)
);

CREATE INDEX session_workspace_activity ON session(workspace_path, updated_at_ms DESC)
    WHERE deleted = 0;
CREATE INDEX session_parent ON session(parent_id) WHERE parent_id IS NOT NULL;
CREATE INDEX session_deleted ON session(id) WHERE deleted = 1;
CREATE INDEX exchange_session_state ON exchange(session_id, state);
CREATE INDEX event_session_observation ON session_event(session_id, kind, event_id)
    WHERE kind IN ('session_context_usage', 'session_auto_compaction');
CREATE INDEX event_session_resume_checkpoint ON session_event(session_id, event_id)
    WHERE kind IN ('turn_finished', 'session_resume_checkpoint');
CREATE INDEX event_session_configuration_effect ON session_event(session_id, event_id)
    WHERE kind IN ('configuration_effect_pending', 'configuration_effect_completed');
CREATE INDEX event_task_notice_retired ON session_event(session_id, item_id, event_id)
    WHERE kind = 'task_timeline_retired';
CREATE INDEX event_task_notice_change ON session_event(session_id, event_id)
    WHERE kind IN ('task_timeline', 'task_timeline_retired', 'task_terminal_disposition');
CREATE INDEX event_task_notice_owner ON session_event(session_id, exchange_id, event_id)
    WHERE kind = 'task_timeline' AND exchange_id IS NOT NULL;
CREATE INDEX event_task_notice_item ON session_event(session_id, item_id, event_id)
    WHERE kind = 'task_timeline';
CREATE UNIQUE INDEX event_task_start_identity ON session_event(session_id, item_id)
    WHERE kind = 'task_start_accepted' OR (kind = 'task_timeline' AND turn_id IS NOT NULL);
CREATE INDEX event_task_terminal_disposition ON session_event(session_id, item_id, event_id)
    WHERE kind = 'task_terminal_disposition';
CREATE INDEX event_exchange_opened ON session_event(session_id, event_id)
    WHERE kind = 'exchange_opened';
CREATE UNIQUE INDEX event_exchange_opening_id ON session_event(exchange_id)
    WHERE kind = 'exchange_opened';
CREATE INDEX event_exchange_generated_input ON session_event(session_id, item_id, event_id)
    WHERE kind = 'exchange_generated_input';
CREATE INDEX event_transcript_root ON session_event(session_id, event_id)
    WHERE kind IN ('exchange_opened', 'compaction_started', 'compaction_finished', 'task_timeline')
        AND (kind = 'exchange_opened' OR exchange_id IS NULL);
CREATE INDEX event_exchange_closed ON session_event(session_id, event_id)
    WHERE kind = 'exchange_closed';
CREATE INDEX event_exchange_phase ON session_event(exchange_id, event_id)
    WHERE kind IN ('exchange_started', 'exchange_finalizing', 'exchange_closed');
CREATE UNIQUE INDEX event_exchange_rollback ON session_event(exchange_id)
    WHERE kind = 'exchange_rolled_back';
CREATE UNIQUE INDEX event_exchange_retraction ON session_event(exchange_id)
    WHERE kind = 'exchange_retracted';
CREATE INDEX event_exchange_clock ON session_event(exchange_id, event_id)
    WHERE kind = 'exchange_clock_changed';
CREATE INDEX event_exchange_checklist ON session_event(session_id, exchange_id, event_id)
    WHERE kind IN ('checklist_revised', 'tool_checklist_attributed');
CREATE INDEX event_exchange_host_effect ON session_event(exchange_id, event_id)
    WHERE kind IN ('host_file_recorded', 'host_file_correlated');
CREATE INDEX event_exchange_retry ON session_event(exchange_id, event_id)
    WHERE kind = 'provider_retry_changed';
CREATE INDEX event_exchange_resume ON session_event(exchange_id, event_id)
    WHERE kind = 'exchange_resumed';
CREATE INDEX event_exchange_wait ON session_event(exchange_id, item_id, event_id)
    WHERE kind = 'exchange_wait_changed';
CREATE INDEX event_turn_kind ON session_event(turn_id, kind);
CREATE UNIQUE INDEX event_turn_lifecycle ON session_event(turn_id, kind)
    WHERE kind IN ('turn_requested', 'turn_resolved', 'turn_finished');
CREATE INDEX event_turn_requested ON session_event(exchange_id, event_id)
    WHERE kind = 'turn_requested';
CREATE INDEX event_turn_finished ON session_event(exchange_id, event_id)
    WHERE kind = 'turn_finished';
CREATE INDEX event_turn_timing ON session_event(turn_id, event_id)
    WHERE kind = 'turn_timing';
CREATE INDEX event_exchange_native_start ON session_event(exchange_id, event_id)
    WHERE kind = 'turn_timing' AND json_extract(details, '$.native_started_at_ms') IS NOT NULL;
CREATE INDEX event_exchange_restart_access ON session_event(exchange_id, CAST(json_extract(details, '$.start_event_id') AS INTEGER))
    WHERE kind = 'turn_restart_access';
CREATE UNIQUE INDEX event_turn_restart_access ON session_event(turn_id)
    WHERE kind = 'turn_restart_access';
CREATE UNIQUE INDEX event_native_turn ON session_event(session_id, json_extract(details, '$.native_turn_id'))
    WHERE kind = 'turn_resolved';
CREATE INDEX event_turn_usage ON session_event(turn_id, item_id, event_id)
    WHERE kind = 'turn_usage';
CREATE INDEX event_exchange_accounting ON session_event(exchange_id, event_id)
    WHERE kind IN ('exchange_accounting_baseline', 'turn_usage', 'turn_collected');
CREATE INDEX event_exchange_source_tail ON session_event(exchange_id, COALESCE(source_event_id, event_id),
    source_relative_position, event_id)
    WHERE kind IN ('message_opened', 'commentary_opened', 'tool_opened', 'delegation',
                   'steering_confirmed', 'steering_unconfirmed', 'steering_adopted',
                   'compaction_started', 'compaction_finished', 'instruction_read', 'skill_read',
                   'implementation_report_recorded')
       OR (kind IN ('prompt_accepted', 'plan_lifecycle', 'plan_amendment_submitted') AND stream_id IS NOT NULL);
CREATE INDEX event_exchange_read ON session_event(exchange_id, event_id)
    WHERE kind IN ('instruction_read', 'skill_read');
CREATE INDEX event_exchange_tool_opening ON session_event(exchange_id, event_id)
    WHERE kind = 'tool_opened';
CREATE UNIQUE INDEX event_exchange_read_identity ON session_event(exchange_id, item_id)
    WHERE kind IN ('instruction_read', 'skill_read');
CREATE INDEX event_display ON session_event(exchange_id, COALESCE(source_event_id, event_id),
    source_relative_position, event_id)
    WHERE kind IN (
        'message_opened', 'commentary_opened', 'tool_opened', 'steering_confirmed', 'steering_unconfirmed', 'steering_adopted',
        'question_opened', 'question_positioned', 'check_started', 'check_finished', 'compaction_started', 'compaction_finished', 'task_timeline',
        'instruction_read', 'skill_read', 'implementation_report_recorded', 'delegation'
    ) OR (kind IN ('plan_lifecycle', 'plan_amendment_submitted') AND stream_id IS NOT NULL);
CREATE INDEX event_group_boundary ON session_event(exchange_id, COALESCE(source_event_id, event_id),
    source_relative_position, event_id)
    WHERE kind IN ('commentary_opened', 'steering_confirmed', 'question_opened', 'question_positioned', 'turn_requested',
                   'implementation_report_recorded', 'delegation')
    OR (kind IN ('plan_lifecycle', 'plan_amendment_submitted') AND stream_id IS NOT NULL);
CREATE INDEX event_implementation_report ON session_event(exchange_id, session_id, event_id)
    WHERE kind = 'implementation_report_recorded';
CREATE UNIQUE INDEX event_implementation_report_turn ON session_event(turn_id)
    WHERE kind = 'implementation_report_recorded';
CREATE UNIQUE INDEX event_steering_adoption ON session_event(item_id)
    WHERE kind = 'steering_adopted';
CREATE INDEX event_steering_source ON session_event(item_id, event_id)
    WHERE kind IN ('steering_adopted', 'steering_confirmed', 'steering_unconfirmed');
CREATE UNIQUE INDEX event_native_item ON session_event(turn_id, json_extract(details, '$.native_item_id'))
    WHERE kind IN ('message_opened', 'commentary_opened', 'tool_opened');
CREATE INDEX event_question_tool ON session_event(session_id, exchange_id, turn_id,
    json_extract(details, '$.tool_item_id'), event_id) WHERE kind = 'question_opened';
CREATE UNIQUE INDEX event_question_position ON session_event(session_id, item_id)
    WHERE kind = 'question_positioned';
CREATE INDEX event_tool_metadata ON session_event(session_id, item_id, event_id)
    WHERE kind IN ('tool_opened', 'tool_metadata_changed');
CREATE INDEX event_tool_changes ON session_event(session_id, item_id, event_id)
    WHERE kind = 'tool_changes';
CREATE INDEX event_file_change_paths ON session_event(session_id, exchange_id, item_id)
    WHERE kind = 'file_change_paths';
CREATE INDEX event_tool_lifecycle ON session_event(session_id, item_id, event_id)
    WHERE kind IN ('tool_opened', 'tool_state_changed', 'tool_finished');
CREATE INDEX event_tool_output ON session_event(session_id, item_id, event_id)
    WHERE kind = 'tool_output';
CREATE UNIQUE INDEX event_tool_timeout ON session_event(exchange_id, item_id)
    WHERE kind = 'tool_timed_out';
CREATE UNIQUE INDEX event_message_opening ON session_event(session_id, item_id)
    WHERE kind IN ('message_opened', 'commentary_opened');
CREATE INDEX event_message_text ON session_event(session_id, item_id, event_id)
    WHERE kind = 'message_text';
CREATE INDEX event_message_lifecycle ON session_event(session_id, item_id, event_id)
    WHERE kind IN ('message_finished', 'message_classified');
CREATE INDEX event_stream ON session_event(stream_id) WHERE stream_id IS NOT NULL;
CREATE INDEX event_exchange_recovery ON session_event(exchange_id, event_id)
    WHERE kind IN (
        'exchange_opened', 'exchange_finalizing', 'exchange_closed',
        'turn_requested', 'turn_resolved', 'turn_finished',
        'tool_opened', 'tool_state_changed', 'tool_finished'
    );
CREATE INDEX event_question_session ON session_event(session_id, event_id)
    WHERE kind IN ('question_opened', 'question_revised', 'question_answered', 'question_withdrawn');
CREATE INDEX event_question_item ON session_event(session_id, item_id, event_id)
    WHERE kind IN ('question_opened', 'question_revised', 'question_answered', 'question_withdrawn');
CREATE INDEX event_question_batch ON session_event(session_id, json_extract(details, '$.batch_id'), event_id)
    WHERE kind = 'question_answered';
CREATE INDEX event_delivery_session ON session_event(session_id, event_id)
    WHERE kind GLOB 'delivery_*';
CREATE INDEX event_delivery_item ON session_event(session_id, item_id, event_id)
    WHERE kind GLOB 'delivery_*';
CREATE INDEX event_delivery_acknowledged ON session_event(exchange_id, event_id)
    WHERE kind = 'delivery_acknowledged';
CREATE INDEX event_check_result_delivery ON session_event(exchange_id, item_id, source_event_id)
    WHERE kind = 'check_result_delivered';
CREATE INDEX event_generated_dispatch ON session_event(session_id, item_id, event_id)
    WHERE kind = 'generated_input_dispatched';
CREATE INDEX event_generated_acceptance ON session_event(session_id, item_id, event_id)
    WHERE kind IN ('generated_input_accepted', 'generated_check_input_accepted');
CREATE INDEX event_generated_check_consumption ON session_event (session_id, item_id, event_id)
    WHERE kind = 'generated_check_input_consumed';
CREATE INDEX event_checkpoint ON session_event(exchange_id, json_extract(details, '$.role'), event_id)
    WHERE kind = 'checkpoint_captured';
CREATE INDEX event_compaction ON session_event(
    session_id, json_extract(details, '$.thread_id'), json_extract(details, '$.id'), event_id
) WHERE kind IN ('compaction_started', 'compaction_finished', 'compaction_updated');
CREATE INDEX event_compaction_item ON session_event(session_id, item_id, event_id)
    WHERE kind IN ('compaction_started', 'compaction_finished', 'compaction_updated');
CREATE INDEX event_exchange_compaction ON session_event(session_id, exchange_id, event_id)
    WHERE exchange_id IS NOT NULL AND kind IN ('compaction_started', 'compaction_finished', 'compaction_updated');
CREATE INDEX event_root_compaction ON session_event(
    session_id, json_extract(details, '$.thread_id'), event_id
) WHERE exchange_id IS NULL AND kind IN ('compaction_started', 'compaction_finished');
CREATE UNIQUE INDEX event_delegation_operation ON session_event(
    session_id, json_extract(details, '$.operation_id')
) WHERE kind = 'delegation';
CREATE UNIQUE INDEX event_frozen_plan_revision ON session_event(
    session_id, item_id, json_extract(details, '$.revision')
) WHERE kind = 'plan_revision_frozen';
CREATE INDEX event_status_question ON session_event(
    session_id, json_extract(details, '$.scope.workspace'), json_extract(details, '$.scope.base'), event_id
) WHERE kind = 'status_question_linked';
CREATE UNIQUE INDEX event_status_question_input ON session_event(
    session_id, json_extract(details, '$.scope.workspace'), json_extract(details, '$.scope.base'), item_id
) WHERE kind = 'status_question_linked';
CREATE INDEX content_chunk_character ON content_chunk(stream_id, character_offset);
CREATE INDEX check_exchange_state ON "check"(exchange_id, state);
CREATE UNIQUE INDEX event_check_lifecycle ON session_event(item_id, kind)
    WHERE kind IN ('check_admitted', 'check_started', 'check_collecting', 'check_retired', 'check_finished');
CREATE INDEX event_check_admitted ON session_event(exchange_id, event_id)
    WHERE kind = 'check_admitted';
CREATE INDEX plan_session ON plan(session_id);
CREATE INDEX event_plan_lifecycle ON session_event(session_id, event_id)
    WHERE kind = 'plan_lifecycle';
CREATE UNIQUE INDEX event_plan_revision_anchor ON session_event(session_id, item_id)
    WHERE kind = 'plan_revision_anchored';
CREATE INDEX artifact_reference_artifact ON artifact_reference(artifact_id);
CREATE INDEX checkpoint_manifest ON checkpoint(manifest_artifact_id);

CREATE INDEX exchange_session_opening ON exchange(session_id, opening_source_event_id);
CREATE INDEX exchange_opening_prompt ON exchange(session_id, opening_prompt_id, opened_at_ms, id)
    WHERE opening_prompt_id IS NOT NULL;
CREATE INDEX exchange_assigning ON exchange(assigning_exchange_id, opened_at_ms, id)
    WHERE assigning_exchange_id IS NOT NULL;
CREATE INDEX turn_exchange_request ON turn(exchange_id, requested_at_ms, id);
CREATE INDEX tool_call_exchange_position ON tool_call(exchange_id, source_event_id, source_relative_position, introduction_event_id);
CREATE INDEX skill_read_exchange_position ON skill_read(exchange_id, source_event_id, source_relative_position, introduction_event_id);
CREATE INDEX instruction_read_exchange_position ON instruction_read(exchange_id, source_event_id, source_relative_position, introduction_event_id);
CREATE INDEX exchange_text_exchange_position ON exchange_text(exchange_id, source_event_id, source_relative_position, introduction_event_id);
CREATE INDEX steer_exchange_position ON steer(exchange_id, source_event_id, source_relative_position, introduction_event_id);
CREATE INDEX compaction_exchange_position ON compaction(exchange_id, source_event_id, source_relative_position, introduction_event_id);
CREATE INDEX compaction_session_position ON compaction(session_id, source_event_id, source_relative_position, introduction_event_id)
    WHERE exchange_id IS NULL;
CREATE INDEX notice_exchange_position ON notice(exchange_id, source_event_id, source_relative_position, introduction_event_id)
    WHERE exchange_id IS NOT NULL AND retired_at_ms IS NULL;
CREATE INDEX notice_session_position ON notice(session_id, source_event_id, source_relative_position, introduction_event_id)
    WHERE exchange_id IS NULL AND retired_at_ms IS NULL;
CREATE INDEX question_set ON question(question_set_id, exchange_id, ordinal);
CREATE INDEX question_message_display ON question_message(question_id, display_at_ms, id);
CREATE INDEX question_message_opening ON question_message(exchange_id, kind, question_id)
    WHERE exchange_id IS NOT NULL;
CREATE INDEX check_exchange_admission ON "check"(exchange_id, admitted_at_ms, id);
CREATE INDEX check_result_artifact ON "check"(result_artifact_id) WHERE result_artifact_id IS NOT NULL;
CREATE INDEX prompt_recall ON prompt(id) WHERE recall_eligible = 1;
CREATE INDEX event_exchange_kind ON session_event(exchange_id, kind, event_id);
CREATE INDEX event_steering_observation ON session_event(turn_id, item_id, event_id)
    WHERE kind IN ('steering_adopted', 'steering_confirmed', 'steering_unconfirmed');
