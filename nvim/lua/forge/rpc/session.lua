---Session creation, saved history and conversation metadata.
local bind = require("forge.rpc.bind")
local M = {}

---@alias ForgeSessionRpcTier "default"|"fast"|"ultrafast"
---@alias ForgeSessionRpcExchangeState "queued"|"running"|"finalizing"|"complete"|"failed"|"cancelled"|"interrupted"
---@alias ForgeSessionRpcPlanState "configuring_checks"|"generating"|"awaiting_input"|"awaiting_review"|"revising"|"accepted"|"rejected"|"cancelled"|"failed"
---@alias ForgeSessionRpcLaunch {kind:string, command:string[]}

---@class ForgeSessionRpcInitialize
---@field data_root string
---@field config_dir? string
---@field permission_file? string
---@field workspace string
---@field client_id string
---@field provider ForgeSessionRpcLaunch
---@field provider_launch_by_provider? table<string, ForgeSessionRpcLaunch>
---@field model? string
---@field effort? string
---@field goal_max_turns? integer
---@field session_id? string
---@field new_session_name? string
---@field background? boolean
---@field services_only? boolean

---@class ForgeSessionRpcNew
---@field source_session_id? string
---@field name? string
---@field provider? string
---@field workspace? string
---@field fork? boolean
---@field wait_for_provider? boolean
---@field model? string
---@field reasoning_effort? string

---@class ForgeSessionRpcAccess
---@field sandbox boolean
---@field read_access "workspace"|"full"
---@field write_access "off"|"workspace"|"full"
---@field readable_directory string[]
---@field writable_directory string[]
---@field isolation_mode? string

---@class ForgeSessionRpcRecord
---@field id string
---@field name string
---@field primary_agent_id string
---@field workspace string
---@field provider string
---@field provider_label string
---@field provider_session_id? string
---@field provider_checkpoint_id? string
---@field model string
---@field model_label? string
---@field resolved_model? string
---@field effort string
---@field context_window? string
---@field context_usage? {used:integer, size:integer, remaining_percent:integer}
---@field service_tier ForgeSessionRpcTier
---@field access ForgeSessionRpcAccess
---@field approval_mode "allow"|"ask"|"deny"
---@field shell "system"|"nushell"
---@field plan_compact boolean
---@field created_at_ms integer
---@field updated_at_ms integer
---@field aside? {session_id:string, session_name:string}
---@field purpose? "conversation"|"inline_discussion"
---@field background? boolean
---@field native_fork boolean
---@field native_compact boolean

---@class ForgeSessionRpcListEntry: ForgeSessionRpcRecord
---@field last_activity_at_ms integer
---@field artifact_count integer
---@field has_conversation boolean
---@field pinned boolean
---@field archived boolean
---@field active boolean

---@class ForgeSessionRpcPlan
---@field id string
---@field session_id string
---@field title string
---@field state ForgeSessionRpcPlanState|"execution_report"
---@field working_path string
---@field document_version integer
---@field model_revision integer
---@field review_digest? string
---@field historical_revision? integer
---@field request? string
---@field submitted_version? integer
---@field accepted_revision? integer
---@field user_revision? integer
---@field accepted_digest? string
---@field created_at_ms? integer
---@field updated_at_ms? integer

---@class ForgeSessionRpcPlanChoice
---@field id string
---@field created_at_ms integer
---@field title string
---@field session_name string
---@field revision_count integer
---@field implemented boolean
---@field state ForgeSessionRpcPlanState
---@field digest? string

---@alias ForgeSessionRpcStartup {phases:table<string,number>, broker?:table<string,number>}

---@class ForgeSessionRpcSnapshot
---@field session ForgeSessionRpcRecord
---@field runtime_epoch string
---@field snapshot_revision integer
---@field timeline_revision integer
---@field access_preference ForgeSessionRpcAccess
---@field access_abbreviation string
---@field ask_model {model?:string, effort?:string, service_tier?:ForgeSessionRpcTier}
---@field subagent_tools boolean
---@field subagent_limit integer
---@field lsp_tools boolean
---@field session_tools boolean
---@field status_thoughts boolean
---@field show_token_usage? boolean
---@field show_context_growth? boolean
---@field show_transcript_guides boolean
---@field show_exchange_timestamps boolean
---@field show_sticky_prompt boolean
---@field check_editing boolean
---@field tui_test? boolean
---@field checks_running boolean
---@field automatic_checks boolean
---@field checks_deferred boolean
---@field active_check_run? string
---@field no_checkpoint boolean
---@field active_plan? ForgeSessionRpcPlan
---@field prompt_recall? boolean
---@field startup_timing? ForgeSessionRpcStartup
---@field storage_notice? string

---@alias ForgeSessionRpcInitialized ForgeSessionRpcSnapshot|{initialized:boolean, startup_timing?:ForgeSessionRpcStartup}

---@class ForgeSessionRpcFork: ForgeSessionRpcSnapshot
---@field fork_performance {total_ms:number, timing:{phase:string, duration_ms:number}[], provider_pending:boolean}

---@class ForgeSessionRpcWidth
---@field columns integer
---@field tabstop integer
---@field variable_tabstop? integer[]
---@field ambiguous? "single"|"double"
---@field cell_width? {first:integer, last:integer, cells:integer}[]

---@class ForgeSessionRpcBlock
---@field id string
---@field text string[]
---@field metadata {prompt_input_id?:string, prompt_preview?:string, transcript_exchange?:string, exchange_opened_at_ms?:integer, content_node?:string, marker_highlight?:string}

---@class ForgeSessionRpcPreview
---@field document string
---@field revision integer
---@field block ForgeSessionRpcBlock[]
---@field show_transcript_guides boolean
---@field show_exchange_timestamps boolean
---@field show_sticky_prompt boolean

---@alias ForgeSessionRpcOwner {kind:"exchange"|"notice"|"compaction", id:string}
---@alias ForgeSessionRpcDetailTarget
---| {kind:"section", block_id:string, version:string, owner:ForgeSessionRpcOwner, thought_child:boolean, fold_id:string}
---| {kind:"body", block_id:string, version:string, owner:ForgeSessionRpcOwner, thought_child:boolean, next_offset:integer, prefix:string}

---@class ForgeSessionRpcTranscript: ForgeSessionRpcPreview
---@field session ForgeSessionRpcRecord
---@field target ForgeSessionRpcDetailTarget[]
---@field focus_block? string

---@alias ForgeSessionRpcDetail
---| {status:"ok", block_id:string, block:ForgeSessionRpcBlock[], target:ForgeSessionRpcDetailTarget[]}
---| {status:"missing"|"changed", block_id:string}

---@class ForgeSessionRpcAnswer
---@field exchange_id string
---@field state ForgeSessionRpcExchangeState
---@field model string
---@field model_label? string
---@field effort string
---@field service_tier ForgeSessionRpcTier
---@field thought? ForgeSessionRpcBlock
---@field activity {elapsed_ms:integer, running_since_ms?:integer, successful_tools:integer, total_tools:integer}
---@field answer? string
---@field failure? string

---@alias ForgeSessionRpcExchange {id:string, state:ForgeSessionRpcExchangeState, prompt:string, task_command?:string}
---@alias ForgeSessionRpcTiming {first_output_ms?:number, first_tool_ms?:number, final_output_ms?:number, tps?:number, native_tps?:number}

---@class ForgeSessionRpcPerformance
---@field provider string
---@field model? string
---@field thinking? string
---@field service_tier? string
---@field native_timing_supported? boolean
---@field session ForgeSessionRpcTiming
---@field day ForgeSessionRpcTiming
---@field week ForgeSessionRpcTiming
---@field month ForgeSessionRpcTiming

---@alias ForgeSessionRpcAmount {count?:string, partial:boolean}
---@alias ForgeSessionRpcTokens {total:ForgeSessionRpcAmount[], main:ForgeSessionRpcAmount[], subagents:ForgeSessionRpcAmount[]}
---@alias ForgeSessionRpcUsageRow {name:string, tokens:ForgeSessionRpcAmount[], credits:{amount?:number, complete:boolean}, cache_writes:ForgeSessionRpcAmount}

---@class ForgeSessionRpcUsage
---@field total ForgeSessionRpcUsageRow
---@field main ForgeSessionRpcUsageRow
---@field subagents ForgeSessionRpcUsageRow
---@field rows ForgeSessionRpcUsageRow[]
---@field notices string[]
---@field token_credits? number[]

---@alias ForgeSessionRpcTrace {level:"none"|"error"|"warn"|"info"|"trace", path:string, configured:boolean, rejected_record_count:integer}
---@alias ForgeSessionRpcRecall {entry?:{cursor:string, draft:{text:string, attachments:string[]}}}
---@alias ForgeSessionRpcForkTurn {id:string, turn_id:string, prompt:string}
---@alias ForgeSessionRpcDeclaration {text:string, path:string, revision:integer, baseline:boolean}

---@type fun(params:ForgeSessionRpcInitialize, callback:fun(result:ForgeSessionRpcInitialized?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.initialize = bind("session.initialize")

---@type fun(session_id:string?, params:ForgeSessionRpcNew, callback:fun(result:ForgeSessionRpcSnapshot?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.new = bind("session.new")

---@type fun(session_id:string, params:{session_id:string}, callback:fun(result:ForgeSessionRpcSnapshot?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.resume = bind("session.resume")

---@type fun(session_id:string, params:{session_id:string}, callback:fun(result:{deleted:string, provider_session_preserved:boolean}?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.delete = bind("session.delete")

---@alias ForgeSessionListScope "worktree"|"repo"|"all"

---@type fun(params:{scope?:ForgeSessionListScope, workspace?:string}, callback:fun(result:ForgeSessionRpcListEntry[]?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.list = bind("session.list")

---@type fun(params:{session_id:string, pinned:boolean}, callback:fun(result:{pinned:boolean}?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.pin_set = bind("session.pin.set")

---@type fun(params:{session_id:string, archived:boolean}, callback:fun(result:{archived:boolean}?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.archive_set = bind("session.archive.set")

---@type fun(session_id:string, params:{session_id?:string, name?:string, aside?:boolean, exchange_id?:string, turn_id?:string}, callback:fun(result:ForgeSessionRpcFork?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.fork = bind("session.fork")

---@type fun(session_id:string, params:{}, callback:fun(result:ForgeSessionRpcForkTurn[]?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.fork_turn_list = bind("session.fork.turn.list")

---@type fun(params:{session_id:string, width?:ForgeSessionRpcWidth}, callback:fun(result:ForgeSessionRpcPreview?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.preview = bind("session.preview")

---@type fun(session_id:string, params:{width?:ForgeSessionRpcWidth, focus?:{exchange_id:string, stream_id:string}}, callback:fun(result:ForgeSessionRpcTranscript?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.transcript_get = bind("session.transcript.get")

---@type fun(session_id:string, params:{width?:ForgeSessionRpcWidth, target:ForgeSessionRpcDetailTarget}, callback:fun(result:ForgeSessionRpcDetail?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.transcript_detail_get = bind("session.transcript.detail.get")

---@type fun(session_id:string, params:{}, callback:fun(result:ForgeSessionRpcExchange[]?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.exchange_list = bind("session.exchange.list")

---@type fun(session_id:string, params:{input_id:string}, callback:fun(result:ForgeSessionRpcAnswer?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.exchange_answer_get = bind("session.exchange.answer.get")

---@type fun(session_id:string, params:{}, callback:fun(result:ForgeSessionRpcPlanChoice[]?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.plan_list = bind("session.plan.list")

---@type fun(session_id:string, params:{plan_id:string, revision?:integer}, callback:fun(result:ForgeSessionRpcPlan?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.plan_get = bind("session.plan.get")

---@type fun(session_id:string, params:{plan_id:string, path:string, revision:integer, baseline?:boolean, document?:boolean}, callback:fun(result:ForgeSessionRpcDeclaration?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.plan_declaration_get = bind("session.plan.declaration.get")

---@type fun(params:{before?:string}, callback:fun(result:ForgeSessionRpcRecall?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.prompt_history_recall = bind("session.prompt.history.recall")

---@type fun(session_id:string, params:{}, callback:fun(result:ForgeSessionRpcPerformance[]?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.performance_get = bind("session.performance.get")

---@type fun(session_id:string, params:{}, callback:fun(result:ForgeSessionRpcTokens?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.usage_tokens_get = bind("session.usage.tokens.get")

---@type fun(session_id:string, params:{view:"overview"|"model"|"profile"|"token_type"}, callback:fun(result:ForgeSessionRpcUsage?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.usage_breakdown_get = bind("session.usage.breakdown.get")

---@type fun(session_id:string, params:{}, callback:fun(result:ForgeSessionRpcTrace?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.trace_clear = bind("session.trace.clear")

return M
