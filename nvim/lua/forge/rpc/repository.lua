local bind = require("forge.rpc.bind")

local M = {}

---@alias ForgeRepoTextInitialize {profile:string, terminology?:string[], assets?:{unigram:string, bigram:string}}
---@alias ForgeRepoTextProfile {profile:string, profile_revision:string, model_revision:string, dictionary_revision:string}
---@alias ForgeRepoTextRange {start:integer, ["end"]:integer}
---@alias ForgeRepoTextCorrect {profile:string, profile_revision:string, occurrence:string, context:string, target:ForgeRepoTextRange, protected?:ForgeRepoTextRange[]}
---@alias ForgeRepoCorrectionReason "spelling"|"contextual_choice"|"standalone_i"|"first_person_contraction"|"sentence_start"
---@alias ForgeRepoCorrection
---| {decision:"unchanged", profile:string, profile_revision:string, model_revision:string, dictionary_revision:string, occurrence:string}
---| {decision:"replace", profile:string, profile_revision:string, model_revision:string, dictionary_revision:string, occurrence:string, original:string, replacement:string, reasons:ForgeRepoCorrectionReason[]}

---@alias ForgeRepoMarkdownRequest
---| {id:string, generation:integer, source:string, width:ForgeGithubWidthProfile, suggestion?:ForgeSuggestionContext}
---| {id:string, release_generation:integer}
---@alias ForgeRepoStyleRequest {id:string, generation:integer, source:string}
---@alias ForgeRepoStyle {generation:integer, block:ForgeGithubBufferBlock}

---@alias ForgeRepoGenerationRequest
---| {operation:"generate"|"preview", workspace:string, comparison:"status"|"head"|"staged"|"latest_commit", ignored_paths?:string[], generation?:ForgeTextGenerationConfig}
---| {operation:"cancel", request_id:integer}
---@class ForgeRepoGeneration
---@field session_id? string
---@field state string
---@field message? string
---@field source_requests integer
---@field diff_pairs integer
---@field prompt? {system:string, user:string, input_bytes:integer, limit_bytes:integer}

---@alias ForgeRepoRevisionRequest {workspace:string, revision?:integer, repository?:string, reference_digest?:string, offset?:integer}
---@class ForgeRepoRevisionPage
---@field revision integer
---@field repository string
---@field reference_digest string
---@field offset integer
---@field next_offset integer
---@field total_bytes integer
---@field count integer
---@field data string

---@alias ForgeRepoSourceRequest
---| {operation:"open", document:string, workspace:string, revision:string, path:string}
---| {operation:"demand", input:ForgeDocumentInput}
---| {operation:"snapshot"|"close", document:string}
---| {operation:"close_view", document:string, view:string}

---@alias ForgeRepoBodyState
---| {state:"deferred"|"loading"|"partial"|"ready"}
---| {state:"unavailable"|"failed", diagnostic:string}

---@class ForgeRepoSourceOpen
---@field diff_view? ForgeGithubDiffViewOptions
---@field snapshot ForgeGithubBufferSnapshot
---@field state ForgeRepoBodyState
---@field more boolean
---@field title string
---@field object string
---@field revision string
---@field syntax_diagnostic? string

---@class ForgeRepoSourceSnapshot : ForgeGithubBufferSnapshot
---@field diff_view? ForgeGithubDiffViewOptions
---@field more boolean

---@alias ForgeRepoSourceDelivery {diff_view?:ForgeGithubDiffViewOptions, patch?:ForgeGithubBufferPatch, state:ForgeRepoBodyState, more:boolean}
---@alias ForgeRepoSourceResult ForgeRepoSourceOpen|ForgeRepoSourceDelivery|ForgeRepoSourceSnapshot|{closed:boolean}

---@alias ForgeRepoWalkthroughRequest
---| {operation:"open", document:string, workspace:string, inventory?:boolean}
---| {operation:"snapshot"|"close", document:string}
---| {operation:"view", document:string, view:string, width:ForgeGithubWidthProfile}
---| {operation:"close_view", document:string, view:string}
---| {operation:"change", document:string, input:ForgeDocumentInput, annotation_document:string, review?:boolean}
---| {operation:"annotation_source"|"review_input", document:string, input:ForgeDocumentInput}
---| {operation:"annotation_snapshot"|"annotation_close", document:string, annotation:string}
---| {operation:"annotation_view", document:string, annotation:string, view:string, width:ForgeGithubWidthProfile}
---| {operation:"annotation_close_view", document:string, annotation:string, view:string}

---@class ForgeRepoWalkthroughSource : ForgeRepoSourceOpen
---@field annotation ForgeGithubBufferSnapshot
---@field source_row integer
---@field stale boolean
---@field review boolean
---@field review_diff_view? ForgeGithubDiffViewOptions

---@alias ForgeRepoWalkthroughResult
---| {snapshot:ForgeGithubBufferSnapshot, stale:boolean, inventory_state:string, inventory_diagnostic?:string}
---| ForgeRepoWalkthroughSource
---| ForgeGithubBufferSnapshot
---| ForgeGithubBufferPatch
---| {closed:boolean}
---| {source_row:integer}

---@alias ForgeRepoWriteAction
---| {kind:"create_branch", name:string}
---| {kind:"commit_editor", command:string, nvim_server:string, amend?:boolean}
---| {kind:"push"|"pull"}
---| {kind:"publish_branch", name:string, head?:string}

---@alias ForgeRepoWriteRequest
---| {operation:"trace", after?:integer}
---| {operation:"prepare", workspace:string, action:ForgeRepoWriteAction}
---| {operation:"submit", intent:string}
---| {operation:"acknowledge", operation_id:integer}
---| {operation:"cancel", intent?:string, operation_id?:integer}

---@class ForgeRepoMutationTrace
---@field sequence integer
---@field operation_id integer
---@field operation string
---@field phase string
---@field elapsed_us integer
---@field phase_us integer
---@field timing_us? table<string,integer>
---@field file_count integer
---@field command_count integer
---@field blocker_id? integer
---@field blocker_operation? string
---@field blocker_phase? string

---@class ForgeRepoWriteReceipt
---@field operation_id integer
---@field success boolean
---@field target {path?:string, completion:string, diagnostic?:string, exit_code?:integer}[]
---@field affected string[]
---@field settlement_diagnostic? string
---@field requires_refresh boolean

---@alias ForgeRepoWriteResult
---| {host_id:string, trace:{sequence:integer, dropped:integer, events:ForgeRepoMutationTrace[]}}
---| {intent:string, operation_id:integer, timing_us:table<string,integer>}
---| ForgeRepoWriteReceipt
---| {acknowledged:boolean}
---| {cancellation_requested:boolean}

---@alias ForgeRepoSection "staged"|"unstaged"|"untracked"|"conflicted"|"ignored"
---@alias ForgeRepoLocation
---| {kind:"boundary", after_files:boolean}
---| {kind:"file", id:integer}
---| {kind:"section", section:ForgeRepoSection}
---| {kind:"context", role:string}
---| {kind:"body", file:integer, generation:integer, revision:integer, block:string, position:{row:integer, column:integer}, target?:string}

---@class ForgeRepoStatusInput
---@field document string
---@field revision integer
---@field view string
---@field sequence integer
---@field action string
---@field location ForgeRepoLocation

---@alias ForgeRepoSelection {target:ForgeRepoLocation[]}
---@alias ForgeRepoStashTarget {position:integer, object:string}
---@alias ForgeRepoStashCapture {input:ForgeRepoStatusInput, selection?:ForgeRepoSelection}
---@alias ForgeRepoStashEntry {target:ForgeRepoStashTarget, message:string}
---@alias ForgeRepoStashAction
---| {kind:"apply", target:ForgeRepoStashTarget, pop:boolean}
---| {kind:"drop", target:ForgeRepoStashTarget[]}
---| {kind:"save", target?:ForgeRepoStashTarget, message?:string, capture:ForgeRepoStashCapture}
---| {kind:"restore", target:ForgeRepoStashTarget, capture:ForgeRepoStashCapture[]}

---@alias ForgeRepoCountTarget {id:integer, generation:integer}
---@alias ForgeRepoFileFilters {adds:boolean, deletes:boolean, modified:boolean, types:boolean, comments:boolean, imports:boolean}
---@alias ForgeRepoFileMatch {id:integer, generation:integer, matches:boolean, diagnostic?:string}
---@class ForgeRepoCallRow
---@field id string
---@field label string
---@field change "added"|"removed"|"context"|"unchanged"
---@field path? string
---@field line? integer One-based definition line.
---@field expandable boolean

---@class ForgeCallTiming
---@field adapters table[]

---@class ForgeRepoCallPage
---@field timing? ForgeCallTiming
---@field warning? string
---@field document string
---@field revision integer
---@field parent? string
---@field offset integer
---@field rows ForgeRepoCallRow[]
---@field next? integer
---@field diagnostics string[]

---@class ForgeRepoCallDefinition
---@field document string
---@field revision integer
---@field id string
---@field path string
---@field line integer
---@field column integer Zero-based byte offset.
---@field source string
---@field blob string

---@class ForgeStatusAnchorSnapshot
---@field blob string
---@field side "old"|"new"
---@field line_range? integer[]

---@alias ForgeStatusAnchorSource {document:string, base:string, checkout?:string, file:integer, generation:integer, data_root:string, side:"old"|"new"}
---@alias ForgeRepoStatusRequest
---| {operation:"call_diff", document:string, revision:integer, parent?:string, offset:integer, timing?:integer}
---| {operation:"call_definition", document:string, revision:integer, id:string}
---| {operation:"capture_discussion", source:ForgeStatusAnchorSource}
---| {operation:"map_discussion", source:ForgeStatusAnchorSource, blob:string, ranges:integer[][]}
---| {operation:"commit", document:string, message:string}
---| {operation:"line_counts", document:string, files:ForgeRepoCountTarget[]}
---| {operation:"filter_files", document:string, revision:integer, files:ForgeRepoCountTarget[], filters:ForgeRepoFileFilters}
---| {operation:"local", document:string, filename:string}
---| {operation:"comparison", document:string, workspace:string, reference:string, worktree:boolean, path?:string, diff_view?:ForgeGithubDiffViewOptions}
---| {operation:"body_snapshot", document:string, file:integer, generation:integer}
---| {operation:"open", document:string, workspace:string}
---| {operation:"snapshot"|"refresh"|"stash_list"|"close", document:string}
---| {operation:"stash_open", parent:string, document:string, target:ForgeRepoStashTarget, side:"staged"|"unstaged"|"untracked", diff_view:ForgeGithubDiffViewOptions}
---| {operation:"stash_write", document:string, action:ForgeRepoStashAction}
---| {operation:"demand"|"source_section"|"open_target", input:ForgeRepoStatusInput}
---| {operation:"expand_gap", input:ForgeRepoStatusInput, gap:{id:string, remaining:integer, direction:"up"|"down"}}
---| {operation:"diff_view", input:ForgeRepoStatusInput, related?:string[]}
---| {operation:"reveal_line", input:ForgeRepoStatusInput, filename:string, line:integer}
---| {operation:"input", input:ForgeRepoStatusInput, selection?:ForgeRepoSelection, accepted_via_event?:boolean}
---| {operation:"review", input:ForgeRepoStatusInput, selection?:ForgeRepoSelection}
---| {operation:"restore_branch_index", input:ForgeRepoStatusInput, selection?:ForgeRepoSelection}
---| {operation:"close_view", document:string, view:string}

---@alias ForgeRepoStatusView {kind:"status"}|{kind:"local", path:string}|{kind:"comparison", title:string, path?:string, worktree:boolean}
---@alias ForgeRepoHead {state:string, reference?:string, object?:string, checkout?:string}
---@alias ForgeRepoCommit {oid:string, reference:string, subject:string}
---@alias ForgeRepoStatusReference {oid:string, summary:ForgeGithubTextChunk[]}
---@class ForgeRepoContext
---@field workspace string
---@field merge? {message_path:string, subject?:string}
---@field head? ForgeRepoStatusReference
---@field branch? string
---@field upstream? ForgeRepoStatusReference
---@field push? ForgeRepoStatusReference
---@field recent ForgeRepoCommit[]
---@field issues integer[]
---@field branch_prefix? string

---@alias ForgeRepoStatistics {state:"unknown"|"lfs"}|{state:"exact", added:integer, deleted:integer}
---@alias ForgeRepoFileCount {target:ForgeRepoCountTarget, stats:ForgeRepoStatistics, suffix?:ForgeGithubTextChunk[]}
---@class ForgeRepoStatusFile
---@field header ForgeGithubTextChunk[]
---@field id integer
---@field section ForgeRepoSection
---@field change string
---@field path string
---@field origin? string
---@field untracked boolean
---@field stats ForgeRepoStatistics
---@field generation integer

---@class ForgeRepoStatusSnapshot
---@field cursor_counts boolean
---@field document string
---@field revision integer
---@field view ForgeRepoStatusView
---@field diff_view ForgeGithubDiffViewOptions
---@field head ForgeRepoHead
---@field context? ForgeRepoContext
---@field section {kind:ForgeRepoSection, file:integer[]}[]
---@field file ForgeRepoStatusFile[]
---@field pending integer[]

---@class ForgeRepoStatusDelta
---@field diff_view? ForgeGithubDiffViewOptions
---@field document string
---@field base integer
---@field next integer
---@field removed integer[]
---@field moved [integer,integer,ForgeRepoSection][]
---@field file ForgeRepoStatusFile[]
---@field section {kind:ForgeRepoSection, file:integer[]}[]
---@field section_edit {kind:ForgeRepoSection, start:integer, removed:integer, file:integer[]}[]
---@field pending integer[]
---@field head? ForgeRepoHead
---@field context? ForgeRepoContext

---@class ForgeRepoBody
---@field file_record? ForgeRepoStatusFile
---@field patch? ForgeGithubBufferPatch
---@field document string
---@field file integer
---@field generation integer
---@field snapshot? ForgeGithubBufferSnapshot
---@field state ForgeRepoBodyState
---@field more boolean
---@field syntax_diagnostic? string

---@class ForgeRepoStatusUpdate
---@field origin? {view: string, sequence: integer} Input that produced this document's accepted edit.
---@field document string
---@field delta ForgeRepoStatusDelta
---@field body ForgeRepoBody[]
---@field operation_id integer
---@field phase string
---@field diagnostic string[]
---@field elapsed_us integer
---@field resync? boolean

---@class ForgeRepoOpenTarget : ForgeRepoStatusInput
---@field id string
---@field kind string
---@field path string
---@field row integer
---@field column integer
---@field workspace? string
---@field source_revision? string

---@class ForgeRepoStatusWrite : ForgeRepoWriteReceipt
---@field patch? ForgeRepoStatusDelta
---@field refresh_error? string

---@alias ForgeRepoStatusResult
---| ForgeRepoCallPage
---| ForgeRepoCallDefinition
---| ForgeRepoFileMatch[]
---| ForgeStatusAnchorSnapshot
---| {side:"old"|"new", unchanged:boolean, ranges:(integer[]|userdata)[]}
---| ForgeRepoStatusSnapshot
---| ForgeRepoStatusDelta
---| ForgeRepoFileCount[]
---| ForgeRepoBody
---| ForgeRepoStatusUpdate[]
---| ForgeRepoOpenTarget
---| ForgeRepoStashEntry[]
---| {updated?:ForgeRepoStashEntry, diagnostic?:string}
---| {body?:ForgeRepoBody, location?:ForgeRepoLocation, more:boolean}
---| {operation_id:integer, accepted_revision:integer, native_us:integer, router_serialization_us:integer}
---| {operation_id:integer, update:ForgeRepoStatusUpdate, router_serialization_us:integer}
---| ForgeRepoStatusWrite
---| {success:boolean, patch?:ForgeRepoStatusDelta}
---| {closed:boolean}

---@alias ForgeWorktreeBase {reference:string, commit:string}
---@alias ForgeCheckout {path:string, branch?:string, commit:string}
---@alias ForgeWorktreeRevision {committed_at:integer, subject:string, upstream?:ForgeWorktreeBase}
---@alias ForgeWorktreeRemoval {state:"removed"}|{state:"confirm",changes:string[],confirmation:string}
---@alias ForgeWorktreeList {root:string, source:string, bases:ForgeWorktreeBase[], checkouts:ForgeCheckout[], revisions:table<string, ForgeWorktreeRevision>}

---@alias ForgeRepoContextRequest
---| {operation:"worktree_list", workspace:string}
---| {operation:"worktree_remove", root:string, source:string, checkout:ForgeCheckout, confirmation?:string}
---| {operation:"worktree_create", workspace:string, root:string, source:string, base:ForgeWorktreeBase, branch:string}
---| {operation:"worktree_copy", root:string, checkout:ForgeCheckout, copy_paths:string[]}
---| {operation:"worktree_verify", workspace:string, root:string, source:string, checkout:ForgeCheckout}
---| {operation:"action", input:ForgeRepoStatusInput}
---| {operation:"issues", input:ForgeRepoStatusInput, text:string}
---| {operation:"commit_message", document:string, workspace:string, oid:string}
---| {operation:"about_message", document:string, text:string}
---@alias ForgeRepoContextResult {kind:"commit", oid:string}|{kind:"pull_request"|"about"}|{kind:"issues", text:string}|ForgeRepoWriteReceipt|ForgeRepoSourceOpen|ForgeWorktreeList|ForgeCheckout|ForgeWorktreeRemoval
---@alias ForgeRepoNavigation {input:ForgeRepoStatusInput, forward:boolean}
---@alias ForgeRepoNavigationEffect {document:string, revision:integer, view:string, sequence:integer, id:string, kind:string, location:ForgeRepoLocation}
---@alias ForgeRepoNavigationResult {effect?:ForgeRepoNavigationEffect, body?:ForgeRepoBody, more:boolean}

---@alias ForgeRepoThreadScope
---| {kind:"status", workspace:string, base:string, checkout?:string}
---| {kind:"plan_review", plan:string, revision:string}
---| {kind:"pull_request", host:string, repository:string, number:integer, base:string, head:string}

---@alias ForgeRepoThreadStep {version:string, step:integer}
---@alias ForgeRepoThreadAnchor
---| {kind:"status", path:string, fingerprint:string, line_range?:integer[], snapshot?:ForgeStatusAnchorSnapshot}
---| {kind:"plan_review", source_line:integer, walkthrough?:ForgeRepoThreadStep, line_range?:integer[]}
---| {kind:"pull_request", path:string, side:"base"|"head", line:integer, walkthrough?:ForgeRepoThreadStep, line_range?:integer[]}

---@class ForgeRepoThread
---@field fork_session_id string
---@field origin_session_id? string
---@field origin_name? string
---@field opening_input_id string
---@field source_anchor ForgeRepoThreadAnchor
---@field provider string
---@field workspace string
---@field read_only boolean
---@field model? string
---@field effort? string
---@field service_tier? string

---@alias ForgeRepoThreadRequest {fork_session_id:string, provider?:string, source_label:string, reservation:{scope:ForgeRepoThreadScope, anchor:ForgeRepoThreadAnchor, opening_input_id:string}}
---@alias ForgeRepoThreadOpened {fork_session_id:string}
---@alias ForgeRepoExchangeRequest {include_handoff?:boolean, change_input_id?:string, input_id?:string, exchange_id?:string}
---@alias ForgeRepoThreadStatusRequest {width:ForgeGithubWidthProfile}
---@alias ForgeRepoThreadStatus {exchange_id:string, block:ForgeGithubBufferBlock, response?:{stream_id:string, text:string}}

---@class ForgeRepoStatusChange
---@field session_id string
---@field exchange_id? string
---@field input_id string
---@field stream_id? string
---@field prompt string
---@field source ForgeStatusChangeSource
---@field location string

---@alias ForgeRepoCompaction {enabled:boolean, threshold_tokens:integer}
---@alias ForgeRepoBackgroundModel {model:string, thinking?:string, service_tier?:ForgeSessionRpcTier}
---@alias ForgeRepoPreferences {auto_compaction:ForgeRepoCompaction, provider?:string, models:table<string,ForgeRepoBackgroundModel>}
---@alias ForgeRepoSettingsRequest {purpose?:"background"|"commit", data_root:string, defaults:ForgeRepoPreferences, expected_revision?:integer, settings?:ForgeRepoPreferences}
---@alias ForgeRepoSettings {revision:integer, settings:ForgeRepoPreferences}
---@class ForgeRepoBackgroundSession
---@field id string
---@field workspace string
---@field name string
---@field provider string
---@field model string
---@field auto_compaction ForgeRepoCompaction
---@field updated_at_ms integer

---@alias ForgeRepoPresentationRequest
---| {operation:"open"|"resize", document:string, view:string, width:ForgeGithubWidthProfile}
---| {operation:"sync", document:string, revision:integer}
---| {operation:"snapshot"|"highlight"|"close", document:string}
---| {operation:"close_view", document:string, view:string}
---| {operation:"input"|"diff_input", input:ForgeDocumentInput}
---| {operation:"navigate_prompt", input:ForgeDocumentInput, previous:boolean}
---| {operation:"select_agent", document:string, sequence:integer, run_id?:string, exchange_id?:string}
---| {operation:"status_action", document:string, status:string, revision:integer, view:string, sequence:integer, target:string}

---@class ForgeRepoPresentation
---@field can_interrupt_steering? boolean
---@field exchange_speed? string
---@field diff_view ForgeGithubDiffViewOptions
---@field status ForgeGithubBufferSnapshot
---@field syntax_pending boolean
---@field activity_due_in_ms? integer

---@class ForgeRepoPresentationOpen : ForgeRepoPresentation
---@field transcript ForgeGithubBufferSnapshot
---@field startup_timing table<string,number>

---@class ForgeRepoPresentationSync : ForgeRepoPresentation
---@field patch ForgeGithubBufferPatch[]
---@field snapshot? ForgeGithubBufferSnapshot

---@class ForgeRepoBackgroundRequest
---@field data_root string
---@field workspace string
---@field session_id? string
---@field presentation? ForgeRepoPresentationRequest
---@field auto_compaction? ForgeRepoCompaction
---@field expected_revision? integer

---@class ForgeRepoBackgroundTimeline
---@field sessions ForgeRepoBackgroundSession[]
---@field session? ForgeRepoBackgroundSession
---@field settings? ForgeRpcSettings
---@field result? ForgeRepoPresentationOpen|ForgeRepoPresentationSync|ForgeGithubBufferSnapshot|ForgeGithubBufferPatch|{closed:boolean}|{}

---@type fun(params: ForgeRepoTextInitialize, callback: fun(result: ForgeRepoTextProfile?, failure: string?, detail: ForgeRpcError?), progress?: function):integer?
M.text_initialize = bind("text.initialize")

---@type fun(params: ForgeRepoTextCorrect, callback: fun(result: ForgeRepoCorrection?, failure: string?, detail: ForgeRpcError?), progress?: function):integer?
M.text_correct = bind("text.correct")

---@type fun(params: ForgeRepoMarkdownRequest, callback: fun(result: ForgeMarkdownPreview?, failure: string?, detail: ForgeRpcError?), progress?: function):integer?
M.markdown_preview = bind("markdown.preview")

---@type fun(params: ForgeRepoStyleRequest, callback: fun(result: ForgeRepoStyle?, failure: string?, detail: ForgeRpcError?), progress?: function):integer?
M.markdown_source_style = bind("markdown.source_style")

---@type fun(params: ForgeRepoSettingsRequest, callback: fun(result: ForgeRepoSettings?, failure: string?, detail: ForgeRpcError?), progress?: function):integer?
M.background_settings = bind("background.settings")

---@type fun(params: ForgeRepoBackgroundRequest, callback: fun(result: ForgeRepoBackgroundTimeline?, failure: string?, detail: ForgeRpcError?), progress?: function):integer?
M.background_session_document = bind("background.session.document")

---@type fun(params: ForgeRepoGenerationRequest, callback: fun(result: ForgeRepoGeneration?, failure: string?, detail: ForgeRpcError?), progress?: function):integer?
M.repository_generation = bind("repository.generation")

---@type fun(params: ForgeRepoRevisionRequest, callback: fun(result: ForgeRepoRevisionPage?, failure: string?, detail: ForgeRpcError?), progress?: function):integer?
M.repository_revision_list = bind("repository.revision.list")

---@type fun(params: ForgeRepoSourceRequest, callback: fun(result: ForgeRepoSourceResult?, failure: string?, detail: ForgeRpcError?), progress?: function):integer?
M.repository_source_document = bind("repository.source.document")

---@type fun(params: ForgeRepoContextRequest, callback: fun(result: ForgeRepoContextResult?, failure: string?, detail: ForgeRpcError?), progress?: function):integer?
M.repository_status_context = bind("repository.status.context")

---@type fun(params: ForgeRepoStatusRequest, callback: fun(result: ForgeRepoStatusResult?, failure: string?, detail: ForgeRpcError?), progress?: function):integer?
M.repository_status_document = bind("repository.status.document")

---@type fun(params: ForgeRepoNavigation, callback: fun(result: ForgeRepoNavigationResult?, failure: string?, detail: ForgeRpcError?), progress?: function):integer?
M.repository_status_navigate = bind("repository.status.navigate")

---@type fun(params: ForgeRepoWalkthroughRequest, callback: fun(result: ForgeRepoWalkthroughResult?, failure: string?, detail: ForgeRpcError?), progress?: function):integer?
M.repository_walkthrough_document = bind("repository.walkthrough.document")

---@type fun(params: ForgeRepoWriteRequest, callback: fun(result: ForgeRepoWriteResult?, failure: string?, detail: ForgeRpcError?), progress?: function):integer?
M.repository_write = bind("repository.write")

---@type fun(params: ForgeRepoThreadScope, callback: fun(result: ForgeRepoThread[]?, failure: string?, detail: ForgeRpcError?), progress?: function):integer?
M.thread_list = bind("thread.list")

---@type fun(session_id: string?, params: ForgeRepoThreadRequest, callback: fun(result: ForgeRepoThreadOpened?, failure: string?, detail: ForgeRpcError?), progress?: function):integer?
M.thread_open = bind("thread.open")

---@type fun(session_id: string, params: ForgeRepoExchangeRequest, callback: fun(result: ForgeInlineThreadExchange[]?, failure: string?, detail: ForgeRpcError?), progress?: function):integer?
M.thread_exchange_list = bind("thread.exchange.list")

---@type fun(session_id: string, params: ForgeRepoThreadStatusRequest, callback: fun(result: ForgeRepoThreadStatus?, failure: string?, detail: ForgeRpcError?), progress?: function):integer?
M.thread_status_get = bind("thread.status.get")

---@alias ForgeThreadArchive {kind:"discussion"}|{kind:"change_request", input_id:string}
---@type fun(session_id:string, params:ForgeThreadArchive, callback:fun(result:{archived:boolean}?, failure:string?, detail:ForgeRpcError?), progress?:function):integer?
M.thread_archive = bind("thread.archive")

---@alias ForgeReviewThreadScope {kind:"worktree", workspace:string, head:string, checkout?:string}|{kind:"branch", workspace:string, checkout:string, reference:string}|{kind:"branch_commit", workspace:string, checkout:string, commit:string}|{kind:"commit", workspace:string, commit:string}|{kind:"pull_request", host:string, repository:string, number:integer}|{kind:"plan_review", session_id:string, plan:string, revision:string}
---@alias ForgeReviewThreadEntry {session_id:string, input_id:string, prompt:string, exchange_id?:string}
---@alias ForgeReviewThread {thread_id:string, source_scope:ForgeRepoThreadScope, anchor:ForgeRepoThreadAnchor, entries:ForgeReviewThreadEntry[], archived:boolean}
---@alias ForgeReviewThreadAction {kind:"append", source_scope:ForgeRepoThreadScope, anchor:ForgeRepoThreadAnchor, entry:ForgeReviewThreadEntry}|{kind:"archive"}|{kind:"link_exchange", session_id:string, input_id:string, exchange_id:string}

---@type fun(params:{scope:ForgeReviewThreadScope}, callback:fun(result:ForgeReviewThread[]?, failure:string?, detail:ForgeRpcError?)):integer?
M.review_thread_list = bind("review.thread.list")

---@type fun(params:{scope:ForgeReviewThreadScope, thread_id:string, action:ForgeReviewThreadAction}, callback:fun(result:ForgeReviewThread?, failure:string?, detail:ForgeRpcError?)):integer?
M.review_thread_update = bind("review.thread.update")

---@type fun(params: ForgeRepoThreadScope, callback: fun(result: ForgeRepoStatusChange[]?, failure: string?, detail: ForgeRpcError?), progress?: function):integer?
M.status_change_list = bind("status.change.list")

return M
