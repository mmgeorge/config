local rpc = require("forge.rpc")
local M = {}
local client = require("forge.client")
local buffer = require("forge.buffer")
local input = require("forge.input")
local comments = require("forge.views.review.draft_comments")
local perf = require("forge.infra.perf")
local block_view = require("forge.block_view")
local source_rows = require("forge.views.plan_review.source_rows")
local diff_selection = require("forge.shared.diff_selection")
local discussions = require("forge.shared.inline_thread")
local discussion_cards = require("forge.shared.discussion_cards")
local review_threads = require("forge.shared.review_threads")

---@type table<string, table<string, boolean>>
local file_fold_choices = {}
local visibility_action = { toggle_visibility = true, toggle_tests = true, toggle_imports = true }
local walkthrough_action = { walkthrough_next = true, walkthrough_previous = true }

---@class ForgePlanWalkthroughProgress
---@field step integer
---@field total integer

---@class ForgePlanReviewJump
---@field annotation_id? string Saved change comment.
---@field thread_id? string Discussion associated with the comment.
---@field reply_index? integer Message position, with zero for the opening prompt.

---@class ForgePlanReviewUpdate
---@field snapshot? {document: string, revision: integer, block: table[]}
---@field patch? table
---@field source_edit {upsert: {id: string, source_line: integer, test_change?: string, test_file?: string, test_summary?: table<string, integer>, file_path?: string, walkthrough_file?: string, walkthrough_note?: {heading: string, body: string}}[], remove: string[]}
---@field annotation {id: string, source: {start_line: integer, end_line: integer, body: string, diff?: ForgeDiffExcerpt}, kind?: string, parent_id?: string}[]
---@field public_only boolean
---@field show_tests boolean
---@field show_imports boolean
---@field walkthrough? ForgePlanWalkthroughProgress
---@field saved_source_digest string
---@field version integer
---@field checks {id: string, name: string, stage: string, enabled: boolean, available: boolean, reason?: string}[]
---@field syntax_diagnostic? string


---@param options table
---@param callback fun(owner: table?, failure: string?)
---@return table
function M.attach(options, callback)
  local open_started = options.open_started or perf.now()
  local plan_key = options.session_id .. "\0" .. options.plan.id
  local owner = { document = "plan:review:" .. vim.uv.hrtime(), generation = client.host_get_generation(), views = {}, pending_operation = {},
    public_only = false, show_tests = false, show_imports = false }
  local diff_view = require("forge.shared.diff_view")
  local diff_requests = diff_view.attach()
  local cards = discussion_cards.attach(options.notice or function() end)
  local diagrams
  local function update_view_state(result)
    for _, field in ipairs({ "public_only", "show_tests", "show_imports" }) do
      if type(result[field]) == "boolean" then owner[field] = result[field] end
    end
    if type(result.walkthrough) == "table" then owner.walkthrough = result.walkthrough end
    if result.syntax_diagnostic and options.notice then options.notice(result.syntax_diagnostic) end
  end
  local folded_thread
  local symbol_namespace = vim.api.nvim_create_namespace("forge.plan_review.symbols")
  local retained_source = {}
  local function alive()
    return not owner.closed and owner.generation == client.host_get_generation() and client.host_is_accepting()
      and vim.api.nvim_buf_is_valid(options.buffer)
  end
  -- Let independent view inputs supersede one another. A file body advances their shared
  -- document revision, so finish earlier inputs before loading it and later inputs afterward.
  local queued, active, loading_body = {}, 0, false
  local function serialized(pending)
    local params = pending.params
    return pending.exclusive or params.operation == "plan_body"
      or (params.input and walkthrough_action[params.input.action])
  end
  local send_waiting_requests
  local function send_request(pending)
    local params, receive = pending.params, pending.receive
    local captured = params.input
    if captured and (captured.action == "viewed" or captured.action == "unviewed" or visibility_action[captured.action]
        or walkthrough_action[captured.action])
      and pending.digest == owner.saved_source_digest and owner.replica.block[captured.block] then
      captured.revision = owner.replica.revision
    end
    active = active + 1
    local exclusive = serialized(pending)
    if exclusive then loading_body = true end
    local function complete(result, failure)
      if owner.closed or not vim.api.nvim_buf_is_valid(options.buffer) then return end
      if not alive() then receive(nil, "Plan host is unavailable. The local draft remains in its buffer.")
      else receive(result, failure) end
      active = active - 1
      if exclusive then loading_body = false end
      send_waiting_requests()
    end
    if not alive() then complete(nil) return end
    rpc.active.document(options.session_id, params, complete)
  end
  send_waiting_requests = function()
    while queued[1] and not loading_body and not owner.closed do
      if active > 0 and serialized(queued[1]) then return end
      send_request(table.remove(queued, 1))
    end
  end
  local function request(params, receive, exclusive)
    queued[#queued + 1] = { params = params, receive = receive, digest = owner.saved_source_digest, exclusive = exclusive }
    send_waiting_requests()
  end
  function owner.attached() return alive() and owner.ready == true end

  ---Reveal the saved review message after the archived document opens.
  ---@param target ForgePlanReviewJump
  function owner.reveal_feedback(target)
    if not owner.attached() then return end
    if target.thread_id and (target.reply_index ~= nil or not target.annotation_id) then
      local window = vim.api.nvim_get_current_win()
      local cursor = vim.api.nvim_win_get_cursor(window)
      cards.reveal(target.thread_id, target.reply_index ~= 0 and target.reply_index or nil, function()
        return owner.attached() and vim.api.nvim_get_current_win() == window
          and vim.api.nvim_win_get_buf(window) == options.buffer
          and vim.deep_equal(cursor, vim.api.nvim_win_get_cursor(window))
      end)
    elseif target.annotation_id and not comments.reveal(options.buffer, target.annotation_id) then
      if options.notice then options.notice("The plan comment is unavailable in this revision") end
    end
  end

  function owner.current_view(window)
    if window then return owner.views[window] end
    local current_window = vim.api.nvim_get_current_win()
    return owner.views[current_window] or owner.views[vim.fn.win_findbuf(options.buffer)[1]]
  end
  function owner.browse_flow()
    local view = owner.current_view()
    if not (diagrams and view) then return end
    local row = vim.api.nvim_win_get_cursor(view.window)[1] - 1
    local fold = require("forge.nodes").at(owner.replica, row, true)
    if fold then diagrams.open(fold.fold.id) end
  end
  function owner.has_view(window)
    local view = owner.views[window]
    return owner.attached() and view ~= nil and view.active
      and vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_buf(window) == options.buffer
  end
  local function input_view(captured)
    for window, view in pairs(owner.views) do
      if view.id == captured.view and owner.has_view(window) then return view end
    end
  end
  function owner.navigate(captured, fields)
    local view = input_view(captured)
    if not view then return end
    -- Keep the requested destination but take the departure point from the live view.
    view.cursor = vim.api.nvim_win_get_cursor(view.window)
    return require("forge.editor_actions").apply(owner.replica, view, vim.tbl_extend("force", {
      id = "plan:" .. captured.sequence, document = owner.document, revision = owner.replica.revision,
      view = view.id, sequence = view.sequence,
    }, fields))
  end
  ---@param captured ForgeDocumentInput
  ---@param capture string?
  function owner.highlight_symbol(captured, capture)
    if not capture or not input_view(captured) then return end
    local node = owner.replica.sequence.node[captured.block]
    if not node then return end
    local _, row = owner.replica.sequence:position(captured.block)
    for _, target in ipairs(node.entry.metadata.target or {}) do
      if target.id == captured.target then
        vim.api.nvim_buf_set_extmark(options.buffer, symbol_namespace, buffer.physical_row(owner.replica, row + target.range.start.row), buffer.physical_column(owner.replica, row + target.range.start.row, target.range.start.column), {
          end_row = buffer.physical_row(owner.replica, row + target.range["end"].row), end_col = buffer.physical_column(owner.replica, row + target.range["end"].row, target.range["end"].column),
          hl_group = capture, priority = 130,
        })
        return
      end
    end
  end
  local function sync_view_capture()
    for window, view in pairs(owner.views) do
      if vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_buf(window) == options.buffer then
        view.cursor = vim.api.nvim_win_get_cursor(window)
        view.changedtick = vim.api.nvim_buf_get_changedtick(options.buffer)
      end
    end
  end
  function owner.recovery()
    if not owner.ready then return nil, "Plan review is not ready" end
    local annotation = comments.capture(options.buffer)
    local anchored = {}
    for _, item in ipairs(annotation) do
      anchored[item.source.start_line], anchored[item.source.end_line] = true, true
    end
    local source_text, files = {}, {}
    for _, row in ipairs(owner.source or {}) do
      if row.source_line > 0 then
        local note = row.walkthrough_note
        source_text[row.source_line] = note and note.heading .. "\n" .. note.body or row.text
      end
      if anchored[row.source_line] then
        local file = row.walkthrough_file or row.block:match("^(plan:design:file:[^:]+)") or row.block:match("^(plan:tests:file:[^:]+)")
        if file then files[file] = true end
      end
    end
    return { annotation = annotation, files = files, saved_source_digest = owner.saved_source_digest,
      source_text = source_text, pending_operation = owner.pending_operation and vim.deepcopy(owner.pending_operation) }
  end
  ---Closes the review. A buffer with unsaved drafts stays attached so reopening the same revision
  ---recovers them, unless `drafts_recovered` says the caller already holds them from `recovery`.
  ---@param drafts_recovered? boolean
  function owner.close(drafts_recovered)
    if owner.closed then return true end
    if owner.saving or owner.submission_pending then return false end
    local view = owner.replica.block_view
    if view then
      local choices = file_fold_choices[plan_key] or {}
      for id, closed in pairs(view.choice) do
        if id:match("^plan:design:file:[^:]+$") or id:match("^plan:tests:file:[^:]+$")
          or vim.startswith(id, "plan:file-tree:") then
          choices[id] = closed
        end
      end
      for id, record in pairs(view.source.fold.record) do
        if not record.fold.closed and view.choice[id] == nil and id:match("^plan:design:file:[^:]+$") then
          choices[id] = false
        end
      end
      file_fold_choices[plan_key] = next(choices) and choices or nil
    end
    if not drafts_recovered and vim.api.nvim_buf_is_valid(options.buffer) and vim.bo[options.buffer].modified then return true end
    owner.closed = true
    diff_requests:close()
    cards.close()
    if diagrams then diagrams.close() end
    comments.detach(options.buffer)
    if owner.gutter_selection then owner.gutter_selection.close() end
    if owner.group then vim.api.nvim_del_augroup_by_id(owner.group) end
    for _, view in pairs(owner.views) do input.close(view) end
    buffer.close(owner.replica, { preserve_buffer = true })
    rpc.active.document(options.session_id, { operation = "plan_close", document = owner.document }, function(_, failure)
      if failure and options.notice then options.notice(failure) end
    end)
    return true
  end
  local send_edit
  local function wrapping()
    return { indent = true, options = "shift:0" }
  end
  ---@param operation table
  ---@param phase string
  ---@param fields? table
  local function trace_operation(operation, phase, fields)
    if not operation.trace_started then return end
    perf.event("harness", "ui.plan.edit", vim.tbl_extend("force", {
      operation_id = operation.params.operation_id, method = operation.method, phase = phase,
      session_id = options.session_id, document = owner.document, revision = owner.version,
      elapsed_ms = perf.elapsed_ms(operation.trace_started),
    }, fields or {}))
  end
  ---Put the composer's comment into captured feedback. An edit keeps its place, and one whose
  ---comment is gone stays out.
  ---@param capture ForgeDraftCommentCapture[]
  ---@param operation {feedback?: ForgeDraftComment, edit?: ForgeDraftCommentCapture}
  ---@return boolean included
  local function include_feedback(capture, operation)
    if operation.feedback then
      table.insert(capture, comments.capture_annotation(operation.feedback))
      return true
    end
    for index, item in ipairs(capture) do
      if operation.edit and item.id == operation.edit.id then
        capture[index] = operation.edit
        return true
      end
    end
    return false
  end
  local function enqueue_operation(operation)
    if owner.saving or owner.submission_pending or owner.completing then
      table.insert(owner.pending_operation, operation)
      trace_operation(operation, "queued", { queue_count = #owner.pending_operation })
    else send_edit(operation) end
  end
  send_edit = function(operation)
    trace_operation(operation, "request")
    local request_started = perf.now()
    local function complete(result, failure, detail)
      trace_operation(operation, "response", { duration_ms = perf.elapsed_ms(request_started),
        status = failure and "failed" or "completed" })
      owner.saving, owner.submission_pending = false, false
      if not failure and alive() then
        perf.trace("harness", "ui.plan.edit.comments_saved", {
          operation_id = operation.params and operation.params.operation_id, document = owner.document,
        }, function()
          if operation.feedback then comments.add(options.buffer, operation.feedback)
          elseif operation.edit then comments.edit(options.buffer, operation.edit) end
          for _, pending in ipairs(owner.pending_operation) do
            if pending.capture then include_feedback(pending.capture, operation) end
          end
          comments.saved(options.buffer, operation.capture)
        end)
      end
      owner.completing = true
      owner.active_edit_operation_id = operation.trace_started and operation.params.operation_id or nil
      local callback_started = perf.now()
      local received, callback_failure = pcall(function()
        if operation.receive then operation.receive(result, failure, detail)
        elseif failure and options.notice then options.notice(failure) end
      end)
      owner.active_edit_operation_id = nil
      trace_operation(operation, "callback", { duration_ms = perf.elapsed_ms(callback_started),
        status = received and "completed" or "failed" })
      trace_operation(operation, "complete", { status = not failure and received and "completed" or "failed" })
      owner.completing = false
      local pending = owner.pending_operation[1]
      if pending and alive() then
        table.remove(owner.pending_operation, 1)
        send_edit(pending)
      end
      if not received then error(callback_failure, 0) end
    end
    if operation.method then
      owner.submission_pending = true
      operation.send(options.session_id, operation.params, function(result, failure, detail)
        if owner.generation ~= client.host_get_generation() or not client.host_is_accepting() then
          complete(nil, "Plan host is unavailable. The local draft remains in its buffer.")
        else complete(result, failure, detail) end
      end)
    else
      if operation.feedback or operation.edit then
        if operation.source_digest ~= owner.saved_source_digest then
          complete(nil, "The reviewed plan revision changed. Reopen feedback on the current revision.")
          return
        end
        operation.capture = comments.capture(options.buffer)
        if not include_feedback(operation.capture, operation) then
          complete(nil, "This comment was deleted. Copy your edits into a new comment.")
          return
        end
      end
      owner.saving = true
      rpc.active.document(options.session_id, {
        operation = "plan_save_annotations", document = owner.document,
        saved_source_digest = owner.saved_source_digest, annotation = operation.capture }, function(result, failure)
        if owner.generation ~= client.host_get_generation() or not client.host_is_accepting() then
          complete(nil, "Plan host is unavailable. The local draft remains in its buffer.")
          return
        end
        complete(result, failure)
      end)
    end
  end
  function owner.submit(send, params, receive)
    local method = rpc.method_name(send)
    if not owner.attached() then receive(nil, "Plan review is not ready") return false end
    local trace_started = perf.now()
    params = vim.deepcopy(params or {})
    local edit = method == "session.active.plan.entity.rename" or method == "session.active.plan.test.delete" or method == "session.active.plan.check.update"
    if edit then params.operation_id = params.operation_id or ("plan-edit:" .. trace_started) end
    local capture = perf.trace("harness", "ui.plan.edit.capture", {
      operation_id = params.operation_id, method = method, document = owner.document,
    }, function() return comments.capture(options.buffer) end)
    local view = owner.current_view()
    local captured, failure = input.capture(owner.replica, view, method)
    if not captured then receive(nil, failure) return false end
    ---@cast captured ForgeDocumentInput
    params.review, params.draft_annotation, params.draft_source_digest = captured, capture, owner.saved_source_digest
    local operation = { send = send, method = method, params = params, capture = capture, receive = receive,
      trace_started = edit and trace_started or nil }
    if method == "session.active.plan.test.delete" then
      local previewed, settle = pcall(owner.preview_tests, params.tests, params.operation_id)
      if not previewed then receive(nil, tostring(settle)) return false end
      operation.receive = function(result, failure)
        local received, applied = pcall(receive, result, failure)
        settle(failure ~= nil or not received or applied ~= true)
        if not received then error(applied, 0) end
      end
    end
    trace_operation(operation, "captured", { count = #capture })
    enqueue_operation(operation)
    return true
  end
  local function save()
    if not owner.attached() then return end
    enqueue_operation({ capture = comments.capture(options.buffer) })
  end
  local publish_body
  local function attach_comment_editor(opened, source_document, mark_phase)
    owner.optimistic_source = nil
    if options.rebase and options.recovery then
      local dropped
      options.recovery, dropped = M.rebase_recovery(options.recovery, opened)
      options.rebase = nil
      if #dropped > 0 and options.notice then
        local lines = { "The plan was revised. These unsaved comments match no line of the new revision and were removed:" }
        for _, item in ipairs(dropped) do lines[#lines + 1] = "- " .. item.source.body end
        options.notice(table.concat(lines, "\n"))
      end
    end
    local recovered = options.recovery ~= nil
    local captured = options.recovery and options.recovery.annotation or opened.annotation or {}
    local baseline = {}
    for _, item in ipairs(opened.annotation or {}) do
      baseline[#baseline + 1] = { id = tostring(item.id), parent_id = item.parent_id,
        source = vim.deepcopy(item.source), attachments = vim.deepcopy(item.attachments) }
    end
    options.recovery = nil
    local annotation = {}
    for _, item in ipairs(captured) do
      annotation[#annotation + 1] = { id = item.id, source_line = item.source.start_line,
        end_source_line = item.source.end_line, body = item.source.body, parent_id = item.parent_id,
        diff = item.source.diff, thread_context = item.source.thread_context, review = item.source.review,
        attachments = vim.deepcopy(item.attachments) }
    end
    if not folded_thread then folded_thread = comments.folded_roots(annotation) end
    owner.comment_state = nil
    local source = assert(opened.source_row, "Plan review source rows are missing")
    owner.source = source
    source_document = source_document or buffer.fragment(opened.snapshot, true)
    local node_owner = owner.replica.block_view
    if not node_owner then
      node_owner = block_view.new(source_document)
      node_owner.choice = vim.tbl_extend("force", {}, file_fold_choices[plan_key] or {})
    end
    node_owner.source = source_document
    owner.replica.block_view = node_owner
    local function refresh_source_view(skip_render)
      buffer.prepare_source_view(owner.replica)
      local layout = require("forge.content_layout")
      for _, row in ipairs(source) do
        row.hidden = not block_view.contains(node_owner, row.block, row.position.row)
        if not row.hidden then
          row.display_indent = layout.leading_width(owner.replica.block[row.block], row.position.row)
        end
      end
      if not skip_render and owner.comment_state then comments.update(options.buffer, {}) end
      return true
    end
    owner.replica.refresh_source_view = function() return refresh_source_view(false) end
    refresh_source_view()
    if mark_phase then mark_phase("fold_layout_ms") end
    local source_message = {}
    local function layout_row(row)
      local anchored = (row.source_line or 0) > 0
      local note = row.walkthrough_note
      row.annotation_anchor = anchored and (note ~= nil or row.target ~= nil)
      row.omit_text = note ~= nil
      if note then
        source_message[row.source_line] = { id = row.block, source_line = row.source_line, end_source_line = row.source_line,
          body = note.body, heading = note.heading, readonly = true }
      end
      for _, conceal in ipairs(row.metadata and row.metadata.conceal or {}) do
        local first, last = conceal.range.start, conceal.range["end"]
        if conceal.line and row.position.row >= first.row
          and (row.position.row < last.row or row.position.row == last.row and last.column > 0) then
          row.omit_text = true
          break
        end
      end
    end
    for _, row in ipairs(source) do
      layout_row(row)
    end
    local namespace = vim.api.nvim_create_namespace("ForgePlanDraftSource" .. options.buffer)
    local function paint(_, _, layout)
      owner.source_generation = (owner.source_generation or 0) + 1
      owner.comment_layout = layout
      local count = 0
      for _, item in ipairs(annotation) do
        if not item.transient and not item.readonly then count = count + 1 end
      end
      if owner.change_request_count ~= count then
        owner.change_request_count = count
        if options.on_change_request_count then options.on_change_request_count() end
      end
      require("forge.shared.comment_highlights").source(options.buffer, namespace, owner.optimistic_source or source, layout)
      if owner.comment_state and options.configure_view then options.configure_view(owner.view, owner) end
      local display_source = owner.optimistic_source or source
      for _, record in ipairs(layout.source_record_list) do
        local row = display_source[record.source_index]
        if row.block:match("^plan:metadata:flows:%d+$") then
          for _, fold in ipairs(row.metadata and row.metadata.fold or {}) do
            if fold.id == row.block then
              local closed = owner.replica.block_view.choice[fold.id]
              if closed == nil then closed = fold.closed end
              vim.api.nvim_buf_set_extmark(options.buffer, namespace, record.row, 0, {
                virt_text = { { closed and "▸  " or "▾  ", "@markup.heading" } },
                virt_text_pos = "overlay", hl_mode = "combine", priority = 120,
              })
              break
            end
          end
        end
      end
      if not diagrams then
        for _, row in ipairs(display_source) do
          if vim.startswith(row.block, "plan:metadata:flows:") then
            diagrams = require("forge.views.plan_review.diagrams").attach(options.buffer, options.notice)
            break
          end
        end
      end
      if diagrams then diagrams.update(display_source, layout) end
    end
    owner.comment_state = nil
    owner.replica.materialized_prefix = true
    owner.replica.physical_row = nil
    if mark_phase then mark_phase("source_layout_ms") end
    owner.comment_state = comments.attach(options.buffer, options.window, annotation, {
      heading = "Feedback",
      source_provider = function() return owner.optimistic_source or source end, after_render = paint,
      source_message = source_message,
      baseline = recovered and baseline or nil,
      readonly = options.plan.historical_revision ~= nil,
      markdown = true,
      thread_fold_changed = cards.fold_changed,
      folded_thread = folded_thread,
    }, mark_phase)
    if mark_phase then mark_phase("source_paint_ms") end
    require("forge.draft_source").attach(owner.replica, owner.comment_state, function() return source end)
    local scope = { kind = "plan_review", session_id = options.session_id, plan = options.plan.id,
      revision = opened.saved_source_digest or owner.saved_source_digest }
    local placements = discussion_cards.placements()
    for _, row in ipairs(source) do
      if row.annotation_anchor then placements.insert(row.source_line, row.source_line, row) end
    end
    cards.attach(scope, owner.comment_state, function(anchor)
      local _, row = placements.resolve(anchor.source_line)
      if not row then return end
      if type(anchor.walkthrough) == "table" then
        if anchor.walkthrough.version ~= scope.revision
          or row.block ~= ("plan:walkthrough:%d"):format(anchor.walkthrough.step) then return end
        return row.source_line, source_message[row.source_line]
      end
      if not row.walkthrough_note then return row.source_line end
    end)
    -- A body patch has the same plan revision, feedback owners and composer.
    -- Retain them while replacing the source index and painting the new fold once.
    publish_body = function(result)
      local view = require("forge.buffer_view")
      local retained
      local _, rows, fragment, prepared = source_rows.apply(retained_source, result,
        function(candidate)
          retained = view.capture(owner.replica, function(id) return not candidate.retired[id] end)
        end)
      if not prepared then return { kind = "Applied" } end
      local replica = owner.replica
      replica.sequence, replica.block, replica.region_owner = fragment.sequence, fragment.block, fragment.region_owner
      replica.row_count = fragment.row_count
      source, owner.source = rows, rows
      placements = discussion_cards.placements()
      for _, row in ipairs(rows) do
        if row.annotation_anchor == nil then layout_row(row) end
        if row.annotation_anchor then placements.insert(row.source_line, row.source_line, row) end
      end
      refresh_source_view(true)
      cards.reposition()
      comments.update(options.buffer, {})
      buffer.apply_validated_source_patch(replica, fragment, prepared)
      view.restore(replica, retained)
      return { kind = "Applied", revision = replica.revision }
    end
    if mark_phase then mark_phase("answer_layout_ms") end
  end
  ---@param selected ForgePlanTestSelection[]
  ---@param operation_id string
  ---@return fun(rollback: boolean)
  function owner.preview_tests(selected, operation_id)
    local started = perf.now()
    local original = owner.source
    local preview = require("forge.views.plan_review.test_preview").render(original, selected)
    owner.optimistic_source = preview
    local settled = false
    local function settle(rollback)
      if settled then return end
      settled = true
      perf.event("harness", "ui.plan.tests_preview", { operation_id = operation_id, document = owner.document,
        phase = rollback and "rollback" or "committed", revision = owner.version, count = #selected })
      if owner.optimistic_source ~= preview then return end
      owner.optimistic_source = nil
      if rollback and owner.source == original and vim.api.nvim_buf_is_valid(options.buffer) then
        comments.update(options.buffer, {})
        sync_view_capture()
      end
    end
    local applied, failure = pcall(comments.update, options.buffer, {})
    if not applied then settle(true) error(failure, 0) end
    sync_view_capture()
    perf.event("harness", "ui.plan.tests_preview", { operation_id = operation_id, document = owner.document, phase = "apply",
      revision = owner.version, count = #selected, duration_ms = perf.elapsed_ms(started) })
    return settle
  end
  local changed_file_section = require("forge.change_selection").crossed("plan:section:changes:viewed")
  local function apply_document(opened, source, mark_phase)
    vim.api.nvim_buf_clear_namespace(options.buffer, symbol_namespace, 0, -1)
    if not source then
      local snapshot, rows, fragment = source_rows.apply(retained_source, opened)
      opened = vim.tbl_extend("force", opened, { snapshot = snapshot, source_row = rows })
      source = fragment
    end
    if mark_phase then mark_phase("snapshot_layout_ms") end
    local applied = buffer.apply_buffer_snapshot(owner.replica, opened.snapshot, function()
      comments.detach(options.buffer)
      owner.replica.locate, owner.replica.physical_row, owner.replica.physical_column = nil, nil, nil
      owner.replica.source_layout_row = nil
      owner.replica.prepare_source, owner.replica.decoration_location, owner.replica.fold_location = nil, nil, nil
      if mark_phase then mark_phase("source_reset_ms") end
      attach_comment_editor(opened, source, mark_phase)
    end, mark_phase, changed_file_section)
    if applied.kind == "Applied" then
      local options = wrapping()
      for _, view in pairs(owner.views) do input.set_wrapping(view, options) end
    end
    return applied
  end
  ---@param plan {id: string, review_digest: string, historical_revision?: integer}
  ---@param opened ForgePlanReviewUpdate
  ---@return boolean?, string?
  function owner.update(plan, opened)
    local update_started = perf.now()
    local operation_id = owner.active_edit_operation_id
    perf.event("harness", "ui.plan.edit.update", { operation_id = operation_id, document = owner.document, phase = "begin" })
    if not alive() then return nil, "Plan host is unavailable. The local draft remains in its buffer." end
    if type(opened) ~= "table" or type(opened.source_edit) ~= "table" then
      return nil, "Updated plan review is missing"
    end
    local valid, snapshot, rows, source = pcall(source_rows.apply, retained_source, opened)
    if not valid then return nil, tostring(snapshot) end
    opened = vim.tbl_extend("force", opened, { snapshot = snapshot, source_row = rows })
    local source_by_position, source_by_target, annotation_by_id, previous_by_line = {}, {}, {}, {}
    for _, row in ipairs(opened.source_row) do
      source_by_position[row.block .. ":" .. row.position.row] = row.source_line
      if type(row.target) == "string" then source_by_target[row.target] = row.source_line end
    end
    for _, annotation in ipairs(opened.annotation or {}) do annotation_by_id[tostring(annotation.id)] = annotation.source end
    for _, row in ipairs(owner.source) do previous_by_line[row.source_line] = row end
    local function relocated(row)
      return row and (source_by_position[row.block .. ":" .. row.position.row] or source_by_target[row.target])
    end
    local function reanchor(annotation)
      local retained = {}
      for _, item in ipairs(annotation) do
        local first, last = previous_by_line[item.source.start_line], previous_by_line[item.source.end_line]
        local saved = annotation_by_id[tostring(item.id)]
        local start_line = relocated(first) or saved and saved.start_line
        local end_line = relocated(last) or saved and saved.end_line
        if start_line and end_line then
          item = vim.deepcopy(item)
          item.source.start_line, item.source.end_line = start_line, end_line
          retained[#retained + 1] = item
        end
      end
      return retained
    end
    if vim.bo[options.buffer].modified then
      options.recovery = { annotation = reanchor(comments.capture(options.buffer)) }
    end
    local applied = perf.trace("harness", "ui.plan.edit.apply_document", {
      operation_id = operation_id, document = owner.document, count = #source,
    }, function() return apply_document(opened, source) end)
    if applied.kind ~= "Applied" then options.recovery = nil return nil, applied.reason or applied.kind end
    options.plan = plan
    update_view_state(opened)
    owner.saved_source_digest, owner.version = opened.saved_source_digest, opened.version
    owner.checks = opened.checks or {}
    sync_view_capture()
    local retained = {}
    for _, pending in ipairs(owner.pending_operation) do
      if pending.capture then pending.capture = reanchor(pending.capture) end
      if pending.method then
        local captured, failure = input.capture(owner.replica, owner.current_view(), pending.method)
        if not captured then
          if pending.receive then pending.receive(nil, failure) end
        else
          pending.params.review, pending.params.draft_annotation = captured, pending.capture
          pending.params.draft_source_digest = owner.saved_source_digest
          pending.params.expected_version = owner.version
          retained[#retained + 1] = pending
        end
      else
        retained[#retained + 1] = pending
      end
    end
    owner.pending_operation = retained
    perf.event("harness", "ui.plan.edit.update", { operation_id = operation_id, document = owner.document,
      phase = "end", elapsed_ms = perf.elapsed_ms(update_started), revision = owner.version })
    return true
  end
  owner.replica = buffer.open(owner.document, { buffer = options.buffer, filetype = "ForgePlan", generated = true, preserve_screen_row = true, source_layout = true,
    expected_changedtick = vim.api.nvim_buf_get_changedtick(options.buffer), notice = options.notice })
  owner.replica.layout_owns_row_marks = true
  local function demand_file(id, command)
    local digest = owner.saved_source_digest
    local pending = diff_requests:request(id, digest, command or "load")
    if not pending then return end
    request({ operation = "plan_body", document = owner.document, saved_source_digest = digest, file = id }, function(result, failure)
      if not diff_requests:finish(pending) or not alive() or owner.saved_source_digest ~= digest then return end
      if not failure and result and result.patch then
        local function publish()
          local ok, applied = pcall(publish_body, result)
          if not ok then return buffer.fail_apply(owner.replica, applied) end
          return applied
        end
        local applied = pending.explicit and diff_view.publish(pending, owner.replica.block_view, publish) or publish()
        if applied.kind ~= "Applied" then failure = applied.reason or applied.kind end
      end
      if failure and options.notice then options.notice(failure) end
    end)
  end
  owner.replica.node_action = function(id, expanded, _, command)
    if owner.replica.block[id .. ":hunk:deferred"] then
      demand_file(id, command or (expanded and "open" or "close"))
      return true
    end
    return buffer.set_expansion(owner.replica, id, expanded)
  end
  local function request_view(view, width, done)
    request({ operation = "plan_view", document = owner.document, view = view.id, width = width }, function(result, failure)
      if not failure and result and result.patch then
        local refreshed = vim.tbl_extend("keep", result, { version = owner.version, public_only = owner.public_only,
          saved_source_digest = owner.saved_source_digest, checks = owner.checks })
        local applied, problem = owner.update(options.plan, refreshed)
        if not applied then failure = problem end
      end
      if failure and options.notice then options.notice(failure) end
      if done then done(failure) end
    end, done ~= nil)
  end
  local function open_view(window)
    local columns = require("forge.window_presentation").capture(window)
    columns.number, columns.relativenumber, columns.statuscolumn = false, false, ""
    local view = input.open(owner.replica, window, { columns = columns, virtualedit = "", conceal = { level = 3, cursor = "nvic" },
      wrapping = wrapping() })
    owner.views[window] = view
    if owner.ready and alive() then
      request_view(view, require("forge.width").capture(window))
    end
    return view
  end
  owner.view = open_view(options.window)
  owner.source_width = require("forge.width").capture(options.window)
  local resizing = false
  local function resize()
    local view = owner.view
    if not owner.attached() or resizing or not vim.api.nvim_win_is_valid(view.window)
      or vim.api.nvim_win_get_buf(view.window) ~= options.buffer then return end
    local width = require("forge.width").capture(view.window)
    if vim.deep_equal(width, owner.source_width) then return end
    resizing = true
    request_view(view, width, function(failure)
      resizing = false
      if failure then return end
      owner.source_width = width
      resize()
    end)
  end
  local started = perf.now()
  -- Drafts rebased onto a new revision were written against another saved source, so only a
  -- same-revision recovery asks the host to confirm the saved source digest.
  local recovered_digest = options.recovery and not options.rebase and options.recovery.saved_source_digest or nil
  local expanded_files = vim.tbl_extend("force", {}, options.rebase and options.recovery and options.recovery.files or {})
  for id, closed in pairs(file_fold_choices[plan_key] or {}) do
    if not closed then expanded_files[id] = true end
  end
  request({ operation = "plan_open", document = owner.document, view = owner.view.id,
    expanded_files = vim.tbl_keys(expanded_files),
    plan_id = options.plan.id, digest = options.plan.review_digest, revision = options.plan.historical_revision,
    saved_source_digest = recovered_digest,
    width = owner.source_width }, function(opened, failure)
    local received = perf.now()
    local response_ms = perf.elapsed_ms(started, received)
    perf.event("harness", "plan.review.open_response", { document = owner.document, session_id = options.session_id,
      elapsed_ms = response_ms, status = failure and "error" or "ok" })
    if failure then callback(nil, failure) return end
    if options.rebase and options.recovery and options.recovery.pending_operation
      and #options.recovery.pending_operation > 0 then
      -- Queued edits name the replaced revision, so the new revision cannot run them.
      options.recovery.pending_operation = nil
      if options.notice then options.notice("The plan was revised before queued review edits ran; repeat them on the new revision") end
    end
    if options.recovery_provider then
      local recovered, recovery_failure = options.recovery_provider()
      if not recovered then callback(nil, recovery_failure) return end
      if recovered.saved_source_digest ~= opened.saved_source_digest then
        callback(nil, "Plan source changed while recovering the draft") return
      end
      options.recovery = recovered
      owner.replica.expected_changedtick = vim.api.nvim_buf_get_changedtick(options.buffer)
    end
    local pending = options.recovery and options.recovery.pending_operation
    local render_started = perf.now()
    local phases, previous = {
      open_setup_ms = perf.elapsed_ms(open_started, started),
      response_setup_ms = perf.elapsed_ms(received, render_started),
    }, render_started
    local function mark_phase(field)
      local now = perf.now()
      phases[field] = perf.elapsed_ms(previous, now)
      previous = now
    end
    local adopted = apply_document(opened, nil, mark_phase)
    mark_phase("view_restore_ms")
    local render_ms = perf.elapsed_ms(render_started)
    if adopted.kind ~= "Applied" then callback(nil, adopted.kind) return end
    update_view_state(opened)
    owner.saved_source_digest, owner.version = opened.saved_source_digest, opened.version
    owner.checks = opened.checks or {}
    owner.ready = true
    if options.configure_view then options.configure_view(owner.view, owner) end
    vim.bo[options.buffer].buftype = "acwrite"
    if options.plan.historical_revision then vim.bo[options.buffer].modifiable = false end
    owner.gutter_selection = require("forge.document_selection").attach_selection(owner.replica, { normalize = true })
    owner.group = vim.api.nvim_create_augroup("ForgePlanDocument" .. options.buffer, { clear = true })
    vim.api.nvim_create_autocmd("BufWriteCmd", { group = owner.group, buffer = options.buffer, callback = function() save() end })
    vim.api.nvim_create_autocmd("BufWinEnter", { group = owner.group, buffer = options.buffer, callback = function()
      local window = vim.api.nvim_get_current_win()
      if not owner.views[window] then open_view(window) end
      resize()
    end })
    vim.api.nvim_create_autocmd({ "WinResized", "VimResized" }, { group = owner.group, callback = resize })
    resize()
    callback(owner)
    mark_phase("commands_ms")
    local timing = vim.tbl_extend("force", phases, { buf = options.buffer, retained_buffer = options.retained_buffer == true,
      document = owner.document, session_id = options.session_id, rows = #owner.source,
      elapsed_ms = perf.elapsed_ms(open_started), response_ms = response_ms, render_ms = render_ms })
    if perf.enabled("harness") then perf.event("harness", "plan.review.open_ready", timing)
    else perf.diagnostic("plan.review.open_ready", timing) end
    for _, operation in ipairs(pending or {}) do
      if operation.method then
        local captured = operation.params.review
        captured.document, captured.revision, captured.view = owner.document, owner.replica.revision, owner.view.id
        owner.view.sequence = owner.view.sequence + 1
        captured.sequence = owner.view.sequence
      end
      enqueue_operation(operation)
    end
  end)
  function owner.refresh_views()
    for window, view in pairs(owner.views) do
      if not vim.api.nvim_win_is_valid(window) or vim.api.nvim_win_get_buf(window) ~= options.buffer then
        input.close(view)
        owner.views[window] = nil
      end
    end
    for _, window in ipairs(vim.fn.win_findbuf(options.buffer)) do
      if not owner.views[window] then open_view(window) end
    end
  end
  ---@param result table
  ---@param captured ForgeDocumentInput
  ---@param view table?
  ---@return ForgeDocumentInput?, string?
  local function apply_action_update(result, captured, view)
    if result.patch then
      -- The same canonical lines own the drafts after a presentation-only patch, including
      -- comments typed while a file move was in flight.
      if vim.bo[options.buffer].modified then
        options.recovery = { annotation = comments.capture(options.buffer) }
      end
      local applied = apply_document(result)
      if applied.kind ~= "Applied" then options.recovery = nil return nil, applied.kind end
      captured = vim.tbl_extend("force", captured, { revision = owner.replica.revision })
    end
    if view and view.id == captured.view then
      local blocks = owner.replica.block_view
      local function reveal(target)
        if type(target) ~= "table" then return false end
        local node = blocks.source.sequence.node[target.block]
        return node and target.position.row < node.entry.row_count
          and block_view.reveal(blocks, target.block, target.position.row)
      end
      local jumped = reveal(result.jump)
      if reveal(result.reveal) or jumped then
        owner.replica.refresh_source_view()
      end
      view.cursor = vim.api.nvim_win_get_cursor(view.window)
      view.changedtick = vim.api.nvim_buf_get_changedtick(options.buffer)
    end
    if type(result.demand_file) == "string" then demand_file(result.demand_file) end
    return captured
  end

  ---@param captured ForgeDocumentInput
  ---@param source ForgeWorkspaceDefinition
  ---@param target ForgeDefinitionLocation
  ---@param receive fun(result: table?, failure: string?, captured: table)
  function owner.definition(captured, source, target, receive)
    if not input_view(captured) then return end
    if vim.bo[options.buffer].modified then
      if options.notice then options.notice("Save plan annotations before jumping to a definition") end
      return
    end
    request({ operation = "plan_definition", input = captured, source = source, target = target }, function(result, failure)
      local view = input_view(captured)
      if not view then return end
      if not failure then
        local applied, apply_error = apply_action_update(result, captured, view)
        if not applied then receive(nil, apply_error, captured) return end
        captured = applied
      end
      receive(result, failure, captured)
    end)
  end

  function owner.expand_gap(action)
    local function resolve(id)
      if not owner.attached() or owner.replica.applying then return end
      if id then
        local node = owner.replica.sequence.node[id]
        if node then return { id = id, metadata = node.entry.metadata }, 0 end
        return
      end
      local row = owner.comment_layout.line_meta_list[vim.api.nvim_win_get_cursor(0)[1]]
      if row and row.block and row.position and row.metadata then
        return { id = row.block, metadata = row.metadata }, row.position.row
      end
    end
    return diff_view.gap(options.buffer, action, resolve, function(gap, block, done)
      local function finish(result, failure)
        if failure and options.notice then options.notice(failure) end
        done(not failure and result ~= nil and type(result.patch) == "table")
      end
      if not owner.action(diff_view.gap_action(gap), finish, vim.api.nvim_get_current_win(), finish,
        { block = block.id, position = { row = 0, column = 0 } }) then done(false) end
    end)
  end

  ---Open the composer on the reviewer's own comment under the cursor.
  ---@return boolean opened
  function owner.edit_comment()
    local window = vim.api.nvim_get_current_win()
    local comment = owner.attached() and comments.editable_at_cursor(window)
    local target = comment and comments.input_target(options.buffer)
    if not comment or not target then return false end
    local source_digest = owner.saved_source_digest
    local edit = comments.capture_annotation(comment)
    require("forge.shared.comment_input").open(target, false, save, options.harness, {
      heading = "Plan feedback", source_caption = "Edit plan feedback", is_current = owner.attached,
      edit = { text = comment.body, attachments = comment.attachments or {} },
      confirm = function(draft, done)
        edit.source.body = draft.text
        edit.attachments = #draft.attachments > 0 and draft.attachments or nil
        enqueue_operation({ edit = edit, source_digest = source_digest, receive = function(_, failure) done(failure) end })
      end,
    })
    return true
  end

  ---Deliver navigation while the original view remains open. A settled callback receives
  ---every reply once, after any applicable document patch.
  ---@param action string
  ---@param receive fun(result: table?, failure: string?, captured: table?)
  ---@param window? integer
  ---@param settled? fun(result: table?, failure: string?)
  ---@param location? table Address of a retained control for repeated input.
  ---@return boolean requested
  function owner.action(action, receive, window, settled, location)
    if not owner.attached() then return false end
    if action == "comment" or action == "question" then
      local captured, thread_context, review, diff_anchor, diff_range
      local target = comments.input_target(options.buffer, function(annotation)
        annotation.diff = captured
        annotation.thread_context = thread_context
        annotation.review = review
        return true
      end, action == "question")
      if not target then return false end
      local visual = vim.fn.mode():match("^[vV\22]") ~= nil
      local first, last, fragments, discussion = diff_selection.region(target.window, visual)
      if target.parent then
        if target.parent.diff then
          captured = vim.deepcopy(target.parent.diff)
          captured.quote = discussion and table.concat(discussion, "\n") or nil
        end
      elseif first and last then
        local _
        captured, _, diff_anchor, diff_range = diff_selection.capture(first, last, fragments, function(index)
          local row = owner.comment_layout.line_meta_list[index + 1]
          if not row or not row.metadata or type(row.metadata.source_anchor) ~= "table" then return end
          local before, after = diff_selection.coordinates(row.metadata, row.position.row)
          local path = row.metadata.source_anchor.owner
          local scope = row.metadata.change_scope
          local marker
          -- A removed pseudocode statement can live on the new side. Use the displayed sign.
          for _, gutter in ipairs(row.metadata.gutter or {}) do
            if gutter.position.row == row.position.row then
              for _, chunk in ipairs(gutter.chunk) do
                if chunk.text == "+" or chunk.text == "-" or chunk.text == "~" then marker = chunk.text break end
                if chunk.capture == "ForgeContextLineNr" and chunk.text == " " then marker = " " end
              end
            end
          end
          return { file = type(scope) == "table" and scope.file or path, path = path,
            comparison = options.plan.state == "execution_report"
              and ("deviations from plan revision " .. owner.version) or ("plan revision " .. owner.version),
            text = row.text,
            before = before, after = after, marker = marker }
        end)
      end
      local card = cards.find(target.parent)
      local source_lines, note, step, source_row, diff_path = {}, nil, nil, nil, nil
      for index, row in ipairs(owner.source or {}) do
        if diff_anchor and row.block == diff_anchor.file then diff_path = row.file_path end
        if row.source_line >= target.first and row.source_line <= target.last and row.annotation_anchor then
          source_row = source_row or row
          if row.walkthrough_note then
            source_row = row
            note = row.walkthrough_note
            step = tonumber(row.block:match("^plan:walkthrough:(%d+)$"))
            local declaration = owner.source[index - 1]
            if declaration then source_lines[#source_lines + 1] = declaration.text end
          else
            source_lines[#source_lines + 1] = row.text
          end
        end
      end
      local popup = require("forge.shared.comment_input")
      if action == "question" then
        local store_scope = { kind = "plan_review", session_id = options.session_id, plan = options.plan.id,
          revision = owner.saved_source_digest }
        local discussion_thread = card and card.discussion
        if card and not discussion_thread then
          local opening = card.thread.entries[1]
          if not opening then receive(nil, "The discussion has no opening input.") return true end
          discussion_thread = discussions.capture({
            scope = card.thread.source_scope, anchor = card.thread.anchor, label = "Plan " .. options.plan.id,
          }, options.session_id, { fork_session_id = opening.session_id, origin_session_id = options.session_id,
            opening_input_id = opening.input_id, source_anchor = card.thread.anchor })
        end
        if not discussion_thread then
          local digest = owner.saved_source_digest
          local context = captured and table.concat(captured.excerpt, "\n") or table.concat(source_lines, "\n")
          if note then context = note.body .. "\n\n" .. context end
          local block = source_row and source_row.block or ""
          local path = diff_path or (diff_anchor and diff_anchor.path) or (source_row and source_row.file_path)
          local section = block:match("^plan:metadata:([^:]+)") or block:match("^plan:section:([^:]+)")
          if section == "flows" then section = "flow" end
          local session_name = path and ("plan-diff@" .. diff_selection.label(path, diff_range))
            or ("plan" .. (section and "@" .. section or "") .. diff_selection.line_suffix({ target.first, target.last }))
          discussion_thread = discussions.capture({
            scope = { kind = "plan_review", plan = options.plan.id, revision = digest },
            anchor = { kind = "plan_review", source_line = target.first, line_range = { target.first, target.last },
              walkthrough = step and { version = digest, step = step } or nil },
            label = captured and captured.caption or note and note.heading or "Plan " .. options.plan.id,
            session_name = session_name,
            context = context,
          }, options.session_id)
        end
        local thread_id = card and card.thread.thread_id or require("forge.command").identity()
        popup.open(target, true, function() end, options.harness, {
          discussion = discussion_thread,
          source_caption = discussion_thread.source.label,
          discussion_quote = target.parent and discussion or nil,
          is_current = owner.attached,
          discussion_sent = function(sent, input_id, done)
            local source = discussion_thread.source
            review_threads.record(store_scope, thread_id, source.scope, source.anchor, {
              session_id = discussion_thread.link.fork_session_id, input_id = input_id, prompt = sent.text,
            }, function(thread, failure)
              if failure or not thread then
                done(failure or "Forge did not confirm the review thread.")
                return
              end
              local annotation = cards.add(store_scope, thread, discussion_thread)
              if annotation then target.follow(annotation) comments.redraw(owner.comment_state) end
              done()
            end)
          end,
        })
      else
        local source_digest = owner.saved_source_digest
        popup.open(target, false, save, options.harness, {
          heading = "Plan feedback",
          source_caption = captured and ("Plan feedback · " .. captured.caption) or "Plan feedback",
          is_current = owner.attached,
          confirm = function(draft, done)
            local function retain(context, failure, discussion_review)
              if failure then done(failure) return end
              thread_context = context
              review = discussion_review
              local feedback = target.prepare_annotation(draft.text, nil, nil, draft.attachments)
              if not feedback then done("The feedback source is unavailable.") return end
              enqueue_operation({ feedback = feedback, source_digest = source_digest,
                receive = function(_, failure) done(failure) end })
            end
            if card then
              discussion_cards.context(card, target.reply_index, retain)
            else
              retain(note and ("Walkthrough\n" .. note.body) or nil)
            end
          end,
        })
      end
      receive({}, nil)
      return true
    end
    if action == "delete" then
      if not cards.archive_at_cursor(window or vim.api.nvim_get_current_win()) and not options.plan.historical_revision then
        comments.delete_at_cursor(options.buffer)
      end
      receive({}, nil)
      return true
    end
    if owner.optimistic_source then
      if options.notice then options.notice("Wait for the planned test deletion to finish") end
      return false
    end
    if (location or visibility_action[action] or action == "toggle_declaration" or action == "jump_entity" or action == "open" or action:find("jump_symbol:", 1, true) == 1 or action:find("reveal_reference:", 1, true) == 1) and vim.bo[options.buffer].modified then
      if options.notice then options.notice("Save plan annotations before changing the source view") end
      return false
    end
    local view = owner.current_view(window)
    if not view then receive(nil, "Plan review window is no longer available") return false end
    local selected_blocks
    if (action == "viewed" or action == "unviewed") and vim.fn.mode():match("^[vV\22]") then
      selected_blocks = require("forge.change_selection").review(owner.replica, view.window, true)
      if #selected_blocks == 0 then return false end
    end
    local captured, failure = input.capture(owner.replica, view, action, location)
    if not captured then receive(nil, failure) return false end
    local preview_started = action == "rename_entity" and perf.now() or nil
    if preview_started then perf.event("harness", "ui.plan.rename_preview", {
      phase = "request", document = owner.document, revision = owner.version, session_id = options.session_id,
    }) end
    request({ operation = "plan_action", input = captured, selected_blocks = selected_blocks }, function(result, error)
      ---@cast captured ForgeDocumentInput
      if preview_started then perf.event("harness", "ui.plan.rename_preview", {
        phase = "response", document = owner.document, revision = owner.version, session_id = options.session_id,
        duration_ms = perf.elapsed_ms(preview_started), status = error and "failed" or "completed",
        count = result and result.rename and #result.rename.preview or 0,
      }) end
      local navigation = walkthrough_action[action] or action == "open" or action == "jump_entity"
        or action == "references" or action == "rename_entity" or action:match("^jump_symbol:")
        or action:match("^reveal_reference:")
      local current = input_view(captured) and (navigation or (captured.revision == owner.replica.revision
        and view.sequence == captured.sequence and view.changedtick == vim.api.nvim_buf_get_changedtick(options.buffer)
        and vim.deep_equal(vim.api.nvim_win_get_cursor(view.window), view.cursor)))
      -- Apply compatible document patches even when the originating view has closed.
      local patched = not error and result.patch
      if not error and not patched then update_view_state(result) end
      if (patched or current and not error and type(result.jump) == "table") and alive()
        and captured.document == owner.document and (not patched or result.patch.base == owner.replica.revision) then
        if current and action == "toggle_declaration" then
          local node = owner.replica.sequence.node[captured.block]
          local collapse = node and node.entry.metadata.collapse and node.entry.metadata.collapse[1]
          if collapse then
            result.viewport = require("forge.buffer_view").capture_viewport(owner.replica,
              view.window, collapse.opening)
          end
        end
        local applied, apply_error = apply_action_update(result, captured, current and view or nil)
        if not applied then
          if settled then settled(nil, apply_error) elseif current then receive(nil, apply_error, captured) end
          return
        end
        captured = applied
        update_view_state(result)
      end
      if settled then settled(result, error) return end
      if current then receive(result, error, captured) end
    end)
    return true
  end
  ---@return {file: string, name: string}[]?, string?, table<string, boolean>?
  function owner.selected_tests()
    if not owner.attached() then return nil, "Plan review is not ready" end
    local view = owner.current_view()
    if not view then return nil, "Plan review window is no longer available" end
    local mode = vim.fn.mode(1)
    if mode ~= "v" and mode ~= "V" and mode ~= "\22" then return nil, "Select the planned tests first" end
    local first, last = require("forge.document_selection").visual_row_range(view.window)
    local selected, seen, checks = {}, {}, {}
    for row = first, last do
      local metadata = owner.comment_layout.line_meta_list[row + 1]
      local test = metadata and metadata.test
      local check = metadata and metadata.check
      if type(check) == "string" then checks[check] = true end
      if type(test) == "table" then
        local identity = vim.json.encode({ test.file, test.name })
        if not seen[identity] then selected[#selected + 1] = vim.deepcopy(test) seen[identity] = true end
      end
    end
    vim.cmd("normal! " .. string.char(27))
    if #selected == 0 and not next(checks) then return nil, "The selection contains no planned tests or checks" end
    return selected, nil, checks
  end
  return owner
end

---Moves unsaved drafts written against an earlier revision onto a newly opened one.
---
---A draft the host already holds takes the host's re-anchored lines. Any other draft moves to the
---new line whose text equals its old line's text, choosing the occurrence nearest its old position;
---its end keeps the same distance from its start when that line still has the same text, and
---otherwise moves to the nearest line with the old end's text. A draft with no such line is
---returned in `dropped` so the caller can report its text, and so are replies whose parent moved
---nowhere.
---@param recovery {annotation: table[], source_text?: table<integer, string>}
---@param opened {source_row: table[], annotation?: table[]}
---@return table recovery
---@return table[] dropped
function M.rebase_recovery(recovery, opened)
  local line_by_text = {}
  local text_by_line = {}
  for _, row in ipairs(opened.source_row) do
    if row.source_line > 0 and (row.walkthrough_note or row.target ~= nil) then
      local note = row.walkthrough_note
      local text = note and note.heading .. "\n" .. note.body or row.text
      line_by_text[text] = line_by_text[text] or {}
      table.insert(line_by_text[text], row.source_line)
      text_by_line[row.source_line] = text
    end
  end
  local function nearest(text, line)
    local best
    for _, candidate in ipairs(text and line_by_text[text] or {}) do
      if not best or math.abs(candidate - line) < math.abs(best - line) then best = candidate end
    end
    return best
  end
  local saved = {}
  for _, item in ipairs(opened.annotation or {}) do saved[tostring(item.id)] = item.source end
  local old_text = recovery.source_text or {}
  local retained, dropped, placed = {}, {}, {}
  for _, item in ipairs(recovery.annotation or {}) do
    local source = saved[tostring(item.id)]
    local start_line, end_line
    if source then
      start_line, end_line = source.start_line, source.end_line
    else
      start_line = nearest(old_text[item.source.start_line], item.source.start_line)
      if start_line then
        local shifted = start_line + item.source.end_line - item.source.start_line
        end_line = text_by_line[shifted] == old_text[item.source.end_line] and shifted
          or nearest(old_text[item.source.end_line], shifted)
      end
    end
    local parent_placed = item.parent_id == nil or placed[tostring(item.parent_id)]
    if start_line and end_line and parent_placed then
      item = vim.deepcopy(item)
      item.source.start_line, item.source.end_line = math.min(start_line, end_line), math.max(start_line, end_line)
      retained[#retained + 1] = item
      placed[tostring(item.id)] = true
    else
      dropped[#dropped + 1] = item
    end
  end
  return vim.tbl_extend("force", recovery, { annotation = retained }), dropped
end

return M
