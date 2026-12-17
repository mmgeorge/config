local rpc = require("forge.rpc")
local M = {}
local buffer = require("forge.status_render")
local buffer_uri = require("forge.infra.buffer_uri")
local input = require("forge.input")
local history = require("forge.status_history")
local replacement = require("forge.views.status.replacement")
local position = require("forge.views.status.position")
local calls = require("forge.views.status.call_diff")
local stashes = require("forge.views.status.stashes")
local perf = require("forge.infra.perf")
local next_document = 0
local runner_for_test
local host_unavailable_message = "Forge host stopped or restarted; refresh or reopen this document"

---@param state ForgeNativeStatus
---@return string workspace
local function status_workspace(state)
  local context = state.replica.inventory and state.replica.inventory.context
  return type(context) == "table" and context.workspace
    or state.replica.workspace or state.replica.display_cwd or vim.fn.getcwd()
end

---@class ForgeStatusSourceLine
---@field filename string
---@field line integer Zero-based worktree line.
---@field screen_row integer One-based terminal row, or zero when not visible.

---@class ForgeNativeStatusOptions
---@field workspace? string
---@field window? integer
---@field started_at? integer Monotonic command-entry time in nanoseconds.
---@field keymaps? table<string, string|false>
---@field filetype? string
---@field name? string
---@field bind? boolean
---@field initial_position? boolean Start at the first change heading when opening a new tab.
---@field filename? string
---@field comparison? {reference: string, worktree: boolean, path?: string}
---@field handler? table<string, function>
---@field before_open? fun(start: fun())
---@field on_ready? fun(state: ForgeNativeStatus)
---@field on_error? fun(failure: string)
---@field open_commit? function
---@field open_pr? function
---@field open_about? function
---@field edit_issues? function

---@class ForgeStatusView: ForgeInputView

---@class ForgeStatusNavigation
---@field window integer
---@field forward boolean
---@field block string
---@field position {row: integer, column: integer}
---@field sequence? integer

---@class ForgeNativeStatus
---@field document string
---@field replica table
---@field view table<integer, ForgeStatusView>
---@field active boolean
---@field pending boolean
---@field pending_file? table<integer, ForgeFileReservation> Outstanding file moves.
---@field move_input? table<string, table> File command context awaiting an accepted Status update.
---@field extraction_jump? { window: integer, location: table, destination: ForgeGithubBlockAnchor, cursor: integer[] }
---@field pending_expansion? table<integer|string, integer>
---@field replacement? table
---@field deferred_updates? table[]
---@field scheduled boolean
---@field done table<integer|string, boolean>
---@field recovering? boolean
---@field body_started? table<integer, integer>
---@field width_owner? integer
---@field host_generation? integer
---@field group integer
---@field request_queue? function[]
---@field request_active? string|false
---@field refresh_body_active? boolean
---@field opening_failed? boolean Initial request failed before a usable snapshot arrived.
---@field stashes? ForgeStatusStashController
---@field finish_open? fun(failure?: string) Completes startup timing on ready, failure, or close.
---@field fold_open? {window: table<integer, boolean>, command: string}
---@field navigation? ForgeStatusNavigation
---@field commands? {close: fun(), refresh: fun()}
---@field diff_pending? table<string, boolean>
---@field diff_window? integer
---@field diff_active? boolean
---@field diff_update? table[]
---@field source_pending? table<string, boolean>
---@field native_context? boolean
---@field context? table
---@field ready? boolean
---@field refresh_epoch? integer
---@field refresh_active? boolean
---@field worktree_changed? boolean
---@field refresh_recover? boolean
---@field refresh_callback? table<integer, fun(success: boolean, failure?: string)>
---@field unsubscribe_document? fun()
---@field applied_operation? table<integer, integer>
---@field awaiting_visible? table<integer, fun(at: integer)>
---@field diff_questions? ForgeStatusDiffQuestions
---@field count_pending? boolean Whether a cursor-driven count read is in flight.
---@field filter_pass? {revision:integer, filters:ForgeRepoFileFilters, options:table, excluded:table<string, boolean>, done:boolean}

---@param message string
local function notice(message)
  vim.notify(message, vim.log.levels.ERROR, { title = "Forge status" })
end

local function host_current(state)
  if runner_for_test or not state.host_generation then return true end
  local client = require("forge.client")
  return state.host_generation == client.host_get_generation() and client.host_is_accepting()
end

-- Refreshing while a write owns the index can return no delta. Keep the
-- notification until settlement publishes the last pending operation.
local function flush_worktree(state)
  if not state.worktree_changed or not state.active or not state.ready
    or state.request_active or state.refresh_active or state.replacement
    or not host_current(state) or next(state.replica.inventory.pending or {}) then return false end
  if vim.fn.bufwinid(state.replica.buffer) == -1 then return false end
  state.worktree_changed = false
  M.refresh(state)
  return true
end

-- Independent display reads may finish after a refresh or a newer selection.
-- Their owners check the reply against the committed document before publication.
local function read_document(params, receive)
  if runner_for_test then runner_for_test(rpc.method_name(rpc.repository_status_document), params, receive)
  else rpc.repository_status_document(params, receive) end
end

local function current_comparison(state)
  return state.active and host_current(state) and not state.refresh_active
    and state.replica.status == "Applied" and not state.replica.applying
    and vim.api.nvim_buf_is_valid(state.replica.buffer)
    and vim.api.nvim_buf_get_changedtick(state.replica.buffer) == state.replica.changedtick
end

local function accepted_visible(state, operation)
  local now = vim.uv.hrtime()
  local finish = state.awaiting_visible and state.awaiting_visible[operation]
  if finish then finish(now) return end
  state.applied_operation = state.applied_operation or {}
  state.applied_operation[operation] = now
end

---@param state ForgeNativeStatus
---@param params table
---@param callback fun(result: table?, failure: string?)
---@param operation? function
---@param prepare? fun() Refresh read-only target metadata after earlier queued requests finish.
local function request(state, params, callback, operation, prepare)
  local send = operation or rpc.repository_status_document
  local method = rpc.method_name(send)
  local queued_at = vim.uv.hrtime()
  state.request_queue = state.request_queue or {}
  local function start()
    local request_started = vim.uv.hrtime()
    require("forge.startup_log").write("status.request", { document = state.document, method = method, operation = params.operation,
      queue_wait_us = math.floor((request_started - queued_at) / 1000) })
    local parallel_body = params.operation == "demand" and state.request_active == "refresh"
    if parallel_body then state.refresh_body_active = true else state.request_active = params.operation or method end
    local delivered = false
    local function receive(result, failure)
      if delivered then return end
      delivered = true
      local received_at = vim.uv.hrtime()
      require("forge.startup_log").write("status.response", { document = state.document, operation = params.operation,
        error = failure, elapsed_ms = math.floor((vim.uv.hrtime() - request_started) / 1e6) })
      if result and not failure and not runner_for_test and not state.host_generation then
        state.host_generation = require("forge.client").host_get_generation()
      end
      vim.schedule(function()
        local callback_started = vim.uv.hrtime()
        require("forge.startup_log").write("status.callback", { document = state.document, operation = params.operation,
          queue_wait_us = math.floor((vim.uv.hrtime() - received_at) / 1000) })
        if not host_current(state) then
          result = nil
          failure = params.operation ~= "close" and host_unavailable_message or nil
        end
        if state.active or params.operation == "close" or params.operation == "expand_gap" then callback(result, failure) end
        if parallel_body then
          state.refresh_body_active = false
          if state.request_active == "refresh" then
            M.demand(state)
            return
          end
        elseif state.refresh_body_active then
          state.request_active = "demand"
          return
        end
        state.request_active = false
        local next_request = table.remove(state.request_queue, 1)
        if next_request then next_request()
        elseif state.active then
          if not flush_worktree(state) and not M.flush_diff_controls(state) then
            if state.navigation then M.navigate_step(state) else M.demand(state) end
          end
        end
        if params.operation == "open" or params.operation == "comparison" or params.operation == "local" then
          require("forge.startup_log").write("status.callback.finished", { document = state.document, operation = params.operation,
            elapsed_us = math.floor((vim.uv.hrtime() - callback_started) / 1000) })
        end
      end)
    end
    if not host_current(state) then receive(nil) return end
    local ok, failure = pcall(function()
      if prepare then prepare() end
      if runner_for_test then runner_for_test(method, params, receive)
      else send(params, receive, function(progress)
        require("forge.startup_log").write("status.native.timing", {
          document = state.document, operation = params.operation, timing = progress,
        })
      end) end
    end)
    if not ok then receive(nil, tostring(failure)) end
  end
  if state.request_active and not (state.request_active == "refresh" and params.operation == "demand"
    and not state.refresh_body_active and #state.request_queue == 0) then
    if #state.request_queue >= 64 and params.operation ~= "close" then
      vim.schedule(function() if state.active then callback(nil, "Status request admission is full") end end)
    else state.request_queue[#state.request_queue + 1] = start end
  else start() end
end

-- Capture only demand results that could be invalidated by this transaction.
-- A full recovery visits the demanded subset, not the repository inventory.
local function demand_generations(state, updates)
  local generations = {}
  local function capture(key)
    if state.done[key] ~= nil then
      local model = state.replica.file[key]
      generations[key] = model and model.record.generation or false
    end
  end
  if updates then
    for _, update in ipairs(updates) do
      local owner = history.owner(state.replica, update.document)
      for _, file in ipairs(update.delta.file or {}) do capture(owner and history.file_key(owner, file.id) or file.id) end
      for _, id in ipairs(update.delta.removed or {}) do capture(owner and history.file_key(owner, id) or id) end
    end
  else
    for key in pairs(state.done) do capture(key) end
  end
  return generations
end

local function retain_demand(state, generations)
  for key, generation in pairs(generations) do
    local model = state.replica.file[key]
    if not model or model.record.generation ~= generation then state.done[key] = nil end
  end
end

local function recover_commit(state, owner)
  if owner.recovering then return end
  owner.recovering = true
  request(state, { operation = "snapshot", document = owner.document }, function(snapshot, failure)
    owner.recovering = nil
    if failure or not snapshot then notice(failure or "Missing commit snapshot") return end
    if state.replica.commit[owner.oid] ~= owner then return end
    if owner.snapshot and owner.snapshot.revision > snapshot.revision then return end
    local generations = demand_generations(state)
    owner.snapshot = snapshot
    buffer.apply_snapshot(state.replica, state.replica.inventory)
    retain_demand(state, generations)
  end)
end

---@param state ForgeNativeStatus
---@param window integer
---@return ForgeStatusView
local function view_for(state, window)
  local view = state.view[window]
  if not view or not view.active then
    local attached = input.open(state.replica, window, { margin = 0 })
    ---@cast attached ForgeStatusView
    view = attached
    state.view[window] = view
    if not state.width_owner then state.width_owner = window buffer.resize(state.replica, window) end
  end
  return view
end

local apply_diff_updates

local function prepare_replacement(state, change, bodies, publish)
  replacement.prepare(state, change, bodies,
    function(params, callback) request(state, params, callback) end,
    function(window) return view_for(state, window) end,
    function(candidates)
      publish(candidates)
      local queued = state.deferred_updates
      state.deferred_updates = nil
      if queued then apply_diff_updates(state, queued) end
    end)
end

local function publish_snapshot(state, snapshot, complete, origin)
  local bodies = {}
  prepare_replacement(state, snapshot, bodies, function(candidates)
    local generations = demand_generations(state)
    buffer.apply_snapshot(state.replica, snapshot, function(applied)
      if applied.kind == "Applied" then
        retain_demand(state, generations)
        for _, body in ipairs(bodies) do state.done[body.file] = not body.more end
      end
      complete(applied)
    end, candidates, origin)
  end)
end

local function recover(state)
  state.awaiting_visible = nil
  state.pending_file = nil
  state.replica.advance = {}
  if state.recovering then return end
  state.recovering = true
  request(state, { operation = "snapshot", document = state.document }, function(result, failure)
    if failure or not result then state.recovering = nil notice(failure or "Missing status snapshot") return end
    publish_snapshot(state, result, function(applied)
      state.recovering = nil
      if applied.kind ~= "Applied" and applied.kind ~= "Superseded" then return end
      if applied.kind == "Superseded" and state.replica.status ~= "Applied" then recover(state) return end
      M.demand(state)
    end)
  end)
end

local function close_view(state, window, view)
  state.replica.advance[window] = nil
  input.close(view)
  state.view[window] = nil
  if state.width_owner == window then
    state.width_owner = next(state.view)
    if state.width_owner and vim.api.nvim_win_is_valid(state.width_owner) then buffer.resize(state.replica, state.width_owner) end
  end
  if state.active and host_current(state) then
    for _, owner in pairs(state.replica.commit) do
      if owner.snapshot then
        request(state, { operation = "close_view", document = owner.document, view = view.id }, function(_, failure)
          if failure then notice(failure) end
        end)
      end
    end
    request(state, { operation = "close_view", document = state.document, view = view.id }, function(patch, failure)
      if failure then notice(failure) return end
      if patch and patch ~= vim.NIL then buffer.apply_patch(state.replica, patch) end
    end)
  end
end


local function log_apply(update, result, started, applying, batch_size, dispatched)
  require("forge.startup_log").write("status.delivery.apply", { document = update.document,
    operation = update.operation_id, phase = update.phase, revision = update.delta.next,
    callback_wait_us = dispatched and math.floor((started - dispatched) / 1000),
    generations_us = math.floor((applying - started) / 1000), buffer_apply_us = math.floor((vim.uv.hrtime() - applying) / 1000),
    batch_size = batch_size, status = result.kind, text_edits = result.edits, metadata_edits = result.metadata_edits })
end

local function publish_updates(state, usable, dispatched)
  local started = vim.uv.hrtime()
  local generations = demand_generations(state, usable)
  local applying = vim.uv.hrtime()
  local result = buffer.apply_updates(state.replica, usable)
  if perf.enabled("diff") then log_apply(usable[#usable], result, started, applying, #usable, dispatched) end
  if result.kind == "Desynchronized" then
    recover(state)
    for _, owner in pairs(state.replica.commit) do if owner.snapshot then recover_commit(state, owner) end end
    return
  end
  if result.kind ~= "Applied" then return end
  retain_demand(state, generations)
  for _, update in ipairs(usable) do
    local owner = history.owner(state.replica, update.document)
    if not owner and update.phase == "accepted" then accepted_visible(state, update.operation_id) end
    if update.phase == "settled" and state.applied_operation then state.applied_operation[update.operation_id] = nil end
    for _, delivery in ipairs(update.body or {}) do
      state.done[owner and history.file_key(owner, delivery.file) or delivery.file] = delivery.more ~= true
    end
  end
  local last = usable[#usable]
  require("forge.startup_log").watch_redraw(state.replica.buffer, state.document, started,
    "status.update.redraw", { operation = last.operation_id, phase = last.phase })
  if state.commands then state.commands.refresh() end
  flush_worktree(state)
  M.demand(state)
end

apply_diff_updates = function(state, updates, dispatched)
  local queued = state.diff_update or {}
  state.diff_update = nil
  vim.list_extend(queued, updates)
  for _, update in ipairs(queued) do
    if update.resync then
      M.apply_update(state, update)
      return
    end
  end
  if #queued == 0 then return end
  table.sort(queued, function(left, right)
    if left.document == right.document then return left.delta.base < right.delta.base end
    return left.document < right.document
  end)
  -- Only the newest generation of each file can still be demanded. Keep
  -- each delivery on its owning delta for revision and origin validation.
  local latest = {}
  for _, update in ipairs(queued) do
    if update.document == state.document and update.delta.next > state.replica.revision then
      for _, file in ipairs(update.delta.file) do latest[file.id] = update end
      for _, id in ipairs(update.delta.removed) do latest[id] = nil end
    end
  end
  local pending = {}
  for _, update in ipairs(queued) do
    local files = {}
    for _, file in ipairs(update.delta.file) do
      if latest[file.id] == update then files[#files + 1] = file end
    end
    if #files > 0 then
      pending[#pending + 1] = { file = files, next = update.delta.next, body = update.body, changes = queued }
    end
  end
  local function prepare(index)
    if state.deferred_updates then
      vim.list_extend(queued, state.deferred_updates)
      state.deferred_updates = nil
      return apply_diff_updates(state, queued, dispatched)
    end
    local change = pending[index]
    if not change then return publish_updates(state, queued, dispatched) end
    replacement.prepare(state, change, change.body,
      function(params, callback) request(state, params, callback) end,
      function(window) return view_for(state, window) end,
      function() prepare(index + 1) end)
  end
  prepare(1)
end

---@param state ForgeNativeStatus
---@param action string
function M.toggle_diff(state, action)
  if not state.active then return end
  state.diff_pending = state.diff_pending or {}
  state.diff_pending[action] = not state.diff_pending[action]
  state.diff_window = vim.api.nvim_get_current_win()
  M.flush_diff_controls(state)
end

---Address a source control in its original worktree, commit or stash body.
---@param state ForgeNativeStatus
---@param view ForgeStatusView
---@param identity string
---@param action string
---@param gap? ForgeGapExpansion
---@param done? fun(success: boolean)
---@return boolean dispatched
local function source_control(state, view, identity, action, gap, done)
  local replica = state.replica
  local file = replica.body_owner[identity]
  local model = file and replica.file[file]
  local block = model and model.body and model.body.block[identity]
  if not block then return false end
  local target, row
  if gap then
    for _, control in ipairs(block.metadata.gaps or {}) do
      if control.id == gap.id and control.remaining == gap.remaining then row = control.row break end
    end
    if not row then return false end
  else
    target = block.metadata.target[1]
    if not target then return false end
    row = 0
  end
  if view.sequence >= 9007199254740991 then notice("input sequence exhausted") return false end
  view.sequence = view.sequence + 1
  local captured = history.input(replica, {
    document = state.document, revision = replica.revision, view = view.id,
    sequence = view.sequence, action = action,
    location = { kind = "body", file = file, generation = model.record.generation,
      revision = model.body.revision, block = identity, position = { row = row, column = 0 }, target = target and target.id },
  })
  request(state, { operation = gap and "expand_gap" or "source_section", input = captured, gap = gap }, function(delivery, failure)
    if not state.active then
      if done then done(false) end
      return
    end
    if failure or not delivery then
      notice(failure or "Missing source control delivery")
      if done then done(false) end
      return
    end
    -- A collapse removes the selected original row. Follow its call only if
    -- the user is still on that original when the response arrives.
    local destination
    if (action == "toggle_extraction" or action == "toggle_replacement") and view.active and view.window == vim.api.nvim_get_current_win()
      and vim.api.nvim_win_get_buf(view.window) == replica.buffer then
      local cursor = vim.api.nvim_win_get_cursor(view.window)
      local located = buffer.locate(replica, cursor[1] - 1, cursor[2])
      local current = located and model.body and model.body.block[located.block]
      local link = current and current.metadata.extraction_target
      if current and current.id ~= identity and current.metadata.replacement_target == identity then
        destination = { position = { row = 0, column = 0 } }
      end
      if type(link) == "table" and link.block == identity and current.metadata.source_anchor then destination = link end
    end
    local result = buffer.apply_body(replica, delivery)
    if result.kind == "Applied" then
      state.done[file] = delivery.more ~= true
      if destination then
        buffer.reveal_line(replica, view.window, { file = file, generation = model.record.generation,
          revision = replica.file[file].body.revision, block = identity, position = destination.position }, 0)
      end
    end
    if done then done(result.kind == "Applied") end
  end)
  return true
end

---@param state ForgeNativeStatus
---@param identity string
---@param expanded boolean
function M.source_section(state, identity, expanded)
  state.source_pending = state.source_pending or {}
  state.source_pending[identity] = expanded
  state.diff_window = vim.api.nvim_get_current_win()
  M.flush_diff_controls(state)
end

---@param state ForgeNativeStatus
---@return boolean
function M.flush_diff_controls(state)
  if state.diff_active then return true end
  if not state.active or not state.ready or state.request_active or state.pending or state.replica.status ~= "Applied" then return false end
  local window = state.diff_window
  if not window or not vim.api.nvim_win_is_valid(window) or vim.api.nvim_win_get_buf(window) ~= state.replica.buffer then
    window = vim.fn.win_findbuf(state.replica.buffer)[1]
  end
  if not window then return false end
  local view = view_for(state, window)
  local action
  for _, candidate in ipairs(require("forge.shared.diff_view").controls) do
    if state.diff_pending and state.diff_pending[candidate] then action = candidate state.diff_pending[candidate] = nil break end
  end
  if action then
    local related = {}
    for _, owner in pairs(state.replica.commit) do if owner.snapshot then related[#related + 1] = owner.document end end
    table.sort(related)
    if view.sequence >= 9007199254740991 then notice("input sequence exhausted") return false end
    view.sequence = view.sequence + 1
    state.diff_active = true
    request(state, { operation = "diff_view", related = related, input = {
      document = state.document, revision = state.replica.revision, view = view.id,
      sequence = view.sequence, action = action, location = { kind = "boundary", after_files = false },
    } }, function(result, failure)
      state.diff_active = nil
      if failure or type(result) ~= "table" then
        notice(failure or "Missing diff control delivery")
        apply_diff_updates(state, {})
        return
      end
      apply_diff_updates(state, result)
    end)
    return true
  end
  for identity, expanded in pairs(state.source_pending or {}) do
    state.source_pending[identity] = nil
    if source_control(state, view, identity, expanded and "source_expand" or "source_collapse") then return true end
  end
  return false
end

---@param state ForgeNativeStatus
---@param window integer
---@param location table
---@param destination ForgeGithubBlockAnchor
---@param revision integer
local function reveal_extraction(state, window, location, destination, revision)
  vim.cmd("normal! m'")
  buffer.reveal_line(state.replica, window, vim.tbl_extend("force", location, {
    block = destination.block, revision = revision, position = destination.position,
  }), 0)
end

---@param state ForgeNativeStatus
---@return ForgeStatusInput|{commit: string, stash?: ForgeStashTarget, side?: string}|nil
local function visible_demand(state)
  for window, view in pairs(state.view) do
    if not vim.api.nvim_win_is_valid(window) or vim.api.nvim_win_get_buf(window) ~= state.replica.buffer then
      close_view(state, window, view)
    end
  end
  for _, window in ipairs(vim.fn.win_findbuf(state.replica.buffer)) do
    local view = view_for(state, window)
    local function file_demand(id)
      view.sequence = view.sequence + 1
      return history.input(state.replica, { document = state.document, revision = state.replica.revision,
        view = view.id, sequence = view.sequence, action = "demand", location = { kind = "file", id = id } })
    end
    local jump = state.extraction_jump
    if jump and jump.window == window then
      local location = jump.location
      local file = state.replica.file[location.file]
      local origin = file and file.body and file.body.block[location.block]
      state.extraction_jump = nil
      if origin and vim.deep_equal(origin.metadata.extraction_target, jump.destination) and file.record.generation == location.generation
        and window == vim.api.nvim_get_current_win() and vim.deep_equal(jump.cursor, vim.api.nvim_win_get_cursor(window)) then
        if file.body.block[jump.destination.block] then
          reveal_extraction(state, window, location, jump.destination, file.body.revision)
        elseif not state.done[location.file] then
          state.extraction_jump = jump
          return file_demand(location.file)
        end
      end
    end
    for id, generation in pairs(state.pending_expansion or {}) do
      local model = state.replica.file[id]
      if not model or model.record.generation ~= generation then
        state.pending_expansion[id] = nil
      elseif not state.done[id] then
        return file_demand(id)
      end
    end
    local question_file = state.diff_questions and state.diff_questions.demand(state.done)
    if question_file then return file_demand(question_file) end
    local first, limit = require("forge.shared.diff_view").viewport(window)
    local last = state.fold_open and vim.api.nvim_buf_line_count(state.replica.buffer) - 1 or limit - 1
    local row = first - 1
    while row <= last do
      local record = require("forge.nodes").at(state.replica, row)
      local folded = record and require("forge.nodes").closed(state.replica, record.fold.id) and row + 1 or -1
      local location = buffer.locate(state.replica, row, 0)
      local deferred_open = state.fold_open and location and location.block:match("^file:")
      local semantic = location and location.location
      local source = location and state.replica.source_entry[location.block]
      local node = source and source.metadata and source.metadata.content_node
      local heading = node and state.replica.source_entry[node]
      local section = heading and heading.metadata and heading.metadata.section and heading.metadata.section[1]
      if section and section.more and not require("forge.nodes").closed(state.replica, node)
        and (location.block:match(":more$") or not section.open) then
        return { section = node }
      end
      if (folded < row + 1 or state.fold_open) and semantic and semantic.kind == "context" and semantic.role:match("^recent:") then
        local oid = semantic.role:sub(8)
        if not state.replica.commit[oid] then return { commit = oid } end
      end
      if (folded < row + 1 or state.fold_open) and semantic and semantic.kind == "stash" then
        for _, side in ipairs(history.stash_sides()) do
          local key = history.stash_comparison_key(semantic.entry, side)
          if not state.replica.commit[key] then return { commit = key, stash = semantic.entry.target, side = side } end
        end
      end
      if (folded < row + 1 or deferred_open) and semantic and (semantic.kind == "file" or semantic.kind == "body") then
        local file = semantic.kind == "file" and semantic.id or semantic.file
        if not state.done[file] then return file_demand(file) end
      end
      row = not state.fold_open and folded >= row + 1 and folded or row + 1
    end
  end
end

local function prune_commits(state)
  local context = state.replica.inventory.context
  local retained = {}
  if type(context) == "table" then
    for _, commit in ipairs(context.recent) do retained[commit.oid] = true end
  end
  for _, entry in ipairs(state.replica.stash or {}) do
    for _, side in ipairs(history.stash_sides()) do retained[history.stash_comparison_key(entry, side)] = true end
  end
  for oid, owner in pairs(state.replica.commit) do
    if not retained[oid] then
      if owner.unsubscribe then owner.unsubscribe() end
      state.replica.commit[oid] = nil
      if owner.snapshot then
        request(state, { operation = "close", document = owner.document }, function(_, failure)
          if failure then notice(failure) end
        end)
      end
    end
  end
end

---@param state ForgeNativeStatus
local function expansion_during_refresh(state)
  return state.request_active == "refresh" and not state.refresh_body_active
    and #state.request_queue == 0 and state.pending_expansion and next(state.pending_expansion) ~= nil
end

function M.demand(state)
  if not state.active or not host_current(state) then return end
  if state.diff_questions and state.replica.status == "Applied" then
    local window = vim.fn.win_findbuf(state.replica.buffer)[1]
    if window then state.diff_questions.sync(window, function() M.demand(state) end) end
  end
  if not state.active or state.navigation or (state.request_active and not expansion_during_refresh(state)) or state.replacement
    or state.pending or state.scheduled or state.replica.status ~= "Applied" then return end
  state.scheduled = true
  vim.schedule(function()
    state.scheduled = false
    if not host_current(state) then return end
    local expanding = expansion_during_refresh(state)
    if not state.active or state.navigation or (state.request_active and not expanding) or state.replacement
      or state.pending or state.replica.status ~= "Applied" then return end
    if not expanding then prune_commits(state) end
    if state.request_active and not expanding then return end
    if not expanding and state.replica.call_diff and current_comparison(state) then
      calls.demand(state.replica, read_document, function() return current_comparison(state) end,
        function() M.demand(state) end)
    end
    local choice = state.replica.projection and state.replica.projection.choice
    if not expanding and choice and require("forge.diff_filters").active(choice) then
      if require("forge.views.status.filter_files").prepare(state, function(params, receive)
        request(state, params, receive)
      end, function() M.demand(state) end, notice) then return end
    end
    local demand = visible_demand(state)
    if expanding and not (demand and demand.location and demand.location.kind == "file"
      and demand.document == state.document and state.pending_expansion[demand.location.id]) then return end
    if not demand then
      require("forge.views.status.line_counts").demand(state, read_document,
        function() return state.active and host_current(state) end, function() M.demand(state) end, notice)
      local fold_open = state.fold_open
      state.fold_open = nil
      if fold_open then
        for window in pairs(fold_open.window) do
          if vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_buf(window) == state.replica.buffer then
            local ids = vim.tbl_keys(state.replica.fold.record)
            for _, id in ipairs(ids) do
              local entry = state.replica.source_entry[id]
              if not entry or entry.kind ~= "call_diff" then require("forge.buffer").set_expansion(state.replica, id, true) end
            end
          end
        end
      end
      return
    end
    if state.request_active and not expanding then return end
    if demand.section then M.source_section(state, demand.section, true) return end
    if demand.commit then
      local owner = history.new(state.document, demand.commit, demand.stash, demand.side)
      state.replica.commit[demand.commit] = owner
      if not runner_for_test then
        owner.unsubscribe = require("forge.client").document_events_subscribe(owner.document, function(event, update, generation)
          vim.schedule(function()
            if not state.active or state.replica.commit[owner.oid] ~= owner
              or state.host_generation and generation ~= state.host_generation then return end
            if event == "status.resync" or not owner.snapshot then recover_commit(state, owner)
            elseif event == "status.update" then M.apply_update(state, update) end
          end)
        end)
      end
      local params = demand.stash and { operation = "stash_open", parent = state.document, document = owner.document,
        target = demand.stash, side = demand.side, diff_view = state.replica.inventory.diff_view }
        or { operation = "comparison", document = owner.document, workspace = state.replica.inventory.context.workspace,
          reference = owner.oid, worktree = false, diff_view = state.replica.inventory.diff_view }
      request(state, params, function(result, failure)
        if failure or not result then
          owner.failure = failure or "Missing comparison"
          if owner.unsubscribe then owner.unsubscribe() owner.unsubscribe = nil end
          notice(owner.failure)
        else owner.snapshot = result end
        buffer.apply_snapshot(state.replica, state.replica.inventory)
      end)
      return
    end
    state.pending = true
    local expanded_generation = expanding and state.pending_expansion[demand.location.id]
    request(state, { operation = "demand", input = demand }, function(result, failure)
      state.pending = false
      if expanded_generation then
        local model = state.replica.file[demand.location.id]
        if not model or model.record.generation ~= expanded_generation
          or result and result.generation ~= expanded_generation then return end
      end
      if failure or not result then
        local key = demand.location.id
        for _, owner in pairs(state.replica.commit) do
          if owner.document == demand.document then key = history.file_key(owner, key) break end
        end
        state.done[key] = true
        if state.pending_expansion then state.pending_expansion[key] = nil end
        notice(failure or "Missing status body delivery")
        return
      end
      local owner = history.owner(state.replica, result.document)
      result = history.delivery(state.replica, result)
      local opening = state.pending_expansion and state.pending_expansion[result.file] == result.generation
      local applied = buffer.apply_body(state.replica, result, opening or nil)
      if applied.kind == "Desynchronized" or applied.kind == "Recovering" then return end
      if applied.kind == "Discarded" then
        state.done[result.file] = true
        if owner then recover_commit(state, owner) else recover(state) end
        return
      end
      local model = state.replica.file[result.file]
      if state.pending_expansion and state.pending_expansion[result.file] == result.generation then
        if model and model.body then
          state.pending_expansion[result.file] = nil
        elseif result.state and result.state.state == "failed" then
          state.pending_expansion[result.file] = nil
        end
      end
      if model and not model.body and result.state and result.state.state == "ready" then
        model.recovering = true
        state.replica.recover_body(result.file, result.generation)
      end
      local started = state.body_started and state.body_started[result.file]
      if started and applied.kind == "Applied" then
        state.body_started[result.file] = nil
        require("forge.startup_log").watch_redraw(state.replica.buffer, state.document, started,
          "status.body.first_redraw", { file = result.file, generation = result.generation })
      end
      state.done[result.file] = result.more ~= true
      if result.state and result.state.state == "failed" then notice(result.state.diagnostic) end
      M.demand(state)
    end)
  end)
end


---@param state ForgeNativeStatus
function M.refresh(state, callback)
  if not state.active then if callback then callback(false, "Status document is closed") end return end
  state.refresh_epoch = (state.refresh_epoch or 0) + 1
  state.refresh_callback = state.refresh_callback or {}
  if callback and #state.refresh_callback >= 64 then
    callback(false, "Status refresh callback admission is full")
    return
  end
  if callback then state.refresh_callback[#state.refresh_callback + 1] = callback end
  if state.refresh_active then return end
  local started = perf.now()
  local trace_id = ("status-refresh:%s:%s"):format(vim.fn.getpid(), started)
  local function record(event, fields)
    perf.event("diff", "status.refresh." .. event, vim.tbl_extend("force", {
      request_id = trace_id, session_id = state.document, elapsed_ms = perf.elapsed_ms(started),
      revision = state.refresh_epoch,
    }, fields or {}))
  end
  record("start")
  state.refresh_active = true
  state.navigation = nil
  local run
  run = function()
    local epoch = state.refresh_epoch
    local request_started = perf.now()
    record("request")
    local function complete(failure)
      if epoch ~= state.refresh_epoch then
        record("superseded")
        state.refresh_recover = true
        run()
        return
      end
      state.refresh_active = false
      local callbacks = state.refresh_callback or {}
      state.refresh_callback = {}
      if failure then
        state.refresh_recover = true
        notice(failure)
      else
        if state.context then state.context.refresh() end
        if state.stashes then state.stashes.refresh() end
        M.demand(state)
      end
      record("complete", { status = failure and "failed" or "ok" })
      for _, complete in ipairs(callbacks) do complete(not failure, failure) end
      flush_worktree(state)
    end
    local function finish(result, failure, snapshot, bodies, candidates)
      local apply_started = perf.now()
      if epoch ~= state.refresh_epoch then
        record("superseded")
        state.refresh_recover = true
        run()
        return
      end
      if failure then complete(failure) return end
      if result and result ~= vim.NIL and not bodies and (snapshot or result.base == state.replica.revision) then
        local deliveries = {}
        return prepare_replacement(state, result, deliveries, function(prepared)
          finish(result, nil, snapshot, deliveries, prepared)
        end)
      end
      if snapshot then
        local generations = demand_generations(state)
        buffer.apply_snapshot(state.replica, result, function(applied)
          record("snapshot.applied", { ms = perf.elapsed_ms(apply_started), status = applied.kind })
          if applied.kind == "Superseded" then
            local inventory = state.replica.inventory
            if state.replica.status ~= "Applied" or not inventory or inventory.revision < result.revision then
              state.refresh_recover = true
              run()
              return
            end
          elseif applied.kind ~= "Applied" then
            complete("Status snapshot could not be applied")
            return
          end
          state.refresh_recover = false
          if applied.kind == "Applied" then
            retain_demand(state, generations)
            for _, body in ipairs(bodies) do state.done[body.file] = not body.more end
          end
          if epoch ~= state.refresh_epoch then record("superseded") run() return end
          complete()
        end, candidates)
        return
      end
      if result and result ~= vim.NIL then
        if result.next and result.next <= (state.replica.revision or -1) then complete() return end
        if result.base ~= state.replica.revision then
          state.refresh_recover = true
          request(state, { operation = "snapshot", document = state.document }, function(value, err)
            finish(value, err or (not value and "Missing status snapshot" or nil), true)
          end)
          return
        end
        local generations = demand_generations(state, { { document = state.document, delta = result } })
        local applied = buffer.apply_update(state.replica, { document = state.document, delta = result, body = bodies })
        record("patch.applied", { ms = perf.elapsed_ms(apply_started), status = applied.kind })
        if applied.kind ~= "Applied" then complete("Status refresh could not be applied") return end
        retain_demand(state, generations)
        for _, body in ipairs(bodies) do state.done[body.file] = not body.more end
      end
      complete()
    end
    request(state, { operation = "refresh", document = state.document }, function(result, failure)
      record("response", { ms = perf.elapsed_ms(request_started), status = failure and "failed" or "ok" })
      if epoch == state.refresh_epoch and not failure and state.refresh_recover then
        local snapshot_started = perf.now()
        record("snapshot.request")
        request(state, { operation = "snapshot", document = state.document }, function(snapshot, snapshot_failure)
          record("snapshot.response", { ms = perf.elapsed_ms(snapshot_started), status = snapshot_failure and "failed" or "ok" })
          finish(snapshot, snapshot_failure or (not snapshot and "Missing status snapshot" or nil), true)
        end)
      else finish(result, failure, false) end
    end)
  end
  run()
end

---@param state ForgeNativeStatus
---@param forward boolean
function M.navigate(state, forward)
  if not host_current(state) then notice(host_unavailable_message) return end
  local window = vim.api.nvim_get_current_win()
  local cursor = vim.api.nvim_win_get_cursor(window)
  local location = buffer.locate(state.replica, cursor[1] - 1, cursor[2])
  if not location then return end
  state.replica.advance[window] = nil
  state.navigation = { window = window, forward = forward, block = location.block, position = location.position }
  M.navigate_step(state)
end

function M.navigate_step(state)
  local navigation = state.navigation
  if not navigation or not state.active or state.request_active then return end
  local window = navigation.window
  if not vim.api.nvim_win_is_valid(window) or vim.api.nvim_win_get_buf(window) ~= state.replica.buffer then
    state.navigation = nil
    return
  end
  local view = view_for(state, window)
  local cursor = vim.api.nvim_win_get_cursor(window)
  local location = buffer.locate(state.replica, cursor[1] - 1, cursor[2])
  if not location or location.block ~= navigation.block or location.position.row ~= navigation.position.row
      or location.position.column ~= navigation.position.column or (navigation.sequence and view.sequence ~= navigation.sequence) then
    state.navigation = nil
    M.demand(state)
    return
  end
  if state.request_active then return end
  local captured, failure = input.capture(state.replica, view, "navigate")
  if not captured then state.navigation = nil notice(failure or "Cannot capture hunk navigation") return end
  navigation.sequence = captured.sequence
  request(state, { input = captured, forward = navigation.forward }, function(result, request_failure)
    if result and result.body and result.body ~= vim.NIL then
      local applied = buffer.apply_body(state.replica, result.body)
      if applied.kind == "Desynchronized" or applied.kind == "Recovering" then
        state.navigation = nil
        return
      end
    end
    if state.navigation ~= navigation then return end
    if request_failure or not result then
      state.navigation = nil
      notice(request_failure or "Missing hunk navigation response")
      return
    end
    if result.effect and result.effect ~= vim.NIL then
      local current = vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_cursor(window)
      local position = current and buffer.locate(state.replica, current[1] - 1, current[2])
      if position and position.block == navigation.block and position.position.row == navigation.position.row
          and position.position.column == navigation.position.column then
        buffer.apply_effect(state.replica, view, result.effect)
      end
    end
    if not result.more then state.navigation = nil end
  end, rpc.repository_status_navigate)
end

---Reveal a matching changed line without taking over a window the user has left.
---@param state ForgeNativeStatus
---@param window integer
---@param source ForgeStatusSourceLine
function M.reveal_line(state, window, source)
  local session = state.replica
  if not state.active or vim.api.nvim_get_current_win() ~= window
    or vim.api.nvim_win_get_buf(window) ~= session.buffer then return end
  local view = view_for(state, window)
  local captured = buffer.capture(session, view, "reveal_line", { target = { { kind = "boundary", after_files = false } } })
  if not captured then return end
  local cursor = vim.api.nvim_win_get_cursor(window)
  local origin_view = vim.fn.winsaveview()
  request(state, { operation = "reveal_line", input = captured, filename = source.filename, line = source.line }, function(result, failure)
    local current = vim.api.nvim_get_current_win() == window and vim.api.nvim_win_get_buf(window) == session.buffer
      and view.active and view.sequence == captured.sequence and session.revision == captured.revision
      and vim.deep_equal(vim.api.nvim_win_get_cursor(window), cursor)
    if current then
      local viewport = vim.fn.winsaveview()
      current = viewport.topline == origin_view.topline and viewport.topfill == origin_view.topfill
        and viewport.skipcol == origin_view.skipcol and viewport.leftcol == origin_view.leftcol
    end
    if failure then if current then notice(failure) end return end
    if not result or result == vim.NIL then return end
    if result.body and result.body ~= vim.NIL then
      local applied = buffer.apply_body(session, result.body)
      if applied.kind ~= "Applied" then return end
      state.done[result.body.file] = result.body.more ~= true
    end
    if not current then return end
    if result.location and result.location ~= vim.NIL then
      buffer.reveal_line(session, window, result.location, source.screen_row)
    elseif result.more then
      M.reveal_line(state, window, source)
    end
  end)
end

---@param replica ForgeStatusReplica
---@param window integer
---@param visual? boolean
---@return boolean
local function call_selection(replica, window, visual)
  if not replica or not replica.call_diff then return false end
  local first, last
  if visual then first, last = require("forge.document_commands").visual_row_range(window)
  else
    first = vim.api.nvim_win_get_cursor(window)[1] - 1
    last = first
  end
  return calls.intersects(replica, first, last)
end

---@param state ForgeNativeStatus
---@param window integer
---@param visual? boolean
---@param stash_only? boolean
---@return boolean
local function drop_stashes(state, window, visual, stash_only)
  local controller = state.stashes
  if not controller or not state.replica.stash or #state.replica.stash == 0 then return false end
  local row = vim.api.nvim_win_get_cursor(window)[1] - 1
  local first, last = row, row
  if visual then first, last = require("forge.document_commands").visual_row_range(window) end
  local entries = {}
  for selected = first, last do
    local folded = vim.fn.foldclosed(selected + 1)
    if folded == -1 or folded == selected + 1 then
      local located = buffer.locate(state.replica, selected, 0)
      local location = located and located.location
      if location and location.kind == "stash" then
        entries[#entries + 1] = location.entry
      elseif stash_only and location and located.target and location.kind ~= "context" then
        return false
      end
    end
  end
  if #entries == 0 then return false end
  if visual then vim.api.nvim_feedkeys(vim.keycode("<Esc>"), "nx", false) end
  controller.drop(entries)
  return true
end

---Capture a stash command against the target displayed at invocation.
---@param state ForgeNativeStatus
---@param action string
---@param visual? boolean
function M.stash_action(state, action, visual)
  if not host_current(state) then notice(host_unavailable_message) return end
  local window = vim.api.nvim_get_current_win()
  if call_selection(state.replica, window, visual) then return end
  if action == "stash_drop" and not visual and state.diff_questions
    and state.diff_questions.archive_at_cursor(window) then return end
  local controller = state.stashes
  if not controller then return end
  if action == "stash_new" then controller.new(window) return end
  if action == "stash_drop" then
    if not drop_stashes(state, window, visual) then notice("Select one or more stash headings") end
    return
  end
  local cursor = vim.api.nvim_win_get_cursor(window)
  local located = buffer.locate(state.replica, cursor[1] - 1, cursor[2])
  local location = located and located.location
  if action == "stash_activate" or action == "stash_apply" or action == "stash_pop" then
    local entry = location and location.kind == "stash" and location.entry
    if not entry then notice("Place the cursor on a stash") return end
    if action == "stash_activate" then controller.activate(entry)
    else controller.apply(entry, action == "stash_pop") end
    return
  end

  local selection
  if visual then
    local first, last = require("forge.document_commands").visual_row_range(window)
    local ok, result = pcall(buffer.selection, state.replica, first, last, action)
    if not ok then notice(tostring(result)) return end
    selection = result
  end
  if action == "stash_save" and replacement.obsolete(state, selection, location) then return end
  local captured, failure = buffer.capture(state.replica, view_for(state, window), action, selection)
  if not captured then notice(failure or "Cannot capture stash selection") return end
  if action == "stash_save" then
    local target = captured.location
    if target.kind ~= "file" and target.kind ~= "body" then notice("Select a file, hunk, or changed lines") return end
    if visual then vim.api.nvim_feedkeys(vim.keycode("<Esc>"), "nx", false) end
    controller.save(window, { input = captured, selection = selection })
    return
  end

  local function comparison(value)
    local model = state.replica.file[value.kind == "file" and value.id or value.file]
    return model and model.owner
  end
  local source = comparison(selection and selection.target[1] or location or {})
  local target = source and source.stash
  if not target then notice("Select changes inside an unfolded stash") return end
  local entry
  for _, value in ipairs(state.replica.stash or {}) do
    if vim.deep_equal(value.target, target) then entry = value break end
  end
  if not entry then notice("Selected stash changed. Select it again.") return end
  local capture = {}
  if selection then
    local grouped = {}
    for _, value in ipairs(selection.target) do
      local owner = comparison(value)
      if not owner or not vim.deep_equal(owner.stash, target) then
        notice("Select changes from one stash")
        return
      end
      local group = grouped[owner]
      local target_input = history.input(state.replica, vim.tbl_extend("force", captured,
        { document = state.document, revision = state.replica.revision, location = value }))
      if not group then
        group = { input = target_input, selection = { target = {} } }
        grouped[owner], capture[#capture + 1] = group, group
      end
      group.selection.target[#group.selection.target + 1] = target_input.location
    end
  else capture[1] = { input = captured } end
  if visual then vim.api.nvim_feedkeys(vim.keycode("<Esc>"), "nx", false) end
  controller.restore(entry, capture)
end

function M.action(state, action, visual)
  local action_started = vim.uv.hrtime()
  local log = require("forge.startup_log")
  local input_at = log.input_time(state.replica.buffer)
  local action_id = tostring(action_started)
  log.write("status.action.enter", { document = state.document, action = action, action_id = action_id,
    input_to_handler_us = input_at and math.floor((action_started - input_at) / 1000) }, action_started)
  if not host_current(state) then notice(host_unavailable_message) return end
  state.navigation = nil
  state.extraction_jump = nil
  local window = vim.api.nvim_get_current_win()
  if state.replica.call_diff then state.replica.call_diff.jump = nil end
  if call_selection(state.replica, window, visual) then
    if visual or action ~= "open" and action ~= "toggle_diff_row" then return true end
    local cursor = vim.api.nvim_win_get_cursor(window)
    local located = buffer.locate(state.replica, cursor[1] - 1, cursor[2])
    local location = located and located.location
    if not location or location.kind ~= "call_diff" then return true end
    if calls.continue(state.replica, location) then M.demand(state) return true end
    if action == "toggle_diff_row" then return false end
    local revision = state.replica.revision
    local function open()
      if not current_comparison(state) or state.replica.revision ~= revision
        or vim.api.nvim_get_current_win() ~= window or vim.api.nvim_get_current_buf() ~= state.replica.buffer
        or not vim.deep_equal(cursor, vim.api.nvim_win_get_cursor(window)) then return end
      calls.open(state.replica, location, read_document, function() return current_comparison(state) end)
    end
    if state.refresh_active then
      state.refresh_callback[#state.refresh_callback + 1] = function(success)
        if success then open() end
      end
    else open() end
    return true
  end
  if action == "ask" then
    state.diff_questions = state.diff_questions or require("forge.views.status.diff_questions").attach(state.replica)
    state.diff_questions.open(visual)
    return
  end
  local removed_offset
  if action == "discard" and drop_stashes(state, window, visual, true) then return end
  if (action == "open" or action == "goto_extraction" or action == "toggle_diff_row") and not visual then
    local cursor = vim.api.nvim_win_get_cursor(window)
    local located = buffer.locate(state.replica, cursor[1] - 1, cursor[2])
    local location = located and located.location
    local file = location and location.kind == "body" and state.replica.file[location.file]
    local origin = file and file.body and file.body.block[location.block]
    local link = origin and origin.metadata.extraction_target
    local anchor = origin and origin.metadata.source_anchor
    if action == "toggle_diff_row" then
      if origin and type(origin.metadata.replacement_target) == "string" then
        return source_control(state, view_for(state, window), origin.metadata.replacement_target, "toggle_replacement")
      end
      if type(link) ~= "table" or type(anchor) ~= "table" then return false end
      local call = type(anchor.after) == "table" and location.block or link.block
      source_control(state, view_for(state, window), call, "toggle_extraction")
      return true
    end
    local removal = located and located.removal
    if type(link) == "table" and (action == "goto_extraction" or not anchor
      or removal and removal.text == "<inline>") then
      if file.body.block[link.block] then
        reveal_extraction(state, window, location, link, file.body.revision)
      else
        state.extraction_jump = { window = window, location = location, destination = link, cursor = cursor }
        M.demand(state)
      end
      return
    elseif action == "goto_extraction" then
      notice("No extracted helper on this line")
      return
    end
    if removal then
      removed_offset = link and 0 or cursor[2] - removal.first
    end
    if located and located.location and located.location.kind == "stash" then
      M.stash_action(state, "stash_activate", false)
      return
    end
    local comments = require("forge.draft_comments")
    local edit = comments.suggestion_at_cursor(window)
    if edit then
      require("forge.shared.suggestion").confirm_apply(status_workspace(state), edit, { save = true })
      return
    end
    local destination = comments.link_at_cursor(window)
    if destination then
      require("forge.views.harness.source_actions").open_link(status_workspace(state), destination)
      return
    end
  end
  local view = view_for(state, window)
  local selection
  local review = action == "viewed" or action == "unviewed"
  local restore_index = action == "restore_branch_index"
  local moves_changes = restore_index or review or action == "stage" or action == "unstage"
  if visual then
    local first, last = require("forge.document_commands").visual_row_range(window)
    if first == last and moves_changes then
      local _, _, omitted = require("forge.gutter").bounds(state.replica, first + 1)
      if omitted then return end
    end
    local ok, result = pcall(buffer.selection, state.replica, first, last, action)
    if not ok then notice(tostring(result)) return end
    selection = result
  elseif moves_changes then
    local bounds = require("forge.gutter").bounds(state.replica, vim.fn.line("."))
    if bounds and bounds.gap then return end
  end
  if state.replacement and (moves_changes or action == "discard" or action == "ignore") then
    local target = buffer.locate(state.replica, vim.fn.line(".") - 1, vim.fn.col(".") - 1)
    if replacement.obsolete(state, selection, target and target.location) then return end
  end
  local captured, failure = buffer.capture(state.replica, view, action, selection)
  log.write("status.action.captured", { document = state.document, action_id = action_id, action = action,
    elapsed_us = math.floor((vim.uv.hrtime() - action_started) / 1000), location = captured and captured.location,
    revision = captured and captured.revision, view = captured and captured.view, sequence = captured and captured.sequence,
    error = failure })
  if not captured then notice(failure or "Cannot capture status input") return end
  if action == "open" and state.context and captured.location.kind == "context" then
    state.context.activate("status:context:" .. captured.location.role)
    return
  end
  if action == "open" then
    if removed_offset then captured.action = "open_removed" end
    local file = captured.location.kind == "file" and state.replica.file[captured.location.id]
    local function open()
      request(state, { operation = "open_target", input = captured }, function(effect, request_failure)
        if request_failure or not effect then notice(request_failure or "Missing file target") return end
        if effect.kind == "open_file" or effect.kind == "open_source" then
          if removed_offset then effect.column = effect.column + removed_offset end
          effect.layout = require("forge.infra.config").options.status_open_target == "buffer" and "current" or "tab"
        end
        buffer.apply_effect(state.replica, view, effect)
      end, nil, function()
        -- File identities survive refresh. Keep the clicked file, but use the
        -- revision committed by requests ahead of this read in the queue.
        local current = file and state.replica.file[captured.location.id]
        if current and captured.document == state.document
          and current.record.path == file.record.path and current.record.section == file.record.section then
          captured.revision = state.replica.revision
        end
      end)
    end
    if state.refresh_active then
      -- Refresh may require a second snapshot request and asynchronous rendering.
      -- Wait for that commit, not merely the first transport response.
      state.refresh_callback = state.refresh_callback or {}
      state.refresh_callback[#state.refresh_callback + 1] = function(success)
        if success and state.active then open() end
      end
    else open() end
    return
  end
  if visual then
    vim.api.nvim_feedkeys(vim.api.nvim_replace_termcodes("<Esc>", true, false, true), "nx", false)
  end
  local release_file
  if not visual then
    local submit
    submit, release_file = position.reserve_file(state, window, captured)
    if not submit then return end
  end
  position.begin(state.replica, window, captured, selection)
  if review or restore_index then
    local record = captured.location.kind == "file" and state.replica.file[captured.location.id]
    local discard_error
    local function submit_review()
      local params = { operation = restore_index and "restore_branch_index" or "review", input = captured, selection = selection }
      request(state, params, function(result, err)
        if err or not result then
          if release_file then release_file() end
          local advance = state.replica.advance[window]
          if advance and advance.sequence == captured.sequence then state.replica.advance[window] = nil end
          notice(err or "Missing branch review result")
          return
        end
        if restore_index then
          publish_snapshot(state, result, function(applied)
            if release_file then release_file() end
            if applied.kind == "Applied" or applied.kind == "Superseded" then M.demand(state) end
          end, captured)
        else
          if release_file then release_file() end
          if result.next == result.base then return end
          apply_diff_updates(state, { { document = result.document, delta = result, body = {}, origin = captured } })
        end
        local head = state.replica.inventory.head
        vim.api.nvim_exec_autocmds("User", { pattern = "ForgeBranchReviewChanged",
          data = { document = state.document, workspace = state.replica.workspace, base = head.object,
            checkout = head.checkout } })
      end, nil, function()
        if discard_error then
          local failure = discard_error()
          if failure then error(failure, 0) end
        end
        local current = record and state.replica.file[captured.location.id]
        if not restore_index and current and not selection and current.record.path == record.record.path
          and current.record.section == record.record.section and current.record.generation == record.record.generation then
          captured.revision = state.replica.revision
        end
      end)
    end
    if restore_index then
      local replica = state.replica
      local dialogs = require("forge.views.status.dialogs")
      local message, files = dialogs.restore_index_message(replica, captured, selection)
      if not message or not files then notice("Select a file, hunk, or changed lines") return end
      local root = status_workspace(state)
      discard_error = function() return dialogs.unsaved_discard_error(root, files) end
      local failure = discard_error()
      if failure then notice(failure) return end
      require("forge.infra.confirm").open(message, function()
        if not state.active or not host_current(state) or not view.active or state.view[window] ~= view
          or replica.revision ~= captured.revision then notice("Branch comparison changed. Select the change again.") return end
        local unsaved = discard_error()
        if unsaved then notice(unsaved) return end
        submit_review()
      end)
    else submit_review() end
    return
  end
  local function submit()
    if action == "stage" or action == "unstage" then
      local key = captured.view .. ":" .. captured.sequence
      local inputs = state.move_input or {}
      state.move_input = inputs
      inputs[key] = captured
      local release = release_file
      release_file = function()
        inputs[key] = nil
        if release then release() end
      end
    end
    log.write("status.action.submit", { document = state.document, action_id = action_id,
      elapsed_us = math.floor((vim.uv.hrtime() - action_started) / 1000) })
    request(state, { operation = "input", input = captured, selection = selection,
      accepted_via_event = state.unsubscribe_document and (action == "stage" or action == "unstage") or nil }, function(result, request_failure)
      log.write("status.action.response", { document = state.document, action_id = action_id,
        operation = result and result.operation_id, error = request_failure,
        router_serialization_us = result and result.router_serialization_us,
        elapsed_us = math.floor((vim.uv.hrtime() - action_started) / 1000) })
      if request_failure or not result or result.operation_id == 0 then
        local advance = state.replica.advance[window]
        if advance and advance.sequence == captured.sequence then state.replica.advance[window] = nil end
      end
      if request_failure or not result then
        if release_file then release_file() end
        notice(request_failure or "Missing Git write outcome")
        return
      end
      if result.update or result.accepted_revision then
        local function finish(visible)
          if release_file then release_file() end
          log.write("status.action.visible", { operation = result.operation_id, action = action, action_id = action_id,
            elapsed_us = math.floor((visible - action_started) / 1000), native_us = result.native_us or result.update.elapsed_us })
          log.watch_redraw(state.replica.buffer, state.document, input_at or action_started,
            "status.action.redraw", { operation = result.operation_id, action = action, action_id = action_id })
          vim.schedule(function()
            log.write("status.action.loop_resumed", { document = state.document, action_id = action_id,
              elapsed_us = math.floor((vim.uv.hrtime() - action_started) / 1000) })
          end)
          if state.applied_operation then state.applied_operation[result.operation_id] = nil end
          if state.awaiting_visible then state.awaiting_visible[result.operation_id] = nil end
        end
        if result.update then M.apply_update(state, result.update) end
        local visible = state.applied_operation and state.applied_operation[result.operation_id]
        local revision = result.accepted_revision or result.update.delta and result.update.delta.next
        if not revision or result.update and result.update.resync then
          if release_file then release_file() end
          return
        end
        if visible or state.replica.revision >= revision then finish(visible or vim.uv.hrtime())
        else
          state.awaiting_visible = state.awaiting_visible or {}
          state.awaiting_visible[result.operation_id] = finish
        end
        return
      end
      if release_file then release_file() end
      if not result.success then
        for _, target in ipairs(result.target or {}) do
          if target.diagnostic then notice(target.diagnostic) end
        end
      end
      if result.settlement_diagnostic then notice(result.settlement_diagnostic) end
      if result.patch and result.patch ~= vim.NIL then
        M.apply_update(state, { document = state.document, delta = result.patch, body = {}, operation_id = result.operation_id or 0,
          phase = "settled", origin = captured })
      else M.refresh(state) end
      if result.operation_id then
        rpc.repository_write({ operation = "acknowledge", operation_id = result.operation_id }, function(_, ack_failure)
          if ack_failure then notice(ack_failure) end
        end)
      end
    end)
  end
  if action == "discard" then
    local replica, generation = state.replica, state.host_generation
    local message = require("forge.views.status.dialogs").discard_message(replica, captured, selection)
    if not message then return end
    require("forge.infra.confirm").open(message, function()
      if not host_current(state) or state.host_generation ~= generation then notice(host_unavailable_message) return end
      if not state.active or state.replica ~= replica or not view.active or state.view[window] ~= view then
        notice("input view is no longer current")
        return
      end
      if view.sequence >= 9007199254740991 then notice("input sequence exhausted") return end
      view.sequence = view.sequence + 1
      captured.sequence = view.sequence
      submit()
    end)
  else submit() end
end

---@param state ForgeNativeStatus
---@param update table
function M.apply_update(state, update, dispatched)
  if not state.active or not host_current(state) then return end
  if update.phase == "accepted" and type(update.origin) == "table" and state.move_input then
    local key = update.origin.view .. ":" .. update.origin.sequence
    update.origin = state.move_input[key] or update.origin
  end
  if not runner_for_test and (update.phase == "accepted" or update.phase == "settled") then
    require("forge.git.write").flush_trace()
  end
  if state.replacement then
    state.deferred_updates = state.deferred_updates or {}
    state.deferred_updates[#state.deferred_updates + 1] = update
    return
  end
  if state.diff_active then
    state.diff_update = state.diff_update or {}
    state.diff_update[#state.diff_update + 1] = update
    return
  end
  local owner = history.owner(state.replica, update.document)
  if update.resync then
    if update.phase == "accepted" then
      for _, diagnostic in ipairs(update.diagnostic or {}) do notice(diagnostic) end
    end
    if owner then recover_commit(state, owner) else recover(state) end
    return
  end
  apply_diff_updates(state, { update }, dispatched)
end

---Mount Status in the requested window, releasing any previous buffer pin.
---@param state ForgeNativeStatus
---@param window integer
---@param initial_position? boolean Start at the first change heading when opening a new view.
---@return integer? window
---@return string? failure
function M.show(state, window, initial_position)
  if not state.active or not vim.api.nvim_buf_is_valid(state.replica.buffer) then
    return nil, "Status document is closed"
  end
  if not vim.api.nvim_win_is_valid(window) then return nil, "Status opening window is closed" end
  local previous_buffer = vim.api.nvim_win_get_buf(window)
  local pinned = vim.wo[window].winfixbuf
  local previous_height = vim.api.nvim_win_get_height(window)
  local ok, failure = xpcall(function()
    -- Status uses a winbar, which needs room above at least one content row.
    if previous_height < 2 then vim.api.nvim_win_set_height(window, 2) end
    vim.wo[window].winfixbuf = false
    vim.api.nvim_win_set_buf(window, state.replica.buffer)
    local replica = state.replica
    if initial_position and replica.inventory.view.kind == "status" then
      local row = 1
      for _, section in ipairs(replica.inventory.section) do
        if section.kind == "unstaged" or section.kind == "staged" then
          local heading = replica.fold.record["section:" .. section.kind]
          local _, start = replica.sequence:position(heading.owner)
          row = require("forge.buffer").physical_row(replica, start + heading.fold.start.row) + 1
          break
        end
      end
      vim.api.nvim_win_set_cursor(window, { row, 0 })
    end
  end, debug.traceback)
  if not ok then
    if vim.api.nvim_win_is_valid(window) then
      if vim.api.nvim_buf_is_valid(previous_buffer) then pcall(vim.api.nvim_win_set_buf, window, previous_buffer) end
      vim.wo[window].winfixbuf = pinned
      if previous_height < 2 then pcall(vim.api.nvim_win_set_height, window, previous_height) end
    end
    return nil, tostring(failure)
  end
  return window
end

---@param options? ForgeNativeStatusOptions
---@return ForgeNativeStatus
function M.open(options)
  require("forge.startup_log").observe_input()
  options = options or {}
  local open_started = options.started_at or vim.uv.hrtime()
  local opening_window = options.window or vim.api.nvim_get_current_win()
  local display_cwd = vim.api.nvim_win_call(opening_window, vim.fn.getcwd)
  local opening_buffer = vim.api.nvim_win_get_buf(opening_window)
  local opening_view = vim.api.nvim_win_call(opening_window, vim.fn.winsaveview)
  next_document = next_document + 1
  local document = "status:" .. tostring(vim.uv.hrtime()) .. ":" .. next_document
  ---@type ForgeNativeStatus
  local state = { document = document, replica = {}, view = {}, active = true,
    pending = false, scheduled = false, done = {}, group = 0 }
  state.finish_open = require("forge.startup_log").span("status.open", { document = document,
    workspace = options.workspace or vim.fn.getcwd(), profile = vim.g.forge_build_profile or "dev",
    command_started_us = math.floor(open_started / 1000),
    entry_to_open_us = math.floor((vim.uv.hrtime() - open_started) / 1000) })
  state.replica = buffer.open(document, { filetype = options.filetype or "forge", notice = notice, recover = function() recover(state) end })
  state.replica.display_cwd = vim.fs.normalize(display_cwd, { expand_env = false })
  state.replica.workspace = options.workspace
  state.replica.filters_changed = function()
    state.filter_pass = nil
    M.demand(state)
  end
  buffer.resize(state.replica, opening_window)
  state.replica.recover_body = function(file, generation)
    local model = state.replica.file[file]
    local owner = model and model.owner
    request(state, { operation = "body_snapshot", document = owner and owner.document or document,
      file = model and model.record.id or file, generation = generation }, function(result, failure)
      if failure or not result then
        local current = state.replica.file[file]
        if current and current.record.generation == generation then
          current.recovering = nil
          state.done[file] = true
        end
        notice(failure or "Missing status body snapshot")
        return
      end
      local opening = state.pending_expansion and state.pending_expansion[file] == generation
      local applied = buffer.apply_body(state.replica, result, opening or nil)
      if applied.kind ~= "Applied" then return end
      local model = state.replica.file[file]
      if model and model.record.generation == generation then
        model.recovering = nil
        if model.body and state.pending_expansion and state.pending_expansion[file] == generation then
          state.pending_expansion[file] = nil
        end
      end
      state.done[file] = result.more ~= true
      M.demand(state)
    end)
  end
  require("forge.startup_log").write("status.buffer.opened", { document = document,
    elapsed_ms = math.floor((vim.uv.hrtime() - open_started) / 1e6) })
  vim.b[state.replica.buffer].forge_native_document = true
  vim.b[state.replica.buffer].forge_workspace = options.workspace
    or (options.filename and vim.fs.dirname(options.filename)) or vim.fn.getcwd()
  local name = options.name or buffer_uri("Status", document)
  if not pcall(vim.api.nvim_buf_set_name, state.replica.buffer, name) then
    vim.api.nvim_buf_set_name(state.replica.buffer, name .. "#" .. state.replica.buffer)
  end
  state.group = vim.api.nvim_create_augroup("ForgeNativeStatus" .. next_document, { clear = true })
  if not runner_for_test then
    state.unsubscribe_document = require("forge.client").document_events_subscribe(document, function(event, update, generation)
      local dispatched = vim.uv.hrtime()
      vim.schedule(function()
        if not state.active or (state.host_generation and generation ~= state.host_generation) then return end
        if event == "status.changed" then
          for _, diagnostic in ipairs(update.diagnostic or {}) do notice(diagnostic) end
          state.worktree_changed = true
          flush_worktree(state)
        elseif event == "status.resync" then recover(state)
        elseif event == "status.update" then M.apply_update(state, update, dispatched) end
      end)
    end)
  end
  local refresh_root = vim.fs.normalize(options.workspace or (options.filename and vim.fs.dirname(options.filename)) or vim.fn.getcwd())
  if vim.fn.has("win32") == 1 then refresh_root = refresh_root:lower() end
  refresh_root = refresh_root:gsub("/$", "") .. "/"
  vim.api.nvim_create_autocmd("BufWritePost", { group = state.group, callback = function(event)
    if not state.ready or not state.active or not host_current(state) then return end
    local filename = vim.fs.normalize(event.file)
    if vim.fn.has("win32") == 1 then filename = filename:lower() end
    if filename:sub(1, #refresh_root) == refresh_root then M.refresh(state) end
  end })
  vim.api.nvim_create_autocmd({ "BufLeave", "BufEnter" }, {
    group = state.group, buffer = state.replica.buffer, callback = function(event)
      local window = vim.api.nvim_get_current_win()
      if event.event == "BufLeave" then position.leave(state.replica, window)
      else position.enter(state.replica, window) end
    end,
  })
  vim.api.nvim_create_autocmd({ "BufEnter", "FocusGained" }, { group = state.group, callback = function()
    if require("forge.infra.popup_window").restoring_origin then return end
    if state.ready and state.active and host_current(state) and vim.api.nvim_get_current_buf() == state.replica.buffer then
      flush_worktree(state)
    end
  end })
  vim.api.nvim_create_autocmd({ "CursorMoved", "WinScrolled", "BufLeave", "ModeChanged" }, {
    group = state.group, buffer = state.replica.buffer, callback = function(event)
      position.moved(state.replica, vim.api.nvim_get_current_win(), event.event)
    end,
  })
  vim.api.nvim_create_autocmd({ "CursorMoved", "WinScrolled", "BufWinEnter" }, {
    group = state.group, buffer = state.replica.buffer, callback = function(event)
      local window = vim.api.nvim_get_current_win()
      if event.event == "BufWinEnter" and state.active and state.replica.status == "Applied" then
        if vim.api.nvim_win_get_buf(window) == state.replica.buffer then view_for(state, window) end
      end
      M.demand(state)
    end,
  })
  vim.api.nvim_create_autocmd("WinClosed", {
    group = state.group, callback = function(event)
      state.replica.reading[tonumber(event.match)] = nil
      M.demand(state)
    end,
  })
  vim.api.nvim_create_autocmd("BufWipeout", { group = state.group, buffer = state.replica.buffer,
    once = true, callback = function() M.close(state) end })
  local handler = {
    open = function(visual) M.action(state, "open", visual) end,
    next_hunk = function() M.navigate(state, true) end,
    previous_hunk = function() M.navigate(state, false) end,
    refresh = function() M.refresh(state) end,
    close = function() M.close(state) end,
    stage = function(visual) M.action(state, "stage", visual) end,
    unstage = function(visual) M.action(state, "unstage", visual) end,
    discard = function(visual) M.action(state, "discard", visual) end,
    ask = function(visual) M.action(state, "ask", visual) end,
    ignore = function(visual) M.action(state, "ignore", visual) end,
    toggle_visibility = function() M.toggle_diff(state, "toggle_visibility") end,
    toggle_presentation = function() M.toggle_diff(state, "toggle_presentation") end,
    toggle_context = function() M.toggle_diff(state, "toggle_context") end,
    goto_extraction = function() M.action(state, "goto_extraction") end,
    toggle_tree_sitter_diff = function() M.toggle_diff(state, "toggle_tree_sitter_diff") end,
    toggle_rename_references = function() M.toggle_diff(state, "toggle_rename_references") end,
  }
  for _, action in ipairs({ "stash_activate", "stash_save", "stash_new", "stash_apply", "stash_pop", "stash_drop", "stash_restore" }) do
    handler[action] = function(visual) M.stash_action(state, action, visual) end
  end
  if options.comparison then
    if options.comparison.worktree then
      handler.viewed = function(visual) M.action(state, "viewed", visual) end
      handler.unviewed = function(visual) M.action(state, "unviewed", visual) end
      vim.api.nvim_create_autocmd("User", { group = state.group, pattern = "ForgeBranchReviewChanged",
        callback = function(event)
          local current = state.replica.inventory
          if state.ready and state.active and current and event.data.document ~= state.document
            and event.data.workspace == state.replica.workspace and event.data.base == current.head.object
            and event.data.checkout == current.head.checkout then
            -- Hidden comparisons have their own handles. Coalesce invalidations
            -- until the user returns rather than refreshing on every mark.
            if vim.fn.bufwinid(state.replica.buffer) ~= -1 then M.refresh(state)
            else state.worktree_changed = true end
          end
        end })
      handler.delete = function(visual)
        local window = vim.api.nvim_get_current_win()
        if call_selection(state.replica, window, visual) then return end
        if not visual and state.diff_questions and state.diff_questions.archive_at_cursor(window) then return end
        if require("forge.draft_comments").annotation_at_cursor(window) then return end
        M.action(state, "restore_branch_index", visual)
      end
    else
      handler.delete = function(visual)
        local window = vim.api.nvim_get_current_win()
        if not visual and state.diff_questions and state.diff_questions.archive_at_cursor(window) then return end
        notice("Can't discard changes between two commits. Compare against your current checkout instead.")
      end
    end
  end
  local function change_effort(direction)
    if not state.active or not host_current(state) then return end
    local session = require("forge.session")
    local id = session.active_session_id()
    local harness = id and session.harness_by_id[id]
    if not harness or not harness.session or harness.session.id ~= id then
      require("forge.infra.notifications").warn("Activate a Harness session before changing thinking levels.", "Forge Status")
      return
    end
    require("forge.views.harness.controller").change_effort(direction, harness)
  end
  handler.effort_down = function() change_effort(-1) end
  handler.effort_up = function() change_effort(1) end
  local function bind_commands()
  state.replica.node_action = function(id, expanded, _, command)
    local entry = state.replica.source_entry[id]
    local location = entry and entry.location
    local model = location and location.kind == "file" and state.replica.file[location.id]
    if model then
      state.pending_expansion = state.pending_expansion or {}
      if expanded and not model.body then
        if state.pending_expansion[location.id] == model.record.generation then
          if command == "toggle" then state.pending_expansion[location.id] = nil end
        else
          state.done[location.id] = nil
          state.pending_expansion[location.id] = model.record.generation
          state.body_started = state.body_started or {}
          state.body_started[location.id] = vim.uv.hrtime()
          M.demand(state)
        end
        return true
      end
      state.pending_expansion[location.id] = nil
    end
    return require("forge.buffer").set_expansion(state.replica, id, expanded)
  end
  if state.commands then state.commands.close() end
  local title = options.comparison and (options.name or "BranchDiff") or "Status"
  state.commands = require("forge.document_commands").attach(state.replica, {
    view = options.comparison and "diff" or "status", title = title,
    expand_gap = function(gap, block, done)
      if not state.active or state.replica.status ~= "Applied" then done(false) return end
      state.navigation = nil
      local view = view_for(state, vim.api.nvim_get_current_win())
      if not source_control(state, view, block.id, "expand_gap", gap, done) then done(false) end
    end,
    toggle_thread = function()
      return state.diff_questions and require("forge.draft_comments").toggle_thread_fold(
        state.replica.buffer, vim.api.nvim_get_current_win())
    end,
    toggle_diff_row = function() return M.action(state, "toggle_diff_row") end,
    filter_source = function(action)
      if type(state.replica.inventory.diff_view) ~= "table" then return false end
      M.toggle_diff(state, action)
      return true
    end,
    before_toggle = function(identity, opening)
      local heading = state.replica.source_entry[identity]
      local section = heading and (heading.metadata.section or {})[1]
      if opening and section and section.more then
        M.source_section(state, identity, true)
        return true
      end
    end,
    keymaps = options.keymaps, handler = vim.tbl_extend("force", handler, options.handler or {}), changed = function(identity, closed)
      local source = identity and state.replica.source_entry[identity]
      if source and source.metadata and source.metadata.section and #source.metadata.section > 0 then
        M.source_section(state, identity, not closed)
      end
      local started = vim.uv.hrtime()
      local cursor = vim.api.nvim_win_get_cursor(0)
      local located = buffer.locate(state.replica, cursor[1] - 1, cursor[2])
      local location = located and located.location
      if located and location and location.kind == "context" and location.role:match("^recent:") and not require("forge.nodes").closed(state.replica, located.block) then
        local oid = location.role:sub(8)
        local owner = state.replica.commit[oid]
        if owner and owner.failure then state.replica.commit[oid] = nil end
      end
      if located and location and location.kind == "stash" and not require("forge.nodes").closed(state.replica, located.block) then
        for _, side in ipairs(history.stash_sides()) do
          local key = history.stash_comparison_key(location.entry, side)
          local owner = state.replica.commit[key]
          if owner and owner.failure then state.replica.commit[key] = nil end
        end
      end
      if located and location and location.kind == "file" and not state.done[location.id] and not require("forge.nodes").closed(state.replica, located.block) then
        state.body_started = state.body_started or {}
        state.body_started[location.id] = started
        require("forge.startup_log").write("status.body.requested", { document = state.document, file = location.id }, started)
      end
      M.demand(state)
    end,
  })
  vim.keymap.set("n", "zR", function()
    state.fold_open = state.fold_open or { window = {}, command = "zR" }
    state.fold_open.window[vim.api.nvim_get_current_win()] = true
    M.demand(state)
  end, { buffer = state.replica.buffer, desc = "Open loaded Forge Status folds" })
  end
  bind_commands()
  require("forge.startup_log").write("status.buffer.prepared", { document = document,
    elapsed_ms = math.floor((vim.uv.hrtime() - open_started) / 1e6) })
  vim.api.nvim_create_autocmd("BufWinLeave", { group = state.group, buffer = state.replica.buffer, callback = function()
    local window = vim.api.nvim_get_current_win()
    if state.view[window] then close_view(state, window, state.view[window]) end
  end })
  local opening = { operation = "open", document = document, workspace = options.workspace or vim.fn.getcwd() }
  local preferences = require("forge.shared.diff_preferences")
  local structural, delimiters = preferences.structural(), preferences.delimiters()
  local extractions = preferences.extractions()
  local hide_references = preferences.hide_rename_references()
  if structural or not delimiters or not extractions or not hide_references then
    opening.diff_view = { presentation = "full", visibility = "all", tree_sitter_diff = structural,
      hide_delimiter_changes = not delimiters or nil, disable_extractions = not extractions or nil }
    if not hide_references then opening.diff_view.hide_rename_references = false end
  end
  if options.comparison then
    opening.operation = "comparison"
    opening.reference, opening.worktree = options.comparison.reference, options.comparison.worktree == true
    opening.path = options.comparison.path and vim.base64.encode(options.comparison.path) or nil
  elseif options.filename then
    opening.operation, opening.filename, opening.workspace = "local", options.filename, nil
  end
  local function start_open()
  require("forge.startup_log").write("status.open.dispatch", { document = document })
  if not state.active then return end
  local function fail_open(failure)
    state.finish_open(failure)
    state.opening_failed = true
    if options.bind ~= false and vim.api.nvim_win_is_valid(opening_window)
      and vim.api.nvim_win_get_buf(opening_window) == state.replica.buffer
      and vim.api.nvim_buf_is_valid(opening_buffer) then
      pcall(vim.api.nvim_win_set_buf, opening_window, opening_buffer)
      vim.api.nvim_win_call(opening_window, function() vim.fn.winrestview(opening_view) end)
    end
    M.close(state)
    notice(failure)
    if options.on_error then options.on_error(failure) end
  end
  request(state, opening, function(result, failure)
    if failure or not result then
      fail_open(failure or "Missing status document")
      return
    end
    local snapshot_apply_started = vim.uv.hrtime()
    if result.view.kind == "status" or (result.view.kind == "comparison" and result.view.worktree) then
      state.replica.call_diff = { branch = {} }
    end
    require("forge.startup_log").write("status.snapshot.apply", { document = document, files = #result.file })
    buffer.apply_snapshot(state.replica, result, function(applied)
    if not state.active or (applied.kind ~= "Applied" and applied.kind ~= "Superseded")
      or state.replica.status ~= "Applied" then return end
    result = state.replica.inventory
    if result.view.kind == "status" and not runner_for_test then
      state.stashes = stashes.attach(state.replica, {
        request = function(params, callback) request(state, params, callback) end,
        refresh = function() M.refresh(state) end,
        redraw = function() buffer.present_sidebar(state.replica) end,
        notice = notice,
        is_alive = function() return state.active and host_current(state) end,
      })
      state.stashes.refresh()
    end
    require("forge.startup_log").write("status.snapshot.applied", { document = document, status = state.replica.status,
      files = #result.file, rows = state.replica.row_count,
      elapsed_ms = math.floor((vim.uv.hrtime() - snapshot_apply_started) / 1e6) })
    local post_apply_started = vim.uv.hrtime()
    if options.bind ~= false and vim.api.nvim_win_is_valid(opening_window)
      and vim.api.nvim_win_get_buf(opening_window) == opening_buffer then
      local mounted, bind_failure = M.show(state, opening_window, options.initial_position)
      if not mounted then fail_open(bind_failure or "Status window could not be opened") return end
    end
    require("forge.startup_log").write("status.window.bound", { document = document, elapsed_us = math.floor((vim.uv.hrtime() - post_apply_started) / 1000) })
    if result.context and result.context ~= vim.NIL then
      state.native_context = true
      local displayed_window = vim.fn.win_findbuf(state.replica.buffer)
      local window = displayed_window[1]
      for _, attached in ipairs(displayed_window) do view_for(state, attached) end
      vim.api.nvim_create_autocmd("WinResized", { group = state.group, callback = function()
        if not host_current(state) then return end
        local owner = state.width_owner
        if owner and vim.api.nvim_win_is_valid(owner) then buffer.resize(state.replica, owner) end
      end })
      local function current(captured)
        local window
        for attached, view in pairs(state.view) do
          if view.id == captured.view then window = attached break end
        end
        if not window then return false end
        local view = state.view[window]
        local alive = state.active and view and view.active and view.id == captured.view and view.sequence == captured.sequence
          and state.replica.revision == captured.revision and vim.api.nvim_win_is_valid(window)
          and vim.api.nvim_win_get_buf(window) == state.replica.buffer
        if not alive then return false end
        local cursor = vim.api.nvim_win_get_cursor(window)
        local location = buffer.locate(state.replica, cursor[1] - 1, cursor[2])
        return location and vim.deep_equal(location.location, captured.location)
      end
      state.context = require("forge.views.status.status_context").attach({
        document_id = document, workspace = options.workspace or vim.fn.getcwd(), window = window,
        is_alive = function() return state.active and host_current(state) end,
        get_info = function() return state.replica.inventory.context end,
        ignored_paths = function()
          local paths = {}
          for _, file in ipairs(state.replica.inventory.file) do
            if file.section == "ignored" then paths[#paths + 1] = file.path end
          end
          return paths
        end,
        get_about_source = function()
          local inventory = state.replica.inventory
          local source = { head = inventory.head and inventory.head.object, file = {} }
          local has_staged = false
          for _, file in ipairs(inventory.file) do
            if file.section == "staged" then has_staged = true break end
          end
          for _, file in ipairs(inventory.file) do
            if file.section == "staged" or not has_staged and file.section ~= "ignored" then
              source.file[#source.file + 1] = { id = file.id, generation = file.generation, section = file.section }
            end
          end
          return source
        end,
        present = function(presentation) buffer.present_context(state.replica, presentation) end,
        animate = function(role, frame) buffer.animate_context(state.replica, role, frame) end,
        request = function(params, callback) request(state, params, callback, rpc.repository_status_context) end,
        is_input_current = current,
        input_window = function(captured)
          for attached, view in pairs(state.view) do if view.id == captured.view then return attached end end
        end,
        capture_input = function(target, original)
          ---@type integer?
          local window = vim.api.nvim_get_current_win()
          if original then
            window = nil
            for attached, view in pairs(state.view) do if view.id == original.view then window = attached break end end
            if not window then return nil, "Context view closed" end
          end
          if not window or not vim.api.nvim_win_is_valid(window) or vim.api.nvim_win_get_buf(window) ~= state.replica.buffer then return nil, "Context view is not attached" end
          local captured, failure = input.capture(state.replica, view_for(state, window), "context")
          if captured and (captured.location.kind ~= "context" or "status:context:" .. captured.location.role ~= target) then return nil, "Context target changed" end
          return captured, failure
        end,
        refresh_status = function() M.refresh(state) end,
        open_commit = options.open_commit,
        open_pr = options.open_pr, open_about = options.open_about,
        edit_issues = options.edit_issues or function(_, _, captured)
          for attached, view in pairs(state.view) do
            if view.id == captured.view then state.replica.issues_editor.focus(attached) return end
          end
        end,
      })
      require("forge.startup_log").write("status.context.bound", { document = document, elapsed_us = math.floor((vim.uv.hrtime() - post_apply_started) / 1000) })
      require("forge.views.status.issues_editor").attach(state.replica, function(text, callback)
        local window = vim.api.nvim_get_current_win()
        local captured, failure = buffer.capture(state.replica, view_for(state, window), "context",
          { target = { { kind = "context", role = "issues" } } })
        if not captured then notice(failure or "Issues input is unavailable") callback(false) return end
        state.context.save_issues(captured, text, callback)
      end)
      handler = vim.tbl_extend("force", handler, require("forge.views.status.status_context").producer_handlers({
        workspace = options.workspace or vim.fn.getcwd(), window = vim.api.nvim_get_current_win,
        is_alive = function() return state.active and host_current(state) end,
        refresh_status = function() M.refresh(state) end,
        context_info = function() return state.context and state.context.info end,
        status_files = function() return state.replica.inventory.file end,
        submit_commit = function(message)
          request(state, { operation = "commit", document = document, message = message }, function(result, failure)
            if not result or failure then notice(failure or "Missing commit receipt") return end
            if not result.success then
              local details = {}
              for _, target in ipairs(result.target or {}) do
                if target.diagnostic then details[#details + 1] = target.diagnostic end
              end
              notice("Git commit failed: " .. table.concat(details, "\n"))
            elseif state.context then
              state.context.clear_about()
            end
            if result.settlement_diagnostic then notice(result.settlement_diagnostic) end
            if result.refresh_error then notice(result.refresh_error) M.refresh(state) return end
            if type(result.patch) == "table" then
              M.apply_update(state, { document = document, delta = result.patch, body = {}, phase = "settled",
                operation_id = result.operation_id })
            end
            if state.context then state.context.refresh() end
          end)
        end,
        context = function() return state.context end,
      }))
      handler.walkthrough = function()
        require("forge.walkthrough").open({ workspace = options.workspace or vim.fn.getcwd(), window = vim.api.nvim_get_current_win() })
      end
      bind_commands()
    end
    if options.bind ~= false and not options.filename then
      state.diff_questions = state.diff_questions or require("forge.views.status.diff_questions").attach(state.replica)
      vim.api.nvim_create_autocmd("User", { group = state.group, pattern = "ForgeActiveSessionChanged",
        callback = function() M.demand(state) end })
    end
    M.demand(state)
    require("forge.startup_log").write("status.demand.sent", { document = document, elapsed_us = math.floor((vim.uv.hrtime() - post_apply_started) / 1000) })
    require("forge.startup_log").write("status.ready", { document = document,
      post_apply_ms = math.floor((vim.uv.hrtime() - post_apply_started) / 1e6),
      elapsed_ms = math.floor((vim.uv.hrtime() - open_started) / 1e6) })
    state.finish_open()
    state.ready = true
    flush_worktree(state)
    if options.bind ~= false then
      require("forge.startup_log").watch_redraw(state.replica.buffer, document, open_started)
      vim.cmd.redraw()
    end
    if options.on_ready then options.on_ready(state) end
    if state.context then
      vim.schedule(function()
        if not state.active or not host_current(state) then return end
        local context_started = vim.uv.hrtime()
        state.context.refresh()
        require("forge.startup_log").write("status.context.ready", { document = document,
          elapsed_us = math.floor((vim.uv.hrtime() - context_started) / 1000) })
      end)
    end
    end)
  end)
  end
  if options.before_open then options.before_open(start_open) else start_open() end
  return state
end

function M.open_local(options)
  local state = M.open(options)
  vim.api.nvim_buf_set_name(state.replica.buffer, buffer_uri("diff", options.filename) .. "#" .. state.replica.buffer)
  return state
end

function M.open_comparison(options)
  local keymaps = vim.tbl_extend("force", options.keymaps or {}, { stage = false, unstage = false, discard = false })
  return M.open(vim.tbl_extend("force", options, { keymaps = keymaps, comparison = {
    reference = options.reference, worktree = options.worktree == true, path = options.path,
  } }))
end

---@param state ForgeNativeStatus
function M.close(state, on_closed)
  if state.finish_open then state.finish_open("view closed") end
  if not state.active then return end
  state.active = false
  if state.unsubscribe_document then state.unsubscribe_document() state.unsubscribe_document = nil end
  for _, complete in ipairs(state.refresh_callback or {}) do complete(false, "Status document is closed") end
  state.refresh_callback = {}
  if state.commands then state.commands.close() end
  if state.context then state.context.close() end
  if state.stashes then state.stashes.close() end
  if state.diff_questions then state.diff_questions.close() end
  for window, view in pairs(state.view) do close_view(state, window, view) end
  if state.group ~= 0 then vim.api.nvim_del_augroup_by_id(state.group) end
  for _, owner in pairs(state.replica.commit) do
    if owner.unsubscribe then owner.unsubscribe() end
    if not owner.failure then
      request(state, { operation = "close", document = owner.document }, function(_, failure)
        if failure then notice(failure) end
      end)
    end
  end
  request(state, { operation = "close", document = state.document }, function(_, failure)
    if failure and not (state.opening_failed and failure == "unknown status document") then notice(failure) end
    if on_closed then on_closed(failure) end
  end)
  buffer.close(state.replica)
end

---@param runner? fun(method: string, params: table, callback: fun(result: table?, failure: string?))
function M._set_runner_for_test(runner)
  runner_for_test = runner
end

return M
