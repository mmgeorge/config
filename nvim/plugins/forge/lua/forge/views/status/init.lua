local control_keys = require("forge.shared.keymaps").controls
local rpc = require("forge.rpc")
local M = {}
local buffer = require("forge.views.status.render")
local buffer_uri = require("forge.infra.buffer_uri")
local input = require("forge.input")
local history = require("forge.status_history")
local replacement = require("forge.views.status.replacement")
local position = require("forge.views.status.position")
local stashes = require("forge.views.status.stashes")
local perf = require("forge.infra.perf")
local next_document = 0
local MAX_CONCURRENT_DEMANDS = 4
local host_unavailable_message = "Forge host stopped or restarted; refresh or reopen this document"
local moves_changes_by_action = { stage = true, unstage = true, viewed = true, unviewed = true, restore_branch_index = true }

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
---@field keymaps? table<string, ForgeKeymap>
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
---@field demand_active_count? integer
---@field demand_inflight table<integer|string, boolean>
---@field pending_file? table<integer, ForgeFileReservation> Outstanding file moves.
---@field move_input? table<string, {input: ForgeStatusInput, release: fun(update?: table)}> Stage and unstage commands awaiting display.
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
---@field opening_failed? boolean Initial request failed before a usable snapshot arrived.
---@field stashes? ForgeStatusStashes
---@field finish_open? fun(failure?: string) Completes startup timing on ready, failure, or close.
---@field fold_open? {window: table<integer, boolean>, command: string}
---@field navigation? ForgeStatusNavigation
---@field commands? {close: fun(), refresh: fun()}
---@field diff_pending? table<string, boolean>
---@field diff_window? integer
---@field diff_active? boolean
---@field diff_update? table[]
---@field source_pending? table<string, boolean>
---@field context? table
---@field ready? boolean
---@field refresh_epoch? integer
---@field refresh_active? boolean
---@field worktree_changed? boolean
---@field refresh_recover? boolean
---@field refresh_callback? table<integer, fun(success: boolean, failure?: string)>
---@field unsubscribe_document? fun()
---@field diff_questions? ForgeStatusDiffQuestions
---@field count_pending? boolean Whether a cursor-driven count read is in flight.
---@field filter_pass? {revision:integer, filters:ForgeRepoFileFilters, options:table, excluded:table<string, boolean>, done:boolean}

---@param message string
local function notice(message)
  vim.notify(message, vim.log.levels.ERROR, { title = "Forge status" })
end

local function host_current(state)
  if not state.host_generation then return true end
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

local function move_key(input)
  return input.view .. ":" .. input.sequence
end

---Let the user address a moved file again.
---@param state ForgeNativeStatus
---@param origin {view: string, sequence: integer}
---@param update? table Accepted update that displayed the move.
local function release_move(state, origin, update)
  local key = move_key(origin)
  local move = state.move_input and state.move_input[key]
  if not move then return end
  state.move_input[key] = nil
  move.release(update)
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
    local is_demand = params.operation == "demand"
    if is_demand then
      state.demand_active_count = (state.demand_active_count or 0) + 1
      if not state.request_active then state.request_active = "demand" end
    else
      state.request_active = params.operation or method
    end
    local received, request_returned = false, false
    local function receive(result, failure)
      if received then return end
      received = true
      local received_at = vim.uv.hrtime()
      require("forge.startup_log").write("status.response", { document = state.document, operation = params.operation,
        error = failure, elapsed_ms = math.floor((vim.uv.hrtime() - request_started) / 1e6) })
      if result and not failure and not state.host_generation then
        state.host_generation = require("forge.client").host_get_generation()
      end
      local function deliver()
        local callback_started = vim.uv.hrtime()
        require("forge.startup_log").write("status.callback", { document = state.document, operation = params.operation,
          queue_wait_us = math.floor((vim.uv.hrtime() - received_at) / 1000) })
        if not host_current(state) then
          result = nil
          failure = params.operation ~= "close" and host_unavailable_message or nil
        end
        if state.active or params.operation == "close" or params.operation == "expand_gap" then callback(result, failure) end
        if is_demand then
          state.demand_active_count = math.max(0, (state.demand_active_count or 1) - 1)
          if state.request_active == "refresh" or state.demand_active_count > 0 then
            if state.active then M.demand(state) end
            return
          end
        elseif (state.demand_active_count or 0) > 0 then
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
      end
      if request_returned and not vim.in_fast_event() then deliver() else vim.schedule(deliver) end
    end
    if not host_current(state) then receive(nil) return end
    local ok, failure = pcall(function()
      if prepare then prepare() end
      send(params, receive, function(progress)
        require("forge.startup_log").write("status.native.timing", {
          document = state.document, operation = params.operation, timing = progress,
        })
      end)
    end)
    request_returned = true
    if not ok then receive(nil, tostring(failure)) end
  end
  local can_parallel = params.operation == "demand"
    and (state.request_active == "refresh" or state.request_active == "demand")
    and (state.demand_active_count or 0) < MAX_CONCURRENT_DEMANDS
    and #state.request_queue == 0
  if state.request_active and not can_parallel then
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
    request(state, { operation = "close_view", document = state.document, view = view.id }, function(_, failure)
      if failure then notice(failure) end
    end)
  end
end


local function log_apply(update, result, started, applying, batch_size, received_at)
  require("forge.startup_log").write("status.delivery.apply", { document = update.document,
    operation = update.operation_id, phase = update.phase, revision = update.delta.next,
    callback_wait_us = received_at and math.floor((started - received_at) / 1000),
    generations_us = math.floor((applying - started) / 1000), buffer_apply_us = math.floor((vim.uv.hrtime() - applying) / 1000),
    batch_size = batch_size, status = result.kind, text_edits = result.edits, metadata_edits = result.metadata_edits })
end

local function publish_updates(state, usable, received_at)
  local started = vim.uv.hrtime()
  local generations = demand_generations(state, usable)
  local applying = vim.uv.hrtime()
  local result = buffer.apply_updates(state.replica, usable)
  if perf.enabled("diff") then log_apply(usable[#usable], result, started, applying, #usable, received_at) end
  for _, update in ipairs(usable) do
    if update.phase == "accepted" and update.origin and update.document == state.document then
      release_move(state, update.origin, update)
    end
  end
  if result.kind == "Desynchronized" then
    recover(state)
    for _, owner in pairs(state.replica.commit) do if owner.snapshot then recover_commit(state, owner) end end
    return
  end
  if result.kind ~= "Applied" then return end
  retain_demand(state, generations)
  for _, update in ipairs(usable) do
    local owner = history.owner(state.replica, update.document)
    for _, body_page in ipairs(update.body or {}) do
      state.done[owner and history.file_key(owner, body_page.file) or body_page.file] = body_page.more ~= true
    end
  end
  local last = usable[#usable]
  require("forge.startup_log").watch_redraw(state.replica.buffer, state.document, started,
    "status.update.redraw", { operation = last.operation_id, phase = last.phase })
  if state.commands then state.commands.refresh() end
  flush_worktree(state)
  M.demand(state)
end

apply_diff_updates = function(state, updates, received_at)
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
  -- each response on its owning delta for revision and origin validation.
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
      return apply_diff_updates(state, queued, received_at)
    end
    local change = pending[index]
    if not change then return publish_updates(state, queued, received_at) end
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
---@return boolean requested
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
  request(state, { operation = gap and "expand_gap" or "source_section", input = captured, gap = gap }, function(body_page, failure)
    if not state.active then
      if done then done(false) end
      return
    end
    if failure or not body_page then
      notice(failure or "Missing source control response")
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
    local result = buffer.apply_body(replica, body_page)
    if result.kind == "Applied" then
      state.done[file] = body_page.more ~= true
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
  if not state.active or not state.ready or state.request_active or next(state.demand_inflight) or state.replica.status ~= "Applied" then return false end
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
        notice(failure or "Missing diff control response")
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
---@param key integer|string
---@param viewport_limit integer Zero-based inclusive row bound with viewport lookahead.
---@return boolean
local function needs_continuation(state, key, viewport_limit)
  if state.fold_open then return true end
  local model = state.replica.file[key]
  if not model or not model.body then return true end
  local id = type(key) == "number" and ("file:" .. string.format("%.0f", key)) or ("file:" .. key)
  local fold = state.replica.fold and state.replica.fold.record and state.replica.fold.record[id]
  local finish = fold and fold.fold and fold.fold["end"]
  if not finish then return true end
  local _, start_row = state.replica.sequence:position(finish.block)
  if not start_row then return true end
  return start_row + finish.position.row - 1 <= viewport_limit
end

---@param state ForgeNativeStatus
---@return ForgeStatusInput|{commit: string, stash?: ForgeStashTarget, side?: string}|nil
---@return integer|string|nil file_key
local function visible_demand(state)
  local inflight = state.demand_inflight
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
        view = view.id, sequence = view.sequence, action = "demand", location = { kind = "file", id = id } }), id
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
          if not inflight[location.file] then return file_demand(location.file) end
        end
      end
    end
    for id, generation in pairs(state.pending_expansion or {}) do
      local model = state.replica.file[id]
      if not model or model.record.generation ~= generation then
        state.pending_expansion[id] = nil
      elseif not state.done[id] and not inflight[id] then
        return file_demand(id)
      end
    end
    local question_file = state.diff_questions and state.diff_questions.demand(state.done)
    if question_file and not inflight[question_file] then return file_demand(question_file) end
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
        if not state.done[file] and not inflight[file] and needs_continuation(state, file, limit - 1) then
          return file_demand(file)
        end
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
  return state.request_active == "refresh"
    and (state.demand_active_count or 0) < MAX_CONCURRENT_DEMANDS
    and #(state.request_queue or {}) == 0 and state.pending_expansion and next(state.pending_expansion) ~= nil
end

---@param state ForgeNativeStatus
local function can_load_pages_in_parallel(state)
  return state.request_active == "demand"
    and vim.tbl_count(state.demand_inflight) < MAX_CONCURRENT_DEMANDS
    and #(state.request_queue or {}) == 0
end

function M.demand(state)
  if not state.active or not host_current(state) then return end
  if state.diff_questions and state.replica.status == "Applied" then
    local window = vim.fn.win_findbuf(state.replica.buffer)[1]
    if window then state.diff_questions.sync(window, function() M.demand(state) end) end
  end
  local parallel = can_load_pages_in_parallel(state)
  local expanding = expansion_during_refresh(state)
  if not state.active or state.navigation or (state.request_active and not expanding and not parallel) or state.replacement
    or vim.tbl_count(state.demand_inflight) >= MAX_CONCURRENT_DEMANDS or state.scheduled or state.replica.status ~= "Applied" then return end
  state.scheduled = true
  vim.schedule(function()
    state.scheduled = false
    if not host_current(state) then return end
    local expanding_now = expansion_during_refresh(state)
    local parallel_now = can_load_pages_in_parallel(state)
    if not state.active or state.navigation or (state.request_active and not expanding_now and not parallel_now) or state.replacement
      or vim.tbl_count(state.demand_inflight) >= MAX_CONCURRENT_DEMANDS or state.replica.status ~= "Applied" then return end
    if not expanding_now and not parallel_now then prune_commits(state) end
    if state.request_active and not expanding_now and not parallel_now then return end
    if not expanding_now and not parallel_now and state.replica.block_view then
      if require("forge.views.status.filter_files").prepare(state, function(params, receive)
        request(state, params, receive)
      end, function() M.demand(state) end, notice) then return end
    end
    local demand, demand_key = visible_demand(state)
    if expanding_now and not (demand and demand.location and demand.location.kind == "file"
      and demand.document == state.document and state.pending_expansion[demand.location.id]) then return end
    if parallel_now and not (demand and demand_key ~= nil) then return end
    if not demand then
      require("forge.views.status.line_counts").demand(state, rpc.repository_status_document,
        function() return state.active and host_current(state) end, function() M.demand(state) end, notice)
      local fold_open = state.fold_open
      state.fold_open = nil
      if fold_open then
        for window in pairs(fold_open.window) do
          if vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_buf(window) == state.replica.buffer then
            local ids = vim.tbl_keys(state.replica.fold.record)
            for _, id in ipairs(ids) do require("forge.buffer").set_expansion(state.replica, id, true) end
          end
        end
      end
      return
    end
    if state.request_active and not expanding_now and not parallel_now then return end
    if demand.section then M.source_section(state, demand.section, true) return end
    if demand.commit then
      local owner = history.new(state.document, demand.commit, demand.stash, demand.side)
      state.replica.commit[demand.commit] = owner
      owner.unsubscribe = require("forge.client").document_events_subscribe(owner.document, function(event, update, generation)
        vim.schedule(function()
          if not state.active or state.replica.commit[owner.oid] ~= owner
            or state.host_generation and generation ~= state.host_generation then return end
          if event == "status.resync" or not owner.snapshot then recover_commit(state, owner)
          elseif event == "status.update" then M.apply_update(state, update) end
        end)
      end)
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
    state.demand_inflight[demand_key] = true
    local expanded_generation = expanding_now and state.pending_expansion[demand.location.id]
    request(state, { operation = "demand", input = demand }, function(result, failure)
      state.demand_inflight[demand_key] = nil
      if expanded_generation then
        local model = state.replica.file[demand.location.id]
        if not model or model.record.generation ~= expanded_generation
          or result and result.generation ~= expanded_generation then return end
      end
      if failure or not result then
        state.done[demand_key] = true
        if state.pending_expansion then state.pending_expansion[demand_key] = nil end
        notice(failure or "Missing status body response")
        return
      end
      local owner = history.owner(state.replica, result.document)
      result = history.namespace_body(state.replica, result)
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
    M.demand(state)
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
      if result and not bodies and (snapshot or result.base == state.replica.revision) then
        local body_pages = {}
        return prepare_replacement(state, result, body_pages, function(prepared)
          finish(result, nil, snapshot, body_pages, prepared)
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
      if result then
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
  local captured, failure = input.capture(state.replica, view, "navigate")
  if not captured then state.navigation = nil notice(failure or "Cannot capture hunk navigation") return end
  navigation.sequence = captured.sequence
  request(state, { input = captured, forward = navigation.forward }, function(result, request_failure)
    if result and result.body then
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
    local cursor_move = result["effect"]
    if cursor_move then
      local current = vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_cursor(window)
      local position = current and buffer.locate(state.replica, current[1] - 1, current[2])
      if position and position.block == navigation.block and position.position.row == navigation.position.row
          and position.position.column == navigation.position.column then
        buffer.apply_action(state.replica, view, cursor_move)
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
    if not result then return end
    if result.body then
      local applied = buffer.apply_body(session, result.body)
      if applied.kind ~= "Applied" then return end
      state.done[result.body.file] = result.body.more ~= true
    end
    if not current then return end
    if result.location then
      buffer.reveal_line(session, window, result.location, source.screen_row)
    elseif result.more then
      M.reveal_line(state, window, source)
    end
  end)
end

---@param state ForgeNativeStatus
---@param window integer
---@param visual? boolean
---@param stash_only? boolean
---@return boolean
local function drop_stashes(state, window, visual, stash_only)
  local stashes = state.stashes
  if not stashes or not state.replica.stash or #state.replica.stash == 0 then return false end
  local row = vim.api.nvim_win_get_cursor(window)[1] - 1
  local first, last = row, row
  if visual then first, last = require("forge.document_selection").visual_row_range(window) end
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
  stashes.drop(entries)
  return true
end

---Capture a stash command against the target displayed at invocation.
---@param state ForgeNativeStatus
---@param action string
---@param visual? boolean
function M.stash_action(state, action, visual)
  if not host_current(state) then notice(host_unavailable_message) return end
  local window = vim.api.nvim_get_current_win()
  if action == "stash_drop" and not visual and state.diff_questions
    and state.diff_questions.archive_at_cursor(window) then return end
  local stashes = state.stashes
  if not stashes then return end
  if action == "stash_new" then stashes.new(window) return end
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
    if action == "stash_activate" then stashes.activate(entry)
    else stashes.apply(entry, action == "stash_pop") end
    return
  end

  local selection
  if visual then
    local first, last = require("forge.document_selection").visual_row_range(window)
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
    stashes.save(window, { input = captured, selection = selection })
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
  stashes.restore(entry, capture)
end

---@class ForgeStatusCursorRow
---@field cursor integer[]
---@field located? table
---@field location? table
---@field file? ForgeStatusFileModel
---@field block? table Loaded source block under the cursor.
---@field extraction? ForgeGithubBlockAnchor

---@return ForgeStatusCursorRow
local function cursor_row(state, window)
  local cursor = vim.api.nvim_win_get_cursor(window)
  local located = buffer.locate(state.replica, cursor[1] - 1, cursor[2])
  local location = located and located.location
  local file = location and location.kind == "body" and state.replica.file[location.file] or nil
  local block = file and file.body and file.body.block[location.block]
  local link = block and block.metadata.extraction_target
  return { cursor = cursor, located = located, location = location, file = file, block = block,
    extraction = type(link) == "table" and link or nil }
end

---Expand or collapse the replacement or extracted helper on the cursor row.
---@param state ForgeNativeStatus
---@return boolean handled
local function toggle_diff_row(state)
  local window = vim.api.nvim_get_current_win()
  local row = cursor_row(state, window)
  local metadata = row.block and row.block.metadata
  if not metadata then return false end
  if type(metadata.replacement_target) == "string" then
    return source_control(state, view_for(state, window), metadata.replacement_target, "toggle_replacement")
  end
  if not row.extraction or type(metadata.source_anchor) ~= "table" then return false end
  local call = type(metadata.source_anchor.after) == "table" and row.location.block or row.extraction.block
  source_control(state, view_for(state, window), call, "toggle_extraction")
  return true
end

local function visit_extraction(state, window, row)
  if row.file.body.block[row.extraction.block] then
    reveal_extraction(state, window, row.location, row.extraction, row.file.body.revision)
    return
  end
  state.extraction_jump = { window = window, location = row.location, destination = row.extraction, cursor = row.cursor }
  M.demand(state)
end

local function goto_extraction(state)
  local window = vim.api.nvim_get_current_win()
  local row = cursor_row(state, window)
  if row.extraction then visit_extraction(state, window, row) else notice("No extracted helper on this line") end
end

---Open what the cursor addresses inside a row, such as a helper, stash, suggestion or link.
---@return boolean handled
---@return integer? removed_offset Column inside deleted text whose source file should open.
local function open_inline(state, window)
  local row = cursor_row(state, window)
  local removal = row.located and row.located.removal
  if row.extraction and (not row.block.metadata.source_anchor or removal and removal.text == "<inline>") then
    visit_extraction(state, window, row)
    return true
  end
  if row.location and row.location.kind == "stash" then
    M.stash_action(state, "stash_activate", false)
    return true
  end
  local comments = require("forge.views.review.draft_comments")
  local edit, refresh = comments.suggestion_at_cursor(window)
  if edit then
    require("forge.shared.suggestion").confirm_apply(status_workspace(state), edit, { save = true, refresh = refresh })
    return true
  end
  local destination = comments.link_at_cursor(window)
  if destination then
    require("forge.views.harness.source_actions").open_link(status_workspace(state), destination)
    return true
  end
  return false, removal and (row.extraction and 0 or row.cursor[2] - removal.first) or nil
end

---@class ForgeStatusCommand
---@field action string
---@field window integer
---@field view ForgeStatusView
---@field input ForgeStatusInput
---@field selection? {target: table[]}
---@field log fun(event: string, fields?: table) Record a step with the elapsed time since the key press.
---@field started integer
---@field input_at? integer

---Capture the target displayed when the user pressed the key.
---@param state ForgeNativeStatus
---@param action string
---@param visual? boolean
---@param command table Timing fields that begin the command.
---@return ForgeStatusCommand?
local function capture_command(state, action, visual, command)
  local window = vim.api.nvim_get_current_win()
  local view, selection = view_for(state, window), nil
  local moves_changes = moves_changes_by_action[action]
  if visual then
    local first, last = require("forge.document_selection").visual_row_range(window)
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
  command.log("captured", { location = captured and captured.location, revision = captured and captured.revision,
    view = captured and captured.view, sequence = captured and captured.sequence, error = failure })
  if not captured then notice(failure or "Cannot capture status input") return end
  command.action, command.window, command.view = action, window, view
  command.input, command.selection = captured, selection
  return command
end

---@param state ForgeNativeStatus
---@param command ForgeStatusCommand
---@param removed_offset? integer
local function open_target(state, command, removed_offset)
  local captured = command.input
  if state.context and captured.location.kind == "context" then
    state.context.activate("status:context:" .. captured.location.role)
    return
  end
  if removed_offset then captured.action = "open_removed" end
  local file = captured.location.kind == "file" and state.replica.file[captured.location.id]
  local function open()
    request(state, { operation = "open_target", input = captured }, function(target, failure)
      if failure or not target then notice(failure or "Missing file target") return end
      if target.kind == "open_file" then
        if removed_offset then target.column = target.column + removed_offset end
        target.layout = require("forge.infra.config").options.status_open_target == "buffer" and "current" or "tab"
      end
      buffer.apply_action(state.replica, command.view, target)
    end, nil, function()
      -- File identities survive refresh. Keep the clicked file, but use the
      -- revision published by the requests ahead of this one.
      local current = file and state.replica.file[captured.location.id]
      if current and captured.document == state.document
        and current.record.path == file.record.path and current.record.section == file.record.section then
        captured.revision = state.replica.revision
      end
    end)
  end
  if not state.refresh_active then open() return end
  -- Refresh may require a second snapshot request and asynchronous rendering.
  -- Wait for that commit, not merely the first transport response.
  state.refresh_callback = state.refresh_callback or {}
  state.refresh_callback[#state.refresh_callback + 1] = function(success)
    if success and state.active then open() end
  end
end

local function cancel_advance(state, command)
  local advance = state.replica.advance[command.window]
  if advance and advance.sequence == command.input.sequence then state.replica.advance[command.window] = nil end
end

local function announce_review(state)
  local head = state.replica.inventory.head
  vim.api.nvim_exec_autocmds("User", { pattern = "ForgeBranchReviewChanged",
    data = { document = state.document, workspace = state.replica.workspace, base = head.object,
      checkout = head.checkout } })
end

---Mark the captured rows viewed or unviewed.
---@param state ForgeNativeStatus
---@param command ForgeStatusCommand
---@param release fun()
local function mark_reviewed(state, command, release)
  local captured, selection = command.input, command.selection
  local before = captured.location.kind == "file" and state.replica.file[captured.location.id]
  request(state, { operation = "review", input = captured, selection = selection }, function(result, failure)
    release()
    if failure or not result then
      cancel_advance(state, command)
      notice(failure or "Missing branch review result")
      return
    end
    if result.next == result.base then return end
    apply_diff_updates(state, { { document = result.document, delta = result, body = {}, origin = captured } })
    announce_review(state)
  end, nil, function()
    local current = before and state.replica.file[captured.location.id]
    if current and not selection and current.record.path == before.record.path
      and current.record.section == before.record.section and current.record.generation == before.record.generation then
      captured.revision = state.replica.revision
    end
  end)
end

---Confirm, then restore the captured rows of the index to the branch version.
---@param state ForgeNativeStatus
---@param command ForgeStatusCommand
local function restore_branch_index(state, command)
  local replica, captured, selection = state.replica, command.input, command.selection
  local dialogs = require("forge.views.status.dialogs")
  local message, files = dialogs.restore_index_message(replica, captured, selection)
  if not message or not files then notice("Select a file, hunk, or changed lines") return end
  local root = status_workspace(state)
  local function unsaved() return dialogs.unsaved_discard_error(root, files) end
  local blocked = unsaved()
  if blocked then notice(blocked) return end
  require("forge.infra.confirm").open(message, function()
    if not state.active or not host_current(state) or not command.view.active
      or state.view[command.window] ~= command.view
      or replica.revision ~= captured.revision then notice("Branch comparison changed. Select the change again.") return end
    blocked = unsaved()
    if blocked then notice(blocked) return end
    request(state, { operation = "restore_branch_index", input = captured, selection = selection }, function(result, failure)
      if failure or not result then notice(failure or "Missing branch review result") return end
      publish_snapshot(state, result, function(applied)
        if applied.kind == "Applied" or applied.kind == "Superseded" then M.demand(state) end
      end, captured)
      announce_review(state)
    end, nil, function()
      blocked = unsaved()
      if blocked then error(blocked, 0) end
    end)
  end)
end

---@param state ForgeNativeStatus
---@param captured ForgeStatusInput
---@param result ForgeRepoStatusWrite
local function finish_write(state, captured, result)
  if not result.success then
    for _, target in ipairs(result.target or {}) do
      if target.diagnostic then notice(target.diagnostic) end
    end
  end
  if result.settlement_diagnostic then notice(result.settlement_diagnostic) end
  if result.patch then
    M.apply_update(state, { document = state.document, delta = result.patch, body = {}, operation_id = result.operation_id or 0,
      phase = "settled", origin = captured })
  else M.refresh(state) end
end

---Remember a stage or unstage until its accepted update is displayed.
---@param state ForgeNativeStatus
---@param command ForgeStatusCommand
---@param release fun()
local function track_move(state, command, release)
  state.move_input = state.move_input or {}
  state.move_input[move_key(command.input)] = { input = command.input, release = function(update)
    release()
    if not update then return end
    command.log("visible", { operation = update.operation_id, native_us = update.elapsed_us })
    require("forge.startup_log").watch_redraw(state.replica.buffer, state.document, command.input_at or command.started,
      "status.action.redraw", { operation = update.operation_id, action = command.action, action_id = tostring(command.started) })
    vim.schedule(function() command.log("loop_resumed") end)
  end }
end

---Move the captured rows between the index and the worktree.
---@param state ForgeNativeStatus
---@param command ForgeStatusCommand
---@param release fun()
local function move_index(state, command, release)
  local captured = command.input
  track_move(state, command, release)
  command.log("submit")
  request(state, { operation = "input", input = captured, selection = command.selection }, function(result, failure)
    command.log("response", { operation = result and result.operation_id, error = failure,
      router_serialization_us = result and result.router_serialization_us })
    if failure or not result or result.operation_id == 0 then cancel_advance(state, command) end
    if failure or not result then
      release_move(state, captured)
      notice(failure or "Missing Git write outcome")
      return
    end
    -- Unstaging an ignored file writes the ignore list and returns its receipt.
    if not result.update and not result.accepted_revision then
      release_move(state, captured)
      finish_write(state, captured, result)
      return
    end
    if result.update then M.apply_update(state, result.update) end
    local revision = result.accepted_revision or result.update.delta and result.update.delta.next
    if not revision or result.update and result.update.resync or state.replica.revision >= revision then
      release_move(state, captured)
    end
  end)
end

---Submit an ignore or a confirmed discard and wait for its receipt.
---@param state ForgeNativeStatus
---@param command ForgeStatusCommand
---@param release fun()
local function write_worktree(state, command, release)
  command.log("submit")
  request(state, { operation = "input", input = command.input, selection = command.selection }, function(result, failure)
    command.log("response", { operation = result and result.operation_id, error = failure })
    release()
    if failure or not result then
      notice(failure or "Missing Git write outcome")
      return
    end
    finish_write(state, command.input, result)
  end)
end

---@param state ForgeNativeStatus
---@param command ForgeStatusCommand
---@param release fun()
local function confirm_discard(state, command, release)
  local replica, generation, view = state.replica, state.host_generation, command.view
  local message = require("forge.views.status.dialogs").discard_message(replica, command.input, command.selection)
  if not message then notice("Select a file, hunk, or changed lines") return end
  require("forge.infra.confirm").open(message, function()
    if not host_current(state) or state.host_generation ~= generation then notice(host_unavailable_message) return end
    if not state.active or state.replica ~= replica or not view.active or state.view[command.window] ~= view then
      notice("input view is no longer current")
      return
    end
    if view.sequence >= 9007199254740991 then notice("input sequence exhausted") return end
    view.sequence = view.sequence + 1
    command.input.sequence = view.sequence
    write_worktree(state, command, release)
  end)
end

local function start_command(state, action)
  local started = vim.uv.hrtime()
  local log = require("forge.startup_log")
  local input_at = log.input_time(state.replica.buffer)
  log.write("status.action.enter", { document = state.document, action = action, action_id = tostring(started),
    input_to_handler_us = input_at and math.floor((started - input_at) / 1000) }, started)
  return { started = started, input_at = input_at, log = function(event, fields)
    log.write("status.action." .. event, vim.tbl_extend("force", { document = state.document, action = action,
      action_id = tostring(started), elapsed_us = math.floor((vim.uv.hrtime() - started) / 1000) }, fields or {}))
  end }
end

---Run a Status command on the row or Visual range under the cursor.
---@param state ForgeNativeStatus
---@param action string
---@param visual? boolean
---@return boolean? handled Whether `toggle_diff_row` found a row to toggle.
function M.action(state, action, visual)
  local started = start_command(state, action)
  if not host_current(state) then notice(host_unavailable_message) return end
  state.navigation, state.extraction_jump = nil, nil
  if action == "ask" then
    state.diff_questions = state.diff_questions or require("forge.views.status.diff_questions").attach(state.replica)
    state.diff_questions.open(visual)
    return
  end
  if action == "toggle_diff_row" then return toggle_diff_row(state) end
  if action == "goto_extraction" then goto_extraction(state) return end
  local window = vim.api.nvim_get_current_win()
  if action == "discard" and drop_stashes(state, window, visual == true, true) then return end
  local handled, removed_offset
  if action == "open" and not visual then handled, removed_offset = open_inline(state, window) end
  if handled then return end
  local command = capture_command(state, action, visual, started)
  if not command then return end
  if action == "open" then open_target(state, command, removed_offset) return end
  local release = function() end
  if visual then
    vim.api.nvim_feedkeys(vim.api.nvim_replace_termcodes("<Esc>", true, false, true), "nx", false)
  else
    local submit, release_file = position.reserve_file(state, window, command.input)
    if not submit then return end
    release = release_file or release
  end
  position.begin(state.replica, window, command.input, command.selection)
  if action == "restore_branch_index" then restore_branch_index(state, command)
  elseif action == "viewed" or action == "unviewed" then mark_reviewed(state, command, release)
  elseif action == "discard" then confirm_discard(state, command, release)
  elseif action == "stage" or action == "unstage" then move_index(state, command, release)
  else write_worktree(state, command, release) end
end

---@param state ForgeNativeStatus
---@param update table
function M.apply_update(state, update, received_at)
  if not state.active or not host_current(state) then return end
  local move = update.phase == "accepted" and type(update.origin) == "table" and state.move_input
    and state.move_input[move_key(update.origin)]
  if move then update.origin = move.input end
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
  apply_diff_updates(state, { update }, received_at)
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
    demand_inflight = {}, scheduled = false, done = {}, group = 0 }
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
  state.unsubscribe_document = require("forge.client").document_events_subscribe(document, function(event, update, generation)
    local received_at = vim.uv.hrtime()
    vim.schedule(function()
      if not state.active or (state.host_generation and generation ~= state.host_generation) then return end
      if event == "status.changed" then
        for _, diagnostic in ipairs(update.diagnostic or {}) do notice(diagnostic) end
        state.worktree_changed = true
        flush_worktree(state)
      elseif event == "status.resync" then recover(state)
      elseif event == "status.update" then M.apply_update(state, update, received_at) end
    end)
  end)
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
        if not visual and state.diff_questions and state.diff_questions.archive_at_cursor(window) then return end
        if require("forge.views.review.draft_comments").annotation_at_cursor(window) then return end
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
    require("forge.views.harness.model_settings").change_effort(direction, harness)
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
      return state.diff_questions and require("forge.views.review.draft_comments").toggle_thread_fold(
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
  vim.keymap.set("n", control_keys.open_folds, function()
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
  if options.comparison then
    opening.operation = "comparison"
    opening.reference, opening.worktree = options.comparison.reference, options.comparison.worktree == true
    opening.path = options.comparison.path and vim.base64.encode(options.comparison.path) or nil
  elseif options.filename then
    opening.operation, opening.filename, opening.workspace = "local", options.filename, nil
  end
  local function start_open()
  require("forge.startup_log").write("status.open.request", { document = document })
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
    require("forge.startup_log").write("status.snapshot.apply", { document = document, files = #result.file })
    buffer.apply_snapshot(state.replica, result, function(applied)
    if not state.active or (applied.kind ~= "Applied" and applied.kind ~= "Superseded")
      or state.replica.status ~= "Applied" then return end
    result = state.replica.inventory
    if result.view.kind == "status" then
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
    if result.context then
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
  preferences.load(options.workspace, function(settings)
    if not state.active then return end
    preferences.apply(opening, settings)
    if options.before_open then options.before_open(start_open) else start_open() end
  end)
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

return M
