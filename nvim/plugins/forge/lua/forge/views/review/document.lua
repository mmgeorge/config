local control_keys = require("forge.shared.keymaps").controls
local M = {}
local rpc = require("forge.rpc")
local buffer = require("forge.buffer")
local editable = require("forge.editable")
local input = require("forge.input")
local diff_view = require("forge.shared.diff_view")
local effects = require("forge.effects")
local log = require("forge.startup_log")
local field_editor = require("github.field_editor")
local description_markdown = require("forge.description_markdown")
local document_window = require("github.document_window")
local finish_close
local dispatch_save
local dispatch_lifecycle
local load_actor
local save_draft_from_composer
---@class ForgeReviewSave
---@field region? string
---@field text table<string, string> Native field values accepted by the latest save action.
---@field capture? table[]
---@type table<string, table>
local retained = {}
local CACHE_LIMIT = 8
-- Times a session is asked to correct a walkthrough the host rejected before the failure is reported.
local WALKTHROUGH_REPAIR_LIMIT = 2

--- Take the host's committed draft as the only saved draft projection.
--- A retained submission freezes draft edits and exposes `gB` recovery at once.
---@param state table
---@param draft ForgeReviewDraft?
local function adopt_draft(state, draft)
  state.draft = draft
  local submission = draft and draft.submission
  state.submission_recovery = nil
  if submission and submission.phase ~= "running" then
    state.submission_recovery = submission.operation_id
  end
  require("forge.review_comments").project_drafts(state, draft)
end

---@param state table
local function retain(state)
  if not state.cache_key then return end
  if not retained[state.cache_key] and vim.tbl_count(retained) >= CACHE_LIMIT then
    local oldest
    for _, candidate in pairs(retained) do
      if candidate.hidden and not vim.bo[candidate.replica.buffer].modified
        and (not oldest or candidate.load_started < oldest.load_started) then oldest = candidate end
    end
    if oldest then finish_close(oldest, true) end
  end
  retained[state.cache_key] = state
end

local function request(state, operation, params, callback)
  local method = rpc.method_name(operation)
  local client = require("forge.client")
  local dispatch_generation = client.host_get_generation()
  -- An open on a cold client has no host until transport admission.
  if operation == rpc.github.review_document_open and not client.host_is_accepting() then
    dispatch_generation = nil
  end
  local started = vim.uv.hrtime()
  log.write("pr.request", { load_id = state.load_id, document = state.document, method = method })
  local delivered = false
  local function receive(result, failure)
    if delivered then return end
    delivered = true
    local generation = dispatch_generation or client.host_get_generation()
    local received = vim.uv.hrtime()
    local function deliver()
      log.write("pr.response", { load_id = state.load_id, document = state.document, method = method,
        elapsed_us = math.floor((received - started) / 1000), schedule_us = math.floor((vim.uv.hrtime() - received) / 1000),
        failed = failure ~= nil, timing = type(result) == "table" and result.timing or nil })
      if generation ~= client.host_get_generation() then
        if state.generation and state.generation ~= generation then return end
        state.host_lost = true
        callback(nil, "Review host changed before response delivery. Local drafts remain in this buffer.")
        return
      end
      local current = state.active and (state.shown or not state.is_current or state.is_current())
      if not current and operation ~= rpc.github.review_document_close then
        if state.active then finish_close(state) end
        if operation == rpc.github.review_document_open
          and type(result) == "table" and type(result.document) == "string" and result.document ~= state.document then
          request(state, rpc.github.review_document_close, { document = result.document }, function() end)
        end
        return
      end
      if operation ~= rpc.github.review_document_close and not state.explicit_repository
        and require("github.repo_cache").hostname() ~= state.hostname then
        callback(nil, "GitHub hostname changed during review request")
      else callback(result, failure) end
    end
    vim.schedule(deliver)
  end
  local ok, failure = pcall(operation, params, receive)
  if not ok then receive(nil, tostring(failure)) end
end

---@param state table
local function revalidate(state, initial)
  if state.revalidating or state.initial_section_loading then return end
  state.revalidating = true
  local params = { document = state.document, directory = state.directory }
  request(state, rpc.github.review_document_header_load, vim.tbl_extend("force", params, { initial = initial }), function(_, failure)
    if failure then state.notice(tostring(failure)) end
    request(state, rpc.github.review_document_load, params, function(result, load_failure)
      if load_failure then state.notice(tostring(load_failure)) end
      for _, diagnostic in ipairs(result and result.diagnostic or {}) do state.notice(diagnostic) end
      state.revalidating = false
      M.refresh(state)
    end)
  end)
end

local function failed(state, failure)
  state.failure = tostring(failure)
  state.notice(state.failure)
end

local function watch_diff_redraw(state)
  local pending = state.diff_redraw
  if not pending or state.replica.revision < pending.revision then return end
  state.diff_redraw = nil
  log.watch_redraw(state.replica.buffer, state.document, pending.started, "pr.diff.redraw",
    { path = pending.path, commit = pending.commit, load_id = state.load_id })
end

local function defer_projection(state)
  state.snapshot_required = true
  state.refresh_pending = true
end

--- Apply a host delivery's patches through the renderer that owns the visible buffer.
---@param state table
---@param patch table[]
---@param inline_anchor? table<string, ForgeReviewCommentAnchor>
---@return boolean applied False after reporting a patch the buffer rejected.
local function apply_patches(state, patch, inline_anchor)
  for _, entry in ipairs(patch) do
    local applied
    if state.local_comment_view then
      applied = require("forge.review_comments").apply_patch(state, entry, inline_anchor)
    else
      applied = buffer.apply_patch(state.replica, entry)
    end
    if applied.kind ~= "Applied" and applied.kind ~= "Deferred" then
      failed(state, applied.reason or applied.kind)
      return false
    end
    if applied.kind == "Deferred" then defer_projection(state) end
  end
  return true
end

--- Take the host's walkthrough for this pull request.
---@param state table
---@param presentation ForgeReviewWalkthrough? Absent when the pull request has none.
---@return boolean changed The cards and title bar need drawing again.
local function adopt_walkthrough(state, presentation)
  if presentation == vim.NIL then presentation = nil end
  if vim.deep_equal(state.walkthrough, presentation) then return false end
  state.walkthrough = presentation
  if state.walkthrough_step and state.walkthrough_step > (presentation and #presentation.step or 0) then
    state.walkthrough_step = nil
  end
  return true
end

--- Draw the walkthrough's cards and title bar status after either changed.
---@param state table
local function draw_walkthrough(state)
  if state.local_comment_view then state.replica.project_source() end
  if state.commands then state.commands.refresh() end
end

local function finish_refresh(state, ok)
  local waiter = state.refresh_waiter or {}
  state.refresh_waiter = {}
  for _, callback in ipairs(waiter) do callback(ok) end
end

local function load_initial_sections(state)
  if not state.active or state.initial_section_loading then return end
  state.initial_section_loading = true
  request(state, rpc.github.review_document_load, {
    document = state.document,
    directory = state.directory,
  }, function(result, failure)
    state.initial_section_loading = false
    state.initial_sections_complete = true
    log.write("pr.sections.ready", { load_id = state.load_id, document = state.document,
      elapsed_us = math.floor((vim.uv.hrtime() - state.load_started) / 1000) })
    if failure then failed(state, failure) end
    for _, diagnostic in ipairs(result and result.diagnostic or {}) do failed(state, diagnostic) end
    M.refresh(state)
  end)
end

finish_close = function(state, dispose)
  if state.final_comment_window then
    require("forge.infra.popup_window").close(state.final_comment_window, false)
  end
  if not dispose and state.replica and vim.api.nvim_buf_is_loaded(state.replica.buffer)
    and (state.cache_key and retained[state.cache_key] == state
      or vim.bo[state.replica.buffer].modified or editable.suspend_generated_text(state.replica.editable)
      or state.saving or state.pending_operation or state.comment_running
      or state.draft_running or state.submission_running or state.lifecycle_running
      or state.save_recovering) then
    state.closing, state.hidden = false, true
    if state.view then state.closed_view = state.view input.close(state.view) state.view = nil end
    for _, view in pairs(state.window_view or {}) do input.close(view) end
    state.window_view = nil
    document_window.unmount(state)
    return
  end
  if state.cache_key and retained[state.cache_key] == state then retained[state.cache_key] = nil end
  state.active = false
  description_markdown.detach(state.markdown)
  state.markdown = nil
  if state.walkthrough_run then
    if state.walkthrough_run.stop then state.walkthrough_run.stop() end
    state.walkthrough_run = nil
  end
  if state.commands then state.commands.close() state.commands = nil end
  if state.view then input.close(state.view) end
  for _, view in pairs(state.window_view or {}) do input.close(view) end
  state.window_view = nil
  if state.group then pcall(vim.api.nvim_del_augroup_by_id, state.group) end
  if state.replica then
    document_window.unmount(state)
    buffer.close(state.replica, { preserve_buffer = state.unloading })
    if not state.unloading and vim.api.nvim_buf_is_valid(state.replica.buffer) then pcall(vim.api.nvim_buf_delete, state.replica.buffer, { force = true }) end
  end
  if state.document then request(state, rpc.github.review_document_close, { document = state.document }, function(_, failure)
    if failure then state.notice(failure) end
  end) end
end

local function operation_busy(state)
  return state.completing or state.saving or state.comment_running or state.lifecycle_running or state.save_recovering
end

--- Report whether a PR field or published comment publication must wait. Submission has its own
--- state and does not block behind the generic `saving` flag, so it never appears here.
local function publication_unavailable(state, comment_recovery)
  if not state.active or state.host_lost or state.save_uncertain or state.rebinding
    or state.submission_recovery or operation_busy(state) then return true end
  if not comment_recovery then
    for _, comment in pairs(state.comment_by_region or {}) do
      if comment.uncertain then return true end
    end
  end
  return false
end

local function settled(state)
  if M.drain_diff_controls(state) then return end
  if publication_unavailable(state) then return end
  local pending = state.pending_operation
  if pending then
    if pending.kind == "save" then dispatch_save(state)
    elseif pending.kind == "comment" then M.comment(state)
    elseif pending.kind == "lifecycle" then dispatch_lifecycle(state) end
    return
  end
  if not state.replica or state.rendering or state.resizing or state.action_running
    or not state.local_comment_view and editable.suspend_generated_text(state.replica.editable) then return end
  if state.effect_pending and state.replica.status == "Applied" then
    effects.apply(state.replica, state.view, state.effect_pending)
    state.effect_pending = nil
  end
  if state.closing then finish_close(state)
  elseif state.refresh_pending then M.refresh(state)
  elseif state.resize_pending then M.resize(state)
  elseif state.activation_pending and state.view_ready then M.activate(state) end
end

local function notify_operation(state, callback, result, failure)
  if not callback then return end
  local completing = state.completing
  state.completing = true
  local received, callback_failure = pcall(callback, result, failure)
  state.completing = completing
  if not received then failed(state, callback_failure) end
end

local function queue_operation(state, operation)
  local previous = state.pending_operation
  state.pending_operation = operation
  if previous then
    notify_operation(state, previous.callback, nil, "A newer explicit review operation replaced this queued operation")
  end
end

function M.attach_fold_window(state, window)
  if not state.active or not state.replica or not vim.api.nvim_win_is_valid(window)
    or vim.api.nvim_win_get_buf(window) ~= state.replica.buffer then return end
  require("forge.nodes").attach(state.replica, window)
  if state.view and window == vim.api.nvim_get_current_win() then
    state.window_view = state.window_view or { [state.view.window] = state.view }
    local view = state.window_view[window]
    if not view or not view.active then
      view = M.open_view(state, window)
      state.window_view[window] = view
    end
    if view ~= state.view then
      state.window, state.view, state.view_ready = window, view, view.ready == true
      if not state.view_ready then M.resize(state) end
    end
  end
  state.fold_initialized = state.fold_initialized or {}
  state.fold_initialized[window] = state.fold_initialized[window] or {}
  for identity in pairs(state.replica.fold and state.replica.fold.record or {}) do
    state.fold_initialized[window][identity] = true
  end
end



---@param state table
---@return string?
function M.editable_region(state)
  local replica = state.replica
  if not replica or not replica.editable.native or replica.editable.fault
    or vim.api.nvim_get_current_buf() ~= replica.buffer then return nil end
  return field_editor.current(replica.editable)
end

---@param state table
function M.sync_editing(state)
  if not state.active or not state.replica or vim.api.nvim_get_current_buf() ~= state.replica.buffer then return end
  local region = M.editable_region(state)
  vim.bo[state.replica.buffer].modifiable = region ~= nil
  if state.commands then state.commands.sync_editing() end
end

---Keep the PR description's rendered Markdown bound to the current buffer and
---editable state, and restyle it when its text changed.
---
---Overview publishes the description as the editable `body` region. Batched
---mode has no description, and a rebind replaces the replica, so this attaches,
---replaces, or releases the description renderer to match.
---@param state table
function M.sync_markdown(state)
  local replica = state.replica
  local native = replica and replica.editable.native
  if state.active and replica and not native and replica.region_owner.body then
    if state.markdown then description_markdown.refresh(state.markdown)
    else state.markdown = description_markdown.attach_snapshot(replica) end
    return
  end
  if not state.active or not native or not native.anchor or not native.anchor.body then
    description_markdown.detach(state.markdown)
    state.markdown = nil
    return
  end
  if state.markdown and state.markdown.active and state.markdown.options.editable == replica.editable
    and state.markdown.options.buffer == replica.buffer then
    description_markdown.refresh(state.markdown)
    return
  end
  description_markdown.detach(state.markdown)
  state.markdown = description_markdown.attach({
    buffer = replica.buffer, editable = replica.editable, region = "body",
    id = state.document .. ":description", reveal_cursor = true,
  })
end

---@param state table
function M.sync_dirty(state)
  local replica = state.replica
  if not replica or not replica.editable.native or not state.fields then return end
  local dirty = field_editor.dirty(state)
  for _, comment in pairs(state.comment_by_region or {}) do
    if comment.dirty or comment.uncertain then dirty = true break end
  end
  vim.bo[replica.buffer].modified = dirty
end

local function attach_comments(state, delivery, recovery)
  require("forge.review_comments").attach(state, delivery, recovery, function()
    M.sync_editing(state)
    M.sync_dirty(state)
  end)
end

local function edit_published_comment(state, comment)
  require("forge.review_comments").edit_published(state, comment, function(command, completed)
    M.sync_dirty(state)
    return M.comment(state, command, completed)
  end)
end

---Attach projected rows before resolving the physical description range.
---@param state table
---@param delivery ForgeGithubReviewMaterialization
function M.present(state, delivery)
  if delivery.comment and not state.local_comment_view then
    attach_comments(state, delivery)
  end
  M.sync_markdown(state)
end

local function mount_editor(state)
  vim.bo[state.replica.buffer].buftype = "acwrite"
  document_window.mount(state, state.window, state.background)
  state.background = nil
  state.shown = true
  retain(state)
  state.view = M.open_view(state)
  M.attach_fold_window(state, state.window)
  M.resize(state)
  if state.on_open then state.on_open(state) end
end

function M.refresh(state, callback)
  if not state.active or not state.document then return end
  state.refresh_waiter = state.refresh_waiter or {}
  if callback then state.refresh_waiter[#state.refresh_waiter + 1] = callback end
  if state.rebinding then state.refresh_pending = true return end
  if state.saving or state.pending_operation or state.overview_requested and state.batched_running then
    state.refresh_pending = true
    return
  end
  if state.rendering or state.resizing or state.action_running then state.refresh_pending = true return end
  if state.replica and not state.local_comment_view and editable.suspend_generated_text(state.replica.editable) then
    state.refresh_pending = true
    return
  end
  state.refresh_pending, state.rendering = false, true
  local save_generation = state.save_generation
  local overview = state.overview_requested
  local width = require("forge.width").capture(vim.api.nvim_win_is_valid(state.window) and state.window or vim.api.nvim_get_current_win())
  request(state, rpc.github.review_document_render, { document = state.document, width = width, overview = overview or nil }, function(delivery, failure)
    local apply_started = vim.uv.hrtime()
    state.rendering = false
    if failure or type(delivery) ~= "table" then
      if not state.refresh_pending then
        failed(state, failure or "Missing native review presentation")
        finish_refresh(state, false)
      end
      settled(state)
      return
    end
    if delivery.field and save_generation == state.save_generation then state.fields = delivery.field end
    local walkthrough_changed = adopt_walkthrough(state, delivery.walkthrough)
    local attached = state.local_comment_view ~= nil
    state.replica.source_projected = delivery.comment ~= nil or attached
    local applied
    if attached then
      applied = require("forge.review_comments").apply_snapshot(state, delivery)
      if applied.kind == "Applied" then state.snapshot_required = nil end
    elseif state.replica.revision == nil or state.snapshot_required then
      applied = buffer.apply_snapshot(state.replica, delivery.snapshot)
      if applied.kind == "Applied" then state.snapshot_required = nil end
    elseif delivery.patch and delivery.patch ~= vim.NIL then applied = buffer.apply_patch(state.replica, delivery.patch)
    elseif delivery.snapshot and delivery.snapshot.revision == state.replica.revision then
      applied = { kind = "Applied" }
    else
      failed(state, "Native review presentation has a missing revision")
      finish_refresh(state, false)
      return
    end
    if applied.kind ~= "Applied" and applied.kind ~= "Deferred" then
      failed(state, applied.reason or applied.kind)
      finish_refresh(state, false)
      return
    end
    if applied.kind == "Deferred" then
      if attached then
        state.snapshot_required = true
        finish_refresh(state, false)
        return
      end
      defer_projection(state)
    end
    if applied.kind == "Applied" and delivery.snapshot.revision == state.replica.revision then
      if overview then state.overview_requested = nil end
      local displayed = type(delivery.draft) == "table" and "batched" or "overview"
      if state.mode ~= displayed then
        state.mode = displayed
        if state.bind_commands then state.bind_commands() end
      end
    end
    if applied.kind == "Applied" and delivery.diff_view then state.diff_view = delivery.diff_view if state.commands then state.commands.refresh() end end
    if not state.shown and applied.kind == "Applied" then
      if not state.is_current() then
        finish_refresh(state, false)
        finish_close(state)
        return
      end
      mount_editor(state)
    end
    if applied.kind == "Applied" then M.present(state, delivery) end
    -- A snapshot the buffer already holds applies without a render, so a walkthrough that
    -- arrived with it would otherwise stay undrawn.
    if walkthrough_changed then draw_walkthrough(state) end

    M.sync_editing(state)
    M.sync_dirty(state)
    if applied.kind == "Applied" then watch_diff_redraw(state) end
    log.write("pr.presentation.applied", { load_id = state.load_id, document = state.document,
      apply_us = math.floor((vim.uv.hrtime() - apply_started) / 1000),
      elapsed_us = math.floor((vim.uv.hrtime() - state.load_started) / 1000), rows = state.replica.row_count })
    log.watch_redraw(state.replica.buffer, state.document, state.load_started, "pr.redraw",
      { load_id = state.load_id, phase = state.initial_sections_complete and "sections" or "header" })
    finish_refresh(state, true)
    settled(state)
    if state.pending_snapshot then M.refresh_snapshot(state, state.pending_snapshot) end
  end)
end

function M.refresh_snapshot(state, snapshot)
  if not state.active then return end
  state.pending_snapshot = snapshot
  if not state.shown or state.rendering or state.snapshot_refreshing or state.revalidating or state.initial_section_loading then return end
  state.pending_snapshot, state.snapshot_refreshing = nil, true
  request(state, rpc.github.review_document_header_load, { document = state.document, directory = state.directory, initial = snapshot }, function(result, failure)
    state.snapshot_refreshing = false
    if failure then failed(state, failure) end
    if type(result) == "table" and result.comparison_changed then load_initial_sections(state) else M.refresh(state) end
  end)
end

function M.resize(state)
  if not state.active or state.rebinding or not state.view then return end
  local view = state.view
  if state.rendering or state.resizing or state.action_running or state.view_ready
    and (state.refresh_pending or not state.local_comment_view and editable.suspend_generated_text(state.replica.editable)) then
    state.resize_pending = true
    return
  end
  state.resize_pending, state.resizing = false, view
  local width = require("forge.width").capture(view.window)
  request(state, rpc.github.review_document_view_set, { document = state.document, view = view.id, width = width }, function(delivery, failure)
    if state.resizing ~= view then return end
    state.resizing = false
    if failure then failed(state, failure) settled(state) return end
    if type(delivery) == "table" and state.local_comment_view and delivery.snapshot then
      local applied = require("forge.review_comments").apply_snapshot(state, delivery)
      if applied.kind == "Applied" then state.snapshot_required = nil
      elseif applied.kind == "Deferred" then defer_projection(state)
      else failed(state, applied.reason or applied.kind) end
    elseif type(delivery) == "table" and delivery.patch and delivery.patch ~= vim.NIL then
      local applied = buffer.apply_patch(state.replica, delivery.patch)
      if applied.kind ~= "Applied" and applied.kind ~= "Deferred" then failed(state, applied.reason or applied.kind) return end
      if applied.kind == "Deferred" then defer_projection(state) end
    end
    view.ready = true
    if state.view ~= view then settled(state) return end
    state.view_ready = true
    M.sync_editing(state)
    settled(state)
  end)
end

---@param effect any
---@return boolean
local function is_compose_effect(effect)
  return type(effect) == "table" and (effect.kind == "compose_comment" or effect.kind == "compose_reply")
end

--- Open the composer requested by an Overview action once Review has drawn. Overview never creates a draft.
--- A reply's target is the published thread, which Review finds after the render.
---@param state table
---@return fun()? Refresh callback, or nil when no composer is pending.
local function open_pending_compose(state)
  local reply, comment_wanted = state.pending_reply, state.pending_compose
  state.pending_reply, state.pending_compose = nil, nil
  if not reply and not comment_wanted then return nil end
  return function()
    if not state.active or state.mode ~= "batched" then return end
    if reply then
      require("forge.review_comments").compose_reply(state, reply, save_draft_from_composer(state))
    else
      M.add_comment(state)
    end
  end
end

--- Carry out a compose effect from an input action. Overview enters Review first and opens the composer after the render.
---@param state table
---@param delivery table
local function open_compose_effect(state, delivery)
  if delivery.effect.kind == "compose_reply" then
    if type(delivery.comment) == "table" then M.focus_comment(state, delivery.comment, true) end
    M.reply_comment(state)
  elseif state.mode == "batched" then
    M.add_comment(state)
  else
    state.pending_compose = true
    M.begin_batched(state)
  end
end

---Request a continuation only at a published boundary in an open file.
local function observe_pages(state)
  if state.page_scheduled then return end
  state.page_scheduled = true
  vim.schedule(function()
    state.page_scheduled = false
    if not state.active or not state.shown or not state.view_ready or state.action_running
      or state.rendering or state.resizing or state.refresh_pending or state.snapshot_required
      or state.pending_operation or state.activation_pending or state.saving or state.rebinding
      or state.replica.status ~= "Applied" or state.replica.update_pending then return end
    for _, window in ipairs(vim.fn.win_findbuf(state.replica.buffer)) do
      local first, last = diff_view.viewport(window)
      for row = first, last do
        local location = buffer.locate(state.replica, row - 1, 0)
        local id = location and location.block
        if id and location.target and (id:match("^section:Files:[^:]+:more$") or id:match("^commit:[^:]+:more:"))
          and (not state.page_attempt or state.page_attempt[id] ~= state.replica.revision) then
          state.page_attempt = state.page_attempt or {}
          state.page_attempt[id] = state.replica.revision
          M.activate(state, "expand", nil, location)
          return
        end
      end
    end
  end)
end

---Keep a cold heading closed until the host supplies its first page.
local function toggle_file(state, id, opening)
  local replica = state.replica
  local projection = replica.projection
  local record = projection and projection.source.fold.record[id]
  local prefix = record and record.owner:match("^(section:Files:.*):title$")
  if not prefix then return false end
  local sequence = projection.source.sequence
  local index = sequence:position(record.owner)
  if index + 1 >= sequence:count() or sequence:at(index + 1).id ~= prefix .. ":deferred" then
    return false
  end
  if not opening then return false end
  local controller = state.diff_controller
  if controller.pending[id] then
    controller:request(id, state.document, "toggle")
    return true
  end
  if state.action_running or state.activation_pending or not state.view_ready or state.rendering
    or state.resizing or state.refresh_pending then return true end
  local intent = controller:request(id, state.document, "toggle")
  if intent and not M.activate(state, "expand", intent) then controller:finish(intent) end
  return true
end

function M.activate(state, action, intent, location, gap_done)
  if not state.active or not state.view or state.action_running then return false end
  action = action or (state.activation_pending and state.activation_pending.action) or "activate"
  if action == "open" and state.local_comment_view then
    local comment = require("forge.review_comments").selected(state)
    if comment and require("forge.views.review.draft_comments").focus(state.replica.buffer, comment.region) then
      M.sync_editing(state)
      return true
    end
  end
  if not state.local_comment_view and (action == "expand" or action:match("^source_") or state.snapshot_required)
    and editable.suspend_generated_text(state.replica.editable) then
    failed(state, "PR diff expansion is paused while this buffer has unsaved edits")
    return false
  end
  state.activation_pending = state.activation_pending or { cursor = vim.api.nvim_win_get_cursor(state.window), action = action }
  if not state.view_ready or state.rendering or state.resizing or state.refresh_pending then return true end
  local pending = state.activation_pending
  state.activation_pending = nil
  if not vim.deep_equal(pending.cursor, vim.api.nvim_win_get_cursor(state.window)) then return false end
  local captured, failure = input.capture(state.replica, state.view, pending.action or "activate", location)
  if not captured then if failure then failed(state, failure) end return false end
  if not captured.target and captured.action ~= "browse" and captured.action ~= "edit_message"
    and not captured.action:match("^toggle_") and not captured.action:match("^source_") then return false end
  state.action_running = true
  local action_started = vim.uv.hrtime()
  request(state, rpc.github.review_document_input_apply, { input = captured, directory = state.directory }, function(delivery, action_failure)
    state.action_running = false
    if intent and not state.diff_controller:finish(intent) then return end
    if action_failure or type(delivery) ~= "table" or type(delivery.patch) ~= "table" then
      if action_failure == "review input revision is stale" then defer_projection(state) end
      if gap_done then gap_done(false) end
      failed(state, action_failure or "Missing native review action delivery") settled(state) return
    end
    if intent and #delivery.patch > 0 then
      local result = diff_view.publish(intent, state.replica.projection, function()
        if not apply_patches(state, delivery.patch, delivery.inline_anchor) then return { kind = "Failed" } end
        return { kind = state.snapshot_required and "Deferred" or "Applied" }
      end)
      if result.kind == "Failed" then return end
    elseif not apply_patches(state, delivery.patch, delivery.inline_anchor) then
      if gap_done then gap_done(false) end
      return
    end
    if gap_done then gap_done(#delivery.patch > 0 and not state.snapshot_required) end
    if #delivery.patch > 0 and type(delivery.timing) == "table" then
      state.diff_redraw = { started = action_started, revision = delivery.patch[#delivery.patch].next,
        path = delivery.timing.path, commit = delivery.timing.commit }
      watch_diff_redraw(state)
    end
    if delivery.diff_view and not state.refresh_pending then
      state.diff_view = delivery.diff_view
      if state.commands then state.commands.refresh() end
    end
    if delivery.effect and delivery.effect ~= vim.NIL and not is_compose_effect(delivery.effect) then
      state.effect_pending = delivery.effect
    end
    if captured.action == "edit_message" and type(delivery.comment) == "table" then
      local comment = delivery.comment
      local prefix = captured.block:match("^(.+):[^:]+$")
      state.comment_by_region[comment.region] = comment
      state.message_regions[prefix] = comment.region
      local function compose(ok)
        if not ok or not state.active or state.mode ~= "overview" or vim.api.nvim_get_current_win() ~= state.window
          or vim.api.nvim_get_current_buf() ~= state.replica.buffer then return end
        local selected = require("forge.review_comments").selected(state)
        if selected and selected.comment == comment.comment then
          edit_published_comment(state, selected)
        end
      end
      if state.refresh_pending then
        state.refresh_waiter = state.refresh_waiter or {}
        table.insert(state.refresh_waiter, compose)
      else compose(true) end
    elseif delivery.comment and delivery.comment ~= vim.NIL then M.focus_comment(state, delivery.comment, true) end
    if delivery.diagnostic and delivery.diagnostic ~= vim.NIL then failed(state, delivery.diagnostic) end
    if delivery.refresh == true then M.read_section(state, "overview") end
    local regroup = false
    if state.mode == "batched" and delivery.diff_view and state.replica.projection then
      for id in pairs(state.replica.projection.source.fold.record) do
        if id:match(":review%-viewed$") then regroup = true break end
      end
    end
    if regroup or state.mode == "batched" and #delivery.patch == 0
      and (intent or captured.action:match("^source_") or location or captured.action == "expand") then
      M.refresh(state)
    elseif #delivery.patch > 0 then
      observe_pages(state)
    end
    M.sync_editing(state)
    M.sync_dirty(state)
    M.sync_markdown(state)
    settled(state)
    if is_compose_effect(delivery.effect) then open_compose_effect(state, delivery) end
    if type(delivery.choice) == "table" and #delivery.choice > 0 then
      require("forge.infra.choice_popup").open({
        title = "PR #" .. tostring(state.number or "") .. " state", options = delivery.choice,
        on_choice = function(action)
          if action and state.active then M.activate(state, action) end
        end,
      })
    end
  end)
  return true
end

--- Ask the active Harness session to write this pull request's walkthrough, then store it.
---
--- The host supplies the prompt and validates the session's answer. A rejected answer goes back
--- to the same session with the host's diagnostics, at most `WALKTHROUGH_REPAIR_LIMIT` times.
---@param state table
---@return boolean started
function M.generate_walkthrough(state)
  if not state.active or not state.document or not state.shown then return false end
  local notifications = require("forge.infra.notifications")
  if state.walkthrough_run then
    notifications.warn("A session is already writing this walkthrough.", "Forge walkthrough")
    return false
  end
  local session = require("forge.session")
  local prompt_answer = require("forge.views.harness.prompt_answer")
  local active = session.active_session_id()
  local harness = active and session.harness_by_id[active]
  local unavailable = not harness and "Activate a Harness session before generating a walkthrough."
    or prompt_answer.unavailable(harness)
  if unavailable then
    notifications.warn(unavailable, "Forge walkthrough")
    return false
  end
  local run = { repair = 0 }
  state.walkthrough_run = run
  local function progress(label)
    state.walkthrough_progress = label
    if state.commands then state.commands.refresh() end
  end
  local function finish(failure)
    if run.stop then run.stop() end
    state.walkthrough_run = nil
    progress(nil)
    if failure then failed(state, failure) end
  end
  local ask
  local function store(head, text)
    progress("Checking")
    request(state, rpc.github.review_document_walkthrough_set,
      { document = state.document, directory = state.directory, head = head, text = text }, function(delivery, failure)
      if state.walkthrough_run ~= run then return end
      if failure or type(delivery) ~= "table" then
        finish(failure or "Missing native walkthrough delivery")
        return
      end
      -- The host read every file the answer names, and those rows stay loaded either way.
      local applied = apply_patches(state, delivery.patch or {}, delivery.inline_anchor)
      local diagnostic = delivery.diagnostic or {}
      local rejection = #diagnostic > 0 and "- " .. table.concat(diagnostic, "\n- ") or nil
      if not applied then
        finish()
      elseif not rejection then
        state.walkthrough_step = nil
        adopt_walkthrough(state, delivery.walkthrough)
        finish()
        draw_walkthrough(state)
      elseif run.repair == WALKTHROUGH_REPAIR_LIMIT then
        finish("The session's walkthrough was rejected:\n" .. rejection)
      else
        run.repair = run.repair + 1
        ask(head, "The walkthrough was rejected:\n" .. rejection
          .. "\n\nReply with the complete corrected JSON array and nothing else.")
      end
      M.sync_editing(state)
      M.sync_dirty(state)
      M.sync_markdown(state)
      settled(state)
    end)
  end
  ask = function(head, text)
    local failure = prompt_answer.unavailable(harness)
    if failure then finish(failure) return end
    run.stop = prompt_answer.submit(harness, text, function(update)
      if state.walkthrough_run ~= run then return end
      if update.failure then finish(update.failure)
      elseif update.text then store(head, update.text)
      else progress(update.label or (run.repair > 0 and "Correcting" or "Writing")) end
    end)
  end
  progress("Preparing")
  request(state, rpc.github.review_document_walkthrough_prompt,
    { document = state.document, directory = state.directory }, function(prompt, failure)
    if state.walkthrough_run ~= run then return end
    if failure or type(prompt) ~= "table" or type(prompt.prompt) ~= "string" or type(prompt.head) ~= "string" then
      finish(failure or "Missing native walkthrough prompt")
      return
    end
    ask(prompt.head, prompt.prompt)
  end)
  return true
end

--- Move the cursor to a walkthrough step's card, opening the folds that hide it.
---@param state table
---@param index integer One-based step.
---@return boolean focused False when the displayed diff has no row for the step.
local function focus_walkthrough(state, index)
  local view = state.local_comment_view
  if not view or not vim.api.nvim_win_is_valid(state.window) then return false end
  local source_line
  for _, annotation in ipairs(view.annotation_list) do
    if annotation.walkthrough_step == index then source_line = annotation.source_line break end
  end
  if not source_line then return false end
  for _, row in ipairs(view.source_provider(vim.api.nvim_win_get_width(state.window))) do
    if row.source_line == source_line then
      if require("forge.node_projection").reveal(state.replica.projection, row.block, row.position.row) then
        state.replica.project_source()
      end
      break
    end
  end
  local card = require("forge.review_walkthrough").card(state, index)
  local header = card and vim.api.nvim_buf_get_extmark_by_id(state.replica.buffer, view.namespace, card.header_mark, {})
  if not header or #header == 0 then return false end
  vim.api.nvim_win_call(state.window, function()
    vim.api.nvim_win_set_cursor(state.window, { header[1] + 1, 0 })
    vim.cmd("normal! zz")
  end)
  return true
end

--- Jump to the next or previous walkthrough step, loading its file's diff when needed.
---@param state table
---@param forward boolean
---@return boolean requested
function M.step_walkthrough(state, forward)
  if not state.active or not state.view_ready or not state.local_comment_view or state.action_running
    or state.rendering or state.resizing or state.refresh_pending then return false end
  local notifications = require("forge.infra.notifications")
  local index = require("forge.review_walkthrough").target(state, forward)
  if not index then
    local key = require("forge.shared.keymap_setup").view_keys_for("review", "walkthrough_generate")[1]
    local message = state.walkthrough and state.walkthrough.stale
      and "The walkthrough describes an earlier commit of this pull request."
      or "This pull request has no walkthrough."
    notifications.warn(message .. (key and (" Press %s to have the active session write one."):format(key) or ""),
      "Forge walkthrough")
    return false
  end
  state.action_running = true
  request(state, rpc.github.review_document_walkthrough_reveal,
    { document = state.document, directory = state.directory, step = index - 1 }, function(delivery, failure)
    state.action_running = false
    if failure or type(delivery) ~= "table" then
      failed(state, failure or "Missing native walkthrough delivery")
      settled(state)
      return
    end
    if not apply_patches(state, delivery.patch or {}, delivery.inline_anchor) then settled(state) return end
    local changed = adopt_walkthrough(state, delivery.walkthrough)
    local step = state.walkthrough and state.walkthrough.step[index]
    if step then state.walkthrough_step = index end
    if changed then draw_walkthrough(state) elseif state.commands then state.commands.refresh() end
    local function focus()
      if step and not focus_walkthrough(state, index) then
        notifications.warn(("Walkthrough step %d (%s) has no row in the displayed diff."):format(index,
          step.symbol ~= "" and step.symbol or step.path), "Forge walkthrough")
      end
    end
    -- A patch the buffer deferred arrives with the next snapshot, which holds the step's rows.
    if state.refresh_pending then
      M.refresh(state, function(rendered) if rendered then focus() end end)
    else
      focus()
    end
    M.sync_editing(state)
    M.sync_dirty(state)
    M.sync_markdown(state)
    settled(state)
  end)
  return true
end

function M.toggle_diff(state, action)
  if not state.active then return false end
  state.diff_controls = state.diff_controls or {}
  state.diff_controls[action] = not state.diff_controls[action]
  M.drain_diff_controls(state)
  return true
end

function M.drain_diff_controls(state)
  if not state.diff_controls or not state.active or state.closing or state.action_running or state.rendering
    or state.resizing or state.refresh_pending
    or state.host_lost or state.rebinding or operation_busy(state) or not state.view_ready or not state.replica
    or not state.local_comment_view and editable.suspend_generated_text(state.replica.editable) then return false end
  for _, action in ipairs(diff_view.controls) do
    if state.diff_controls[action] then
      state.diff_controls[action] = false
      if M.activate(state, action) then return true end
      state.diff_controls[action] = true
      return false
    end
  end
  return false
end

-- Only explicit publication resolves attachments. Reattach and local draft
-- operations must preserve their Markdown without starting uploads.
local function publish_capture(state, operation, params, receive)
  local texts = {}
  for index, field in ipairs(params.capture) do texts[index] = field.text end
  require("github.images").prepare(state, texts, function(prepared, failure)
    if not state.active then return end
    if not prepared or state.host_lost or state.document ~= params.document then
      receive(nil, failure or "PR changed during image upload. Save again.")
      return
    end
    for index, field in ipairs(params.capture) do field.text = prepared[index] end
    request(state, operation, params, receive)
  end)
end

---@param state table
dispatch_save = function(state)
  if publication_unavailable(state) or not state.pending_operation
    or state.pending_operation.kind ~= "save" or not state.replica then return end
  if state.repository and not state.actor then load_actor(state) return end
  for login in (state.pending_operation.text.reviewers or ""):gmatch("[^,%s]+") do
    if state.actor and login:gsub("^@", ""):lower() == state.actor:lower() then
      state.pending_operation = nil
      M.sync_dirty(state)
      failed(state, "You cannot request a review from yourself (@" .. state.actor .. ")")
      return
    end
  end
  state.saving, state.pending_operation = state.pending_operation, nil
  local capture = state.saving.capture
  for _, field in ipairs(capture) do field.base = state.replica.editable.region[field.region].revision end
  state.snapshot_required = true
  publish_capture(state, rpc.github.review_document_save, {
    document = state.document, capture = capture, region = state.saving.region,
  }, function(result, failure)
    state.saving = nil
    state.save_generation = (state.save_generation or 0) + 1
    local snapshot = type(result) == "table" and type(result.snapshot) == "table" and result.snapshot
    local remote = type(result) == "table" and type(result.remote) == "table" and result.remote
    if snapshot and snapshot.field then
      editable.saved_capture(state.replica.editable, capture, snapshot.field)
      state.fields = snapshot.field
    end
    if not failure and not snapshot then
      failure = "Missing native review save result"
    elseif snapshot and snapshot.uncertain then
      failure = failure or "Review save outcome requires reconciliation"
    elseif remote and remote.outcome ~= "confirmed" then
      failure = failure or remote.message or "Review save was rejected"
    end
    local uncertain = snapshot and snapshot.uncertain
      or failure and failure:find("requires reconciliation", 1, true) ~= nil
    if failure then
      if not uncertain then failed(state, failure) end
    end
    M.sync_dirty(state)
    local start_review = state.review_after_save
    state.review_after_save = nil
    if uncertain then
      state.save_uncertain = true
      M.reconcile_save(state)
    elseif state.pending_operation or editable.suspend_generated_text(state.replica.editable) then
      state.refresh_pending = true
    else
      state.reconciling = true
      M.refresh(state, function(ok)
        state.reconciling = false
        if ok and start_review and not failure and not field_editor.dirty(state) then
          M.begin_batched(state, start_review.callback)
        end
      end)
    end
    settled(state)
  end)
end

---@param state table
load_actor = function(state)
  if state.actor_loading or not state.repository then return end
  state.actor_loading = true
  request(state, rpc.github.actor_get, { repository = state.repository }, function(actor, failure)
    state.actor_loading = false
    if failure or type(actor) ~= "table" or type(actor.login) ~= "string" or actor.login == "" then
      if state.pending_operation and state.pending_operation.kind == "save" then state.pending_operation = nil end
      M.sync_dirty(state)
      failed(state, failure or "Missing authenticated GitHub user")
      settled(state)
      return
    end
    state.actor = actor.login
    settled(state)
  end)
end

---@param state table
function M.reconcile_save(state)
  if not state.active or state.rebinding or state.host_lost or state.save_recovering or state.saving
    or state.comment_running or state.submission_running or state.lifecycle_running then return false end
  state.save_recovering = true
  request(state, rpc.github.review_document_reconcile, { document = state.document }, function(snapshot, failure)
    state.save_recovering = false
    if failure or type(snapshot) ~= "table" or type(snapshot.field) ~= "table" or snapshot.uncertain then
      state.save_uncertain = true
      failed(state, (failure or "Review save remains unresolved") .. ". Press gR to retry recovery. Your edits are retained.")
      M.sync_dirty(state)
      return
    end
    state.save_uncertain = false
    state.failure = nil
    state.fields = snapshot.field
    state.save_generation = (state.save_generation or 0) + 1
    M.sync_dirty(state)
    M.refresh(state)
    settled(state)
  end)
end

-- Each comment owns a separate remote mutation. Capture the whole batch before
-- starting the first request so later typing stays local.
local function save_comments(state, finish)
  local commands = {}
  local edit = state.replica.editable
  for _, region in ipairs(vim.fn.sort(vim.tbl_keys(state.comment_by_region or {}))) do
    local comment = state.comment_by_region[region]
    local field = edit.region[region]
    if comment.viewer_did_author and not comment.deleted and (comment.dirty or field and field.pending) then
      commands[#commands + 1] = { id = comment.comment, capture = editable.capture_draft(edit, { [region] = true }) }
    end
  end
  if #commands == 0 then return false end
  if state.comment_running or state.pending_operation then return true end
  local function submit(index)
    local item = commands[index]
    if not item then return finish() end
    M.comment(state, { operation = "save", comment = item.id, action = "save" }, function(_, failure)
      if not failure then submit(index + 1) end
    end, item.capture)
  end
  submit(1)
  return true
end

local function save_field(state, region)
  if state.mode ~= "overview" or publication_unavailable(state) or state.pending_operation
    or not field_editor.can_save(state, region) then
    state.notice("Finish the pending PR update before saving this field.")
    return
  end
  local capture = editable.capture_draft(state.replica.editable, { [region] = true })
  if #capture == 0 then return end
  queue_operation(state, { kind = "save", region = region, capture = capture, text = { [region] = capture[1].text } })
  dispatch_save(state)
end

--- Save PR fields in Overview. The review composer saves its own draft.
---@param state table
---@param confirmed? boolean
function M.save(state, confirmed)
  if state.mode == "batched" then return end
  if not state.active or not state.replica or not state.replica.editable.native then return end
  for _, field in ipairs(state.fields or {}) do
    if field.uncertain then state.save_uncertain = true end
  end
  ---@type ForgeReviewSave
  local submitted = { kind = "save", text = {} }
  if not field_editor.can_save(state) then return end
  if not confirmed and field_editor.confirm(state, function() M.save(state, true) end) then return end
  if field_editor.save_projects(state, function(success)
    M.sync_dirty(state)
    if success and (vim.bo[state.replica.buffer].modified or state.review_after_save) then M.save(state, true) end
  end) then return end
  local selected = {}
  for _, field in ipairs(state.fields or {}) do
    local anchor = state.replica.editable.native.anchor[field.region]
    if anchor then
      selected[field.region] = true
      submitted.text[field.region] = table.concat(vim.api.nvim_buf_get_text(state.replica.buffer,
        anchor.start.row, anchor.start.column, anchor.finish.row, anchor.finish.column, {}), "\n")
    end
  end
  state.editing_region = nil
  submitted.capture = editable.capture_draft(state.replica.editable, selected)
  if save_comments(state, function()
    if #submitted.capture > 0 or state.review_after_save
      or vim.iter(state.fields or {}):any(function(field) return field.dirty end) then
      queue_operation(state, submitted)
    end
  end) then return end
  if not state.saving or not vim.deep_equal(submitted, state.saving) or state.pending_operation then
    queue_operation(state, submitted)
  end
  M.sync_dirty(state)
  if state.save_uncertain or state.save_recovering then M.reconcile_save(state)
  else dispatch_save(state) end
end

local lifecycle_desired = { draft = "DRAFT", open = "OPEN", closed = "CLOSED" }

local function lifecycle_result(state, result, failure, callback)
  state.lifecycle_running = false
  if failure or type(result) ~= "table" then
    failed(state, failure or "Missing native lifecycle delivery")
    notify_operation(state, callback, nil, failure or state.failure)
    settled(state)
    return
  end
  state.lifecycle = result
  M.read_section(state, "overview")
  notify_operation(state, callback, result)
  settled(state)
end

dispatch_lifecycle = function(state)
  if publication_unavailable(state) or not state.pending_operation
    or state.pending_operation.kind ~= "lifecycle" then return false end
  local pending = state.pending_operation
  state.pending_operation, state.lifecycle_running = nil, true
  request(state, pending.operation, pending.params, function(result, failure)
    lifecycle_result(state, result, failure, pending.callback)
  end)
  return true
end

function M.transition(state, desired, callback)
  desired = lifecycle_desired[desired] or desired
  if not state.active or type(desired) ~= "string" then return false end
  if desired ~= "DRAFT" and desired ~= "OPEN" and desired ~= "CLOSED" then return false end
  queue_operation(state, { kind = "lifecycle", operation = rpc.github.review_document_transition, callback = callback,
    params = { document = state.document, desired = desired } })
  dispatch_lifecycle(state)
  return true
end

function M.reconcile_lifecycle(state, callback)
  if not state.active then return false end
  queue_operation(state, { kind = "lifecycle", operation = rpc.github.review_document_lifecycle_reconcile, callback = callback,
    params = { document = state.document } })
  dispatch_lifecycle(state)
  return true
end

function M.resolve_lifecycle(state, operation_id, resolution, callback)
  if not state.active or type(operation_id) ~= "string" or type(resolution) ~= "table" then return false end
  queue_operation(state, { kind = "lifecycle", operation = rpc.github.review_document_lifecycle_resolve, callback = callback,
    params = { document = state.document, operation_id = operation_id, resolution = vim.deepcopy(resolution) } })
  dispatch_lifecycle(state)
  return true
end

function M.begin_batched(state, callback)
  if not state.active or not state.document or state.batched_running or state.overview_requested then return false end
  if state.mode == "overview" and state.replica and field_editor.dirty(state) then
    if state.saving or state.project_saving or state.pending_operation then
      failed(state, "Wait for the current write before starting Review")
      return false
    end
    local replica = state.replica
    require("forge.infra.choice_popup").open({
      title = "Unsaved PR changes",
      options = {
        { key = control_keys.save, value = "save", label = "Save and start Review" },
        { key = control_keys.discard, value = "discard", label = "Discard local edits and start Review" },
        { key = control_keys.cancel_review_start, value = "cancel", label = "Cancel" },
      },
      on_choice = function(choice)
        if not state.active or state.replica ~= replica or state.mode ~= "overview" then return end
        if choice == "save" and field_editor.can_save(state) then
          state.review_after_save = { callback = callback }
          M.save(state)
        elseif choice == "discard" and field_editor.discard(state) then
          M.sync_dirty(state)
          M.begin_batched(state, callback)
        else
          state.pending_reply, state.pending_compose = nil, nil
        end
      end,
    })
    return true
  end
  state.batched_running = true
  request(state, rpc.github.review_document_batch_begin, { document = state.document }, function(delivery, failure)
    state.batched_running = false
    if failure or type(delivery) ~= "table" then
      failed(state, failure or "Missing native batched-review delivery")
      if callback then callback(nil, failure or state.failure) end
      if state.overview_requested then M.refresh(state) end
      return
    end
    state.viewed_file = delivery.viewed_file or {}
    adopt_draft(state, delivery.draft)
    local compose = open_pending_compose(state)
    M.refresh(state, function(applied)
      if applied and state.mode == "batched" then
        if compose then compose() end
        if callback then callback(delivery) end
      elseif callback then callback(nil, state.failure or "Review has not been displayed") end
    end)
  end)
  return true
end

local function submit_viewed(state, params, viewed, callback)
  if not state.active or not state.document or state.batched_running or type(viewed) ~= "boolean" then return false end
  state.batched_running = true
  params.document, params.viewed = state.document, viewed
  request(state, rpc.github.review_document_file_viewed_set, params, function(delivery, failure)
    state.batched_running = false
    if failure or type(delivery) ~= "table" then
      failed(state, failure or "Missing native viewed-state delivery")
      if callback then callback(nil, failure or state.failure) end
      if state.overview_requested then M.refresh(state) end
      return
    end
    state.viewed_file = delivery.viewed_file or {}
    M.refresh(state)
    if callback then callback(delivery) end
  end)
  return true
end

function M.set_viewed(state, path, viewed, callback)
  if type(path) ~= "string" then return false end
  return submit_viewed(state, { path = path }, viewed, callback)
end

function M.set_viewed_active(state, viewed, visual)
  local blocks = require("forge.change_selection").review(state.replica, state.window, visual)
  if #blocks == 0 then return false end
  return submit_viewed(state, { selected_blocks = blocks, revision = state.replica.revision, visual = visual == true }, viewed)
end

--- Send one local draft operation with the last observed draft revision and adopt the committed result.
--- Draft operations run one at a time and never wait for a GitHub write. A conflict adopts the stored
--- draft and reports failure so the composer or summary keeps its text. A frozen draft reports the retained submission.
---@param state table
---@param operation ForgeGithubReviewDraftOperation
---@param callback? fun(delivery: ForgeGithubReviewDraftApplyDelivery?, failure: string?)
---@param revision? string Revision observed when opening a longer-lived editor.
---@return boolean started
function M.apply_draft(state, operation, callback, revision)
  if not state.active or not state.document or not state.draft or state.draft_running then return false end
  state.draft_running = true
  local params = { document = state.document, revision = revision or state.draft.revision, draft = operation }
  request(state, rpc.github.review_document_batch_draft_apply, params, function(delivery, failure)
    state.draft_running = false
    if failure or type(delivery) ~= "table" or type(delivery.draft) ~= "table" then
      failure = failure or "Missing native draft delivery"
      failed(state, failure)
      notify_operation(state, callback, nil, failure)
      settled(state)
      return
    end
    adopt_draft(state, delivery.draft)
    local message
    if delivery.outcome == "conflict" then
      message = "The draft changed elsewhere. The stored draft is shown and your text is kept."
    elseif delivery.outcome == "frozen" then
      message = "The draft is frozen while its review submission is unresolved."
    end
    if message then failed(state, message) end
    notify_operation(state, callback, delivery, message)
    if not state.submission_running then M.refresh(state) end
    settled(state)
  end)
  return true
end

--- Edit a local final comment without changing the diff buffer or publishing the review.
---@param state table
function M.open_final_comment(state)
  if not state.active or state.mode ~= "batched" or not state.document or not state.draft then return end
  if state.final_comment_window and vim.api.nvim_win_is_valid(state.final_comment_window) then
    vim.api.nvim_set_current_win(state.final_comment_window)
    return
  end
  local document, revision = state.document, state.draft.revision
  local popup = require("forge.infra.popup_window")
  local buf, win = popup.open({
    origin = popup.capture_origin(),
    parent_win = state.window,
    title = "Final review comment (local draft)",
    width = math.max(1, math.min(72, vim.api.nvim_win_get_width(state.window) - 4)),
    height = math.max(1, math.min(6, vim.api.nvim_win_get_height(state.window) - 4)),
    filetype = "ForgeReviewFinalComment",
    wrap = true,
    linebreak = true,
  })
  state.final_comment_window = win
  vim.api.nvim_create_autocmd("WinClosed", {
    pattern = tostring(win), once = true, callback = function() state.final_comment_window = nil end,
  })
  vim.bo[buf].buftype = "acwrite"
  vim.api.nvim_buf_set_name(buf, "ForgeReviewFinalComment://" .. buf)
  local markdown = require("github.markdown_text")
  local baseline = state.draft.summary
  vim.api.nvim_buf_set_lines(buf, 0, -1, false, vim.split(markdown.display(baseline), "\n", { plain = true }))
  vim.bo[buf].modified = false
  require("github.images").attach(buf, state)
  local function save()
    if not state.active or state.mode ~= "batched" or state.document ~= document or state.host_lost or state.rebinding then
      return failed(state, "The review changed. Reopen the final comment before saving.")
    end
    if state.submission_running or state.draft_running then
      return failed(state, "The review draft is busy. Try saving again.")
    end
    local tick = vim.api.nvim_buf_get_changedtick(buf)
    local text = table.concat(vim.api.nvim_buf_get_lines(buf, 0, -1, false), "\n")
    if not M.apply_draft(state, { operation = "summary", text = markdown.authored(baseline, text) }, function(delivery, failure)
      if delivery then revision = delivery.draft.revision end
      if delivery and not failure then baseline = delivery.draft.summary end
      if not failure and vim.api.nvim_buf_is_valid(buf) and vim.api.nvim_buf_get_changedtick(buf) == tick then
        vim.bo[buf].modified = false
      end
    end, revision) then failed(state, "The review draft is unavailable. Reopen the final comment before saving.") end
  end
  for _, key in ipairs(require("forge.shared.keymap_setup").view_keys_for("review", "sync")) do
    vim.keymap.set({ "n", "i" }, key, save, { buffer = buf, desc = "Save final review comment locally" })
  end
  vim.api.nvim_create_autocmd("BufWriteCmd", { buffer = buf, callback = save })
  vim.keymap.set({ "n", "i" }, control_keys.escape, function()
    vim.cmd("stopinsert")
    popup.close(win)
  end, { buffer = buf, desc = "Close final review comment" })
end

--- Remove the draft card under the cursor from the local draft.
---@param state table
---@param callback? fun(delivery: table?, failure: string?)
---@return boolean started
function M.delete_draft(state, callback)
  local draft = require("forge.review_comments").selected_draft(state)
  if not draft then return false end
  return M.apply_draft(state, { operation = "delete", comment = draft.comment }, callback)
end

--- Composer save callback that upserts one draft and finishes the composer only after the write commits.
--- A failed or conflicting write leaves the composer open with its text.
---@param state table
---@return fun(definition: table, text: string, done: fun(failure: string?))
save_draft_from_composer = function(state)
  return function(definition, text, done)
    local operation = { operation = "upsert", text = text }
    if definition.comment then operation.comment = definition.comment end
    if definition.anchor then operation.anchor = definition.anchor end
    if definition.reply_to then operation.reply_to = definition.reply_to end
    if not M.apply_draft(state, operation, function(_, failure) done(failure) end) then
      done("The review draft is busy. Try saving again.")
    end
  end
end

--- Apply a submission delivery: adopt its committed draft, then report the outcome.
--- A confirmed outcome clears the submitted cards. A rejected outcome keeps the intact draft. An unknown or
--- failed-settlement outcome keeps the draft frozen with `gB` available.
---@param state table
---@return fun(delivery: table?, failure: string?)
local function finish_submission(state)
  return function(delivery, failure)
    state.submission_running = false
    if type(delivery) == "table" and type(delivery.draft) == "table" then adopt_draft(state, delivery.draft) end
    if failure or type(delivery) ~= "table" then
      failed(state, failure or "Missing native review submission delivery")
    elseif delivery.outcome == "outcome_unknown" then
      state.submission_recovery = delivery.operation_id
      failed(state, "Review outcome is unknown and requires recovery")
    elseif delivery.outcome == "rejected" then
      failed(state, "Review submission was rejected" .. (delivery.message and (": " .. delivery.message) or ""))
    elseif delivery.outcome == "settlement_failed" then
      state.submission_recovery = delivery.operation_id
      failed(state, "Review was submitted, but its local draft could not be cleared. Recover it with gB.")
    elseif delivery.outcome == "conflict" then
      failed(state, "The draft changed before submission. Review it and submit again.")
    elseif delivery.outcome == "blocked" then
      local block = delivery.block or {}
      if block.reason == "stale_anchor" then
        failed(state, "Some draft comments name an older commit. Refresh them before submitting.")
      elseif block.reason == "fresh_observation_required" then
        failed(state, "Review outcome was closed as unknown. Refresh before submitting again.")
      else
        failed(state, "This review has no saved content to submit.")
      end
    end
    M.refresh(state)
    settled(state)
  end
end

---@param state table
---@param document string
---@param draft ForgeGithubReviewDraftState
---@param comparison ForgeGithubReviewComparisonIdentity?
---@param verdict ForgeGithubReviewVerdict
local function dispatch_submission(state, document, draft, comparison, verdict)
  state.submission_running = true
  local texts = { draft.summary }
  for _, card in ipairs(draft.comment or {}) do table.insert(texts, card.text) end
  local finish = finish_submission(state)
  require("github.images").prepare(state, texts, function(prepared, failure)
    if not state.active then return end
    if not prepared then return finish(nil, failure) end
    -- The host submits its saved cards by revision. Commit only rewritten
    -- cards, advancing the revision once per successful local write.
    local function advance(index, expected)
      if not state.active then return end
      if state.host_lost or state.rebinding or state.mode ~= "batched" or state.document ~= document or not state.draft
        or state.draft.revision ~= expected or not vim.deep_equal(state.comparison, comparison) then
        return finish(nil, "The review changed during upload. Check the draft before submitting.")
      end
      while index < #texts and texts[index + 1] == prepared[index + 1] do index = index + 1 end
      if index == #texts then
        local params = { document = document, verdict = verdict, revision = expected, summary = prepared[1] }
        request(state, rpc.github.review_document_batch_submit, params, finish)
        return
      end
      local edit = { operation = "upsert", comment = draft.comment[index].comment, text = prepared[index + 1] }
      if not M.apply_draft(state, edit, function(delivery, problem)
        if problem or not delivery then finish(nil, problem) else advance(index + 1, delivery.draft.revision) end
      end) then finish(nil, "The review draft is busy. Try submitting again.") end
    end
    advance(1, draft.revision)
  end)
end

local verdict_label = { approve = "Approve", request_changes = "Request changes", comment = "Comment only" }

--- Confirm one verdict for the displayed PR comparison and saved draft revision.
---@param state table
---@param verdict ForgeGithubReviewVerdict
---@return boolean opened
function M.submit_batched(state, verdict)
  if not state.active or state.mode ~= "batched" or not state.document or not state.draft or not verdict_label[verdict] then
    return false
  end
  if state.draft.submission then
    failed(state, "The review has an unresolved submission. Recover it with gB.")
    return false
  end
  if state.submission_running or state.draft_running or state.rebinding or state.host_lost then
    failed(state, "The review draft is busy. Try again after it settles.")
    return false
  end
  local document, draft, comparison = state.document, state.draft, vim.deepcopy(state.comparison)
  local repository = state.repository
  local name = repository and (repository.owner .. "/" .. repository.name) or "PR"
  local comments, replies = 0, 0
  for _, card in ipairs(draft.comment or {}) do
    if card.reply_to then replies = replies + 1 else comments = comments + 1 end
  end
  require("forge.infra.confirm").open({
    ("%s#%s: %s"):format(name, tostring(state.number), verdict_label[verdict]),
    ("%d inline comments, %d replies"):format(comments, replies),
    vim.trim(draft.summary) ~= "" and "Final comment: saved" or "Final comment: none",
  }, function()
    if not state.active or state.mode ~= "batched" or state.document ~= document or not state.draft
      or state.draft.submission or state.draft.revision ~= draft.revision or state.draft_running
      or state.submission_running or state.host_lost or state.rebinding or not vim.deep_equal(state.comparison, comparison) then
      return failed(state, "The review changed while confirming. Check the draft before submitting.")
    end
    dispatch_submission(state, document, draft, comparison, verdict)
  end, nil, { title = "Submit GitHub review", yes_label = "Send to GitHub", no_label = "Keep draft" })
  return true
end

function M.recover_batched_submission(state, resolution, callback)
  local operation_id = state.submission_recovery
  if not state.active or state.rebinding or state.host_lost or state.draft_running or state.submission_running
    or type(operation_id) ~= "string" or type(resolution) ~= "table" then return false end
  state.submission_running = true
  request(state, rpc.github.review_document_batch_recover, {
    document = state.document, operation_id = operation_id, resolution = vim.deepcopy(resolution),
  }, function(delivery, failure)
    state.submission_running = false
    if failure or type(delivery) ~= "table" or type(delivery.submission) ~= "table" then
      failure = failure or "Missing native review recovery delivery"
      failed(state, failure)
    else
      state.submission_recovery = nil
      adopt_draft(state, delivery.submission.draft)
      if delivery.fresh_required then failed(state, "Review outcome was closed as unknown. Refresh before submitting again.") end
      M.refresh(state)
    end
    notify_operation(state, callback, delivery, failure)
    settled(state)
  end)
  return true
end

local function pick_mutation_recovery(state, comment)
  if not comment and not state.submission_recovery then return end
  local popup = require("forge.infra.popup_window")
  local resource = comment and "comment" or "review"
  local buffer, window = popup.open({ title = "Resolve " .. resource .. " outcome", relative = "editor", width = 42, height = 5, filetype = "ForgeReviewRecovery" })
  local choices = { "l  Link confirmed " .. resource .. " ID", "r  Mark not dispatched", "c  Close outcome as unknown", "q  Cancel" }
  if comment then table.insert(choices, 1, "o  Observe remote state") end
  vim.api.nvim_buf_set_lines(buffer, 0, -1, false, choices)
  vim.bo[buffer].modifiable = false
  local done = false
  local function finish(resolution, observe)
    if done then return end
    done = true
    popup.close(window)
    if comment and (resolution or observe) then
      M.comment(state, { operation = "recover", comment = comment.comment, resolution = resolution })
    elseif resolution then M.recover_batched_submission(state, resolution) end
  end
  vim.keymap.set("n", control_keys.link, function()
    popup.input({ prompt = "Confirmed " .. resource .. " ID: " }, function(value)
      local remote_id = tonumber(value)
      if remote_id and remote_id > 0 and remote_id % 1 == 0 then finish({ resolution = "link", remote_id = remote_id }) end
    end)
  end, { buffer = buffer, nowait = true, desc = "Link by remote ID" })
  if comment then vim.keymap.set("n", control_keys.observe, function() finish(nil, true) end, { buffer = buffer, nowait = true, desc = "Observe comment" }) end
  vim.keymap.set("n", control_keys.retry_review, function() finish({ resolution = "not_dispatched" }) end, { buffer = buffer, nowait = true, desc = "Mark as not dispatched" })
  vim.keymap.set("n", control_keys.resolve, function() finish({ resolution = "close_unknown" }) end, { buffer = buffer, nowait = true, desc = "Close unresolved" })
  for _, key in ipairs(control_keys.dismiss) do
    vim.keymap.set("n", key, function() finish(nil) end, { buffer = buffer, nowait = true, desc = "Cancel" })
  end
end

function M.focus_comment(state, comment, edit)
  if type(comment) ~= "table" or type(comment.comment) ~= "number" or type(comment.region) ~= "string" then return false end
  state.comment_by_region = state.comment_by_region or {}
  state.comment_by_region[comment.region] = vim.deepcopy(comment)
  state.comment_focus = vim.deepcopy(comment)
  vim.schedule(function()
    if not state.active or not state.replica or (state.comment_focus or {}).region ~= comment.region then return end
    if edit and require("forge.views.review.draft_comments").focus(state.replica.buffer, comment.region) then
      M.sync_editing(state)
      return
    end
    local native = state.replica.editable and state.replica.editable.native
    local anchor = native and native.anchor and native.anchor[comment.region]
    if not anchor or not vim.api.nvim_win_is_valid(state.window) then return end
    vim.api.nvim_win_call(state.window, function()
      vim.api.nvim_win_set_cursor(state.window, { anchor.start.row + 1, anchor.start.column })
    end)
  end)
  return true
end

function M.sync_comment_focus(state)
  if not state.active or not state.comment_by_region or not vim.api.nvim_win_is_valid(state.window) then return end
  if state.local_comment_view then
    local selected = require("forge.review_comments").selected(state)
    if selected then state.comment_focus = selected return end
  end
  local row = vim.api.nvim_win_get_cursor(state.window)[1] - 1
  local native = state.replica and state.replica.editable and state.replica.editable.native
  local anchor = native and native.anchor or {}
  for region, comment in pairs(state.comment_by_region) do
    local bounds = anchor[region]
    if bounds and row >= bounds.start.row and row <= bounds.finish.row then
      state.comment_focus = comment
      return
    end
  end
  state.comment_focus = nil
end

--- Save or delete the focused published comment from Overview. Review shows published comments read-only.
function M.save_comment(state, action, callback)
  local comment = state.comment_focus
  if not state.active or not comment or type(comment.comment) ~= "number" or state.mode == "batched" then return false end
  if comment.viewer_did_author == false then return false end
  if action ~= "save" and action ~= "delete" then return false end
  local command = { operation = "save", comment = comment.comment, action = action }
  return M.comment(state, command, function(delivery, failure)
    if not failure and delivery and delivery.snapshot and delivery.snapshot ~= vim.NIL then
      if action == "delete" then
        state.comment_by_region[comment.region] = nil
        if state.comment_focus and state.comment_focus.region == comment.region then state.comment_focus = nil end
      else M.focus_comment(state, delivery.snapshot) end
    end
    if callback then callback(delivery, failure) end
  end)
end

--- Reply to the focused published thread. Overview switches to Review and opens the shared composer
--- at that thread; Review opens the composer directly.
function M.reply_comment(state, callback)
  local comment = state.comment_focus
  if not state.active or type(comment) ~= "table" or type(comment.comment) ~= "number"
    or not comment.anchor or comment.anchor == vim.NIL then return false end
  if state.mode == "batched" then
    return require("forge.review_comments").compose_reply(state, comment, save_draft_from_composer(state))
  end
  state.pending_reply = comment
  local started = M.begin_batched(state, callback)
  if not started then state.pending_reply = nil end
  return started
end

local function compose_conversation(state)
  local repository = state.repository
  if not repository or not state.number or not state.local_comment_view then return false end
  local target = require("forge.views.review.draft_comments").input_target(state.replica.buffer, nil, true)
  if not target then return false end
  local confirm = require("github.conversation").confirmation(state, function(text, parent, done)
    if publication_unavailable(state) or state.pending_operation or state.conversation_recovery or state.mode ~= "overview" then
      return done("Finish the pending PR update or recovery before posting.")
    end
    if repository.hostname ~= require("github.repo_cache").hostname() then
      return done("The GitHub host changed. Reopen this pull request.")
    end
    state.comment_running = true
    require("github.mutation").run({
      repo = repository.owner .. "/" .. repository.name, number = state.number, parent_node_id = parent,
      mutation = { operation = "conversation_create", body = text },
    }, function(record, failure)
      state.comment_running = false
      local phase = record and record.state.phase
      if failure and record and phase ~= "rejected" then state.conversation_recovery = record end
      if phase == "confirmed" then
        done()
        M.read_section(state, "conversation")
      else
        done(failure or "GitHub did not confirm the comment.")
      end
      settled(state)
    end)
  end)
  require("forge.shared.comment_input").open(target, false, function() end, nil, {
    plain = true, image_document = state, filetype = "ForgeReviewCommentInput", heading = "PR comment",
    source_caption = "Post a PR comment", save_view = "review", save_action = "sync",
    confirm_label = "Post comment to GitHub", confirm = confirm,
    is_current = function() return state.active and state.mode == "overview" end,
  })
  return true
end

---Post a conversation comment in Overview. Review comments belong to the batched draft.
function M.add_comment(state, callback)
  if state.active and state.replica and state.mode == "overview" then return compose_conversation(state) end
  if not state.active or not state.replica or state.mode ~= "batched" then return false end
  return require("forge.review_comments").compose(state, save_draft_from_composer(state))
end

function M.comment(state, command, callback, submitted)
  if not state.active or not state.document or not state.replica then return false end
  if command and command.operation == "save" and (state.save_uncertain or state.host_lost
    or state.submission_recovery or state.rebinding or state.conversation_recovery
    or vim.iter(state.comment_by_region or {}):any(function(_, item) return item.uncertain end)) then
    if callback then callback(nil, "Recover the pending PR update before saving a comment.") end
    return true
  end
  local recovering = command and command.operation == "recover"
  local pending
  if recovering then
    if publication_unavailable(state, true) then return false end
    pending = { kind = "comment", command = vim.deepcopy(command), callback = callback, capture = {} }
  elseif command then
    local selected = {}
    for region, comment in pairs(state.comment_by_region or {}) do
      if (command.comment and comment.comment == command.comment) or region == command.region then
        selected[region] = true
      end
    end
    local saving = command.operation == "save"
    local capture = submitted or saving and editable.capture_draft(state.replica.editable, selected) or {}
    queue_operation(state, { kind = "comment", command = vim.deepcopy(command), callback = callback, capture = capture })
  end
  pending = pending or state.pending_operation
  if not pending or pending.kind ~= "comment" then return command ~= nil end
  if publication_unavailable(state, recovering) then return command ~= nil end
  if not recovering then state.pending_operation = nil end
  state.comment_running = true
  local capture = pending.capture
  for _, field in ipairs(capture) do
    local entry = state.replica.editable.region[field.region]
    if entry then field.base = entry.revision end
  end
  publish_capture(state, rpc.github.review_document_comment, { document = state.document, command = pending.command, capture = capture },
    function(delivery, failure)
    state.comment_running = false
    if not failure and type(delivery) ~= "table" then failure = "Missing native comment delivery" end
    if not failure and recovering and (type(delivery.snapshot) ~= "table"
      or type(delivery.snapshot.region) ~= "string") then failure = "Missing native comment recovery snapshot" end
    if not failure and delivery.snapshot and delivery.snapshot ~= vim.NIL
      and type(delivery.snapshot.region) == "string" then
      editable.saved_capture(state.replica.editable, capture, { delivery.snapshot })
      state.comment_by_region = state.comment_by_region or {}
      state.comment_by_region[delivery.snapshot.region] = vim.deepcopy(delivery.snapshot)
      local remote = delivery.remote
      if type(remote) == "table" and (remote.outcome == "rejected" or remote.outcome == "outcome_unknown") then
        failure = remote.message or "GitHub did not confirm the comment change"
      end
    elseif not failure then
      failure = "Missing native comment snapshot"
    end
    if not failure and delivery.patch and delivery.patch ~= vim.NIL then
      if not apply_patches(state, { delivery.patch }) then failure = "Could not apply the comment update" end
    end
    if failure then failed(state, failure) end
    notify_operation(state, pending.callback, delivery, failure)
    if not failure and type(delivery.remote) == "table" and delivery.remote.outcome == "confirmed" then
      for prefix, region in pairs(state.message_regions or {}) do
        if region == delivery.snapshot.region and prefix:match("^section:Conversation:") then
          if delivery.snapshot.deleted then
            state.message_regions[prefix] = nil
            state.message_previews[region] = nil
          end
          M.read_section(state, "conversation")
          break
        end
      end
    end
    M.sync_editing(state)
    M.sync_dirty(state)
    M.sync_markdown(state)
    settled(state)
  end)
    return true
end

function M.read_section(state, section, cursor)
  if not state.active or not state.document then return end
  request(state, rpc.github.review_document_section_get, {
    document = state.document, directory = state.directory, section = section, cursor = cursor,
  }, function(_, failure)
    if failure then failed(state, failure) end
    M.refresh(state)
  end)
end

function M.read_file(state, path, continuation, callback)
  if not state.active or not state.document or not state.replica or not state.shown then return end
  local operation = continuation and rpc.github.review_document_file_page_get or rpc.github.review_document_file_get
  local params = { document = state.document, path = path,
    directory = not continuation and state.directory or nil }
  request(state, operation, params, function(delivery, failure)
    if failure or type(delivery) ~= "table" then
      failed(state, failure or "Missing native review file delivery")
      return
    end
    if delivery.patch and delivery.patch ~= vim.NIL then
      local applied = buffer.apply_patch(state.replica, delivery.patch)
      if applied.kind ~= "Applied" and applied.kind ~= "Deferred" then
        failed(state, applied.reason or applied.kind)
        return
      end
    end
    if state.mode == "batched" and type(delivery.patch) ~= "table" then M.refresh(state) end
    if callback then callback(delivery) end
    settled(state)
  end)
end

function M.read_thread(state, thread_node_id, cursor, callback)
  if not state.active or not state.document or not state.replica then return end
  request(state, rpc.github.review_document_thread_get, {
    document = state.document, directory = state.directory,
    thread_node_id = thread_node_id, cursor = cursor,
  }, function(delivery, failure)
    if failure or type(delivery) ~= "table" then
      failed(state, failure or "Missing native thread delivery")
      if callback then callback(nil, failure or state.failure) end
      return
    end
    if delivery.patch and delivery.patch ~= vim.NIL then
      local applied = buffer.apply_patch(state.replica, delivery.patch)
      if applied.kind ~= "Applied" and applied.kind ~= "Deferred" then
        failed(state, applied.reason or applied.kind)
        if callback then callback(nil, state.failure) end
        return
      end
    else M.refresh(state) end
    if callback then callback(delivery) end
    settled(state)
  end)
end

function M.close(state)
  if not state.active or state.closing then return end
  state.closing = true
  if state.diff_controller then state.diff_controller:close() end
  finish_close(state)
end

function M.rebind(state, callback)
  if not state.active or state.rebinding or not state.replica then return false end
  if not state.host_lost and state.generation == require("forge.client").host_get_generation()
    and (state.saving or state.comment_running or state.draft_running or state.submission_running
      or state.lifecycle_running or state.save_recovering) then
    return false
  end
  state.rebinding = true
  local candidate = { active = true, shown = true, explicit_repository = true, notice = state.notice }
  local function reject(message)
    state.rebinding = false
    if candidate.document then request(candidate, rpc.github.review_document_close, { document = candidate.document }, function() end) end
    failed(state, message)
    if callback then callback(nil, message) end
  end
  local params = state.target and { directory = state.directory, target = vim.deepcopy(state.target) }
    or { directory = state.directory, repository = vim.deepcopy(state.repository), number = state.number }
  request(candidate, rpc.github.review_document_open, params, function(opened, failure)
    if failure or type(opened) ~= "table" or type(opened.document) ~= "string" then
      reject(failure or "Missing replacement review identity") return
    end
    candidate.document, candidate.generation = opened.document, require("forge.client").host_get_generation()
    request(candidate, rpc.github.review_document_header_load, { document = candidate.document, directory = state.directory }, function(_, header_failure)
      if header_failure then reject(header_failure) return end
      request(candidate, rpc.github.review_document_load, { document = candidate.document, directory = state.directory }, function(_, load_failure)
        if load_failure then reject(load_failure) return end
        local function materialize()
        request(candidate, rpc.github.review_document_render, { document = candidate.document,
          width = require("forge.width").capture(state.window), overview = state.mode == "overview" or nil }, function(delivery, presentation_failure)
          if not state.active or not vim.api.nvim_buf_is_valid(state.replica.buffer) then
            reject("Review buffer was collected during recovery") return
          end
          if presentation_failure or type(delivery) ~= "table" or type(delivery.snapshot) ~= "table"
            or delivery.snapshot.document ~= candidate.document then
            reject(presentation_failure or "Missing replacement review snapshot") return
          end
          local capture = editable.capture_draft(state.replica.editable)
          local recovery = require("forge.review_comments").capture(state)
          local required = vim.deepcopy(capture)
          if state.pending_operation then
            vim.list_extend(required, state.pending_operation.capture or {})
          end
          local previous_field, next_field, source_identity = {}, {}, {}
          for _, field in ipairs(state.fields or {}) do previous_field[field.region] = field end
          for _, field in ipairs(delivery.field or opened.field or {}) do next_field[field.region] = field end
          for region, comment in pairs(state.comment_by_region or {}) do previous_field[region] = comment end
          for _, comment in ipairs(delivery.comment or {}) do next_field[comment.region] = comment end
          for _, block in ipairs(delivery.snapshot.block) do
            for index in ipairs(block.text) do source_identity[block.id .. ":" .. index] = true end
          end
          for _, annotation in ipairs(recovery and recovery.annotation or {}) do
            if not source_identity[annotation.source_id] then reject("Review comment source changed during recovery") return end
            local previous_anchor = annotation.comment.anchor
            if previous_anchor and previous_anchor ~= vim.NIL then
              local matching
              for _, replacement_anchor in pairs(delivery.inline_anchor or {}) do
                if vim.deep_equal(previous_anchor, replacement_anchor) then matching = true break end
              end
              if not matching then reject("Review inline revision changed during recovery") return end
            end
          end
          for _, captured in ipairs(required) do
            local previous, replacement = previous_field[captured.region], next_field[captured.region]
            local submitted = state.saving and state.saving.text[captured.region]
            local baseline_matches = previous and replacement and type(previous.baseline) == "string"
              and type(replacement.baseline) == "string" and (previous.baseline == replacement.baseline
              or submitted ~= nil and submitted == replacement.baseline)
            if not baseline_matches or replacement.conflict then
              reject("Review field changed during recovery: " .. captured.region) return
            end
          end
          local staged = buffer.open(candidate.document, { editable = {} })
          local applied = buffer.apply_snapshot(staged, delivery.snapshot)
          local valid = applied.kind == "Applied"
          for _, captured in ipairs(required) do
            valid = valid and staged.editable.native.anchor[captured.region] ~= nil
          end
          local staged_state = { replica = staged, window = -1 }
          if valid and recovery then
            valid = pcall(require("forge.review_comments").attach, staged_state, delivery, recovery)
            require("forge.review_comments").detach(staged_state)
          end
          buffer.close(staged)
          if not valid then reject("Replacement review cannot restore every local field") return end
          local retained_buffer, sequence = state.replica.buffer, state.replica.editable.sequence
          if state.view then input.close(state.view) end
          for _, view in pairs(state.window_view or {}) do input.close(view) end
          state.window_view = nil
          if state.commands then state.commands.close() state.commands = nil end
          require("forge.review_comments").detach(state)
          buffer.invalidate(state.replica)
          state.document, state.generation = candidate.document, candidate.generation
          if state.diff_controller then state.diff_controller:close() end
          state.diff_controller, state.page_attempt = diff_view.attach(), nil
          if state.pending_operation and state.pending_operation.params then
            state.pending_operation.params.document = state.document
          end
          state.replica = buffer.open(state.document, { buffer = retained_buffer, generated = true, preserve_screen_row = true, source_projected = delivery.comment ~= nil,
            expected_changedtick = vim.api.nvim_buf_get_changedtick(retained_buffer), editable = { notice = state.notice } })
          assert(buffer.apply_snapshot(state.replica, delivery.snapshot).kind == "Applied")
          vim.bo[retained_buffer].buftype = "acwrite"
          field_editor.attach(state)
          state.replica.editable.sequence = math.max(state.replica.editable.sequence, sequence or 0)
          if state.pending_operation then
            for _, field in ipairs(state.pending_operation.capture or {}) do
              state.replica.editable.sequence = state.replica.editable.sequence + 1
              field.document, field.sequence = state.document, state.replica.editable.sequence
              field.base = next_field[field.region] and next_field[field.region].revision or 0
            end
          end
          if recovery then attach_comments(state, delivery, recovery) end
          table.sort(capture, function(left, right)
            local anchor = state.replica.editable.native.anchor
            return (anchor[left.region] and anchor[left.region].start.row or -1)
              > (anchor[right.region] and anchor[right.region].start.row or -1)
          end)
          for _, captured in ipairs(capture) do
            local anchor = state.replica.editable.native.anchor[captured.region]
            if anchor then
              field_editor.replace(state.replica.editable, captured.region, vim.split(captured.text, "\n", { plain = true }))
            end
          end
          state.fields, state.save_uncertain = delivery.field or opened.field, opened.uncertain == true
          state.diff_view = delivery.diff_view or opened.diff_view or state.diff_view
          for _, field in ipairs(state.fields or {}) do
            if field.uncertain then state.save_uncertain = true end
          end
          state.host_lost, state.rebinding, state.saving = false, false, nil
          state.comment_running, state.submission_running, state.lifecycle_running, state.save_recovering = false, false, false, false
          state.rendering, state.snapshot_refreshing, state.revalidating, state.initial_section_loading = false, false, false, false
          state.resizing, state.resize_pending, state.refresh_pending, state.activation_pending = false, false, false, nil
          state.action_running, state.batched_running, state.initial_sections_complete = false, false, true
          state.view = M.open_view(state)
          state.view_ready, state.snapshot_required = false, nil
          if state.bind_commands then state.bind_commands() end
          M.attach_fold_window(state, state.window)
          M.resize(state)
          M.sync_editing(state)
          M.sync_dirty(state)
          M.sync_markdown(state)
          -- Draft cards are not editable regions, so Review reloads its committed draft after the replacement renders.
          if state.mode == "batched" then M.begin_batched(state) end
          if callback then callback(state) end
        end)
        end
        if state.mode == "batched" then
          request(candidate, rpc.github.review_document_batch_begin, { document = candidate.document }, function(_, mode_failure)
            if mode_failure then reject(mode_failure) else materialize() end
          end)
        else materialize() end
      end)
    end)
  end)
  return true
end

local function reference_title(state, number)
  local repo = state.repository
  local function title(candidate)
    if candidate.number ~= number or not candidate.repository
      or candidate.hostname:lower() ~= state.hostname:lower()
      or (candidate.repository.owner or ""):lower() ~= repo.owner:lower()
      or (candidate.repository.name or ""):lower() ~= repo.name:lower() then return nil end
    for _, field in ipairs(candidate.fields or {}) do
      if field.region == "title" then return field.baseline end
    end
  end
  local current = title(state)
  if current then return current end
  for _, candidate in pairs(retained) do
    if candidate ~= state then
      local known = title(candidate)
      if known then return known end
    end
  end
  local status = package.loaded["forge.views.status.status_context"]
  if status then return status.cached_pr_title(state.hostname, repo.owner .. "/" .. repo.name, number) end
end

---Create the window presentation shared by Overview and the GitHub picker.
---@param state table
---@param window? integer
---@return ForgeInputView
function M.open_view(state, window)
  local repository = state.repository
  if repository and repository.owner and repository.name and state.hostname == require("github.repo_cache").hostname() then
    local repo = repository.owner .. "/" .. repository.name
    local issues = require("github.issue_index")
    require("forge.review_references").attach(state, function(number)
      return issues.cached_title(repo, number) or reference_title(state, number)
    end)
  end
  return input.open(state.replica, window or state.window, {
    margin = 0, virtualedit = "", conceal = { level = 2, cursor = state.replica.editable.native and "" or "nvic" },
  })
end

local function browse_reference(state)
  local destination = require("forge.views.review.draft_comments").link_at_cursor(vim.api.nvim_get_current_win())
  if destination then
    require("forge.views.harness.source_actions").open_link(state.directory, destination)
    return true
  end
  local repo = state.repository
  if not repo or not repo.owner or not repo.name then return false end
  local cursor = vim.api.nvim_win_get_cursor(0)
  local number = require("forge.review_references").at(state.replica, cursor[1] - 1, cursor[2])
  if not number then return false end
  local path = (number == state.number or reference_title(state, number)) and "pull" or "issues"
  local _, failure = vim.ui.open(("https://%s/%s/%s/%s/%d"):format(state.hostname, repo.owner, repo.name, path, number))
  if failure then failed(state, failure) end
  return true
end

---@param state table
---@param params ForgeGithubReviewOpenParams
---@param ready fun()
---@param reject fun(failure:string)
local function open_header(state, params, ready, reject)
  request(state, rpc.github.review_document_open, params, function(opened, failure)
    if failure or type(opened) ~= "table" or type(opened.document) ~= "string" then
      reject(failure or "Missing native review identity")
      return
    end
    state.document = opened.document
    state.generation = require("forge.client").host_get_generation()
    state.fields = opened.field
    state.diff_view = opened.diff_view or { visibility = "all", presentation = "full" }
    state.save_uncertain = opened.uncertain == true
    request(state, rpc.github.review_document_header_load, {
      document = state.document, directory = state.directory,
    }, function(_, header_failure)
      if header_failure then reject(header_failure) else ready() end
    end)
  end)
end

---Load the same Overview header and sections as an editor, outside its retained document cache.
---@param target GithubPickerTarget
---@param width ForgeGithubWidthProfile
---@param current fun():boolean
---@param publish GithubPickerPublish
---@return fun()
function M.picker_preview(target, width, current, publish)
  local directory = target.directory
  local state = target
  state.explicit_repository, state.is_current = true, current
  local function close()
    if state.shown then return end
    state.active = false
    local document = state.document
    state.document = nil
    if document and state.generation == require("forge.client").host_get_generation() then
      request(state, rpc.github.review_document_close, { document = document }, function(_, failure)
        if failure then vim.notify(failure, vim.log.levels.ERROR, { title = "Forge review preview" }) end
      end)
    end
  end
  local function reject(failure)
    close()
    publish(nil, failure)
  end
  local function render(ready)
    request(state, rpc.github.review_document_render, {
      document = state.document, width = width, overview = true,
    }, function(delivery, failure)
      if state.shown then
        state.initial_section_loading, state.initial_sections_complete = false, true
        if failure then failed(state, failure) end
        state.snapshot_required = true
        M.refresh(state)
        return
      end
      if failure or not delivery or not delivery.snapshot or delivery.snapshot.document ~= state.document then
        reject(failure or "Missing native review snapshot")
        return
      end
      if not ready then state.initial_section_loading, state.initial_sections_complete = false, true end
      if delivery.diff_view then state.diff_view = delivery.diff_view end
      adopt_walkthrough(state, delivery.walkthrough)
      publish(delivery, nil, ready)
    end)
  end
  local function load_sections()
    state.initial_section_loading = true
    request(state, rpc.github.review_document_load, {
      document = state.document, directory = directory,
    }, function(result, failure)
      if state.shown then
        state.initial_section_loading, state.initial_sections_complete = false, true
        if failure then failed(state, failure) end
        for _, diagnostic in ipairs(result and result.diagnostic or {}) do failed(state, diagnostic) end
        M.refresh(state)
        return
      end
      if failure then reject(failure) return end
      for _, diagnostic in ipairs(result and result.diagnostic or {}) do state.notice(diagnostic) end
      render()
    end)
  end
  open_header(state, {
    directory = directory, number = target.number, repository = target.repository,
  }, function() render(load_sections) end, reject)
  return close
end

function M.open(options)
  local started = options.started_at or vim.uv.hrtime()
  local window = options.window or vim.api.nvim_get_current_win()
  local origin = vim.api.nvim_win_get_buf(window)
  local is_current = options.is_current
  local background = options.background
  local repository = options.repository or (options.target and options.target.repository)
  local cache_key = repository and repository.hostname and repository.owner and repository.name
    and vim.json.encode({ options.directory, repository.hostname, repository.owner, repository.name,
      options.number or (options.target and options.target.number) }) or nil
  if not cache_key and options.target then
    cache_key = vim.json.encode({ options.directory, require("github.repo_cache").hostname(),
      vim.inspect(options.target) })
  end
  local cached = cache_key and retained[cache_key]
  if cached and cached.active and cached.replica.status ~= "Closed" and vim.api.nvim_buf_is_loaded(cached.replica.buffer) then
    if options.take_preview then options.take_preview(true) end
    if options.overview then cached.overview_requested = true end
    cached.load_started, cached.load_id = started, tostring(started)
    cached.hidden, cached.closing = false, false
    cached.on_open = options.on_open
    if options.on_error then cached.notice = options.on_error end
    document_window.mount(cached, window, background)
    window = cached.window
    if cached.host_lost or cached.generation ~= require("forge.client").host_get_generation() then
      M.rebind(cached, function(reopened)
        if reopened.overview_requested then M.refresh(reopened) end
        if options.on_open then options.on_open(reopened) end
      end)
      return cached
    end
    local previous_view = cached.view or cached.closed_view
    if previous_view then input.close(previous_view) end
    cached.view = M.open_view(cached)
    if previous_view then cached.view.id, cached.view.sequence = previous_view.id, previous_view.sequence end
    cached.closed_view, cached.view_ready = nil, false
    M.attach_fold_window(cached, window)
    M.resize(cached)
    if cached.overview_requested then M.refresh(cached) end
    log.write("pr.cache.hit", { load_id = cached.load_id, document = cached.document,
      elapsed_us = math.floor((vim.uv.hrtime() - started) / 1000) })
    log.watch_redraw(cached.replica.buffer, cached.document, started, "pr.redraw",
      { load_id = cached.load_id, phase = "cached" })
    if cached.on_open then cached.on_open(cached) end
    M.sync_editing(cached)
    M.sync_dirty(cached)
    revalidate(cached, options.initial)
    return cached
  end
  if cached then finish_close(cached, true) end
  local preview = options.take_preview and options.take_preview(false)
  local state = preview or {}
  local attributes = {
    active = true, directory = assert(options.directory), window = window, background = background,
    mode = "overview", number = options.number or (options.target and options.target.number),
    overview_requested = options.overview,
    origin = origin, cache_key = cache_key, load_started = started, load_id = tostring(started),
    repository = repository,
    target = options.target and vim.deepcopy(options.target),
    hostname = repository and repository.hostname or require("github.repo_cache").hostname(),
    explicit_repository = repository ~= nil,
    is_current = function()
      return (background or vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_buf(window) == origin)
        and (not is_current or is_current())
    end,
    on_open = options.on_open,
    notice = options.on_error or function(message) vim.notify(message, vim.log.levels.ERROR, { title = "Forge review" }) end,
  }
  for key, value in pairs(attributes) do state[key] = value end
  state.save_field = function(region) save_field(state, region) end
  log.write("pr.open", { load_id = state.load_id, elapsed_us = math.floor((vim.uv.hrtime() - started) / 1000) })
  local params = options.target and { directory = state.directory, target = vim.deepcopy(options.target) }
    or { directory = state.directory, repository = vim.deepcopy(assert(options.repository)), number = assert(options.number), initial = vim.deepcopy(options.initial) }
  local function initialize_editor()
    state.replica = state.replica or buffer.open(state.document, {
      filetype = "forge", notice = state.notice, source_projected = true, preserve_screen_row = true,
      recover = function() failed(state, "Review presentation requires explicit recovery") end,
      editable = { notice = state.notice },
    })
    if preview then
      state.overview_requested = nil
      state.replica.notice, state.replica.edit_options.notice = state.notice, state.notice
      state.replica.recover = function() failed(state, "Review presentation requires explicit recovery") end
      vim.bo[state.replica.buffer].readonly = false
    end
    vim.bo[state.replica.buffer].buftype = "acwrite"
    vim.bo[state.replica.buffer].buflisted = true
    if state.repository then load_actor(state) end
    if repository and repository.owner and repository.name then
      local repo = repository.owner .. "/" .. repository.name
      local cache = require("github.repo_cache")
      if not repository.hostname or repository.hostname == cache.hostname() then
        cache.enable_user_completion(state.replica.buffer, repo)
        cache.ensure_metadata(state.directory, repo)
        local issues = require("github.issue_index")
        local references = require("forge.review_references")
        issues.ensure_repo(state.directory, repo, { manual = false, on_complete = function(result)
          if result.ok and state.active and vim.api.nvim_buf_is_valid(state.replica.buffer) then
            references.refresh(state.replica.buffer)
          end
        end })
      end
    end
    state.group = vim.api.nvim_create_augroup("ForgeReviewDocument" .. state.replica.buffer, { clear = true })
    vim.api.nvim_create_autocmd("BufWriteCmd", { group = state.group, buffer = state.replica.buffer, callback = function() M.save(state) end })
    vim.api.nvim_create_autocmd("BufUnload", { group = state.group, buffer = state.replica.buffer, callback = function() state.unloading = true finish_close(state, true) end })
    vim.api.nvim_create_autocmd("BufWinEnter", { group = state.group, buffer = state.replica.buffer,
      callback = function() M.attach_fold_window(state, vim.api.nvim_get_current_win()) end })
    vim.api.nvim_create_autocmd("WinEnter", { group = state.group, buffer = state.replica.buffer,
      callback = function() M.attach_fold_window(state, vim.api.nvim_get_current_win()) end })
    vim.api.nvim_create_autocmd({ "CursorMoved", "CursorMovedI", "BufEnter", "InsertEnter", "InsertLeave", "TextChanged", "TextChangedI" }, {
      group = state.group, buffer = state.replica.buffer,
      callback = function(event)
        M.sync_comment_focus(state)
        M.sync_editing(state)
        if event.event == "InsertEnter" then state.editing_region = M.editable_region(state) end
        if event.event == "InsertLeave" then state.editing_region = nil end
        if event.event == "InsertEnter" or event.event == "InsertLeave"
          or event.event == "TextChanged" or event.event == "TextChangedI" then M.sync_dirty(state) end
      end })
    field_editor.attach(state)
    vim.api.nvim_create_autocmd({ "VimResized", "WinResized" }, { group = state.group, callback = function(event)
      local windows = event.event == "WinResized" and vim.v.event.windows
      if not windows or vim.tbl_contains(windows, state.window) then M.resize(state) end
    end })
    vim.api.nvim_create_autocmd({ "WinScrolled", "WinResized" }, {
      group = state.group, callback = function() observe_pages(state) end,
    })
    state.bind_commands = function()
    if state.commands then state.commands.close() end
    local batched = state.mode == "batched"
    local label = (batched and "review-" or "pr-") .. tostring(state.number)
    local name = vim.fs.joinpath(state.directory, label)
    local existing = vim.fn.bufnr("^" .. vim.fn.escape(name, [[\.^$~[]]) .. "$")
    if vim.uv.fs_stat(name) or (existing >= 0 and existing ~= state.replica.buffer and vim.api.nvim_buf_is_loaded(existing)) then
      name = "forge://" .. state.document .. "/" .. label
    end
    if vim.api.nvim_buf_get_name(state.replica.buffer) ~= name then
      vim.api.nvim_buf_set_name(state.replica.buffer, name)
    end
    state.diff_controller = state.diff_controller or diff_view.attach()
    local function titled(title)
      local status = require("forge.review_walkthrough").status(state)
      return status and title .. " • " .. status or title
    end
    state.commands = require("forge.document_commands").attach(state.replica, {
      editable = function() return M.editable_region(state) ~= nil end,
      view = batched and "review" or "pr",
      title = function() return titled((batched and "Review #" or "PR #") .. tostring(state.number or "")) end,
      narrow_title = function() return titled("< #" .. tostring(state.number or "")) end,
      toggle_thread = function()
        return require("forge.review_comments").toggle_fold(state)
      end,
      expand_gap = function(gap, block, done)
        local location = { block = block.id, position = { row = 0, column = 0 } }
        if state.activation_pending or not state.view_ready or state.rendering or state.resizing or state.refresh_pending
          or not M.activate(state, diff_view.gap_action(gap), nil, location, done) then done(false) end
      end,
      before_toggle = function(id, opening) return toggle_file(state, id, opening) end,
      filter_source = function(action) M.toggle_diff(state, action) return true end,
      changed = function(identity, closed)
        local cursor = vim.api.nvim_win_get_cursor(state.window)
        local location = buffer.locate(state.replica, cursor[1] - 1, cursor[2])
        local node = location and state.replica.sequence.node[location.block]
        local owner = node and node.entry.metadata.content_node
        if owner and owner ~= vim.NIL and (not identity or owner == identity) then
          if closed == nil then closed = require("forge.nodes").closed(state.replica, owner) end
          M.activate(state, closed and "source_collapse" or "source_expand")
        elseif identity and location and location.block:match("^section:Files:.*:title$") then
          if not closed then observe_pages(state) end
        elseif location and location.target and closed ~= true then M.activate(state, "expand") end
      end,
      handler = {
        toggle_visibility = function() M.toggle_diff(state, "toggle_visibility") end,
        toggle_presentation = function() M.toggle_diff(state, "toggle_presentation") end,
        toggle_context = function() M.toggle_diff(state, "toggle_context") end,
        refresh = function() M.refresh(state) end,
        open = function()
          if field_editor.pick(state) then return end
          if require("forge.shared.diff_jump").open_diff_line(state.replica, state.directory) then return end
          M.activate(state, "open")
        end,
        browse = function(visual)
          if visual or not browse_reference(state) then M.activate(state, "browse") end
        end,
        review = function() M.begin_batched(state) end,
        ask = function(visual) require("forge.review_comments").ask(state, visual) end,
        reply = function() if not M.reply_comment(state) then M.refresh(state) end end,
        comment = function() M.add_comment(state) end,
        sync = function() M.save(state) end,
        delete = function()
          if state.discussion_cards and state.discussion_cards.archive_at_cursor(vim.api.nvim_get_current_win()) then return end
          if state.mode == "batched" then M.delete_draft(state) else M.save_comment(state, "delete") end
        end,
        viewed = function(visual) M.set_viewed_active(state, true, visual) end,
        unviewed = function(visual) M.set_viewed_active(state, false, visual) end,
        final_comment = function() M.open_final_comment(state) end,
        approve_review = function() M.submit_batched(state, "approve") end,
        request_review_changes = function() M.submit_batched(state, "request_changes") end,
        comment_review = function() M.submit_batched(state, "comment") end,
        walkthrough_generate = function() M.generate_walkthrough(state) end,
        walkthrough_next = function() M.step_walkthrough(state, true) end,
        walkthrough_previous = function() M.step_walkthrough(state, false) end,
      },
    })
    end
    state.bind_commands()
    local function recover()
      if state.conversation_recovery then
        require("github.mutation").resolve(state.conversation_recovery, nil, function(_, failure)
          if failure then state.notice(failure) return end
          state.conversation_recovery = nil
          M.read_section(state, "conversation")
        end)
        return
      end
      for _, region in ipairs(vim.fn.sort(vim.tbl_keys(state.comment_by_region or {}))) do
        local comment = state.comment_by_region[region]
        if comment.uncertain then pick_mutation_recovery(state, comment) return end
      end
      if state.save_uncertain or state.fields and vim.iter(state.fields):any(function(field) return field.uncertain end) then
        M.reconcile_save(state)
      else M.reconcile_lifecycle(state) end
    end
    state.field_bindings = field_editor.bind(state, {
      edit_message = function()
        local comments = require("forge.review_comments")
        if comments.selected_draft(state) then M.add_comment(state) return end
        local comment = comments.selected(state)
        if state.mode ~= "overview" then return end
        if comment then return edit_published_comment(state, comment) end
        local cursor = vim.api.nvim_win_get_cursor(state.window)
        local location = state.replica.decoration_location(cursor[1] - 1)
        if location and (location.block:match("^section:Conversation:%x+:") or location.block:match("^thread:%x+:%x+:")) then
          M.activate(state, "edit_message")
        end
      end,
      browse = function() if not browse_reference(state) then M.activate(state, "browse") end end,
      close = function() M.close(state) end,
      refresh = function()
        field_editor.load_projects(state)
        M.refresh(state)
      end,
      recover = recover,
      review = function()
        if state.mode == "batched" then
          state.overview_requested = true
          M.refresh(state)
        else M.begin_batched(state) end
      end,
    })
    vim.keymap.set("n", control_keys.recover, function() pick_mutation_recovery(state) end,
      { buffer = state.replica.buffer, desc = "Resolve review submission" })
    if preview then
      mount_editor(state)
      if state.local_comment_view then state.local_comment_view.win = state.window end
      M.sync_editing(state)
      M.sync_dirty(state)
      if state.save_uncertain then M.reconcile_save(state) end
      return
    end
    M.refresh(state, function(rendered)
      if rendered then
        field_editor.load_projects(state)
        load_initial_sections(state)
        if state.save_uncertain then M.reconcile_save(state) end
      end
    end)
  end
  if preview then
    initialize_editor()
    return state
  end
  open_header(state, params, initialize_editor, function(failure)
    failed(state, failure)
    finish_close(state)
  end)
  return state
end

return M
