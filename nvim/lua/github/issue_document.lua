local M = {}
local buffer = require("forge.buffer")
local editable = require("forge.editable")
local input = require("forge.input")
local effects = require("forge.effects")
local choice_popup = require("forge.infra.choice_popup")
local issue_gutter = require("github.issue_gutter")
local document_window = require("github.document_window")
local description_markdown = require("forge.description_markdown")
local rpc = require("forge.rpc")
local runner_for_test
local apply_patch
local retained = {}

local field_editor = require("github.field_editor")
local thread = require("github.issue_thread")

local function report(state, failure)
  state.failure = tostring(failure)
  state.notice(state.failure)
end

local function current(state)
  return state.active and (state.hidden or state.shown or not state.is_current or state.is_current())
end

local function description(state)
  if state.thread then return state.thread.root.body end
  local replica = state.replica
  local native = replica and replica.editable.native
  local bounds = native and native.anchor.body
  if not bounds then return end
  local rows = vim.api.nvim_buf_get_text(replica.buffer, bounds.start.row, bounds.start.column,
    bounds.finish.row, bounds.finish.column, {})
  return table.concat(rows, "\n"), bounds
end

local function close_preview(state)
  local preview = state.preview
  if not preview then return end
  state.preview = nil
  require("forge.markdown_preview").invalidate(preview.id)
  if vim.api.nvim_buf_is_valid(preview.buffer) then
    vim.api.nvim_buf_delete(preview.buffer, { force = true })
  end
end

local function update_preview(state)
  local preview = state.preview
  if not preview or not vim.api.nvim_win_is_valid(preview.window)
    or vim.api.nvim_win_get_buf(preview.window) ~= preview.buffer then return end
  local source = description(state)
  if not source then return end
  local width = require("forge.width").capture(preview.window)
  if preview.source == source and vim.deep_equal(preview.width, width) then return end
  preview.source, preview.width = source, width
  local renderer = require("forge.render.markdown_preview")
  local function paint(result)
    if state.preview ~= preview or not vim.api.nvim_win_is_valid(preview.window)
      or vim.api.nvim_win_get_buf(preview.window) ~= preview.buffer
      or description(state) ~= source or not vim.deep_equal(width, require("forge.width").capture(preview.window)) then return end
    local rows = result and result.block.text or vim.split(source, "\n", { plain = true })
    preview.result = result
    vim.bo[preview.buffer].modifiable = true
    vim.api.nvim_buf_set_lines(preview.buffer, 0, -1, false, rows)
    vim.bo[preview.buffer].modifiable = false
    vim.api.nvim_buf_clear_namespace(preview.buffer, preview.namespace, 0, -1)
    if result then renderer.paint(result, preview.buffer, preview.namespace, 0) end
    if state.staged_images then require("github.image_preview").refresh(preview.buffer) end
  end
  paint(nil)
  renderer.request(preview.id, source, width, function(result, failure)
    if failure then report(state, failure) end
    if result then paint(result) end
  end, paint)
end

function M.preview(state)
  if not current(state) or not description(state) then return false end
  if state.preview and vim.api.nvim_win_is_valid(state.preview.window)
    and vim.api.nvim_win_get_buf(state.preview.window) == state.preview.buffer then
    vim.api.nvim_set_current_win(state.preview.window)
    return true
  end
  close_preview(state)
  local preview_buffer = vim.api.nvim_create_buf(false, true)
  vim.bo[preview_buffer].bufhidden = "wipe"
  vim.bo[preview_buffer].filetype = "ForgeGithubIssuePreview"
  if state.staged_images then require("github.images").preview(state, preview_buffer) end
  vim.api.nvim_cmd({ cmd = "vsplit", mods = { split = "belowright" } }, {})
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, preview_buffer)
  vim.wo[window].number, vim.wo[window].relativenumber = false, false
  vim.wo[window].wrap = false
  vim.wo[window].signcolumn, vim.wo[window].foldcolumn, vim.wo[window].statuscolumn = "no", "0", ""
  vim.wo[window].winbar = "Issue #" .. state.number .. " description"
  state.preview = {
    id = state.document .. ":description",
    buffer = preview_buffer,
    window = window,
    namespace = vim.api.nvim_create_namespace("ForgeIssueDescriptionPreview"),
  }
  vim.api.nvim_create_autocmd("BufWipeout", {
    buffer = preview_buffer, once = true, callback = function()
      if state.preview and state.preview.buffer == preview_buffer then
        require("forge.markdown_preview").invalidate(state.preview.id)
        state.preview = nil
      end
    end,
  })
  vim.keymap.set("n", "q", "<cmd>close<CR>", { buffer = preview_buffer, desc = "Close description preview" })
  vim.keymap.set("n", "b", function()
    local preview = state.preview
    local result = preview and preview.result
    if not result then return end
    local cursor = vim.api.nvim_win_get_cursor(window)
    local target = buffer.target_at(result.block.metadata.target or {},
      { row = cursor[1] - 1, column = cursor[2] })
    for _, link in ipairs(result.link or {}) do
      if link.target == target and link.destination:match("^https?://") then
        vim.ui.open(link.destination)
        break
      end
    end
  end, { buffer = preview_buffer, desc = "Browse description link" })
  update_preview(state)
  return true
end

local function release_code(state)
  if state.code_owner then
    require("forge.markdown_preview").invalidate(state.document .. ":embedded")
    require("forge.embedded_markdown").close(state.code_owner)
    state.code_owner, state.code_tick = nil, nil
  end
end

local function sync_code(state)
  local replica = state.replica
  if not state.active or not replica or not replica.editable.native then return end
  local bounds = replica.editable.native.anchor.body
  local win = vim.fn.win_findbuf(replica.buffer)[1]
  if not bounds or not win then return end
  local tick = vim.api.nvim_buf_get_changedtick(replica.buffer)
  if state.code_tick == tick then return end
  local source = description(state)
  if not source:find("```", 1, true) and not source:find("~~~", 1, true) then
    release_code(state)
    return
  end
  local embedded = require("forge.embedded_markdown")
  state.code_owner = state.code_owner or embedded.open(replica.buffer, state.directory)
  state.code_tick = tick
  embedded.invalidate(state.code_owner)
  local owner = state.code_owner
  local captured = vim.deepcopy(bounds)
  local function publish(result)
    if result and state.active and state.code_owner == owner then
      embedded.apply(owner, tick, source, captured, result)
    end
  end
  require("forge.markdown_preview").request(state.document .. ":embedded", source,
    require("forge.width").capture(win), publish)
end

local function sync_editing(state)
  local replica = state.replica
  if not state.active or not replica or not replica.editable.native
    or vim.api.nvim_get_current_buf() ~= replica.buffer then return end
  vim.bo[replica.buffer].modifiable = field_editor.current(replica.editable) ~= nil
  if replica.editable.policy then vim.bo[replica.buffer].modified = thread.dirty(state) or field_editor.dirty(state) end
  sync_code(state)
  update_preview(state)
end

local function refresh_presentation(state)
  if not state.replica then return end
  thread.attach(state, sync_editing)
  if not state.thread then issue_gutter.refresh(state.replica) end
  sync_editing(state)
  description_markdown.refresh(state.markdown)
  update_preview(state)
end

local function adopt_save_state(state, result)
  state.fields = result.fields
  state.recovery = result.recovery ~= vim.NIL and result.recovery or nil
  state.fresh_required = result.fresh_required == true
end

local function has_dirty_fields(state)
  for _, field in ipairs(state.fields or {}) do
    if field.dirty then return true end
  end
  return false
end

local function recovery_operation_id(state)
  local capture = state.recovery and state.recovery.capture or nil
  local operation_id = capture and capture.operation_id or nil
  if type(operation_id) ~= "string" or operation_id == "" or #operation_id > 256 or operation_id:find("%c") then
    return nil
  end
  return operation_id
end

local function request(state, operation, params, callback)
  params.operation = operation
  local generation = require("forge.client").host_get_generation()
  local delivered = false
  local function receive(result, failure)
    if delivered then return end
    delivered = true
    vim.schedule(function()
      if generation ~= require("forge.client").host_get_generation() then
        if state.generation and state.generation ~= generation then return end
        state.host_lost = true
        callback(nil, "Issue host changed before response delivery. Local text remains available in this buffer.")
      else callback(result, failure) end
    end)
  end
  if not runner_for_test and state.generation then
    local client = require("forge.client")
    if state.generation ~= client.host_get_generation() or not client.host_is_accepting() then
      receive(nil, "Issue host was collected. Local text remains available in this buffer.")
      return
    end
  end
  local accepted, failure = pcall(function()
    if runner_for_test then runner_for_test("github.issue.document", params, receive)
    else require("forge.client").request({ method = "github.issue.document", params = params }, receive) end
  end)
  if not accepted then receive(nil, tostring(failure)) end
end

local function apply_window_options(state, window)
  if not state.replica or not vim.api.nvim_win_is_valid(window)
    or vim.api.nvim_win_get_buf(window) ~= state.replica.buffer then
    return
  end
  vim.wo[window].wrap = true
  vim.wo[window].linebreak = true
  vim.wo[window].breakindent = true
end

local function attach_view(state, window)
  if not state.active or not state.replica or not vim.api.nvim_win_is_valid(window)
    or vim.api.nvim_win_get_buf(window) ~= state.replica.buffer then
    return nil
  end
  local view = state.view[window]
  if not view then
    -- An empty concealcursor reveals the cursor row's description source in every mode.
    view = input.open(state.replica, window, { columns = state.columns, conceal = { level = 2, cursor = "" } })
    view.issue_winbar = { previous = vim.wo[window].winbar }
    state.view[window] = view
  end
  apply_window_options(state, window)
  thread.attach(state, sync_editing)
  if not state.thread then issue_gutter.refresh(state.replica) end
  local hint = {}
  for _, binding in ipairs(state.bindings.binding) do
    if vim.tbl_contains({ "sync", "close", "help", "refresh" }, binding.spec.id) then
      hint[#hint + 1] = binding.keys[1] .. " " .. binding.spec.label
    end
  end
  local title = "Issue #" .. state.number
  local text = table.concat(hint, " | ")
  if vim.fn.strdisplaywidth(title .. "  " .. text) > vim.api.nvim_win_get_width(window) then title = "" end
  local winbar = title:gsub("%%", "%%%%") .. "%=" .. text:gsub("%%", "%%%%")
  view.issue_winbar.value = winbar
  vim.wo[window].winbar = winbar
  request(state, "view", {
    document = state.document,
    view = view.id,
    width = require("forge.width").capture(window),
  }, function(patch, failure)
    if failure then report(state, failure) return end
    apply_patch(state, patch)
  end)
  sync_editing(state)
  return view
end

local function toggle_fold(state)
  local window = vim.api.nvim_get_current_win()
  if state.thread then
    require("forge.draft_comments").toggle_thread_fold(state.replica.buffer, window)
    return
  end
  local cursor = vim.api.nvim_win_get_cursor(window)
  local location = buffer.locate(state.replica, cursor[1] - 1, cursor[2])
  local block = location and state.replica.block[location.block]
  if location and location.block:match("^issue:comment:%d+:label$")
    and location.position.row == 0 and block and block.row_count > 1 then
    vim.api.nvim_win_set_cursor(window, { cursor[1] + 1, 0 })
    vim.cmd("normal! za")
    vim.api.nvim_win_set_cursor(window, cursor)
    return
  end
  vim.cmd("normal! za")
end

local function close_view(state, window, callback)
  local view = state.view[window]
  if not view then
    if callback then callback() end
    return
  end
  state.view[window] = nil
  if vim.api.nvim_win_is_valid(window) and vim.wo[window].winbar == view.issue_winbar.value then
    vim.wo[window].winbar = view.issue_winbar.previous
  end
  input.close(view)
  request(state, "close_view", { document = state.document, view = view.id }, function(_, failure)
    if failure then report(state, failure) end
    if callback then callback() end
  end)
end

local function finish_close(state)
  description_markdown.detach(state.markdown)
  state.markdown = nil
  if state.closing_request then return end
  state.closing_request = true
  local function close_document()
    request(state, "close", { document = state.document }, function(result, failure)
    state.closing_request = false
      if failure or type(result) ~= "table" or result.collected ~= true then
        report(state, failure or "Native issue close did not confirm collection")
        return
      end
      state.active = false
      release_code(state)
      close_preview(state)
      if retained[state.cache_key] == state then retained[state.cache_key] = nil end
      if state.group then pcall(vim.api.nvim_del_augroup_by_id, state.group) end
      if state.replica then
        if state.thread then require("forge.draft_comments").detach(state.replica.buffer, false) end
        issue_gutter.clear(state.replica)
        document_window.unmount(state)
        buffer.close(state.replica)
        if vim.api.nvim_buf_is_valid(state.replica.buffer) then
          pcall(vim.api.nvim_buf_delete, state.replica.buffer, { force = true })
        end
      end
    end)
  end
  local windows = {}
  for window in pairs(state.view) do windows[#windows + 1] = window end
  if #windows == 0 then close_document() return end
  local pending = #windows
  for _, window in ipairs(windows) do
    close_view(state, window, function()
      pending = pending - 1
      if pending == 0 then close_document() end
    end)
  end
end

local function settled(state)
  if state.host_lost then return end
  if state.save_pending and not state.saving then M.save(state, state.save_pending, true) return end
  if state.replica and editable.suspend_generated_text(state.replica.editable) then return end
  if state.closing then finish_close(state) end
  if state.refresh_pending then M.refresh(state) end
end

-- A reply is a separate GitHub write. Retire each confirmed draft before sending
-- the next one, so a later rejection cannot replay earlier comments.
local function publish_replies(state, replies, index, bodies)
  local reply = replies[index]
  if not reply then
    state.saving = false
    vim.bo[state.replica.buffer].modified = thread.dirty(state) or field_editor.dirty(state)
    require("github.issue_index").after_save(state.directory, state.repository, state.number)
    M.refresh(state)
    return
  end
  state.saving = true
  local operation = vim.text.hexencode(assert(vim.uv.random(16)))
  request(state, "reply", { document = state.document, comment_id = reply.comment_id, body = bodies[index], operation_id = operation },
    function(result, failure)
      if not state.active then return end
      if not failure and type(result) == "table" and result.outcome == "confirmed" then
        reply.body = bodies[index]
        thread.remove(state, reply, true)
        publish_replies(state, replies, index + 1, bodies)
        return
      end
      state.saving = false
      for _, draft in ipairs(replies) do draft.posting = nil end
      if type(result) == "table" and type(result.recovery) == "table" then state.recovery = result.recovery end
      if failure or type(result) ~= "table" or result.outcome ~= "rejected" then
        reply.uncertain = true
        reply.heading = "You • Check delivery before retrying"
        if state.thread then require("forge.draft_comments").redraw(state.thread.view) end
      end
      report(state, failure or type(result) == "table" and result.diagnostic or "Issue reply was not confirmed")
      if index > 1 and not reply.uncertain then M.refresh(state) end
    end)
end

local function save_prepared(state, capture, replies, bodies)
  if #replies > 0 and #capture == 0 and not has_dirty_fields(state) then
    publish_replies(state, replies, 1, bodies)
    return
  end
  for _, field in ipairs(capture) do field.base = state.replica.editable.region[field.region].revision end
  request(state, "save", { document = state.document, capture = capture }, function(result, failure)
    if type(result) == "table" and result.fields then
      editable.saved_capture(state.replica.editable, capture, result.fields)
    end
    state.submitted, state.saving = nil, false
    if failure or type(result) ~= "table" then
      report(state, failure or "Missing native issue save result")
    else
      adopt_save_state(state, result)
      if #replies > 0 and not result.fresh_required and not has_dirty_fields(state)
        and (not result.diagnostic or result.diagnostic == vim.NIL) then
        publish_replies(state, replies, 1, bodies)
        return
      end
      if #capture > 0 and not result.fresh_required and not has_dirty_fields(state)
        and (not result.diagnostic or result.diagnostic == vim.NIL) then
        require("github.issue_index").after_save(state.directory, state.repository, state.number)
      end
      if result.diagnostic and result.diagnostic ~= vim.NIL then report(state, result.diagnostic) end
      for _, field in ipairs(result.fields or {}) do
        if field.uncertain then report(state, "Issue save outcome requires reconciliation") break end
      end
    end
    for _, reply in ipairs(replies) do reply.posting = nil end
    if not state.host_lost and not state.save_pending and not editable.suspend_generated_text(state.replica.editable) then
      local replica = state.replica
      request(state, "snapshot", { document = state.document }, function(opened, snapshot_failure)
        if not state.active or state.replica ~= replica or state.saving
          or editable.suspend_generated_text(replica.editable) then return end
        if snapshot_failure then report(state, snapshot_failure) return end
        local snapshot = type(opened) == "table" and opened.snapshot
        if type(snapshot) ~= "table" or snapshot.document ~= state.document or type(snapshot.block) ~= "table" then
          report(state, "Missing issue snapshot after save")
          return
        end
        thread.detach(state)
        local adopted = buffer.apply_snapshot(replica, snapshot)
        if adopted.kind ~= "Applied" and adopted.kind ~= "Deferred" then report(state, adopted.reason or adopted.kind) end
        if adopted.kind == "Applied" then
          adopt_save_state(state, opened)
          vim.bo[replica.buffer].modified = thread.dirty(state) or has_dirty_fields(state)
        end
        refresh_presentation(state)
      end)
    end
    settled(state)
  end)
end

function M.save(state, capture, confirmed)
  if not current(state) or not state.replica then return false end
  if state.fresh_required then
    report(state, "Issue requires a fresh remote observation before saving. Press R to refresh.")
    return false
  end
  if not field_editor.can_save(state) then return false end
  if not confirmed and field_editor.confirm(state, function() M.save(state, capture, true) end) then return true end
  if not capture then capture = editable.capture_draft(state.replica.editable) end
  if state.saving and thread.dirty(state) then return false end
  if state.saving and vim.deep_equal(capture, state.submitted) and not state.save_pending then return true end
  if state.saving or state.host_lost then state.save_pending = capture return true end
  local replies = vim.list_extend({}, state.replies or {})
  for _, reply in ipairs(replies) do
    if reply.uncertain then
      report(state, "Check GitHub and resolve the unconfirmed reply before saving. Remove the local copy with J.")
      return false
    end
  end
  if field_editor.save_projects(state, function(success)
    sync_editing(state)
    if success and (#capture > 0 or has_dirty_fields(state) or #replies > 0) then
      M.save(state, capture, true)
    end
  end) then return true end
  for _, reply in ipairs(replies) do reply.posting = true end
  state.save_pending, state.saving = nil, true
  state.submitted = capture
  local texts = {}
  for _, reply in ipairs(replies) do table.insert(texts, reply.body) end
  for _, field in ipairs(capture) do table.insert(texts, field.text) end
  local document = state.document
  require("github.images").prepare(state, texts, function(prepared, failure)
    if not state.active then return end
    if not prepared or state.host_lost or state.document ~= document then
      state.submitted, state.saving = nil, false
      for _, reply in ipairs(replies) do reply.posting = nil end
      report(state, failure or "Issue changed during image upload. Save again.")
      return
    end
    for index, field in ipairs(capture) do field.text = prepared[#replies + index] end
    save_prepared(state, capture, replies, prepared)
  end)
  return true
end

function M.refresh(state)
  if not current(state) or not state.replica or state.refreshing then return false end
  if state.saving or editable.suspend_generated_text(state.replica.editable) then
    state.refresh_pending = true
    return true
  end
  state.refresh_pending, state.refreshing = false, true
  field_editor.load_projects(state)
  request(state, "refresh", { document = state.document }, function(result, failure)
    state.refreshing = false
    if failure or type(result) ~= "table" then
      report(state, failure or "Missing native issue refresh result")
    else
      adopt_save_state(state, result)
      if result.patch and result.patch ~= vim.NIL then apply_patch(state, result.patch) end
    end
    settled(state)
  end)
  return true
end

---@param state table
---@param resolution {resolution: "close_unknown"|"not_dispatched"}
---@return boolean
function M.resolve(state, resolution)
  if not current(state) or not state.replica or state.resolving then return false end
  local operation_id = recovery_operation_id(state)
  if not operation_id then
    if state.fresh_required then
      report(state, "Issue requires a fresh remote observation before saving. Press R to refresh.")
    else
      report(state, "Issue has no unresolved save operation")
    end
    return false
  end
  state.resolving = true
  request(state, "resolve", {
    document = state.document,
    operation_id = operation_id,
    resolution = resolution,
  }, function(result, failure)
    state.resolving = false
    if failure or type(result) ~= "table" then
      report(state, failure or "Missing native issue recovery result")
    else
      adopt_save_state(state, result)
      if result.diagnostic and result.diagnostic ~= vim.NIL then report(state, result.diagnostic) end
      if state.fresh_required then
        report(state, "Issue outcome was closed without confirmation. Press R to refresh before saving.")
      end
    end
    settled(state)
  end)
  return true
end

---@param state table
function M.recover(state)
  if not current(state) or state.resolving then return end
  local operation_id = recovery_operation_id(state)
  if not operation_id then
    if state.fresh_required then
      report(state, "Issue requires a fresh remote observation before saving. Press R to refresh.")
    else
      report(state, "Issue has no unresolved save operation")
    end
    return
  end
  local phase = state.recovery.state and state.recovery.state.phase or "unknown"
  local options = {
    {
      key = "c",
      value = { resolution = "close_unknown" },
      label = "Close unknown outcome and require a fresh remote observation",
    },
  }
  if phase == "prepared" then
    table.insert(options, 1, {
      key = "n",
      value = { resolution = "not_dispatched" },
      label = "Confirm the operation was not dispatched",
    })
  end
  choice_popup.open({
    title = "Issue Save Recovery",
    options = options,
    cancel_label = "keep pending",
    on_choice = function(resolution)
      if resolution then M.resolve(state, resolution) end
    end,
  })
end

function M.close(state)
  if not state.active or state.closing then return end
  state.closing = true
  close_preview(state)
  if not state.opened then return end
  if state.replica and vim.bo[state.replica.buffer].modified then
    state.closing, state.hidden = false, true
    retained[state.cache_key] = state
    local windows = vim.fn.win_findbuf(state.replica.buffer)
    for _, window in ipairs(windows) do
      close_view(state, window)
      document_window.unmount(state, window)
    end
    return
  end
  if not state.saving then finish_close(state) end
end

apply_patch = function(state, patch)
  if not patch or patch == vim.NIL then return true end
  if state.thread and editable.suspend_generated_text(state.replica.editable) then
    state.refresh_pending = true
    return true
  end
  local modified = vim.bo[state.replica.buffer].modified
  thread.detach(state)
  local applied = buffer.apply_patch(state.replica, patch)
  thread.attach(state, sync_editing)
  if applied.kind == "Applied" then
    vim.bo[state.replica.buffer].modified = modified or has_dirty_fields(state)
  end
  if applied.kind == "Applied" or applied.kind == "Deferred" then
    refresh_presentation(state)
    return true
  end
  report(state, applied.reason or applied.diagnostic or applied.kind)
  return false
end

function M.activate(state)
  if not current(state) or not state.replica then return false end
  local window = vim.api.nvim_get_current_win()
  local view = state.view[window] or attach_view(state, window)
  if not view then
    report(state, "Issue view is not ready for input")
    return false
  end
  local captured, failure = input.capture(state.replica, view, "browse", thread.location(state))
  if not captured then report(state, failure) return false end
  request(state, "act", { input = captured }, function(delivery, request_failure)
    if request_failure or type(delivery) ~= "table" then
      report(state, request_failure or "Missing native issue action result")
      return
    end
    if delivery.diagnostic and delivery.diagnostic ~= vim.NIL then report(state, delivery.diagnostic) return end
    if not current(state) or state.view[window] ~= view then return end
    local outcome, effect_failure = effects.apply(state.replica, view, delivery)
    if outcome == "Failed" then report(state, effect_failure) end
  end)
  return true
end

local function attach(state, result)
  state.replica = buffer.open(state.document, {
    buffer = state.retained_buffer, generated = state.retained_buffer ~= nil,
    expected_changedtick = state.retained_buffer and vim.api.nvim_buf_get_changedtick(state.retained_buffer) or nil,
    filetype = "ForgeGithubIssue", notice = state.notice,
    recover = function() report(state, "Issue presentation requires explicit recovery") end,
    editable = { notice = state.notice },
  })
  local applied = buffer.apply_snapshot(state.replica, result.snapshot)
  if applied.kind ~= "Applied" then report(state, applied.reason or applied.kind) return end
  if state.restore_capture then
    state.replica.editable.sequence = math.max(state.replica.editable.sequence, state.restore_sequence or 0)
    for _, field in ipairs(state.save_pending or {}) do
      state.replica.editable.sequence = state.replica.editable.sequence + 1
      field.document, field.sequence = state.document, state.replica.editable.sequence
      field.base = state.replica.editable.region[field.region].revision
    end
  end
  for _, captured in ipairs(state.restore_capture or {}) do
    local anchor = state.replica.editable.native.anchor[captured.region]
    vim.bo[state.replica.buffer].modifiable = true
    vim.api.nvim_buf_set_text(state.replica.buffer, anchor.start.row, anchor.start.column,
      anchor.finish.row, anchor.finish.column, vim.split(captured.text, "\n", { plain = true }))
  end
  local native_buffer = state.replica.buffer
  vim.bo[native_buffer].buftype = "acwrite"
  vim.bo[native_buffer].modified = has_dirty_fields(state) or #(state.restore_capture or {}) > 0
  state.restore_capture = nil
  -- A rebind replaces the replica, so the previous attachment is released first.
  description_markdown.detach(state.markdown)
  state.markdown = not state.replica.block["issue:author"] and description_markdown.attach({
    buffer = native_buffer, editable = state.replica.editable, region = "body",
    id = state.document .. ":description", reveal_cursor = true,
  }) or nil
  vim.bo[native_buffer].buflisted = true
  if vim.api.nvim_buf_get_name(native_buffer) == "" then
    vim.api.nvim_buf_set_name(native_buffer, require("forge.infra.buffer_uri")("Issue", state.document))
  end
  require("github.repo_cache").enable_user_completion(
    native_buffer,
    state.repository.owner .. "/" .. state.repository.name
  )
  state.group = vim.api.nvim_create_augroup("ForgeIssueDocument" .. native_buffer, { clear = true })
  vim.api.nvim_create_autocmd({ "CursorMoved", "CursorMovedI", "BufEnter", "InsertEnter", "InsertLeave",
    "TextChanged", "TextChangedI" }, {
    group = state.group, buffer = native_buffer, callback = function() sync_editing(state) end,
  })
  vim.api.nvim_create_autocmd("BufWriteCmd", {
    group = state.group, buffer = native_buffer, callback = function() M.save(state) end,
  })
  vim.api.nvim_create_autocmd("BufUnload", {
    group = state.group, buffer = native_buffer, callback = function() M.close(state) end,
  })
  vim.api.nvim_create_autocmd("BufWinLeave", {
    group = state.group, buffer = native_buffer, callback = function()
      close_view(state, vim.api.nvim_get_current_win())
    end,
  })
  vim.api.nvim_create_autocmd({ "BufWinEnter", "WinEnter" }, {
    group = state.group, buffer = native_buffer, callback = function()
      if state.active then
        for _, window in ipairs(vim.fn.win_findbuf(native_buffer)) do attach_view(state, window) end
      end
    end,
  })
  vim.api.nvim_create_autocmd({ "WinResized", "VimResized" }, {
    group = state.group, callback = function()
      if state.active then
        for _, window in ipairs(vim.fn.win_findbuf(native_buffer)) do attach_view(state, window) end
        update_preview(state)
      end
    end,
  })
  field_editor.attach(state)
  state.bindings = field_editor.bind(state, {
    ask = function() thread.compose(state, false) end,
    edit_message = function() thread.compose(state, true) end,
    comment = function() thread.compose(state, true) end,
    delete = function() thread.delete(state) end,
    next_comment = function() thread.jump(state, 1) end,
    prev_comment = function() thread.jump(state, -1) end,
    choose = function() field_editor.pick(state) end,
    close = function() M.close(state) end,
    sync = function() M.save(state) end,
    browse = function() M.activate(state) end,
    preview = function() M.preview(state) end,
    refresh = function() M.refresh(state) end,
    recover = function() M.recover(state) end,
    toggle = function() toggle_fold(state) end,
  })
  local original_window = vim.api.nvim_win_is_valid(state.window)
    and (vim.api.nvim_win_get_buf(state.window) == state.origin
      or vim.api.nvim_win_get_buf(state.window) == state.retained_buffer)
  if current(state) and (state.background or original_window) then
    document_window.mount(state, state.window, state.background)
    state.background = nil
    state.shown = true
    attach_view(state, state.window)
    field_editor.load_projects(state)
    if state.on_open then state.on_open(state) end
  else M.close(state) end
end

function M.rebind(state, callback)
  if not state.active or state.rebinding or not state.replica then return false end
  state.rebinding = true
  local binding = { document = "issue:" .. tostring(vim.uv.hrtime()), notice = state.notice }
  request(binding, "open", { document = binding.document,
    database = state.database, repository = vim.deepcopy(state.repository), number = state.number,
  }, function(result, failure)
    state.rebinding = false
    if failure or type(result) ~= "table" or type(result.snapshot) ~= "table"
      or result.snapshot.document ~= binding.document then
      report(state, failure or "Missing replacement issue snapshot")
      if callback then callback(nil, failure or state.failure) end
      return
    end
    local capture = editable.capture_draft(state.replica.editable)
    local function reject_replacement(message)
      request(binding, "close", { document = binding.document }, function() end)
      report(state, message)
      if callback then callback(nil, state.failure) end
    end
    local previous_field, next_field = {}, {}
    for _, field in ipairs(state.fields or {}) do previous_field[field.region] = field end
    for _, field in ipairs(result.fields or {}) do next_field[field.region] = field end
    local required = vim.deepcopy(capture)
    vim.list_extend(required, state.save_pending or {})
    for _, captured in ipairs(required) do
      local previous, replacement = previous_field[captured.region], next_field[captured.region]
      if not previous or not replacement or type(previous.baseline) ~= "string"
        or previous.baseline ~= replacement.baseline or replacement.uncertain or replacement.conflict then
        reject_replacement("Issue field changed while recovering local text: " .. captured.region)
        return
      end
    end
    local staged = buffer.open(binding.document, { editable = {} })
    local adopted = buffer.apply_snapshot(staged, result.snapshot)
    local valid = adopted.kind == "Applied"
    for _, captured in ipairs(required) do
      valid = valid and staged.editable.native and staged.editable.native.anchor[captured.region] ~= nil
    end
    buffer.close(staged)
    if not valid then
      reject_replacement("Replacement issue snapshot cannot restore every local field")
      return
    end
    local retained_buffer = state.replica.buffer
    thread.detach(state)
    release_code(state)
    for _, view in pairs(state.view) do input.close(view) end
    if state.group then vim.api.nvim_del_augroup_by_id(state.group) end
    state.restore_sequence = state.replica.editable.sequence
    state.replica.editable.suspended = false
    for _, field in pairs(state.replica.editable.region) do field.pending = nil end
    buffer.close(state.replica, { preserve_buffer = true })
    state.document, state.generation = binding.document, require("forge.client").host_get_generation()
    state.host_lost, state.saving, state.view = false, false, {}
    state.retained_buffer, state.restore_capture = retained_buffer, capture
    local current_buffer = vim.api.nvim_win_get_buf(state.window)
    if current_buffer ~= retained_buffer then state.origin = current_buffer end
    adopt_save_state(state, result)
    attach(state, result)
    if state.save_pending then
      for _, field in ipairs(state.save_pending) do
        field.document = state.document
        field.base = state.replica.editable.region[field.region].revision
      end
    end
    if callback then callback(state) end
  end)
  return true
end

local function issue_database(repository)
  local name = repository.owner .. "/" .. repository.name
  return vim.fs.joinpath(require("github.repo_cache").repo_dir(name, repository.hostname), "issues", "issues.redb")
end

---Render a detached snapshot without acquiring the editable issue's document lease.
---@param item GithubSubject
---@param width ForgeGithubWidthProfile
---@param publish GithubPickerPublish
function M.picker_preview(item, width, publish)
  local owner, name = item.repo:match("^([^/%s]+)/([^/%s]+)$")
  if not owner then publish(nil, "GitHub issue repository must use owner/repo") return end
  local repository = { hostname = require("github.repo_cache").hostname(), owner = owner, name = name }
  local document = "issue-preview:" .. tostring(vim.uv.hrtime())
  rpc.github.issue_document({
    operation = "preview", document = document, database = issue_database(repository),
    repository = repository, number = item.number, updated_at = item.updated_at, width = width,
  }, function(snapshot, failure)
    if failure or type(snapshot) ~= "table" or snapshot.document ~= document then
      publish(nil, failure or "Missing native issue preview")
      return
    end
    publish(snapshot)
  end)
end

function M.open(options)
  local repository = vim.deepcopy(assert(options.repository, "Issue repository is required"))
  if options.kind == "pr" then
    return require("forge.review_document").open({
      directory = options.cwd or vim.fn.getcwd(), repository = repository, number = options.number,
      is_current = options.is_current, window = options.window,
      on_open = options.on_open, on_error = options.on_error,
    })
  end
  local window = options.window or vim.api.nvim_get_current_win()
  local cache_key = table.concat({ repository.hostname, repository.owner, repository.name,
    tostring(options.number), vim.fs.normalize(options.cwd or vim.fn.getcwd()) }, "\0")
  local previous = retained[cache_key]
  if previous and previous.active and vim.api.nvim_buf_is_loaded(previous.replica.buffer) then
    previous.hidden, previous.is_current = false, options.is_current
    previous.on_open = options.on_open
    document_window.mount(previous, window, options.background)
    if previous.host_lost or previous.generation and previous.generation ~= require("forge.client").host_get_generation() then
      M.rebind(previous)
    elseif options.on_open then options.on_open(previous) end
    return previous
  end
  local baseline = require("forge.window_presentation").capture(window)
  local columns = {}
  for _, name in ipairs({ "number", "relativenumber", "signcolumn", "foldcolumn", "statuscolumn" }) do
    columns[name] = baseline[name]
  end
  local state = {
    active = true, document = "issue:" .. tostring(vim.uv.hrtime()), cache_key = cache_key,
    repository = repository, number = assert(options.number),
    directory = vim.fs.normalize(options.cwd or vim.fn.getcwd()),
    window = window, background = options.background,
    origin = vim.api.nvim_win_get_buf(window), is_current = options.is_current,
    on_open = options.on_open, view = {}, columns = columns,
    notice = options.on_error or function(message)
      vim.notify(message, vim.log.levels.ERROR, { title = "Forge issue" })
    end,
  }
  local database = options.database or issue_database(repository)
  state.database = database
  request(state, "open", { document = state.document,
    database = database, repository = repository, number = state.number,
  }, function(result, failure)
    if failure or type(result) ~= "table" or type(result.snapshot) ~= "table"
      or result.snapshot.document ~= state.document then
      report(state, failure or "Missing native issue document")
      state.active = false
      return
    end
    state.opened = true
    if not runner_for_test then state.generation = require("forge.client").host_get_generation() end
    adopt_save_state(state, result)
    if state.closing or not current(state) then finish_close(state) return end
    attach(state, result)
  end)
  return state
end

function M._set_runner_for_test(runner)
  runner_for_test = runner
end

return M
