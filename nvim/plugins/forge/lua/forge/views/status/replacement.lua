local M = {}
local render = require("forge.views.status.render")
local buffer = require("forge.buffer")

-- Changes to an expanded file can invalidate its body independently of its
-- heading. Demand the replacement under its new handle while the committed
-- buffer remains available for reading and movement.
local function visible(session, files, completed)
  for _, window in ipairs(vim.fn.win_findbuf(session.buffer)) do
    local first, limit = require("forge.shared.diff_view").viewport(window)
    for _, file in ipairs(files) do
      local old = session.file[file.id]
      if old and old.body and file.generation ~= old.record.generation and not completed[file.id] then
        local id = "file:" .. tostring(file.id)
        if session.sequence.node[id] and not require("forge.nodes").closed(session, id) then
          local _, start = session.sequence:position(id)
          local heading = buffer.physical_row(session, start)
          local last = buffer.physical_row(session, math.min(start + old.body.row_count, session.row_count - 1))
          if heading < limit and last >= first - 1 then
            return window, file, math.min(limit - heading, old.body.row_count)
          end
        end
      end
    end
  end
end

---Guard writes only to files the pending publication retires or replaces.
---@param state ForgeNativeStatus
---@param selection? table
---@param location? table
---@return boolean
function M.obsolete(state, selection, location)
  local pending = state.replacement
  if not pending then return false end
  for _, target in ipairs(selection and selection.target or { location }) do
    if target.kind == "section" or pending.obsolete[target.file or target.id] then
      state.replica.notice("The selected diff is refreshing")
      return true
    end
  end
  return false
end

local function obsolete_files(session, change)
  local obsolete = {}
  if change.revision then
    for id in pairs(session.file) do obsolete[id] = true end
  end
  for _, update in ipairs(change.changes or { { document = session.document, delta = change } }) do
    if update.document == session.document then
      for _, id in ipairs(update.delta.removed or {}) do obsolete[id] = true end
      for _, file in ipairs(update.delta.file) do
        local old = session.file[file.id]
        obsolete[file.id] = old and file.generation ~= old.record.generation
      end
    end
  end
  return obsolete
end

-- A replacement can cover the viewport before it covers a previously
-- displayed discussion. Follow only the pages needed to reach its coordinates.
local function awaiting_source(target, body_page)
  if not target or not body_page.more then return false end
  local snapshot = body_page.snapshot ~= vim.NIL and body_page.snapshot
  local patch = body_page.patch ~= vim.NIL and body_page.patch
  for _, block in ipairs(snapshot and snapshot.block or patch and patch.metadata_edit or {}) do
    local source = block.metadata.source_anchor
    if type(source) == "table" then
      if target.old and type(source.before) == "table" and source.before["end"] >= target.old then target.old = nil end
      if target.new and type(source.after) == "table" and source.after["end"] >= target.new then target.new = nil end
    end
  end
  return next(target) ~= nil
end

---@param state ForgeNativeStatus
---@param change table
---@param body_pages table[]
---@param request fun(params: table, callback: function)
---@param view_for fun(window: integer): ForgeStatusView
---@param publish fun(candidates?: table)
function M.prepare(state, change, body_pages, request, view_for, publish)
  local session, base = state.replica, state.replica.revision
  local completed, candidates = {}, {}
  local obsolete, targets
  local page_index = {}
  for index, body_page in ipairs(body_pages) do
    completed[body_page.file], page_index[body_page.file] = true, index
  end
  local function next_file()
    if session.revision ~= base then return publish() end
    local window, file, needed = visible(session, change.file, completed)
    if not window then
      local prepared = next(candidates) and candidates or nil
      if targets or not state.diff_questions or not next(completed) then return publish(prepared) end
      local pending = { obsolete = obsolete or obsolete_files(session, change) }
      state.replacement = pending
      return state.diff_questions.prepare(change.file, completed, function(placements)
        if state.replacement ~= pending or state.active == false then return end
        state.replacement = nil
        if session.revision ~= base then return publish() end
        targets = placements
        local more = false
        for index, body_page in ipairs(body_pages) do
          if awaiting_source(targets[body_page.file], body_page) then
            completed[body_page.file], page_index[body_page.file] = nil, index
            more = true
          end
        end
        if more then next_file() else publish(prepared) end
      end)
    end
    local view = view_for(window)
    obsolete = obsolete or obsolete_files(session, change)
    local pending = { obsolete = obsolete }
    state.replacement = pending
    local function finish(body_page, failure)
      if state.replacement ~= pending then return end
      state.replacement = nil
      completed[file.id] = true
      if failure then session.notice(failure)
      elseif body_page and body_page.snapshot and body_page.snapshot ~= vim.NIL then
        local ok, candidate = pcall(render.candidate, session, body_page, file)
        if ok then
          candidates[file.id] = candidate
          body_pages[page_index[file.id] or #body_pages + 1] = body_page
        else session.notice(candidate) end
      end
      next_file()
    end
    local demand
    demand = function()
      view.sequence = view.sequence + 1
      request({ operation = "demand", input = { document = state.document, view = view.id,
        sequence = view.sequence, action = "demand", revision = change.next or change.revision,
        location = { kind = "file", id = file.id } } }, function(body_page, failure)
        if failure or not body_page or session.revision ~= base or body_page.generation ~= file.generation
          or body_page.file ~= file.id or body_page.document ~= state.document then
          return finish(nil, failure)
        end
        local snapshot = body_page.snapshot ~= vim.NIL and body_page.snapshot
        local patch = body_page.patch ~= vim.NIL and body_page.patch
        if body_page.more and (snapshot or patch) then
          local count = patch and patch.next_rows or 0
          if snapshot then
            for _, block in ipairs(snapshot.block) do count = count + #block.text end
          end
          if awaiting_source(targets and targets[file.id], body_page) or count < needed then return demand() end
        end
        if snapshot then return finish(body_page) end
        if patch or body_page.state and body_page.state.state == "ready" then
          request({ operation = "body_snapshot", document = state.document,
            file = file.id, generation = file.generation }, finish)
        else
          finish(nil, body_page.state and body_page.state.diagnostic)
        end
      end)
    end
    demand()
  end
  next_file()
end

return M
