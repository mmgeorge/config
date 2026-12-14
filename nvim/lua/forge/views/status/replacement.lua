local M = {}
local render = require("forge.status_render")
local buffer = require("forge.buffer")

-- Changes to an expanded file can invalidate its body independently of its
-- heading. Demand the replacement under its new handle while the committed
-- projection remains available for reading and movement.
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

---@param state ForgeNativeStatus
---@param change table
---@param deliveries table[]
---@param request fun(params: table, callback: function)
---@param view_for fun(window: integer): ForgeStatusView
---@param publish fun(candidates?: table)
function M.prepare(state, change, deliveries, request, view_for, publish)
  local session, base = state.replica, state.replica.revision
  local completed, candidates = {}, {}
  local obsolete
  for _, delivery in ipairs(deliveries) do completed[delivery.file] = true end
  local function next_file()
    if session.revision ~= base then return publish() end
    local window, file, needed = visible(session, change.file, completed)
    if not window then return publish(next(candidates) and candidates or nil) end
    local view = view_for(window)
    obsolete = obsolete or obsolete_files(session, change)
    local pending = { obsolete = obsolete }
    state.replacement = pending
    local function finish(delivery, failure)
      if state.replacement ~= pending then return end
      state.replacement = nil
      completed[file.id] = true
      if failure then session.notice(failure)
      elseif delivery and delivery.snapshot and delivery.snapshot ~= vim.NIL then
        local ok, candidate = pcall(render.candidate, session, delivery, file)
        if ok then
          candidates[file.id] = candidate
          deliveries[#deliveries + 1] = delivery
        else session.notice(candidate) end
      end
      next_file()
    end
    local demand
    demand = function()
      view.sequence = view.sequence + 1
      request({ operation = "demand", input = { document = state.document, view = view.id,
        sequence = view.sequence, action = "demand", revision = change.next or change.revision,
        location = { kind = "file", id = file.id } } }, function(delivery, failure)
        if failure or not delivery or session.revision ~= base or delivery.generation ~= file.generation
          or delivery.file ~= file.id or delivery.document ~= state.document then
          return finish(nil, failure)
        end
        local snapshot = delivery.snapshot ~= vim.NIL and delivery.snapshot
        local patch = delivery.patch ~= vim.NIL and delivery.patch
        if delivery.more and (snapshot or patch) then
          local count = patch and patch.next_rows or 0
          if snapshot then
            for _, block in ipairs(snapshot.block) do count = count + #block.text end
          end
          if count < needed then return demand() end
        end
        if snapshot then return finish(delivery) end
        if patch or delivery.state and delivery.state.state == "ready" then
          request({ operation = "body_snapshot", document = state.document,
            file = file.id, generation = file.generation }, finish)
        else
          finish(nil, delivery.state and delivery.state.diagnostic)
        end
      end)
    end
    demand()
  end
  next_file()
end

return M
