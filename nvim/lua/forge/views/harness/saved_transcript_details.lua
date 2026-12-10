local M = {}
local client = require("forge.client")
local notifications = require("forge.infra.notifications")
local replica = require("forge.buffer")
local width = require("forge.width")

---@class ForgeSavedTranscriptTarget
---@field block_id string
---@field version string
---@field kind "section"|"body"
---@field owner {kind: "exchange"|"notice"|"compaction", id: string}
---@field fold_id? string
---@field next_offset? integer
---@field prefix? string
---@field thought_child boolean

---@class ForgeSavedTranscriptDetails
---@field activate fun()
---@field collapse fun()
---@field invalidate fun()

---@alias ForgeSavedTranscriptRendered fun(failure?: string)
---@alias ForgeSavedTranscriptRender fun(view: ForgeSavedTranscriptView, block: table[], current: ForgeHarnessOpenCurrent, done: ForgeSavedTranscriptRendered)

---@param block table[]
---@param id string
---@param fold_id? string
local function extent(block, id, fold_id)
  local first, last_id
  for index, entry in ipairs(block) do
    if entry.id == id then
      first = index
      for _, fold in ipairs(entry.metadata.fold or {}) do
        if not fold_id or fold.id == fold_id then last_id = fold["end"].block break end
      end
      if not last_id or last_id == id then return first, first end
    end
    if first and entry.id == last_id then return first, index end
  end
  if first then return first, first end
end

---Replace a saved heading and its materialized rows, keeping the enclosing fold's end valid.
local function splice(block, first, last, replacement)
  local result = {}
  local removed = {}
  for index = first, last do removed[block[index].id] = true end
  local final = replacement[#replacement]
  for index, entry in ipairs(block) do
    if index == first then vim.list_extend(result, replacement) end
    if index < first or index > last then
      local rewritten
      for fold_index, fold in ipairs(entry.metadata.fold or {}) do
        if removed[fold["end"].block] then
          rewritten = rewritten or vim.deepcopy(entry)
          rewritten.metadata.fold[fold_index]["end"] = {
            block = final.id, position = { row = #final.text, column = 0 },
          }
        end
      end
      result[#result + 1] = rewritten or entry
    end
  end
  return result
end

---@param view ForgeSavedTranscriptView
---@param result ForgeSavedTranscript
---@param render ForgeSavedTranscriptRender
---@return ForgeSavedTranscriptDetails
function M.new(view, result, render)
  local blocks = result.block
  ---@type table<string, ForgeSavedTranscriptTarget>
  local target_by_block = {}
  for _, target in ipairs(result.target or {}) do target_by_block[target.block_id] = target end
  local pending, expanded = {}, {}
  local rendering, dirty = false, false
  local revision = 0
  local function displayed()
    return not view.closed and not view.retired and view.destination ~= nil
      and require("forge.views.harness.session_open").is_displayed(view.destination)
  end
  local function publish()
    if rendering then dirty = true return end
    local generation = revision
    rendering, dirty = true, false
    render(view, blocks, function() return displayed() and revision == generation end, function(failure)
      rendering = false
      if displayed() and revision == generation and failure then
        notifications.error(failure, "Saved transcript")
      end
      if dirty then publish() end
    end)
  end
  local function clear_range(first, last, keep)
    for index = first, last do
      local id = blocks[index].id
      target_by_block[id], pending[id] = nil, nil
      if id ~= keep then expanded[id] = nil end
    end
  end
  local function collapse(id)
    pending[id] = nil
    local branch = expanded[id]
    if not branch then return end
    local first, last = extent(blocks, id, branch.fold)
    if not first then return end
    clear_range(first, last)
    for key, target in pairs(branch.target) do target_by_block[key] = target end
    blocks = splice(blocks, first, last, branch.block)
    publish()
  end
  local function request(id, target, window)
    local request_generation = revision
    local host_generation = client.host_is_accepting() and client.host_get_generation() or nil
    local token = {}
    pending[id] = token
    client.request({ session_id = view.session.id, method = "session.transcript.detail.get",
      params = { target = target, width = width.capture(window) },
    }, function(detail, failure)
      if not displayed() or request_generation ~= revision
        or (host_generation and client.host_get_generation() ~= host_generation)
        or pending[id] ~= token or target_by_block[id] ~= target then return end
      pending[id] = nil
      if failure then
        notifications.error(failure, "Saved transcript")
        return
      end
      if not detail or detail.status ~= "ok" then
        local reason = detail and detail.status == "missing" and "Saved transcript detail is unavailable"
          or "Saved transcript detail changed"
        local key = require("forge.shared.keymaps").view_keys_for("harness", "retry_saved")[1]
        if key then reason = reason .. " · " .. key .. " refresh saved transcript" end
        notifications.warn(reason, "Saved transcript")
        return
      end
      if detail.block_id ~= id or not detail.block or not detail.block[1] or detail.block[1].id ~= id then
        notifications.error("Saved transcript returned a different detail target", "Saved transcript")
        return
      end
      local branch = expanded[id]
      local first, last = extent(blocks, id, branch and branch.fold or target.fold_id)
      if not first then return end
      if not branch then
        branch = { block = {}, target = {}, fold = target.fold_id }
        for index = first, last do
          local entry = blocks[index]
          branch.block[#branch.block + 1] = entry
          branch.target[entry.id] = target_by_block[entry.id]
        end
        expanded[id] = branch
      end
      clear_range(first, last, id)
      for _, nested in ipairs(detail.target or {}) do target_by_block[nested.block_id] = nested end
      blocks = splice(blocks, first, last, detail.block)
      publish()
    end)
  end
  local function cursor_block()
    local window = assert(view.destination).window
    if view.refreshing or vim.api.nvim_get_current_win() ~= window or not displayed() then return end
    local cursor = vim.api.nvim_win_get_cursor(window)
    local location = replica.locate(view.transcript, cursor[1] - 1, cursor[2])
    return location and location.block, window
  end
  return {
    activate = function()
      local id, window = cursor_block()
      if not id or not window then return end
      local entry = view.transcript.block[id]
      local owner = entry.metadata.content_node
      if type(owner) == "string" and target_by_block[owner] then id = owner end
      local target = target_by_block[id]
      if pending[id] or (expanded[id] and not target) then
        collapse(id)
      elseif target then
        request(id, target, window)
      end
    end,
    collapse = function()
      local id = cursor_block()
      if not id then return end
      if expanded[id] or pending[id] then collapse(id) return end
      local _, index = extent(blocks, id)
      if not index then return end
      for previous = index - 1, 1, -1 do
        local outer = blocks[previous].id
        local branch = expanded[outer]
        if branch then
          local _, last = extent(blocks, outer, branch.fold)
          if last and last >= index then collapse(outer) return end
        end
      end
    end,
    invalidate = function()
      revision = revision + 1
      pending, dirty = {}, false
    end,
  }
end

return M
