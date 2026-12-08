local M = {}

local notifications = require("forge.infra.notifications")
local namespace = vim.api.nvim_create_namespace("ForgeHarnessAttachment")
---@type table<integer, ForgeAttachmentOwner>
local owner_by_buffer = {}
local paste_installed = false
---@type ForgeAttachmentOwner?
local paste_owner

---@alias ForgeAttachmentSelection string

---@class ForgePromptDraft
---@field text string
---@field attachments ForgeAttachmentSelection[]

---@class ForgePendingAttachment
---@field first integer
---@field last integer
---@field source string
---@field path string

---@class ForgeAttachmentOwner
---@field buffer integer
---@field queue ForgePendingAttachment[]
---@field head integer
---@field active? ForgePendingAttachment
---@field paths ForgeAttachmentSelection[]
---@field render fun()
---@field paste_start_tick? integer Buffer change tick before the latest bracketed paste began.
---@field paste_end_tick? integer Buffer change tick after the latest bracketed paste ended.

---@param buffer integer
---@param mark integer
---@return integer[]?
local function position(buffer, mark)
  local point = vim.api.nvim_buf_get_extmark_by_id(buffer, namespace, mark, {})
  return #point == 2 and point or nil
end

---@param owner ForgeAttachmentOwner
---@param item ForgePendingAttachment
---@return integer[]?, integer[]?
local function range(owner, item)
  if not vim.api.nvim_buf_is_valid(owner.buffer) then return end
  local first, last = position(owner.buffer, item.first), position(owner.buffer, item.last)
  if not first or not last then return end
  local line_count = vim.api.nvim_buf_line_count(owner.buffer)
  if first[1] >= line_count or last[1] >= line_count or first[1] > last[1]
    or (first[1] == last[1] and first[2] > last[2]) then return end
  local first_line = vim.api.nvim_buf_get_lines(owner.buffer, first[1], first[1] + 1, false)[1]
  local last_line = vim.api.nvim_buf_get_lines(owner.buffer, last[1], last[1] + 1, false)[1]
  if first[2] > #first_line or last[2] > #last_line then return end
  local source = table.concat(vim.api.nvim_buf_get_text(owner.buffer, first[1], first[2], last[1], last[2], {}), "\n")
  if source == item.source then return first, last end
end

---@param owner ForgeAttachmentOwner
---@param item ForgePendingAttachment
local function release(owner, item)
  if vim.api.nvim_buf_is_valid(owner.buffer) then
    vim.api.nvim_buf_del_extmark(owner.buffer, namespace, item.first)
    vim.api.nvim_buf_del_extmark(owner.buffer, namespace, item.last)
  end
end

---Get the filename for a path on either supported platform.
---@param path string
---@return string
function M.filename(path)
  return path:match("[^/\\]+$") or path
end

---@param buffer integer?
---@return ForgePromptDraft
function M.capture(buffer)
  if not buffer or not vim.api.nvim_buf_is_valid(buffer) then return { text = "", attachments = {} } end
  local owner = owner_by_buffer[buffer]
  return {
    text = table.concat(vim.api.nvim_buf_get_lines(buffer, 0, -1, false), "\n"),
    attachments = owner and vim.list_slice(owner.paths) or {},
  }
end

---@param buffer integer
---@param attachments ForgeAttachmentSelection[]?
function M.restore(buffer, attachments)
  local owner = owner_by_buffer[buffer]
  if not owner then return end
  owner.paths = vim.list_slice(attachments or {})
  owner.render()
end

---@param owner ForgeAttachmentOwner
local function pump(owner)
  if owner.active or owner_by_buffer[owner.buffer] ~= owner then return end
  local item = owner.queue[owner.head]
  while item and not range(owner, item) do
    release(owner, item)
    owner.head = owner.head + 1
    item = owner.queue[owner.head]
  end
  if not item then owner.queue, owner.head = {}, 1 return end
  owner.active = item
  vim.uv.fs_stat(item.path, vim.schedule_wrap(function(failure, metadata)
    owner.active = nil
    owner.head = owner.head + 1
    local first, last = range(owner, item)
    if owner_by_buffer[owner.buffer] == owner and first and last then
      if metadata and metadata.type == "file" then
        vim.api.nvim_buf_set_text(owner.buffer, first[1], first[2], last[1], last[2], { "" })
        owner.paths[#owner.paths + 1] = item.path
        owner.render()
        vim.api.nvim__redraw({ buf = owner.buffer, statusline = true })
      elseif failure and not (failure:match("^ENOENT") or failure:match("^ENOTDIR")
        or failure:match("^ENAMETOOLONG") or failure:match("^EINVAL")) then
        notifications.error(failure, "Harness attachment")
      end
    end
    if vim.api.nvim_buf_is_valid(owner.buffer) then release(owner, item) end
    vim.schedule(function() pump(owner) end)
  end))
end

---@param source string
---@return string?
local function absolute_path(source)
  local path = source
  if path:match("^file://") then
    local ok, decoded = pcall(vim.uri_to_fname, path)
    if not ok then return end
    path = decoded
  elseif path:sub(1, 1) == "/" then
    path = path:gsub("\\ ", " "):gsub("\\([()])", "%1")
  end
  if path:match("^[A-Za-z]:[/\\]") or path:match("^\\\\[^\\]") then return path end
  if path:sub(1, 1) == "/" then return path end
end

---@param line string
---@return { first: integer, last: integer, path: string }[]?
local function path_list(line)
  local first, last = line:find("%S"), line:match(".*%S()")
  if not first then return {} end
  local initial = line:sub(first, first)
  if initial ~= '"' and initial ~= "'" and not absolute_path(line:sub(first, last - 1)) then return end
  local result, offset = {}, first
  while offset < last do
    local quote = line:sub(offset, offset)
    local closing, path
    if quote == '"' or quote == "'" then
      closing = line:find(quote, offset + 1, true)
      if not closing then return end
      path = absolute_path(line:sub(offset + 1, closing - 1))
    else
      closing = last - 1
      local search = offset
      while true do
        local space_first, space_last = line:find("%s+", search)
        if not space_first then break end
        local following = line:sub(space_last + 1, space_last + 9)
        if following:match("^[A-Za-z]:[/\\]") or following:match("^file://")
          or following:match("^[/\"']") or following:match("^\\\\") then
          closing = space_first - 1
          break
        end
        search = space_last + 1
      end
      path = absolute_path(line:sub(offset, closing))
    end
    if not path then return end
    result[#result + 1] = { first = offset - 1, last = closing, path = path }
    offset = closing + 1
    local next_nonspace = line:find("%S", offset)
    if not next_nonspace then break end
    if next_nonspace == offset then return end
    offset = next_nonspace
  end
  return result
end

---@param owner ForgeAttachmentOwner
local function select_paste(owner)
  local first = vim.api.nvim_buf_get_mark(owner.buffer, "[")
  local last = vim.api.nvim_buf_get_mark(owner.buffer, "]")
  if first[1] == 0 or last[1] < first[1] then return end
  local final_line = vim.api.nvim_buf_get_lines(owner.buffer, last[1] - 1, last[1], false)[1] or ""
  local final_column = math.min(#final_line, last[2] + #vim.fn.strcharpart(final_line:sub(last[2] + 1), 0, 1))
  local lines = vim.api.nvim_buf_get_text(owner.buffer, first[1] - 1, first[2], last[1] - 1, final_column, {})
  local candidates = {}
  for index, line in ipairs(lines) do
    local paths = path_list(line)
    if not paths then return end
    for _, path in ipairs(paths) do
      local column = index == 1 and first[2] or 0
      candidates[#candidates + 1] = { row = first[1] + index - 2,
        first = path.first + column, last = path.last + column, path = path.path }
    end
  end
  if #candidates == 0 then return end
  for _, candidate in ipairs(candidates) do
    local text = vim.api.nvim_buf_get_text(owner.buffer, candidate.row, candidate.first, candidate.row, candidate.last, {})[1]
    local item = {
      first = vim.api.nvim_buf_set_extmark(owner.buffer, namespace, candidate.row, candidate.first, { right_gravity = true }),
      last = vim.api.nvim_buf_set_extmark(owner.buffer, namespace, candidate.row, candidate.last, { right_gravity = false }),
      source = text,
      path = candidate.path,
    }
    owner.queue[#owner.queue + 1] = item
  end
  pump(owner)
end

local function install_paste()
  if paste_installed then return end
  paste_installed = true
  local pending
  local function finish_register_paste()
    local captured = pending
    pending = nil
    if not captured then return end
    local owner = captured.owner
    if owner_by_buffer[owner.buffer] ~= owner or not vim.api.nvim_buf_is_valid(owner.buffer)
      or vim.api.nvim_get_current_buf() ~= owner.buffer
      or vim.api.nvim_buf_get_changedtick(owner.buffer) == captured.tick then return end
    local ok, failure = pcall(select_paste, owner)
    if not ok then notifications.error(tostring(failure), "Harness attachment") end
  end
  vim.on_key(function(key)
    finish_register_paste()
    local owner = owner_by_buffer[vim.api.nvim_get_current_buf()]
    if not owner or (key ~= "p" and key ~= "P") then return end
    local mode = vim.fn.mode(1)
    if mode ~= "n" and mode ~= "v" and mode ~= "V" and mode ~= "\22" then return end
    pending = { owner = owner, tick = vim.api.nvim_buf_get_changedtick(owner.buffer) }
    vim.schedule(finish_register_paste)
  end, namespace)
  local previous = vim.paste
  -- Neovim exposes this function as the supported override for bracketed paste handling.
  ---@diagnostic disable-next-line: duplicate-set-field
  vim.paste = function(lines, phase)
    if phase == -1 or phase == 1 then
      paste_owner = owner_by_buffer[vim.api.nvim_get_current_buf()]
      if vim.fn.getcmdtype() ~= "" then paste_owner = nil end
      if paste_owner then
        paste_owner.paste_start_tick = vim.api.nvim_buf_get_changedtick(paste_owner.buffer)
        paste_owner.paste_end_tick = nil
      end
    end
    local accepted = previous(lines, phase)
    if phase == -1 or phase == 3 then
      local owner = paste_owner
      paste_owner = nil
      if accepted and owner and vim.api.nvim_get_current_buf() == owner.buffer then
        local ok, failure = pcall(select_paste, owner)
        if not ok then notifications.error(tostring(failure), "Harness attachment") end
      end
      if owner and vim.api.nvim_buf_is_valid(owner.buffer) then
        owner.paste_end_tick = vim.api.nvim_buf_get_changedtick(owner.buffer)
      end
    end
    return accepted
  end
end

---@param buffer integer?
---@return boolean
function M.pending(buffer)
  local owner = owner_by_buffer[buffer]
  return owner ~= nil and (owner.active ~= nil or owner.queue[owner.head] ~= nil)
end

---Observe how the draft changes from this moment on.
---
---The returned function reports `"none"` while the buffer is unchanged, `"paste"` when one
---complete bracketed paste is the only change, and `"edited"` for any other change, including a
---paste still in progress.
---@param buffer integer
---@return fun(): "none"|"paste"|"edited"
function M.observe_changes(buffer)
  local observed_tick = vim.api.nvim_buf_get_changedtick(buffer)
  return function()
    if not vim.api.nvim_buf_is_valid(buffer) then return "edited" end
    local current_tick = vim.api.nvim_buf_get_changedtick(buffer)
    if current_tick == observed_tick then return "none" end
    local owner = owner_by_buffer[buffer]
    if owner and owner.paste_start_tick == observed_tick and owner.paste_end_tick == current_tick then
      return "paste"
    end
    return "edited"
  end
end

---@param buffer integer
function M.decorate(buffer)
  vim.api.nvim_set_hl(0, "ForgeHarnessAttachmentLabel", { link = "Special", default = true })
end

---@param buffer integer
---@param resized fun()
function M.attach(buffer, resized)
  if owner_by_buffer[buffer] then return end
  local display
  local owner = { buffer = buffer, queue = {}, head = 1, paths = {} }
  owner.render = function()
    if display then vim.api.nvim_buf_del_extmark(buffer, namespace, display) end
    local lines = {}
    for _, path in ipairs(owner.paths) do
      lines[#lines + 1] = { { vim.fn.strtrans(M.filename(path)), "ForgeHarnessAttachmentLabel" } }
    end
    if #lines > 0 then
      local last_row = vim.api.nvim_buf_line_count(buffer) - 1
      display = vim.api.nvim_buf_set_extmark(buffer, namespace, last_row, 0, { virt_lines = lines })
    else
      display = nil
    end
    resized()
  end
  owner_by_buffer[buffer] = owner
  install_paste()
  M.decorate(buffer)
  local group = vim.api.nvim_create_augroup("ForgeAttachmentOwner" .. buffer, { clear = true })
  vim.api.nvim_create_autocmd({ "TextChanged", "TextChangedI", "TextChangedP" }, {
    group = group,
    buffer = buffer,
    callback = function()
      if not display then return end
      local mark = position(buffer, display)
      if not mark or mark[1] ~= vim.api.nvim_buf_line_count(buffer) - 1 then owner.render() end
    end,
  })
  vim.api.nvim_create_autocmd("BufWipeout", {
    group = group,
    buffer = buffer,
    callback = function() owner_by_buffer[buffer] = nil end,
  })
end

return M
