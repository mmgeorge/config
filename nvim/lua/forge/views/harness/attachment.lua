local M = {}

local notifications = require("forge.infra.notifications")
local namespace = vim.api.nvim_create_namespace("ForgeHarnessAttachment")
local pending_namespace = vim.api.nvim_create_namespace("ForgeHarnessAttachmentPending")
---@type table<integer, ForgeAttachmentOwner>
local owner_by_buffer = {}
local paste_installed = false
---@type ForgeAttachmentOwner?
local paste_owner

---@alias ForgeAttachmentSelection string

---@class ForgePromptDraft
---@field text string
---@field attachments ForgeAttachmentSelection[]
---@field placement? ForgeAttachmentPlacement[]

---@class ForgeAttachmentPlacement
---@field offset integer Zero-based byte offset of the label in the prompt.
---@field label string

---@class ForgeAttachmentLabel
---@field path ForgeAttachmentSelection
---@field label string

---@class ForgePlacedAttachment : ForgeAttachmentLabel
---@field row integer
---@field column integer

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
---@field labels table<integer, ForgeAttachmentLabel>
---@field label_count table<string, integer>
---@field render fun()
---@field paste_start_tick? integer Buffer change tick before the latest bracketed paste began.
---@field paste_end_tick? integer Buffer change tick after the latest bracketed paste ended.

---@param buffer integer
---@param mark integer
---@return integer[]?
local function position(buffer, mark)
  local point = vim.api.nvim_buf_get_extmark_by_id(buffer, pending_namespace, mark, {})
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
    vim.api.nvim_buf_del_extmark(owner.buffer, pending_namespace, item.first)
    vim.api.nvim_buf_del_extmark(owner.buffer, pending_namespace, item.last)
  end
end

---Get the filename for a path on either supported platform.
---@param path string
---@return string
function M.filename(path)
  return path:match("[^/\\]+$") or path
end

local image_extension = {
  avif = true, bmp = true, gif = true, heic = true, ico = true, jpeg = true, jpg = true,
  png = true, svg = true, tif = true, tiff = true, webp = true,
}

---@param path string
---@param counts table<string, integer>
---@return string
local function numbered_label(path, counts)
  local extension = M.filename(path):lower():match("%.([^%.]+)$")
  local kind = extension and image_extension[extension] and "Image" or "File"
  counts[kind] = (counts[kind] or 0) + 1
  return ("[%s #%d]"):format(kind, counts[kind])
end

---@param owner ForgeAttachmentOwner
---@param row integer
---@param column integer
---@param label ForgeAttachmentLabel
local function bind(owner, row, column, label)
  local mark = vim.api.nvim_buf_set_extmark(owner.buffer, namespace, row, column, {
    end_row = row, end_col = column + #label.label, right_gravity = true, end_right_gravity = false,
    invalidate = true, undo_restore = true, hl_group = "ForgeHarnessAttachmentLabel",
  })
  if mark then owner.labels[mark] = label end
end

---@param owner ForgeAttachmentOwner
---@return ForgePlacedAttachment[]
local function intact_labels(owner)
  local labels = {}
  local lines = vim.api.nvim_buf_get_lines(owner.buffer, 0, -1, false)
  for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(owner.buffer, namespace, 0, -1, { details = true })) do
    local label = owner.labels[mark[1]]
    local row, column, details = mark[2], mark[3], mark[4]
    local line = lines[row + 1]
    if label and line and not details.invalid and details.end_row == row and details.end_col == column + #label.label
      and line:sub(column + 1, details.end_col) == label.label then
      labels[#labels + 1] = { row = row, column = column, path = label.path, label = label.label }
    end
  end
  return labels
end

---@param buffer integer?
---@return ForgePromptDraft
function M.capture(buffer)
  if not buffer or not vim.api.nvim_buf_is_valid(buffer) then return { text = "", attachments = {} } end
  local owner = owner_by_buffer[buffer]
  local source = table.concat(vim.api.nvim_buf_get_lines(buffer, 0, -1, false), "\n")
  local chunks, attachments, placement = {}, {}, {}
  local cursor, adjustment, counts = 0, 0, {}
  for _, label in ipairs(owner and intact_labels(owner) or {}) do
    local offset = vim.api.nvim_buf_get_offset(buffer, label.row) + label.column
    if offset >= cursor then
      chunks[#chunks + 1] = source:sub(cursor + 1, offset)
      attachments[#attachments + 1] = label.path
      -- Native image numbers follow document order, even after a deletion or register paste.
      local inline = numbered_label(label.path, counts)
      chunks[#chunks + 1] = inline
      placement[#placement + 1] = { offset = offset + adjustment, label = inline }
      cursor, adjustment = offset + #label.label, adjustment + #inline - #label.label
    end
  end
  chunks[#chunks + 1] = source:sub(cursor + 1)
  return { text = table.concat(chunks), attachments = attachments, placement = #placement > 0 and placement or nil }
end

---Keep label positions when a command or leading blank lines are removed before delivery.
---@param draft ForgePromptDraft
---@param text string
---@return ForgeAttachmentPlacement[]?
function M.placement_for_text(draft, text)
  if text == draft.text then return draft.placement end
  if not draft.placement then return nil end
  local prefix = #draft.text - #text
  if prefix < 0 or draft.text:sub(prefix + 1) ~= text then
    local trimmed_end = #draft.text:gsub("%s+$", "")
    prefix = trimmed_end - #text
    if prefix < 0 or draft.text:sub(prefix + 1, trimmed_end) ~= text then return nil end
  end
  return vim.tbl_map(function(point)
    return { offset = math.max(0, math.min(#text, point.offset - prefix)), label = point.label }
  end, draft.placement)
end

---Recover inline positions from stored prompt text and the ordered selection.
---Older drafts without labels still insert their files at the end.
---@param text string
---@param attachments ForgeAttachmentSelection[]
---@return ForgeAttachmentPlacement[]?
function M.positions(text, attachments)
  local counts, points, cursor = {}, {}, 1
  for index, path in ipairs(attachments) do
    local label = numbered_label(path, counts)
    local first, last = text:find(label, cursor, true)
    if not first then return nil end
    points[index] = { offset = first - 1, label = label }
    cursor = last + 1
  end
  return points
end

---@param buffer integer
---@param attachments ForgeAttachmentSelection[]
---@param placement? { offset: integer, label?: string }[]
function M.insert(buffer, attachments, placement)
  local owner = owner_by_buffer[buffer]
  if not owner then return end
  local lines = vim.api.nvim_buf_get_lines(buffer, 0, -1, false)
  local length = vim.api.nvim_buf_get_offset(buffer, #lines - 1) + #lines[#lines]
  local placed = {}
  local row, line_offset, previous_offset = 1, 0, 0
  for index, path in ipairs(attachments) do
    local point = placement and placement[index]
    local offset = point and point.offset or length
    if offset < previous_offset or offset > length then offset, point = length, nil end
    while row < #lines and line_offset + #lines[row] < offset do
      line_offset = line_offset + #lines[row] + 1
      row = row + 1
    end
    local label = numbered_label(path, owner.label_count)
    if point and point.label then label = point.label end
    placed[index] = { row = row - 1, column = offset - line_offset, path = path, label = label }
    previous_offset = offset
  end
  for index = #placed, 1, -1 do
    local label = placed[index]
    local point = placement and placement[index]
    if not (point and point.label and lines[label.row + 1]:sub(label.column + 1, label.column + #label.label) == label.label) then
      vim.api.nvim_buf_set_text(buffer, label.row, label.column, label.row, label.column, { label.label })
    end
    bind(owner, label.row, label.column, label)
  end
  owner.render()
end

---@param buffer integer
---@param attachments ForgeAttachmentSelection[]?
---@param placement? ForgeAttachmentPlacement[]
function M.restore(buffer, attachments, placement)
  local owner = owner_by_buffer[buffer]
  if not owner then return end
  local labels = intact_labels(owner)
  vim.api.nvim_buf_clear_namespace(buffer, namespace, 0, -1)
  vim.api.nvim_buf_clear_namespace(buffer, pending_namespace, 0, -1)
  owner.labels, owner.label_count = {}, {}
  for index = #labels, 1, -1 do
    local label = labels[index]
    vim.api.nvim_buf_set_text(buffer, label.row, label.column, label.row, label.column + #label.label, { "" })
  end
  if not placement and attachments and #attachments > 0 then
    placement = M.positions(table.concat(vim.api.nvim_buf_get_lines(buffer, 0, -1, false), "\n"), attachments)
  end
  M.insert(buffer, attachments or {}, placement)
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
        local label = numbered_label(item.path, owner.label_count)
        vim.api.nvim_buf_set_text(owner.buffer, first[1], first[2], last[1], last[2], { label })
        bind(owner, first[1], first[2], { path = item.path, label = label })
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

---@param buffer integer
---@return integer[]?, integer[]?
local function operation_range(buffer)
  local first = vim.api.nvim_buf_get_mark(buffer, "[")
  local last = vim.api.nvim_buf_get_mark(buffer, "]")
  if first[1] == 0 or last[1] < first[1] then return end
  local final_line = vim.api.nvim_buf_get_lines(buffer, last[1] - 1, last[1], false)[1] or ""
  last[2] = math.min(#final_line, last[2] + #vim.fn.strcharpart(final_line:sub(last[2] + 1), 0, 1))
  first[1], last[1] = first[1] - 1, last[1] - 1
  return first, last
end

---@param owner ForgeAttachmentOwner
local function select_paste(owner)
  local first, last = operation_range(owner.buffer)
  if not first or not last then return end
  local lines = vim.api.nvim_buf_get_text(owner.buffer, first[1], first[2], last[1], last[2], {})
  local candidates = {}
  for index, line in ipairs(lines) do
    local paths = path_list(line)
    if not paths then return end
    for _, path in ipairs(paths) do
      local column = index == 1 and first[2] or 0
      candidates[#candidates + 1] = { row = first[1] + index - 1,
        first = path.first + column, last = path.last + column, path = path.path }
    end
  end
  if #candidates == 0 then return end
  for _, candidate in ipairs(candidates) do
    local text = vim.api.nvim_buf_get_text(owner.buffer, candidate.row, candidate.first, candidate.row, candidate.last, {})[1]
    local item = {
      first = vim.api.nvim_buf_set_extmark(owner.buffer, pending_namespace, candidate.row, candidate.first, { right_gravity = true }),
      last = vim.api.nvim_buf_set_extmark(owner.buffer, pending_namespace, candidate.row, candidate.last, { right_gravity = false }),
      source = text,
      path = candidate.path,
    }
    owner.queue[#owner.queue + 1] = item
  end
  pump(owner)
end

---@class ForgeAttachmentRegister
---@field text string
---@field kind string
---@field labels ForgePlacedAttachment[]

---@param owner ForgeAttachmentOwner
---@param first integer[]
---@param kind string
---@param lines string[]
---@return ForgePlacedAttachment[]
local function register_labels(owner, first, kind, lines)
  local block = kind:sub(1, 1) == "\22" and vim.fn.getregionpos(vim.fn.getpos("'["), vim.fn.getpos("']"), { type = kind })
  local labels = {}
  for _, label in ipairs(intact_labels(owner)) do
    local row = label.row - first[1]
    local line = lines[row + 1]
    if line then
      local points = block and block[row + 1]
      local start = points and points[1][3] - 1 or (row == 0 and first[2] or 0)
      local column = label.column - start
      if (not block or points and points[1][4] == 0) and column >= 0
        and line:sub(column + 1, column + #label.label) == label.label then
        labels[#labels + 1] = { row = row, column = column, path = label.path, label = label.label }
      end
    end
  end
  return labels
end

local function install_paste()
  if paste_installed then return end
  paste_installed = true
  ---@type table<string, ForgeAttachmentRegister>
  local registers = {}
  local function register_key(name, info)
    return info.points_to or name:lower()
  end
  local function clipboard_register()
    local clipboard = vim.opt.clipboard:get()
    if clipboard.unnamedplus then return "+" end
    if clipboard.unnamed then return "*" end
  end
  vim.api.nvim_create_autocmd("TextYankPost", {
    group = vim.api.nvim_create_augroup("ForgeAttachmentRegister", { clear = true }),
    callback = function(event)
      local yank = vim.v.event
      local name = yank.regname ~= "" and yank.regname or '"'
      local owner = owner_by_buffer[event.buf]
      if not owner and not next(registers) then return end
      local key = register_key(name, vim.fn.getreginfo(name))
      local clipboard = name == '"' and clipboard_register()
      registers[key] = nil
      if clipboard then registers[clipboard] = nil end
      if not owner then return end
      local first, last = operation_range(event.buf)
      if not first or not last then return end
      local lines = yank.regcontents
      local labels = register_labels(owner, first, yank.regtype, lines)
      if #labels > 0 then
        local register = { text = table.concat(lines, "\n"), kind = yank.regtype, labels = labels }
        registers[key] = register
        if clipboard then registers[clipboard] = register end
      end
    end,
  })
  local function bind_register_put(owner, register)
    local first, last = operation_range(owner.buffer)
    if not first or not last then return false end
    if register.kind:sub(1, 1) == "\22" then
      local actual = vim.api.nvim_buf_get_lines(owner.buffer, first[1], last[1] + 1, false)
      local inserted = vim.split(register.text, "\n", { plain = true })
      local start_column = vim.fn.virtcol({ first[1] + 1, first[2] + 1 })
      local window = vim.api.nvim_get_current_win()
      local columns = {}
      for index, line in ipairs(inserted) do
        local column = vim.fn.virtcol2col(window, first[1] + index, start_column) - 1
        if column < 0 or not actual[index] or actual[index]:sub(column + 1, column + #line) ~= line then return false end
        columns[index] = column
      end
      for _, label in ipairs(register.labels) do
        bind(owner, first[1] + label.row, columns[label.row + 1] + label.column, label)
      end
      return true
    end
    local source = table.concat(vim.api.nvim_buf_get_text(owner.buffer, first[1], first[2], last[1], last[2], {}), "\n")
    local separator = register.kind == "V" and "\n" or ""
    local repeated = register.text .. separator
    local count = (#source + #separator) / #repeated
    if count < 1 or count % 1 ~= 0 or (source .. separator) ~= repeated:rep(count) then return false end
    local row, column = first[1], first[2]
    local _, newlines = repeated:gsub("\n", "")
    local tail = repeated:match("[^\n]*$")
    for _ = 1, count do
      for _, label in ipairs(register.labels) do
        bind(owner, row + label.row, label.column + (label.row == 0 and column or 0), label)
      end
      row = row + newlines
      column = newlines == 0 and column + #tail or #tail
    end
    return true
  end
  local pending
  local function finish_register_paste()
    local captured = pending
    pending = nil
    if not captured then return end
    local owner = captured.owner
    if owner_by_buffer[owner.buffer] ~= owner or not vim.api.nvim_buf_is_valid(owner.buffer)
      or vim.api.nvim_get_current_buf() ~= owner.buffer
      or vim.api.nvim_buf_get_changedtick(owner.buffer) == captured.tick then return end
    local ok, failure = pcall(function()
      if not captured.register or not bind_register_put(owner, captured.register) then select_paste(owner) end
    end)
    if not ok then notifications.error(tostring(failure), "Harness attachment") end
  end
  vim.on_key(function(key)
    finish_register_paste()
    local owner = owner_by_buffer[vim.api.nvim_get_current_buf()]
    if not owner or (key ~= "p" and key ~= "P") then return end
    local mode = vim.fn.mode(1)
    if mode ~= "n" and mode ~= "v" and mode ~= "V" and mode ~= "\22" then return end
    ---@type ForgeAttachmentRegister?
    local register
    if next(registers) then
      local name = vim.v.register
      if name == '"' then name = clipboard_register() or name end
      local info = vim.fn.getreginfo(name)
      register = registers[register_key(name, info)]
      if register and (info.regtype ~= register.kind
        or table.concat(info.regcontents or {}, "\n") ~= register.text) then register = nil end
    end
    pending = { owner = owner, tick = vim.api.nvim_buf_get_changedtick(owner.buffer), register = register }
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
  local owner = { buffer = buffer, queue = {}, head = 1, labels = {}, label_count = {}, render = resized }
  owner_by_buffer[buffer] = owner
  install_paste()
  M.decorate(buffer)
  local group = vim.api.nvim_create_augroup("ForgeAttachmentOwner" .. buffer, { clear = true })
  vim.api.nvim_create_autocmd("BufWipeout", {
    group = group,
    buffer = buffer,
    callback = function() owner_by_buffer[buffer] = nil end,
  })
end

return M
