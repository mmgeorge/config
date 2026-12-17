local notifications = require("forge.infra.notifications")

local M = {}
local windows = vim.fn.has("win32") == 1

---@class ForgeHarnessSourceAction
---@field path string Absolute or workspace-relative source file.
---@field line? number One-based line, when known.
---@field column? number One-based UTF-8 byte column, when known.

---@param workspace string
---@param path string
---@return string path
---@return boolean absolute Whether the destination was already absolute.
local function source_path(workspace, path)
  if windows then path = path:gsub("^/(%a:[/\\])", "%1") end
  local normalized = vim.fs.normalize(path, { expand_env = false })
  if vim.fs.abspath(normalized) == normalized then return normalized, true end
  return vim.fs.joinpath(workspace, path), false
end

---Follow a rendered Markdown destination without opening another editor tab.
---@param workspace string
---@param destination string
---@param column? integer Zero-based source byte column for a verified excerpt row.
function M.open_link(workspace, destination, column)
  if destination == "" or destination:find("%c") then
    notifications.warn("Invalid link destination", "Forge link")
    return
  end
  if destination:match("^https?://") or destination:match("^mailto:") then
    local _, failure = vim.ui.open(destination)
    if failure then notifications.error(failure, "Forge link") end
    return
  end
  local path, line = destination:match("^(.-)#L(%d+)%-L%d+$")
  if not path then path, line = destination:match("^(.-)#L(%d+)$") end
  path = path or destination
  if path:match("^file://") then path = vim.uri_to_fname(path)
  elseif path:match("^%a[%w+.-]*:") and not path:match("^%a:[/\\]") then
    notifications.warn("Unsupported link destination: " .. destination, "Forge link")
    return
  else path = vim.uri_decode(path) end
  if path == "" or path:find("%c") or path:sub(1, 1) == "#" then
    notifications.warn("Invalid file link: " .. destination, "Forge link")
    return
  end
  local resolved, absolute = source_path(workspace, path)
  local readable = vim.fn.filereadable(resolved) == 1
  if not readable and absolute and not line then
    local file, suffix = path:match("^(.+):(%d+)$")
    if file then
      local target = source_path(workspace, file)
      if vim.fn.filereadable(target) == 1 then
        resolved, line, readable = target, suffix, true
      end
    end
  end
  if not readable then
    notifications.warn("Source file is no longer available: " .. resolved, "Forge link")
    return
  end
  local window, origin = vim.api.nvim_get_current_win(), vim.api.nvim_get_current_buf()
  local pinned = vim.wo[window].winfixbuf
  local origin_view = vim.fn.winsaveview()
  vim.cmd("normal! m'")
  vim.wo[window].winfixbuf = false
  local opened, failure = pcall(vim.api.nvim_cmd, {
    cmd = "edit", args = { resolved }, mods = { keepjumps = true }, magic = { file = false, bar = false },
  }, {})
  if not opened then
    vim.wo[window].winfixbuf = pinned
    notifications.error(failure, "Forge link")
    return
  end
  if vim.api.nvim_win_get_buf(window) ~= origin then
    vim.api.nvim_create_autocmd("BufEnter", { buffer = origin, callback = function()
      if not vim.api.nvim_win_is_valid(window) then return true end
      if vim.api.nvim_get_current_win() == window then
        vim.wo[window].winfixbuf = pinned
        vim.fn.winrestview(origin_view)
        return true
      end
    end })
  else
    vim.wo[window].winfixbuf = pinned
  end
  local target_line = math.max(1, math.min(tonumber(line) or 1, vim.api.nvim_buf_line_count(0)))
  vim.api.nvim_win_set_cursor(window, { target_line, column or 0 })
end

---Check a complete logical line without altering whitespace or searching nearby.
---@param buffer integer
---@param line integer
---@param text string
---@return boolean
local function matches(buffer, line, text)
  return line > 0 and line <= vim.api.nvim_buf_line_count(buffer)
    and vim.api.nvim_buf_get_lines(buffer, line - 1, line, true)[1] == text
end

---@param buffer integer
---@param target table
---@param text string
---@return boolean
local function compatible(buffer, target, text)
  if not matches(buffer, target.line, text) then return false end
  if not target.context then return true end
  for _, neighbor in ipairs(target.context) do
    if matches(buffer, neighbor.line, neighbor.text) then return true end
  end
  return false
end

---Resolve both paths before allowing a patch to open a local file.
---@param workspace? string
---@param name string
---@return string?
local function workspace_file(workspace, name)
  if not workspace or workspace == "" or name:find("%c") then return end
  for component in name:gmatch("[^/\\]+") do
    if component == ".." then return end
  end
  local root = vim.uv.fs_realpath(workspace)
  local path = source_path(workspace, name)
  local real = vim.uv.fs_realpath(path)
  if not root or not real or not vim.fs.relpath(root, real) then return end
  local stat = vim.uv.fs_stat(real)
  if stat and stat.type == "file" and vim.fn.filereadable(real) == 1 then return path end
end

---Handle only mapped code rows. Leave gaps, headings and other actions to the caller.
---@param session table
---@param workspace? string
---@return boolean
function M.open_diff_line(session, workspace)
  if not session or session.buffer ~= vim.api.nvim_get_current_buf() then return false end
  local window, revision = vim.api.nvim_get_current_win(), session.revision
  local cursor = vim.api.nvim_win_get_cursor(window)
  local location = require("forge.buffer").display_location(session, cursor[1] - 1, cursor[2])
  if not location then return false end
  local source = session.projection and session.projection.source or session
  local entry = source.block[location.block]
  if not entry or not entry.metadata.source_lines then return false end
  local position = require("forge.node_projection").source_position(session, location.block, location.position)
  local target
  for _, line in ipairs(entry.metadata.source_lines) do
    if line.row == position.row then target = line break end
  end
  if not target then return false end
  local function decline(message)
    notifications.warn(message, "Forge diff")
    return true
  end
  local tick = vim.api.nvim_buf_get_changedtick(session.buffer)
  local function current()
    return session.status == "Applied" and not session.applying and not session.update_pending
      and session.revision == revision and session.changedtick == tick and vim.api.nvim_get_current_win() == window
      and vim.api.nvim_get_current_buf() == session.buffer and vim.api.nvim_buf_get_changedtick(session.buffer) == tick
      and vim.deep_equal(vim.api.nvim_win_get_cursor(window), cursor)
  end
  if not current() then return decline("The diff is updating") end
  local display = session.block[location.block]
  local column, removal = require("forge.inline_removals").source(display.metadata, location.position.row, cursor[2])
  if removal then return decline("Inline deletion markers have no source location") end
  local row = entry.text and entry.text[position.row + 1] or vim.api.nvim_get_current_line()
  local prefix = #row - target.bytes
  if prefix < 0 then return decline("The diff line is incomplete") end
  local expected = row:sub(prefix + 1)
  local path = workspace_file(workspace, target.path)
  if not path then return decline("Source file is missing or outside the workspace") end
  local added, buffer = pcall(vim.fn.bufadd, path)
  if not added or buffer <= 0 then return decline("Could not open the source file") end
  local loaded = vim.api.nvim_buf_is_loaded(buffer)
  local function reject(message)
    if not loaded and vim.api.nvim_buf_is_loaded(buffer) and not vim.bo[buffer].modified
      and #vim.fn.win_findbuf(buffer) == 0 then
      pcall(vim.api.nvim_buf_delete, buffer, { unload = true })
    end
    return decline(message)
  end
  if not loaded and (not pcall(vim.fn.bufload, buffer) or not vim.api.nvim_buf_is_loaded(buffer)) then
    return reject("Could not load the source file")
  end
  if vim.bo[buffer].buftype ~= "" or workspace_file(workspace, target.path) ~= path then
    return reject("The source file is no longer available")
  end
  local changed = vim.api.nvim_buf_get_changedtick(buffer)
  if not compatible(buffer, target, expected) then return reject("Source line or adjacent context no longer matches") end
  if not current() then return reject("The diff changed while opening the source file") end
  if changed ~= vim.api.nvim_buf_get_changedtick(buffer) and not compatible(buffer, target, expected) then
    return reject("Source changed while opening the file")
  end
  M.open_file(workspace, { path = path, line = target.line, column = math.max(column - prefix, 0) + 1 }, buffer)
  return true
end

---Open a source location, clamping stale coordinates to the current file.
---@param workspace string
---@param action ForgeHarnessSourceAction
---@param verified? integer Buffer whose source text was checked before opening.
function M.open_file(workspace, action, verified)
  local path = source_path(workspace, action.path)
  if vim.fn.filereadable(path) ~= 1 then
    notifications.warn("Source file is no longer available: " .. path, "ForgeHarness")
    return
  end
  local return_path = vim.api.nvim_buf_get_name(0)
  local jump = require("forge.infra.jump")
  local origin = verified and jump.push(vim.api.nvim_get_current_win())
  local opened, failure = pcall(function()
    if verified then vim.cmd("tab sbuffer " .. verified)
    else vim.api.nvim_cmd({ cmd = "tabedit", args = { path } }, {}) end
  end)
  if not opened then notifications.error(failure, "ForgeHarness") return end
  if origin then jump.link(vim.api.nvim_get_current_win(), origin) end
  if return_path ~= "" or origin then
    vim.keymap.set("n", ",", function()
      if jump.back(vim.api.nvim_get_current_win()) then return end
      local returned, return_failure = pcall(vim.api.nvim_cmd, { cmd = "tabprevious" }, {})
      if not returned then
        notifications.error(return_failure, "ForgeHarness")
        return
      end
      if vim.api.nvim_buf_get_name(0) ~= return_path then
        local reopened, reopen_failure = pcall(vim.api.nvim_cmd, { cmd = "tabedit", args = { return_path } }, {})
        if not reopened then notifications.error(reopen_failure, "ForgeHarness") end
      end
    end, { buffer = 0, desc = "Return to the Forge timeline" })
  end
  local line = math.max(1, math.min(type(action.line) == "number" and action.line or 1, vim.api.nvim_buf_line_count(0)))
  local text = vim.api.nvim_buf_get_lines(0, line - 1, line, false)[1] or ""
  local column = math.max(0, math.min(type(action.column) == "number" and action.column - 1 or 0, #text))
  while column > 0 and column < #text do
    local byte = text:byte(column + 1)
    if byte < 128 or byte >= 192 then break end
    column = column - 1
  end
  vim.api.nvim_win_set_cursor(0, { line, column })
end

return M
