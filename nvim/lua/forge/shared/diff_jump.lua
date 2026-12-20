local jump = require("forge.infra.jump")
local notifications = require("forge.infra.notifications")

local M = {}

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
  local path = vim.fs.joinpath(workspace, name)
  local real = vim.uv.fs_realpath(path)
  if not root or not real or not vim.fs.relpath(root, real) then return end
  return path
end

---Handle only mapped code rows. Leave gaps, headings and other actions to the caller.
---@param session table
---@param workspace? string
---@return boolean
function M.open_diff_line(session, workspace)
  if not session or session.buffer ~= vim.api.nvim_get_current_buf() then return false end
  local window = vim.api.nvim_get_current_win()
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
  local display = session.block[location.block]
  local column = require("forge.inline_removals").source(display.metadata, location.position.row, cursor[2])
  local row = entry.text and entry.text[position.row + 1] or vim.api.nvim_get_current_line()
  local prefix = math.max(0, #row - target.bytes)
  local path = workspace_file(workspace, target.path)
  if path then
    local ok, failure = pcall(jump.open_file, path, target.line, column - prefix)
    if not ok then notifications.error(failure, "Forge diff") end
  else
    notifications.warn("Source file is missing or outside the workspace: " .. target.path, "Forge diff")
  end
  return true
end

return M
