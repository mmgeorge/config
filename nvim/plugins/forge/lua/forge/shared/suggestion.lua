--- Write source selections as linked fences and apply confirmed suggestion edits.
--- The host decides which reply proposes an edit; this module only formats the
--- captured selection and replaces a verified span in a live buffer.
local util = require("forge.infra.util")

local M = {}

---@class ForgeSuggestionEdit
---@field path string Workspace-relative, percent-decoded path of the captured source.
---@field first_line integer One-based source line of the first captured line.
---@field original string[] Every captured line, verified before any change.
---@field start_line integer One-based first replaced line.
---@field end_line integer One-based, inclusive last replaced line.
---@field replacement string[] Replacement lines; empty deletes the span.

---@class ForgeSourceSelection
---@field workspace string Absolute workspace root.
---@field path string Absolute or workspace-relative path of the selected file.
---@field first_line integer One-based first selected line.
---@field lines string[] Verbatim selected lines.

---@param workspace string
---@param path string
---@return string? relative
local function workspace_relative(workspace, path)
  local root = workspace:gsub("\\", "/"):gsub("/+$", "")
  local full = path:gsub("\\", "/")
  if full:sub(1, #root + 1) == root .. "/" then
    return full:sub(#root + 2)
  end
  if full:sub(1, 1) ~= "/" and not full:match("^%a:") then
    return full
  end
  return nil
end

---@param lines string[]
---@return string marker A backtick run longer than any run inside `lines`.
local function fence_marker(lines)
  local longest = 0
  for _, line in ipairs(lines) do
    for run in line:gmatch("`+") do
      if #run > longest then longest = #run end
    end
  end
  return string.rep("`", math.max(3, longest + 1))
end

---Format whole selected lines as a linked fence, or return nil when the path cannot
---be written as a workspace-relative fence destination.
---@param selection ForgeSourceSelection
---@return string[]? fence Fence rows, starting with the `language path#Lfirst-Llast` header.
function M.source_fence(selection)
  local relative = workspace_relative(selection.workspace, selection.path)
  if not relative or relative == "" or relative:find("[:#%c]") then return nil end
  local language = util.detect_filetype(vim.fs.joinpath(selection.workspace, relative)) or ""
  local last = selection.first_line + #selection.lines - 1
  local marker = fence_marker(selection.lines)
  local destination = relative:gsub(" ", "%%20")
  local header = marker .. language .. " " .. destination .. "#L" .. selection.first_line .. "-L" .. last
  local rows = { header }
  vim.list_extend(rows, selection.lines)
  rows[#rows + 1] = marker
  return rows
end

---@param lines string[]
---@param original string[]
---@param first_line integer
---@return boolean
local function matches_at(lines, original, first_line)
  for offset, text in ipairs(original) do
    if lines[first_line + offset - 1] ~= text then return false end
  end
  return true
end

---Find the captured block at its original line, or at exactly one other
---position when edits above it moved it.
---@param lines string[]
---@param original string[]
---@param first_line integer
---@return {kind: "found"|"missing"|"ambiguous", shift?: integer}
local function locate_original(lines, original, first_line)
  if matches_at(lines, original, first_line) then
    return { kind = "found", shift = 0 }
  end
  local found = {}
  for start = 1, #lines - #original + 1 do
    if lines[start] == original[1] and matches_at(lines, original, start) then
      found[#found + 1] = start
    end
  end
  if #found == 0 then return { kind = "missing" } end
  if #found > 1 then return { kind = "ambiguous" } end
  return { kind = "found", shift = found[1] - first_line }
end

---Replace the proposed span in a live buffer after verifying the captured lines.
---@param workspace string
---@param edit ForgeSuggestionEdit
---@param options? {save?: boolean}
---@return boolean applied
---@return string? reason Why the edit was not applied.
function M.apply(workspace, edit, options)
  local path = vim.fs.joinpath(workspace, edit.path)
  local buffer = util.loaded_file_buffer(path)
  if not buffer then
    buffer = vim.fn.bufadd(path)
    vim.fn.bufload(buffer)
  end
  if options and options.save and vim.bo[buffer].modified then
    return false, edit.path .. " has unsaved changes"
  end
  if not vim.bo[buffer].modifiable or vim.bo[buffer].readonly then
    return false, edit.path .. " is read-only"
  end
  local lines = vim.api.nvim_buf_get_lines(buffer, 0, -1, false)
  local located = locate_original(lines, edit.original, edit.first_line)
  if located.kind == "missing" then
    return false, "The selected lines changed in " .. edit.path
  end
  if located.kind == "ambiguous" then
    return false, "The selected lines appear more than once in " .. edit.path
  end
  local start_row = edit.start_line - 1 + located.shift
  local end_row = edit.end_line + located.shift
  vim.api.nvim_buf_set_lines(buffer, start_row, end_row, true, edit.replacement)
  if options and options.save then
    local ok, failure = pcall(vim.api.nvim_buf_call, buffer, function() vim.cmd("silent write") end)
    if not ok then return false, "Could not save " .. edit.path .. ": " .. tostring(failure) end
    if vim.api.nvim_buf_is_loaded(buffer) and vim.bo[buffer].modified then
      return false, edit.path .. " still has unsaved changes after writing"
    end
    require("forge.infra.notifications").info("Saved " .. edit.path, "Suggested change")
  else
    require("forge.infra.notifications").info("Replaced lines in " .. edit.path .. " (unsaved)", "Suggested change")
  end
  return true
end

---Ask before replacing, then apply the edit to the live buffer as one undoable change.
---@param workspace string Absolute workspace root that the edit's path is relative to.
---@param edit ForgeSuggestionEdit
---@param options? {save?: boolean, refresh?: fun(applied: boolean)}
function M.confirm_apply(workspace, edit, options)
  local save = options and options.save
  if save then
    local buffer = util.loaded_file_buffer(vim.fs.joinpath(workspace, edit.path))
    if buffer and vim.bo[buffer].modified then
      require("forge.infra.notifications").warn(edit.path .. " has unsaved changes", "Suggested change")
      return
    end
  end
  local label = edit.path .. ":" .. edit.start_line .. "-" .. edit.end_line
  require("forge.infra.confirm").open({ save and "Replace code and save?" or "Replace code?", label }, function()
    local applied, reason = M.apply(workspace, edit, options)
    if options and options.refresh then options.refresh(applied) end
    if not applied then
      require("forge.infra.notifications").warn(reason, "Suggested change")
    end
  end, nil, { title = "Suggested change" })
end

return M
