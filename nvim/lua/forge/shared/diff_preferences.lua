--- Editor-wide preferences sampled when opening a Status document.
local markers = require("forge.views.picker.markers")
local M = {}

local function path()
  return markers.path("display", "tree-sitter-diff")
end

---@return boolean
function M.extractions()
  return vim.uv.fs_stat(markers.path("display", "diff-extractions") .. ".disabled") == nil
end

---@param enabled boolean
---@return boolean
function M.set_extractions(enabled)
  return markers.set(markers.path("display", "diff-extractions"), "disabled", not enabled)
end

---@return boolean
function M.hide_rename_references()
  return vim.uv.fs_stat(markers.path("display", "hide-rename-references") .. ".disabled") == nil
end

---@param enabled boolean
---@return boolean
function M.set_hide_rename_references(enabled)
  return markers.set(markers.path("display", "hide-rename-references"), "disabled", not enabled)
end

---@return boolean
function M.structural()
  return vim.uv.fs_stat(path() .. ".disabled") == nil
end

---@param enabled boolean
---@return boolean
function M.set_structural(enabled)
  return markers.set(path(), "disabled", not enabled)
end

---@return boolean
function M.delimiters()
  return vim.uv.fs_stat(markers.path("display", "diff-delimiters") .. ".disabled") == nil
end

---@param enabled boolean
---@return boolean
function M.set_delimiters(enabled)
  return markers.set(markers.path("display", "diff-delimiters"), "disabled", not enabled)
end

return M
