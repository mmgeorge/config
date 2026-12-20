local rpc = require("forge.rpc")
local M = {}

---@class ForgeMarkdownPreviewBlock
---@field id string
---@field text string[]
---@field metadata table

---@class ForgeMarkdownPreview
---@field generation integer
---@field block ForgeMarkdownPreviewBlock
---@field link? {target: string, destination: string}[]
---@field source? {source: {start: integer, ["end"]: integer}, output: {start: integer, ["end"]: integer}}[]
---@field code? {language: string, row: {position: {row: integer, column: integer}, text: string}[]}[]
---@field suggestion? ForgeSuggestionPreview Preview rows and edit for a valid reply suggestion.

---@class ForgeSuggestionPreview
---@field target string Activation target covering the preview rows.
---@field rows {start: integer, ["end"]: integer} Zero-based, end-exclusive preview rows in `block.text`.
---@field edit ForgeSuggestionEdit

---@class ForgeSuggestionContext
---@field workspace? string Workspace containing the selected source.
---@field applied? boolean Whether this preview follows a successful save.
---@field base? integer Published generation containing the preceding page.
---@field pages? integer Requested comparison extent, including the first page.
---@field request string Prompt the reply answers.
---@field opening? string Opening request of the discussion, used when `request` has no source fence.

---@type table<string, integer>
local pending = {}
local generation = 0
local partial = {}

local function release(id, base)
  if not base then return end
  local client = require("forge.client")
  if client.host_is_accepting() then
    rpc.markdown_preview({ id = id, release_generation = base }, function() end)
  end
end

local function has_more(result)
  for _, section in ipairs(result.block.metadata.section or {}) do
    if result.suggestion and section.id == result.suggestion.target and section.more then return true end
  end
  return false
end

--- Request rendered rows for an editor-owned surface.
--- A newer request for the same id or an invalidation discards older replies.
---@param id string
---@param source string
---@param width table
---@param apply fun(result: ForgeMarkdownPreview?, failure: string?)
---@param progress? fun(result: ForgeMarkdownPreview) Receives readable formula source while conversion runs.
---@param suggestion? ForgeSuggestionContext Thread requests that let a reply's suggestion fence render a preview.
function M.request(id, source, width, apply, progress, suggestion)
  generation = generation + 1
  local requested = generation
  pending[id] = requested
  if partial[id] and (not suggestion or suggestion.base ~= partial[id]) then
    release(id, partial[id])
    partial[id] = nil
  end

  local function accept(result)
    return type(result) == "table" and result.generation == requested
      and type(result.block) == "table" and result.block.id == id
      and type(result.block.text) == "table" and type(result.block.metadata) == "table"
  end

  rpc.markdown_preview({ id = id, generation = requested, source = source, width = width, suggestion = suggestion }, function(result, failure)
    if pending[id] ~= requested then
      if accept(result) and has_more(result) then release(id, requested) end
      return
    end
    pending[id] = nil
    if failure then
      apply(nil, failure)
    elseif accept(result) then
      partial[id] = has_more(result) and requested or nil
      apply(result, nil)
    else
      apply(nil, "Invalid Forge Markdown preview response")
    end
  end, function(result)
    if progress and pending[id] == requested and accept(result) then progress(result) end
  end)
end

--- Discard replies after the owning surface closes or changes context.
---@param id string
function M.invalidate(id)
  release(id, partial[id])
  pending[id], partial[id] = nil, nil
end

return M
