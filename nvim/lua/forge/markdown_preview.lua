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

---@type table<string, integer>
local pending = {}
local generation = 0

--- Request rendered rows for an editor-owned surface.
--- A newer request for the same id or an invalidation discards older replies.
---@param id string
---@param source string
---@param width table
---@param apply fun(result: ForgeMarkdownPreview?, failure: string?)
---@param progress? fun(result: ForgeMarkdownPreview) Receives readable formula source while conversion runs.
function M.request(id, source, width, apply, progress)
  generation = generation + 1
  local requested = generation
  pending[id] = requested

  local function accept(result)
    return type(result) == "table" and result.generation == requested
      and type(result.block) == "table" and result.block.id == id
      and type(result.block.text) == "table" and type(result.block.metadata) == "table"
  end

  require("forge.client").request({
    method = "markdown.preview",
    params = { id = id, generation = requested, source = source, width = width },
  }, function(result, failure)
    if pending[id] ~= requested then return end
    pending[id] = nil
    if failure then
      apply(nil, failure)
    elseif accept(result) then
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
  pending[id] = nil
end

return M
