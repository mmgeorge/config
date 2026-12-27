local bind = require("forge.rpc.bind")
local client = require("forge.client")

local M = {}
local next_id = 0

---@class ForgePlanDiagramGrid
---@field cell_width integer Cell width in pixels
---@field cell_height integer Cell height in pixels
---@field max_columns integer Available text columns

---@type fun(params: {id:integer, source:string, grid?:ForgePlanDiagramGrid}, callback: fun(result: {png_base64:string}?, failure:string?)): integer?
local render = bind("plan.diagram.render")
---@type fun(params: {id:integer}, callback: fun(result: table?, failure:string?)): integer?
local cancel = bind("plan.diagram.cancel")

---Request a PNG from the host and return a function that cancels the render.
---@param source string Mermaid source
---@param grid? ForgePlanDiagramGrid Terminal grid, omitted for natural-size output
---@param callback fun(png: string?, failure: string?)
---@return fun()
function M.render(source, grid, callback)
  next_id = next_id + 1
  local id = next_id
  local generation, request_id
  local finished = false
  client.host_start(function(_, failure)
    if finished then return end
    if failure then finished = true callback(nil, failure) return end
    generation = client.host_get_generation()
    request_id = render({ id = id, source = source, grid = grid }, function(result, render_failure)
      if finished then return end
      finished = true
      if not result then callback(nil, render_failure) return end
      local ok, png = pcall(vim.base64.decode, result.png_base64)
      if ok then callback(png) else callback(nil, "renderer returned invalid PNG data") end
    end)
  end)
  return function()
    if finished then return end
    finished = true
    if not request_id or generation ~= client.host_get_generation() or not client.host_is_accepting() then return end
    if client.cancel_before_send(request_id, generation) == "sent" then
      cancel({ id = id }, function() end)
    end
  end
end

return M
