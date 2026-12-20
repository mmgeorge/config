local M = {}
local spinner = require("forge.render.spinner")

local function label(state, frame)
  local model = (state.model or "resolving model"):match("[^\r\n]*")
  return frame .. " Generating with " .. model
end

---@param state {model?: string}
---@param now_ms? integer
---@return string
function M.text(state, now_ms)
  return label(state, spinner.frame_at(now_ms or vim.uv.now()))
end

---@param state {state: string, model?: string}
---@param current fun(): boolean
---@param update fun(text: string, frame: string)
---@return fun()
function M.watch(state, current, update)
  return spinner.watch(function() return state.state == "generating" and current() end, function(frame)
    update(label(state, frame), frame)
  end)
end

return M
