local layout = require("forge.views.harness.layout")
local shared_prompt = require("forge.shared.prompt")

local M = {}

---The composer always belongs to Main. Child timelines are read-only.
---@param state ForgeHarnessPresentationState
---@param command_set fun(): ForgeViewCommandSet
function M.attach(state, command_set)
  local buffer = state.composer_buf
  if not (buffer and vim.api.nvim_buf_is_valid(buffer)) then return end
  local previous = shared_prompt.get(buffer)
  if previous and previous.target.session == state then
    previous.target.window = state.composer_win
    return
  end
  local set = command_set()
  ---@type ForgePromptTarget
  local target = { kind = "main", session = state, composer = true }
  target.window = state.composer_win
  target.is_current = function()
    return state.composer_buf == buffer
  end
  target.resize = function()
    if state.composer_win then layout.resize_composer(buffer, state.composer_win) end
  end
  shared_prompt.attach(buffer, target, set)
end

return M
