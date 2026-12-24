local config = require("forge.infra.config")
local keymap_setup = require("forge.shared.keymap_setup")
local picker = require("forge.views.picker")
local session = require("forge.session")
local turn_control = require("forge.views.harness.turn_control")

local M = {}

function M.for_session(state)
  local window_list = {}
  for _, win in pairs({ state.transcript_win, state.composer_win }) do
    if win and vim.api.nvim_win_is_valid(win) then window_list[#window_list + 1] = win end
  end
  local current = vim.api.nvim_get_current_win()
  local control_win = vim.tbl_contains(window_list, current) and current or state.composer_win or state.transcript_win
  local actions = {}
  for _, key in ipairs(keymap_setup.view_keys_for("harness", "cancel")) do
    actions[#actions + 1] = {
      key = key, modes = { "n", "i" }, desc = "Cancel Harness task", input = true, label = "cancel",
      callback = function()
        picker.close(true, "user")
        if session.harness == state then turn_control.cancel_exchange(state) end
      end,
    }
  end
  return {
    action_list = actions,
    status_view = state.transcript_view and state.transcript_view.status_view,
    window_list = window_list,
    control_win = control_win,
    transcript_win = state.transcript_win,
    composer_win = state.composer_win,
  }
end

---@class ForgeHarnessChoicePickerOptions
---@field empty_text? string
---@field selected_index? integer
---@field wrap_selection? boolean
---@field assign_choice_keys? boolean
---@field height_ratio? number
---@field column_headers? string[]
---@field flexible_column? integer
---@field preview? ForgeHarnessExchangePreview
---@field host? table

---@param options? ForgeHarnessChoicePickerOptions
function M.choose(state, title, subtitle, option_list, callback, options)
  options = options or {}
  local preview = options.preview
  if options.assign_choice_keys ~= false then
    for index, option in ipairs(option_list) do
      option.key = option.key or config.options.picker.choice_keys[index]
    end
  end
  picker.open({
    host = options.host or M.for_session(state),
    height_ratio = options.height_ratio,
    page_list = {
      {
        id = title,
        title = title,
        subtitle = subtitle,
        column_headers = options.column_headers or { "Choice", "Details" },
        flexible_column = options.flexible_column,
        option_list = option_list,
        empty_text = options.empty_text,
        selected_index = options.selected_index,
        wrap_selection = options.wrap_selection,
      },
    },
    on_change = preview and function(context)
      local interaction = context.option and context.option.value
      preview.show(interaction and interaction.id, context.preview_height)
    end,
    on_dispose = preview and preview.close,
    on_confirm = function(result) callback(result.option.value) end,
  })
end

return M
