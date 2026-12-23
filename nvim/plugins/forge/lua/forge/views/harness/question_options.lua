local M = {}

---Put recommended choices first without changing the labels or values sent on submission.
---@param options table[] Fresh picker rows in question order.
---@return table[]
function M.ordered_options(options)
  local recommended, remaining = {}, {}
  for _, option in ipairs(options) do
    option.columns = { option.label }
    if option.detail and option.detail ~= "" then
      option.child_content_list = { { text = option.detail, group = "ForgePickerHint" } }
    end
    if option.recommended then
      local legacy_suffix = option.label:lower():find("%s*%(recommended%)$")
      local name = legacy_suffix and option.label:sub(1, legacy_suffix - 1) or option.label
      option.columns[1] = "Recommended. " .. name
      option.column_segments = { { { "Recommended.", "ForgePickerRecommended" } } }
      recommended[#recommended + 1] = option
    else
      remaining[#remaining + 1] = option
    end
  end
  return vim.list_extend(recommended, remaining)
end

---Include the named option in a clarification. Freeform questions need no framing.
---@param text string
---@param option_label? string
---@return string
function M.clarification_text(text, option_label)
  if not option_label then return text end
  local option = "Option: " .. option_label
  if require("forge.shared.prompt").has_leading_skill(text) then return text .. "\n\n" .. option end
  return option .. "\n\n" .. text
end

return M
