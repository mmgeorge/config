local activity = require("forge.views.harness.activity")
local M = {}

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

---@param active_elicitation table?
---@return string?
function M.key(active_elicitation)
  local elicitation = active_elicitation and active_elicitation.elicitation
  local question_set = elicitation and elicitation.question_set
  if not (active_elicitation and elicitation and question_set) then return nil end
  local owner_id = active_elicitation.plan_id or active_elicitation.exchange_id or "unknown"
  local revision = elicitation.revision or question_set.id or 1
  return table.concat({ active_elicitation.owner or "unknown", owner_id, question_set.id, tostring(revision) }, ":")
end

---@param state ForgeHarnessPresentationState
---@return boolean
function M.should_present(state)
  local key = M.key(state.active_elicitation)
  return not activity.busy(state) and key ~= nil and key ~= state.presented_question_key
end

function M.receive(state, incoming, replace)
  local current = state.active_elicitation
  if not incoming or incoming == vim.NIL then return false end
  if not replace and M.key(current) ~= M.key(incoming) then return false end
  if current and current ~= vim.NIL and current.owner == incoming.owner
    and current.plan_id == incoming.plan_id and current.exchange_id == incoming.exchange_id
    and current.elicitation.question_set.id == incoming.elicitation.question_set.id then
    local before, after = current.elicitation, incoming.elicitation
    if (after.revision or 0) < (before.revision or 0) then return false end
    if after.revision == before.revision and (after.answer_revision or 0) < (before.answer_revision or 0) then return false end
  end
  state.active_elicitation = incoming
  return true
end

---@param state ForgeHarnessPresentationState
function M.mark_presented(state)
  state.presented_question_key = M.key(state.active_elicitation)
end

---@param state ForgeHarnessPresentationState
function M.reset(state)
  state.presented_question_key = nil
end

return M
