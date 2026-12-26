local M = {}

---@class ForgePlanQuestionEntry
---@field kind "choice"|"other"
---@field label string
---@field description string
---@field option string?
---@field recommended? boolean

---@param question table
---@return ForgePlanQuestionEntry[]
function M.entries(question)
  local entry_list = {}
  for _, option in ipairs(question.options or {}) do
    entry_list[#entry_list + 1] = {
      kind = "choice",
      label = option.label or "[unnamed option]",
      description = option.description or "",
      option = option.label,
      recommended = option.recommended,
    }
  end
  if question.allow_freeform ~= false then
    entry_list[#entry_list + 1] = {
      kind = "other",
      label = "Other…",
      description = "Write in your own words.",
    }
  end
  return entry_list
end

---@param elicitation table
---@return table?
function M.current_question(elicitation)
  local question_list = elicitation.question_set and elicitation.question_set.questions or {}
  return question_list[(elicitation.current_index or 0) + 1]
end

---@param elicitation table
---@param question_id string
---@return table?
function M.answer_for(elicitation, question_id)
  for _, answer in ipairs(elicitation.answer or {}) do
    if answer.question_id == question_id then return answer end
  end
end

---@param entry_list ForgePlanQuestionEntry[]
---@param answer table?
---@return integer
function M.selected_entry_index(entry_list, answer)
  local response = answer and answer.response or nil
  if not response then return 1 end
  for index, entry in ipairs(entry_list) do
    if response.kind == "selected" and entry.kind == "choice" and entry.option == response.option then
      return index
    end
    if response.kind == "other" and entry.kind == "other" then return index end
  end
  return 1
end

---@param entry ForgePlanQuestionEntry
---@param answer table?
---@return string
function M.input_text(entry, answer)
  local response = answer and answer.response or nil
  if not response then return "" end
  if entry.kind == "choice" and response.kind == "selected" and entry.option == response.option then
    return response.feedback or ""
  end
  if entry.kind == "other" and response.kind == "other" then return response.text or "" end
  return ""
end

return M
