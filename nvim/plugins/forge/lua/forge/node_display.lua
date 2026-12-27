local M = {}

---Choose the fold marker from the explicit node display or the leading fold.
---@param entry {metadata: table}
---@return string
function M.fold_icon(entry)
  local state = entry.metadata.node
  if state then
    local collapsed = state.display == "heading" or state.kind == "message" and state.display == "preview"
    return collapsed and "▸" or "▾"
  end
  for _, range in ipairs(entry.metadata.fold or {}) do
    if range.start.row == 0 and range.closed then return "▸" end
  end
  return "▾"
end

return M
