local M = {}

---Capture visible change rows. A file heading selects the file only if no body row was selected.
---@param first integer Zero-based inclusive row.
---@param last integer Zero-based inclusive row.
---@param locate fun(row: integer): {kind: string, file?: string|integer, key: string|integer, value: any}?
---@return table[]
function M.rows(first, last, locate)
  local candidates, body, seen, selected = {}, {}, {}, {}
  for row = first, last do
    local folded = vim.fn.foldclosed(row + 1)
    if folded == -1 or folded == row + 1 then
      local item = locate(row)
      if item then
        candidates[#candidates + 1] = item
        if item.kind == "body" then body[item.file] = true end
      end
    end
  end
  for _, item in ipairs(candidates) do
    if not seen[item.key] and not (item.kind == "file" and body[item.file])
      and not (item.kind == "section" and first ~= last) then
      selected[#selected + 1], seen[item.key] = item.value, true
    end
  end
  return selected
end

---Capture review block identities against the replica displayed at invocation.
function M.review(session, window, visual)
  local buffer = require("forge.buffer")
  local function locate(row)
    local location = buffer.locate(session, row, 0)
    if not location then return end
    local node = session.block[location.block]
    local scope = node and node.metadata.change_scope
    if not scope or scope == vim.NIL then return end
    return { kind = scope.kind == "file" and "file" or "body", file = scope.file,
      key = location.block, value = location.block }
  end
  if not visual then
    local current = locate(vim.api.nvim_win_get_cursor(window)[1] - 1)
    return current and { current.value } or {}
  end
  local first, last = require("forge.document_selection").visual_row_range(window)
  local selected = M.rows(first, last, locate)
  vim.cmd("normal! " .. vim.keycode("<Esc>"))
  return selected
end

---Treat every retained block that crosses the section boundary as displaced, including annotations.
function M.crossed(boundary)
  return function(id, before, after)
    if not before.node[boundary] or not after.node[boundary] then return false end
    if not after.node[id] then
      -- Reuniting a split file retires its second heading rather than moving it.
      return before.node[id].entry.metadata.change_scope ~= nil
    end
    return (before:position(id) > before:position(boundary)) ~= (after:position(id) > after:position(boundary))
  end
end

return M
