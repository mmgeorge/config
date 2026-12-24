local M = {}

---@class ForgeEditorAction
---@field id string
---@field document string
---@field revision integer
---@field view string
---@field sequence integer
---@field kind "cursor"|"notify"|"open_file"|"open_commit"|"browser"
---@field url? string
---@field block? string
---@field position? {row: integer, column: integer}
---@field jump? boolean
---@field viewport? ForgeRetainedViewport
---@field message? string
---@field level? integer
---@field path? string
---@field row? integer
---@field column? integer
---@field layout? "current"|"split"|"vsplit"|"tab"
---@field workspace? string
---@field oid? string

---@param session table
---@param view ForgeInputView
---@param action ForgeEditorAction
---@return "Applied"|"Discarded"|"Duplicate"|"Failed"
---@return string?
function M.apply(session, view, action)
  if not view.active or view.document ~= session.document or session.status ~= "Applied" or session.applying
    or action.document ~= session.document or action.revision ~= session.revision
    or action.view ~= view.id or action.sequence ~= view.sequence
    or not vim.api.nvim_win_is_valid(view.window) or vim.api.nvim_win_get_buf(view.window) ~= session.buffer
  then
    return "Discarded"
  end
  if view.applied_actions[action.id] then return "Duplicate" end
  if action.kind ~= "notify" and view.cursor
    and not vim.deep_equal(vim.api.nvim_win_get_cursor(view.window), view.cursor)
  then return "Discarded" end
  local ok, failure = pcall(function()
    assert(type(action.id) == "string" and #action.id > 0 and not action.id:find("%c"), "invalid action identity")
    assert(vim.tbl_count(view.applied_actions) < 64, "editor action limit exceeded")
    assert(not vim.in_fast_event(), "editor actions require the main loop")
    if action.kind == "cursor" then
      local node = assert(session.sequence.node[action.block], "cursor block was removed")
      local position = assert(action.position, "cursor position is missing")
      assert(position.row >= 0 and position.row < node.entry.row_count and position.row == math.floor(position.row), "cursor row is outside block")
      local _, start_row = session.sequence:position(action.block)
      local source_row = start_row + position.row
      local column = require("forge.buffer").physical_column(session, source_row, position.column)
      start_row = require("forge.buffer").physical_row(session, source_row)
      local row = vim.api.nvim_buf_get_lines(session.buffer, start_row, start_row + 1, true)[1]
      local byte = row:byte(column + 1)
      assert(column >= 0 and column <= #row and column == math.floor(column)
        and (not byte or byte < 128 or byte >= 192), "cursor column splits UTF-8")
      view.applied_actions[action.id] = true
      if action.jump then vim.api.nvim_win_call(view.window, function() vim.cmd("normal! m'") end) end
      vim.api.nvim_win_set_cursor(view.window, { start_row + 1, column })
      if action.viewport then require("forge.buffer_view").restore_viewport(session, action.viewport) end
      view.cursor = vim.api.nvim_win_get_cursor(view.window)
    elseif action.kind == "open_commit" then
      assert(type(action.workspace) == "string" and #action.workspace <= 32768
        and vim.fs.abspath(action.workspace) == vim.fs.normalize(action.workspace), "invalid commit workspace")
      assert(type(action.oid) == "string" and #action.oid == 40 and action.oid:match("^%x+$"), "invalid commit object ID")
      view.applied_actions[action.id] = true
      require("forge.source_document").open_commit({ workspace = action.workspace, oid = action.oid, window = view.window,
        is_current = function()
          return view.active and view.sequence == action.sequence and session.revision == action.revision
            and session.status == "Applied" and vim.api.nvim_win_is_valid(view.window)
            and vim.api.nvim_win_get_buf(view.window) == session.buffer
            and (not view.cursor or vim.deep_equal(vim.api.nvim_win_get_cursor(view.window), view.cursor))
        end,
        on_error = session.notice or function(message) vim.notify(message, vim.log.levels.ERROR) end })
    elseif action.kind == "open_file" then
      assert(type(action.path) == "string" and #action.path > 0 and #action.path <= 32768
        and not action.path:find("%z") and vim.fs.abspath(action.path) == vim.fs.normalize(action.path), "invalid absolute file path")
      local row, column = action.row or 0, action.column or 0
      assert(type(row) == "number" and row >= 0 and row == math.floor(row)
        and type(column) == "number" and column >= 0 and column == math.floor(column), "invalid source position")
      view.applied_actions[action.id] = true
      require("forge.infra.jump").open_file(action.path, row + 1, column, action.layout or "current", view.window)
    elseif action.kind == "browser" then
      assert(type(action.url) == "string" and #action.url <= 65536 and not action.url:find("%c")
        and (action.url:match("^https://[^/]+") or action.url:match("^http://[^/]+")), "invalid browser URL")
      view.applied_actions[action.id] = true
      local _, failure = vim.ui.open(action.url)
      if failure then error(failure) end
    elseif action.kind == "notify" then
      assert(type(action.message) == "string", "invalid notification text")
      view.applied_actions[action.id] = true
      vim.notify(action.message, action.level or vim.log.levels.INFO)
    else
      error("unsupported editor action")
    end
  end)
  if not ok then
    if session.notice then session.notice(tostring(failure)) else vim.notify(tostring(failure), vim.log.levels.ERROR) end
    return "Failed", tostring(failure)
  end
  return "Applied"
end

return M
