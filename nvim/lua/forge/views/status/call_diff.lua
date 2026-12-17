local M = {}
local perf = require("forge.infra.perf")
local next_operation = 0
local cells = vim.fn.strdisplaywidth
local clip_path_tail = require("forge.render.display_text").clip_path_tail
local root = "call-diff"
local styles = {
  added = { sign = "+", gutter = "ForgeAddLineNr", background = "ForgeAddBg" },
  removed = { sign = "-", gutter = "ForgeDeleteLineNr", background = "ForgeDeleteBg" },
  context = { sign = "~", gutter = "ForgeModifyLineNr", background = "ForgeModifyBg" },
  unchanged = { sign = " ", gutter = "ForgeContextLineNr" },
}

---@class ForgeCallBranch
---@field warning? string
---@field revision integer
---@field rows ForgeRepoCallRow[]
---@field diagnostics string[]
---@field next? integer
---@field failure? string
---@field offset? integer Requested continuation or retry.
---@field loading? boolean

---@class ForgeCallTree
---@field branch table<string, ForgeCallBranch>
---@field pending? ForgeRepoStatusRequest
---@field jump? ForgeRepoStatusRequest
---@field scanned? table Last committed heading region with no outstanding requests.

local function clean(text)
  return (text:gsub("%c", " "))
end

-- Count suffixes once per distinct path. Several rows can share one definition.
local function gutter(rows, width)
  local paths, counts = {}, {}
  for _, item in ipairs(rows) do
    local path = item.row and item.row.path
    if path and not paths[path] then
      local suffixes = {}
      paths[path] = suffixes
      local suffix = ""
      for part in path:reverse():gmatch("[^/]+") do
        suffix = part:reverse() .. (suffix == "" and "" or "/" .. suffix)
        suffixes[#suffixes + 1] = suffix
        counts[suffix] = (counts[suffix] or 0) + 1
      end
    end
  end
  local widest = 0
  for _, item in ipairs(rows) do
    local row = item.row
    if row and row.path and row.line then
      local options = paths[row.path]
      local path = row.path
      for _, suffix in ipairs(options) do
        if counts[suffix] == 1 then path = suffix break end
      end
      local line = ":" .. row.line
      local room = math.max(cells(options[1]), math.floor(width / 2) - cells(line))
      item.gutter = clean(clip_path_tail(path, room)) .. line
      widest = math.max(widest, cells(item.gutter))
    end
  end
  return widest
end

local function children(stack, item, branch)
  if not branch then return end
  local function message(kind, label, capture, offset)
    stack[#stack + 1] = { block = "call-diff:" .. kind .. ":" .. item.block,
      depth = item.depth + 1, label = clean(label), capture = capture,
      parent = item.block, offset = offset }
  end
  if branch.failure then
    message("retry", "Retry · " .. branch.failure, "ErrorMsg", branch.next or 0)
  elseif branch.loading then
    message("pending", "Loading…", "Comment")
  elseif branch.next then
    message("more", "Show more", "Comment", branch.next)
  elseif #branch.rows == 0 and #branch.diagnostics == 0 and not branch.offset then
    message("empty", item.block == root and "No changed calls" or "No outgoing calls", "Comment")
  end
  for i = #branch.diagnostics, 1, -1 do
    message("diagnostic:" .. i, branch.diagnostics[i], "WarningMsg")
  end
  for i = #branch.rows, 1, -1 do
    local row = branch.rows[i]
    stack[#stack + 1] = { block = "call-diff:row:" .. row.id, depth = item.depth + 1,
      row = row, label = clean(row.label), capture = "@function", expandable = row.expandable }
  end
  if branch.warning then message("warning", "⚠ " .. branch.warning, "Comment") end
end

---Build the visible tree independently of the owning document's source rows.
---@param tree ForgeCallTree
---@param choice table<string,boolean>
---@param revision integer
---@param columns integer
---@return table[]
function M.rows(tree, choice, revision, columns)
  local rows, stack = {}, { { block = root, depth = 0, label = "Call changes:",
    expandable = true, capture = "ForgeStatusHeader", current = true } }
  while #stack > 0 do
    local item = table.remove(stack)
    rows[#rows + 1] = item
    if item.expandable and choice[item.block] == false then
      local branch = tree.branch[item.block]
      local first = #stack
      children(stack, item, branch)
      for i = first + 1, #stack do
        stack[i].current = item.current and branch.revision == revision
      end
    end
  end

  local width = gutter(rows, columns)
  for _, item in ipairs(rows) do
    item.prefix, item.indent, item.decoration = "", "", {}
    if item.row then
      local style = styles[item.row.change]
      local label = item.gutter or ""
      local indicator = item.expandable and (choice[item.block] == false and "▾" or "▸") or " "
      item.prefix = label .. string.rep(" ", width - cells(label)) .. "  " .. style.sign .. " " .. indicator .. " "
      item.prefix_capture = style.gutter
      item.indent = string.rep("  ", item.depth - 1)
      if style.background then
        item.decoration[1] = { capture = style.background, priority = 95,
          range = { start = { row = 0, column = 0 }, ["end"] = { row = 1, column = 0 } } }
      end
    elseif item.depth > 0 then
      item.indent = string.rep("  ", item.depth)
    end
  end
  return rows
end

---Project only expanded branches into the normal Status prefix.
---@param session ForgeStatusReplica
---@param revision integer
---@param push function
---@param fold function
---@param entry function
function M.render(session, revision, push, fold, entry)
  session.call_diff = session.call_diff or { branch = {} }
  local choice = session.projection and session.projection.choice or {}
  local rows = M.rows(session.call_diff, choice, revision, session.width)
  push("call-diff:space", entry({ "" }, { {} }, nil, "label"))
  local ancestors, last = {}, nil
  local function finish(depth)
    while #ancestors > 0 and ancestors[#ancestors].depth >= depth do
      local item = table.remove(ancestors)
      fold(item.block, item.node, 0, last, 1, choice[item.block] ~= false)
    end
  end
  for _, item in ipairs(rows) do
    finish(item.depth)
    local text = item.indent .. item.label
    local location = { kind = "call_diff", block = item.block, row = item.row,
      current = item.current, parent = item.parent, offset = item.offset }
    local value = entry({ text }, { { { text, item.capture } } }, location, "call_diff")
    value.metadata = { target = {}, decoration = item.decoration, editable_region = {}, call_diff = location }
    if item.row then
      value.metadata.gutter = {
        { position = { row = 0, column = 0 }, placement = "inline", priority = 100,
          chunk = { { text = item.prefix, capture = item.prefix_capture } } },
      }
    end
    last = push(item.block, value)
    if item.expandable then
      item.node = last
      ancestors[#ancestors + 1] = item
    end
  end
  finish(0)
end

---Check the original inclusive physical selection, before source-only filtering.
---@param session ForgeStatusReplica
---@param first integer
---@param last integer
---@return boolean
function M.intersects(session, first, last)
  local record = session.call_diff and session.fold and session.fold.record[root]
  if not record then return false end
  local _, start = session.sequence:position(root)
  local _, finish = session.sequence:position(record.fold["end"].block)
  local buffer = require("forge.buffer")
  return first <= buffer.physical_row(session, finish) and last >= buffer.physical_row(session, start)
end

local function refresh(session)
  require("forge.status_render").present_sidebar(session)
end

---A collapse only changes projection intent. A late response may populate the
---cache but cannot cause a fold to reopen.
---@param session ForgeStatusReplica
---@param id string
---@param expanded boolean
function M.expand(session, id, expanded)
  session.projection.choice[id] = not expanded
  local branch = session.call_diff.branch[id]
  if expanded and branch and branch.failure then
    branch.offset, branch.failure = branch.next or 0, nil
  end
  refresh(session)
end

---@param page ForgeRepoCallPage
---@param params table
---@param branch ForgeCallBranch
local function delivery(page, params, branch)
  assert(page.document == params.document and page.revision == params.revision
    and page.parent == params.parent and page.offset == params.offset, "Call changes response is stale")
  assert(not page.next or page.next > page.offset, "Call changes page did not advance")
  if params.offset == 0 then branch.rows, branch.diagnostics, branch.failure = {}, {}, nil end
  vim.list_extend(branch.rows, page.rows)
  vim.list_extend(branch.diagnostics, page.diagnostics)
  branch.warning = page.warning
  branch.revision, branch.next = page.revision, page.next
end

local function log_result(id, started, page, outcome)
  local function fields(stats)
    local result = { operation_id = id }
    for key, value in pairs(stats) do
      if key:sub(-3) == "_us" then
        result[key:sub(1, -4) .. "_ms"] = value / 1000
      elseif type(value) ~= "table" then
        result[key] = value
      end
    end
    return result
  end
  local timing = type(page) == "table" and page.timing or {}
  for _, adapter in ipairs(timing.adapters or {}) do
    perf.event("diff", "call_changes.adapter", fields(adapter))
    for _, side in ipairs(adapter.sides) do
      local stats = fields(side)
      stats.language = adapter.language
      perf.event("diff", "call_changes.side", stats)
    end
  end
  local result = fields(timing)
  result.elapsed_ms, result.outcome = perf.elapsed_ms(started), outcome
  perf.event("diff", "call_changes.finish", result)
end

---Load a page for either review renderer, validating its generation before publication.
---@param session table
---@param item table
---@param send function
---@param current fun(): boolean
---@param visible fun(): boolean
---@param redraw function
---@param again function
function M.load(session, item, send, current, visible, redraw, again)
  local tree = session.call_diff
  local branch = tree.branch[item.block]
  local params = { operation = "call_diff", document = session.document, revision = session.revision,
    parent = item.row and item.row.id, offset = branch and branch.revision == session.revision and branch.offset or 0 }
  local started
  if perf.enabled("diff") then
    next_operation = next_operation + 1
    params.timing = next_operation
    started = perf.now()
    perf.event("diff", "call_changes.start", {
      operation_id = next_operation, revision = params.revision, operation = params.parent and "children" or "roots",
    })
  end
  tree.pending = params
  branch = branch or { rows = {}, diagnostics = {}, revision = session.revision, offset = 0 }
  tree.branch[item.block] = branch
  local function valid()
    return current() and tree.pending == params and session.revision == params.revision
  end
  vim.defer_fn(function()
    if valid() and visible() then
      branch.loading = true
      redraw()
    end
  end, 100)
  send(params, function(page, failure)
    vim.schedule(function()
      if not valid() then
        if started then log_result(params.timing, started, page, "stale") end
        if tree.pending == params then tree.pending, branch.loading = nil, nil end
        return
      end
      tree.pending, branch.loading, branch.offset = nil, nil, nil
      local ok, problem = pcall(delivery, page, params, branch)
      if started then log_result(params.timing, started, page, ok and "ok" or "error") end
      if not ok then
        branch.failure = failure or tostring(problem)
        if branch.revision ~= session.revision then
          branch.rows, branch.diagnostics, branch.next, branch.warning = {}, {}, nil, nil
          branch.revision = session.revision
        end
      end
      if visible() then redraw() end
      again()
    end)
  end)
end

---Load one requested branch at a time without holding up Status refreshes.
---@param session ForgeStatusReplica
---@param send fun(params: ForgeRepoStatusRequest, callback: function)
---@param current fun():boolean
---@param again fun()
function M.demand(session, send, current, again)
  local tree = session.call_diff
  if not tree or not session.projection or session.projection.choice[root] ~= false then return end
  if tree.pending and tree.pending.revision == session.revision then return end
  local head = session.presentation_regions and session.presentation_regions.head
  if not head then return end
  if tree.scanned == head then return end
  for _, block in ipairs(head) do
    local location = session.source_entry[block.id].location
    if location and location.kind == "call_diff" and location.current and session.projection.choice[block.id] == false
      and session.fold.record[block.id] then
      local branch = tree.branch[block.id]
      if not branch or branch.revision ~= session.revision or branch.offset then
        M.load(session, location, send, current, function()
          return session.sequence.node[block.id] and session.projection.choice[block.id] == false
        end, function() refresh(session) end, again)
        return
      end
    end
  end
  tree.scanned = head
end

---Consume Tab or Enter on a continuation or failed page.
---@param session ForgeStatusReplica
---@param location table
---@return boolean
function M.continue(session, location)
  if not location.offset then return false end
  if location.current then
    local branch = session.call_diff.branch[location.parent]
    session.call_diff.scanned = nil
    branch.offset, branch.failure = location.offset, nil
  end
  return true
end

---Navigate only while the originating row, window and comparison are current.
---@param session ForgeStatusReplica
---@param location table
---@param send fun(params: ForgeRepoStatusRequest, callback: function)
---@param current fun():boolean
function M.open(session, location, send, current)
  local tree, row = session.call_diff, location.row
  if not location.current or not row or not row.path or not row.line then return end
  local window = vim.api.nvim_get_current_win()
  local cursor = vim.api.nvim_win_get_cursor(window)
  local params = { operation = "call_definition", document = session.document, revision = session.revision, id = row.id }
  tree.jump = params
  local function valid()
    if not current() or tree.jump ~= params or session.revision ~= params.revision
      or vim.api.nvim_get_current_win() ~= window or vim.api.nvim_get_current_buf() ~= session.buffer
      or not vim.deep_equal(cursor, vim.api.nvim_win_get_cursor(window)) then return false end
    local here = session.locate(cursor[1] - 1, cursor[2])
    return here and here.block == location.block
  end
  send(params, function(result, failure)
    vim.schedule(function()
      if not valid() then return end
      if failure or not result then session.notice(failure or "Missing call definition") return end
      if result.document ~= params.document or result.revision ~= params.revision or result.id ~= params.id
        or result.path ~= row.path or result.line ~= row.line then return end
      if type(result.source) ~= "string" or type(result.blob) ~= "string" then
        session.notice("Missing call definition source")
        return
      end
      require("forge.source_document").open({
        workspace = session.workspace or session.display_cwd, path = result.path, revision = result.blob,
        captured = result.source, line = result.line, column = result.column, window = window, is_current = valid,
        layout = require("forge.infra.config").options.status_open_target == "buffer" and "current" or "tab",
        on_error = session.notice,
      })
    end)
  end)
end

return M
