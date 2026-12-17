local M = {}
local calls = require("forge.views.status.call_diff")
local comments = require("forge.draft_comments")

local function active(state, tree)
  local replica = state.replica
  return state.active and state.mode == "batched" and replica.call_diff == tree
    and not state.rebinding and not state.host_lost and vim.api.nvim_buf_is_valid(replica.buffer)
end

local function demand(state, tree)
  local replica = state.replica
  local function current() return active(state, tree) end
  if not current() or not state.read_calls or tree.pending and tree.pending.revision == replica.revision then return end
  for _, item in ipairs(tree.rows) do
    if item.current and item.expandable and tree.choice[item.block] == false then
      local branch = tree.branch[item.block]
      if not branch or branch.revision ~= replica.revision or branch.offset then
        calls.load(replica, item, state.read_calls, current, function()
          return tree.visible[item.block] and tree.choice[item.block] == false
        end, function() comments.update(replica.buffer, {}) end, function() demand(state, tree) end)
        return
      end
    end
  end
end

---Insert navigation rows only in the local display. They cannot own an
---annotation and never enter the host fragment used to apply file patches.
---@param state ForgeReviewCommentOwner
---@param display table[]
---@param replaced table<string,boolean>
---@param revision integer
function M.project(state, display, replaced, revision)
  local replica = state.replica
  local at
  for index, row in ipairs(display) do
    if row.block == "section:Files:Unviewed:heading" then at = index break end
  end
  if not at then replica.call_diff = nil return end
  local tree = replica.call_diff or { branch = {}, choice = {} }
  replica.workspace = state.directory
  replica.call_diff = tree
  local rows = calls.rows(tree, tree.choice, revision, require("forge.width").capture(state.window).columns)
  tree.rows, tree.visible = rows, {}
  local heading = display[at]
  for index = #display, at, -1 do display[index + #rows] = display[index] end
  for index, item in ipairs(rows) do
    local text = item.indent .. item.label
    local segments = { { text, item.capture } }
    if item.row then table.insert(segments, 1, { item.prefix, item.prefix_capture }) end
    tree.visible[item.block], replaced[item.block] = true, true
    display[at + index - 1] = {
      id = item.block, block = item.block, call = item, annotation_anchor = false,
      source_line = heading.source_line, position = { row = 0, column = 0 },
      -- Keep the native heading's exact integer address for source navigation.
      canonical_row = heading.canonical_row - 1 + index / (#rows + 1),
      text = item.prefix .. text, segments = segments, metadata = { decoration = item.decoration },
    }
  end
  if tree.choice[rows[1].block] == false then
    vim.schedule(function() demand(state, tree) end)
  end
end

---@param state ForgeReviewCommentOwner
---@param visual? boolean
---@return boolean
function M.intersects(state, visual)
  local replica = state.replica
  if not replica or not replica.call_diff or not replica.decoration_location then return false end
  local first = vim.api.nvim_win_get_cursor(state.window)[1] - 1
  local last = first
  if visual then first, last = require("forge.document_commands").visual_row_range(state.window) end
  for index = first, last do
    local row = replica.decoration_location(index)
    if row and row.call then return true end
  end
  return false
end

---@param state ForgeReviewCommentOwner
---@param open boolean
---@return boolean
function M.activate(state, open)
  local replica = state.replica
  local tree = replica.call_diff
  if not tree or not replica.decoration_location then return false end
  local row = replica.decoration_location(vim.api.nvim_win_get_cursor(state.window)[1] - 1)
  local item = row and row.call
  if not item then return false end
  tree.jump = nil
  if not active(state, tree) or not item.current then return true end
  if calls.continue(replica, item) then
    demand(state, tree)
  elseif open and item.row then
    calls.open(replica, item, state.read_calls, function() return active(state, tree) end)
  elseif item.expandable then
    tree.choice[item.block] = tree.choice[item.block] == false
    comments.update(replica.buffer, {})
  end
  return true
end

return M
