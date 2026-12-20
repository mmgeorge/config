--- Places a pull request walkthrough's comment cards on the rows of the review diff, and picks
--- the step that the next and previous commands move to.
---
--- The host resolves each authored step to source rows of one comparison side. This module only
--- matches those rows against the diff rows the buffer currently holds, so a step whose file is
--- not loaded has no card until the host reveals it.
local M = {}

---@class ForgeReviewWalkthroughStep
---@field path string Changed file, at its path in the head commit.
---@field symbol string Qualified declaration name, or empty for a comment on the whole file.
---@field title? string Plain-text card heading.
---@field comment string Card body.
---@field side "before"|"after" Comparison source that `anchor`, `first`, and `last` count rows in.
---@field anchor? integer Zero-based last row of the declaration's signature. Absent for a whole-file comment.
---@field first integer Zero-based first row of the declaration, or of the file.
---@field last integer Zero-based last row of the declaration, or of the file.
---@field scope string Block identity prefix shared by every diff row of the file.

---@class ForgeReviewWalkthrough
---@field stale boolean The pull request head moved after the steps were resolved, so `step` is empty.
---@field step ForgeReviewWalkthroughStep[]

---@class ForgeReviewWalkthroughOwner
---@field walkthrough? ForgeReviewWalkthrough
---@field walkthrough_step? integer One-based step the reviewer last moved to.
---@field walkthrough_progress? string Activity of a running generation.
---@field local_comment_view? ForgeDraftCommentState
---@field replica table
---@field window integer

---@param index integer One-based step.
---@return string
function M.annotation_id(index)
  return "walkthrough:" .. index
end

---Identify the ordered generated walkthrough independently of projection and fold state.
---@param authored ForgeReviewWalkthrough
---@return string
function M.version(authored)
  local steps = {}
  for index, step in ipairs(authored.step) do
    steps[index] = { step.path, step.symbol, step.title or vim.NIL, step.comment,
      step.side, step.anchor or vim.NIL, step.first, step.last }
  end
  return vim.fn.sha256(vim.json.encode(steps))
end

---@param value any
---@return any? value `nil` for a JSON null.
local function present(value)
  if value ~= vim.NIL then return value end
end

--- Find the diff row a step's card follows, among the rows of the step's file.
---
--- The row showing the end of the signature wins. A semantic diff that folds the declaration
--- shows its heading instead, and a full diff whose hunks miss the signature shows the first hunk
--- that touches the declaration. A whole-file comment follows the file's first diff row.
---@param step ForgeReviewWalkthroughStep
---@param rows table[] Source rows of the step's file, in buffer order.
---@param fragment table Retained source that owns the rows' blocks.
---@return table? row
local function place(step, rows, fragment)
  local anchor = present(step.anchor)
  if not anchor then return rows[1] end
  local prefix = #step.scope + 2
  local signature, declaration, declaration_rows, hunk, extent
  for _, row in ipairs(rows) do
    local block = fragment.block[row.block]
    local span = block and present(block.metadata.source_anchor)
    span = span and present(span[step.side])
    if span then
      local kind = row.block:match("^%a+", prefix)
      local contains = span.start <= anchor and anchor < span["end"]
      if kind == "source" and contains and row.position.row <= anchor - span.start then
        signature = row
      elseif kind == "declaration" and contains and (not declaration
        or span["end"] - span.start <= declaration_rows) then
        declaration, declaration_rows = row, span["end"] - span.start
      elseif span.start <= step.last and step.first < span["end"] then
        if kind == "group" and (not hunk or hunk.block == row.block) then hunk = row end
        extent = extent or row
      end
    end
  end
  return signature or declaration or hunk or extent
end

--- Build the cards of every step that has a row in the buffer's diff.
---@param walkthrough ForgeReviewWalkthrough?
---@param rows table[] Every source row of the review, in buffer order.
---@param fragment table Retained source that owns the rows' blocks.
---@return ForgeDraftComment[]
function M.annotations(walkthrough, rows, fragment)
  local annotation = {}
  if not walkthrough or walkthrough.stale or #walkthrough.step == 0 then return annotation end
  local version = M.version(walkthrough)
  local rows_by_scope = {}
  for _, step in ipairs(walkthrough.step) do rows_by_scope[step.scope] = {} end
  for _, row in ipairs(rows) do
    local scoped = rows_by_scope[row.block:match("^file:%x+")]
    if scoped then scoped[#scoped + 1] = row end
  end
  for index, step in ipairs(walkthrough.step) do
    local row = place(step, rows_by_scope[step.scope], fragment)
    if row then
      annotation[#annotation + 1] = {
        id = M.annotation_id(index), source_line = row.source_line, end_source_line = row.source_line,
        body = step.comment, readonly = true, transient = true, walkthrough_step = index,
        walkthrough_version = version,
        heading = ("%d/%d %s"):format(index, #walkthrough.step, present(step.title) or "Walkthrough"),
        walkthrough_label = step.symbol ~= "" and step.symbol or vim.fs.basename(step.path),
      }
    end
  end
  return annotation
end

--- Replace the walkthrough cards in a comment view's annotations with the current placement.
---@param list ForgeDraftComment[] Annotations of the attached comment view, changed in place.
---@param walkthrough ForgeReviewWalkthrough?
---@param rows table[] Every source row of the review, in buffer order.
---@param fragment table Retained source that owns the rows' blocks.
function M.sync(list, walkthrough, rows, fragment)
  local retained = {}
  for index = #list, 1, -1 do
    if list[index].walkthrough_step then
      retained[list[index].id] = table.remove(list, index)
    end
  end
  for _, next_card in ipairs(M.annotations(walkthrough, rows, fragment)) do
    local prior = retained[next_card.id]
    if prior and prior.walkthrough_version == next_card.walkthrough_version then
      prior.source_line, prior.end_source_line = next_card.source_line, next_card.end_source_line
      next_card = prior
    end
    list[#list + 1] = next_card
  end
end

--- Find the rendered card of a step.
---@param state ForgeReviewWalkthroughOwner
---@param index integer One-based step.
---@return ForgeDraftCommentRange?
function M.card(state, index)
  for _, range in ipairs(state.local_comment_view and state.local_comment_view.range_list or {}) do
    if range.annotation.walkthrough_step == index then return range end
  end
end

--- Get the step whose card the cursor is on.
---@param state ForgeReviewWalkthroughOwner
---@return integer?
local function cursor_step(state)
  local view = state.local_comment_view
  if not view or not vim.api.nvim_win_is_valid(state.window) then return nil end
  local buffer = state.replica.buffer
  local cursor = vim.api.nvim_win_get_cursor(state.window)[1] - 1
  for _, range in ipairs(view.range_list) do
    if range.annotation.walkthrough_step then
      local first = vim.api.nvim_buf_get_extmark_by_id(buffer, view.namespace, range.header_mark, {})
      local last = vim.api.nvim_buf_get_extmark_by_id(buffer, view.namespace, range.footer_mark, {})
      if #first > 0 and #last > 0 and cursor >= first[1] and cursor <= last[1] then
        return range.annotation.walkthrough_step
      end
    end
  end
end

--- Pick the step a next or previous command moves to.
---
--- Movement is relative to the card under the cursor, otherwise to the step last moved to, and
--- stops at either end. Without either, next starts at the first step and previous at the last.
---@param state ForgeReviewWalkthroughOwner
---@param forward boolean
---@return integer? index One-based step, or `nil` when there is no step to show.
function M.target(state, forward)
  local walkthrough = state.walkthrough
  local total = walkthrough and not walkthrough.stale and #walkthrough.step or 0
  if total == 0 then return nil end
  local current = cursor_step(state) or state.walkthrough_step
  if not current then return forward and 1 or total end
  return math.max(1, math.min(total, current + (forward and 1 or -1)))
end

--- Describe the walkthrough for the view's title bar.
---@param state ForgeReviewWalkthroughOwner
---@return string? status `nil` when the pull request has no walkthrough and none is being written.
function M.status(state)
  if state.walkthrough_progress then return "Walkthrough: " .. state.walkthrough_progress end
  local walkthrough = state.walkthrough
  if not walkthrough then return nil end
  if walkthrough.stale then return "Walkthrough outdated" end
  if #walkthrough.step == 0 then return nil end
  return ("Walkthrough %d/%d"):format(state.walkthrough_step or 0, #walkthrough.step)
end

return M
