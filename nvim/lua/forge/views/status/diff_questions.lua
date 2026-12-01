local M = {}
local status_render = require("forge.status_render")
local document_commands = require("forge.document_commands")
local projection = require("forge.node_projection")
local comment_box = require("forge.render.comment_box")
local comment_model = require("forge.shared.comment_model")
local prompt_answer = require("forge.views.harness.prompt_answer")
local notifications = require("forge.infra.notifications")
local session = require("forge.session")

local namespace = vim.api.nvim_create_namespace("forge.status.diff_questions")

---@class ForgeStatusQuestionAnchor
---@field path string
---@field origin? string
---@field commit? string
---@field file integer|string
---@field section string
---@field block string
---@field row integer
---@field text? string
---@field before? integer
---@field after? integer

---@class ForgeStatusQuestionCard
---@field anchor ForgeStatusQuestionAnchor
---@field body ForgeCommentBoxContent
---@field row? integer
---@field mark? integer
---@field matched? boolean
---@field close? fun()

local function coordinate(entry, row)
  local source = entry.metadata.source_anchor
  if not source or source == vim.NIL then return end
  local function line(range)
    return type(range) == "table" and math.min(range.start + row, range["end"] - 1) or nil
  end
  return line(source.before), line(source.after)
end

local function capture(replica, row)
  local located = status_render.locate(replica, row, 0)
  local location = located and located.location
  local file = location and (location.kind == "file" and location.id or location.file)
  local model = file and replica.file[file]
  if not model then return end
  local entry = replica.source_entry[located.block]
  local offset = located.position.row
  local before, after = coordinate(entry, offset)
  return { path = model.record.path, origin = type(model.record.origin) == "string" and model.record.origin or nil,
    commit = model.owner and model.owner.oid, file = file,
    section = model.record.section, block = located.block, row = offset, text = entry.text[offset + 1],
    before = before, after = after }
end

local function projected_row(replica, block, row)
  if not replica.sequence.node[block] then return end
  local mapping = replica.next_projection_mapping or replica.projection and replica.projection.mapping
  if mapping then row = projection.visible_position(mapping, block, row) end
  local _, start = replica.sequence:position(block)
  if row then return start + row end
end

-- File handles and hunk blocks change when a diff moves between index sides. Resolve
-- the original row in the new source using both its text and its side coordinates.
local function file_matches(model, anchor)
  local record = model.record
  return (record.path == anchor.path or record.origin == anchor.path or record.path == anchor.origin)
    and (model.owner and model.owner.oid) == anchor.commit
end

local function relocate(replica, anchor)
  local selected, selected_block, selected_row, best_distance, best_priority
  local fallback, fallback_priority
  for file, model in pairs(replica.file) do
    local record = model.record
    if file_matches(model, anchor) then
      local priority = file == anchor.file and 2 or model.record.section == anchor.section and 1 or 0
      if record.path == anchor.path then priority = priority + 3 end
      if not fallback or priority > fallback_priority then fallback, fallback_priority = file, priority end
      if model.body and (anchor.before or anchor.after) then
        for block, entry in pairs(model.body.block) do
          for row, line in ipairs(entry.text) do
            if line == anchor.text then
              local before, after = coordinate(entry, row - 1)
              if (before ~= nil) == (anchor.before ~= nil) and (after ~= nil) == (anchor.after ~= nil) then
                local distance = math.min(before and math.abs(before - anchor.before) or math.huge,
                  after and math.abs(after - anchor.after) or math.huge)
                local rank = priority + (block == anchor.block and row - 1 == anchor.row and 4 or 0)
                if not selected or distance < best_distance or distance == best_distance and rank > best_priority then
                  selected, selected_block, selected_row = file, block, row - 1
                  best_distance, best_priority = distance, rank
                end
              end
            end
          end
        end
      end
    end
  end
  local file = selected or fallback
  if not file then return end
  if selected then
    anchor.file, anchor.section = selected, replica.file[selected].record.section
    local row = projected_row(replica, selected_block, selected_row)
    if row then return row, best_distance == 0 end
  elseif file == anchor.file then
    local entry = replica.source_entry[anchor.block]
    local row = entry and entry.text[anchor.row + 1] == anchor.text and projected_row(replica, anchor.block, anchor.row)
    if row then return row end
  end
  local file_block = "file:" .. (type(file) == "number" and string.format("%.0f", file) or file)
  return projected_row(replica, file_block, 0), best_distance == 0
end

local function captured_context(replica, first, last)
  local anchor, change, files, seen = nil, nil, {}, {}
  for row = first, last do
    local current = capture(replica, row)
    if current then
      if not anchor or current.before or current.after then anchor = current end
      if (current.before ~= nil) ~= (current.after ~= nil) then change = current end
      if not seen[current.file] then
        seen[current.file] = true
        files[#files + 1] = ("%s (%s)"):format(current.path, current.commit or current.section)
      end
    end
  end
  if not anchor then return end
  if change and change.file == anchor.file then anchor = change end
  local location = anchor.after and ("new line %d"):format(anchor.after + 1)
    or anchor.before and ("old line %d"):format(anchor.before + 1)
  if location then location = anchor.path .. ", " .. location end
  local repository = replica.inventory.context
  local workspace = type(repository) == "table" and repository.workspace or replica.workspace or replica.display_cwd
  return anchor, "Repository: " .. tostring(workspace) .. "\nFiles: " .. table.concat(files, ", ")
    .. (location and "\nAnchor: " .. location or "")
end

---@param replica ForgeStatusReplica
---@return ForgeStatusDiffQuestions
function M.attach(replica)
  ---@class ForgeStatusDiffQuestions : ForgeCommentComposerState
  ---@field open fun(visual: boolean)
  ---@field close fun()
  ---@field demand fun(done: table<integer|string, boolean>): integer|string?
  local owner = {}
  ---@type ForgeStatusQuestionCard[]
  local cards = {}

  local function draw(card)
    if card.row == nil then
      if card.mark then vim.api.nvim_buf_del_extmark(replica.buffer, namespace, card.mark) end
      card.mark = nil
      return
    end
    local box = comment_box.build_box_lines(card.body, replica.width)
    card.mark = vim.api.nvim_buf_set_extmark(replica.buffer, namespace, card.row, 0, {
      id = card.mark, virt_lines = vim.list_slice(box),
    })
  end

  replica.after_commit = function()
    for _, card in ipairs(cards) do
      card.row, card.matched = relocate(replica, card.anchor)
      draw(card)
    end
    if owner.reposition_input then owner.reposition_input() end
  end

  -- When only a hunk moves, both sections keep the path and the destination can
  -- be folded. Load its diff without changing the user's fold choices.
  function owner.demand(done)
    for _, card in ipairs(cards) do
      if not card.matched and not card.anchor.commit and (card.anchor.before or card.anchor.after) then
        for file, model in pairs(replica.file) do
          if file ~= card.anchor.file and not done[file] and file_matches(model, card.anchor) then return file end
        end
      end
    end
  end

  function owner.open(visual)
    local active_id = session.active_session_id()
    local harness = active_id and session.harness_by_id[active_id]
    local failure = prompt_answer.unavailable(harness)
    if failure then notifications.warn(failure, "Forge diff question") return end
    local window = vim.api.nvim_get_current_win()
    local first, last = vim.api.nvim_win_get_cursor(window)[1] - 1
    if visual then first, last = document_commands.visual_row_range(window) else last = first end
    local anchor, context = captured_context(replica, first, last)
    if not anchor then notifications.warn("Select a file or diff line to ask about.", "Forge diff question") return end
    local excerpt = visual and document_commands.selection_lines(replica)
      or vim.api.nvim_buf_get_lines(replica.buffer, first, last + 1, true)
    local card
    local function placement()
      if not vim.api.nvim_win_is_valid(window) or vim.api.nvim_win_get_buf(window) ~= replica.buffer then return end
      local row = relocate(replica, anchor)
      if row then return row, 2, comment_box.inner_width(vim.api.nvim_win_get_width(window)) end
    end
    local function append(body)
      local unavailable = prompt_answer.unavailable(harness)
      if unavailable then notifications.error(unavailable, "Forge diff question") return false end
      local row, matched = relocate(replica, anchor)
      card = { anchor = anchor, row = row, matched = matched, body = { heading = "Diff question", markdown = true,
        body_lines = vim.split(body, "\n", { plain = true }) } }
      cards[#cards + 1] = card
      return true
    end
    require("forge.shared.comment_input").open({
      window = window, heading = "Diff question", state = owner, expand = function() return false end,
      placement = placement, append = append,
    }, true, function()
      local question = table.concat({
        "Answer this Forge Status question about the captured Git diff. Do not change files or the Git index.",
        assert(context),
        "Captured diff excerpt:\n" .. table.concat(vim.tbl_map(function(line) return "    " .. line end, excerpt), "\n"),
        table.concat(card.body.body_lines, "\n"),
      }, "\n\n")
      card.close = prompt_answer.submit(harness, question, function(update)
        local reply = { heading = "Diff answer" }
        if update.text or update.failure then
          reply.body_lines = vim.split(update.text or ("No answer · " .. update.failure), "\n", { plain = true })
        else
          reply.status = comment_model.status(harness, update.model)
          if update.label then
            table.insert(reply.status, 1, require("forge.shared.keymaps").winbar_separator)
            table.insert(reply.status, 1, { text = update.label, group = "ForgeStatusHint" })
          end
        end
        card.body.replies = { reply }
        draw(card)
      end)
    end, harness, { heading = "Diff question", filetype = "ForgeDiffQuestionInput", session_model = true, replica = replica })
  end

  function owner.close()
    for _, card in ipairs(cards) do if card.close then card.close() end end
    replica.after_commit = nil
  end
  return owner
end

return M
