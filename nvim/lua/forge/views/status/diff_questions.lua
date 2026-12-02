local M = {}
local status_render = require("forge.status_render")
local projection = require("forge.node_projection")
local comments = require("forge.draft_comments")
local highlight = require("forge.shared.comment_highlights")
local markdown = require("forge.render.harness.markdown")
local buffer_view = require("forge.buffer_view")
local comment_model = require("forge.shared.comment_model")
local prompt_answer = require("forge.views.harness.prompt_answer")
local notifications = require("forge.infra.notifications")
local session = require("forge.session")
local client = require("forge.client")

local namespace = vim.api.nvim_create_namespace("forge.status.diff_questions")

---@class ForgeStatusDiffTarget
---@field owner "status_diff"
---@field action "ask"|"request_changes"
---@field context { location: string, excerpt: string[], quote?: string, thread: { request: string, replies: string[] }[] }
local function live_scope(replica)
  local inventory = replica.inventory
  if not inventory or not inventory.view or inventory.view.kind ~= "status" then return end
  local context, head = inventory.context, inventory.head
  if type(context) == "table" and type(context.workspace) == "string" and head and type(head.object) == "string" then
    return { workspace = context.workspace, base = head.object }
  end
end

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
---@field scope? {workspace: string, base: string}
---@field fingerprint? string
---@field generation? integer
---@field heading? boolean

---@class ForgeStatusQuestionCard
---@field anchor ForgeStatusQuestionAnchor
---@field annotation ForgeDraftComment
---@field context string
---@field excerpt string[]
---@field caption? string
---@field harness ForgeHarnessPresentationState
---@field parent? ForgeStatusQuestionCard
---@field matched? boolean
---@field close? fun()
---@field session_id? string
---@field input_id? string

local function coordinate(entry, row)
  local source = entry.metadata.source_anchor
  if not source or source == vim.NIL then return end
  local function line(range)
    return type(range) == "table" and math.min(range.start + row, range["end"] - 1) or nil
  end
  return line(source.before), line(source.after)
end

local function file_fingerprint(model)
  local sequence = model.body and model.body.sequence
  local first = sequence and sequence:count() > 0 and sequence:at(0)
  return first and first.entry.metadata.diff_question_file or nil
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
    before = before, after = after, generation = model.record.generation,
    heading = location.kind == "file" or type(entry.metadata.node) == "table" or #(entry.metadata.fold or {}) > 0,
    scope = not model.owner and live_scope(replica) or nil,
    fingerprint = location.kind == "file" and file_fingerprint(model) or entry.metadata.diff_question_anchor }
end

local function projected_row(replica, block, row)
  if not replica.sequence.node[block] then return end
  local mapping = replica.next_projection_mapping or replica.projection and replica.projection.mapping
  if mapping then row = projection.exact_position(mapping, block, row) end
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
    return projected_row(replica, selected_block, selected_row), best_distance == 0
  elseif file == anchor.file then
    local entry = replica.source_entry[anchor.block]
    if entry and entry.text[anchor.row + 1] == anchor.text then
      return projected_row(replica, anchor.block, anchor.row)
    end
  end
  if not anchor.block:match("^file:") then return end
  local file_block = "file:" .. (type(file) == "number" and string.format("%.0f", file) or file)
  return projected_row(replica, file_block, 0), best_distance == 0
end

local function number_ranges(numbers, side)
  if #numbers == 0 then return end
  table.sort(numbers)
  local span, first, last = {}, numbers[1], numbers[1]
  for index = 2, #numbers do
    local number = numbers[index]
    if number > last + 1 then
      span[#span + 1] = first == last and tostring(first) or ("%d–%d"):format(first, last)
      first = number
    end
    last = number
  end
  span[#span + 1] = first == last and tostring(first) or ("%d–%d"):format(first, last)
  local singular = #span == 1 and first == last
  return ("%s %s %s"):format(side, singular and "line" or "lines", table.concat(span, ", "))
end

local function captured_context(replica, first, last, selection)
  local anchor, change, files, by_file = nil, nil, {}, {}
  for row = first, last do
    local current = capture(replica, row)
    if current then
      if not anchor or current.before or current.after then anchor = current end
      if (current.before ~= nil) ~= (current.after ~= nil) then change = current end
      local file = by_file[current.file]
      if not file then
        file = { path = current.path, origin = current.origin, comparison = current.commit or current.section,
          before = {}, after = {}, lines = {} }
        by_file[current.file] = file
        files[#files + 1] = file
      end
      if not current.heading then
        local before, after = current.before, current.after
        local marker = before == nil and after ~= nil and "+" or after == nil and before ~= nil and "-" or " "
        local coordinates = {}
        if before ~= nil then
          coordinates[#coordinates + 1] = ("old:%d"):format(before + 1)
          file.before[#file.before + 1] = before + 1
        end
        if after ~= nil then
          coordinates[#coordinates + 1] = ("new:%d"):format(after + 1)
          file.after[#file.after + 1] = after + 1
        end
        local text = selection and selection[row - first + 1] or current.text
        file.lines[#file.lines + 1] = ("%s %s | %s"):format(marker, table.concat(coordinates, " "), text)
      end
    end
  end
  if not anchor then return end
  if change and change.file == anchor.file then anchor = change end
  local repository = replica.inventory.context
  local workspace = type(repository) == "table" and repository.workspace or replica.workspace or replica.display_cwd
  local labels, excerpt = {}, {}
  for _, file in ipairs(files) do
    local path = file.origin and ("%s -> %s"):format(file.origin, file.path) or file.path
    local old = number_ranges(file.before, "old")
    local new = number_ranges(file.after, "new")
    local ranges = old and new and old .. ", " .. new or old or new
    labels[#labels + 1] = path .. (ranges and " · " .. ranges or "")
    excerpt[#excerpt + 1] = ("File: %s (%s)"):format(path, file.comparison)
    vim.list_extend(excerpt, file.lines)
  end
  local caption = labels[1] .. (#labels > 1 and (" · +%d files"):format(#labels - 1) or "")
  return anchor, "Repository: " .. tostring(workspace) .. "\nSelection: " .. table.concat(labels, "; "), excerpt, caption
end

---@param replica ForgeStatusReplica
---@return ForgeStatusDiffQuestions
function M.attach(replica)
  ---@class ForgeStatusDiffQuestions : ForgeCommentComposerState
  ---@field open fun(visual: boolean, action: "ask"|"request_changes")
  ---@field close fun()
  ---@field demand fun(done: table<integer|string, boolean>): integer|string?
  ---@field sync fun(window: integer, ready: fun())
  local owner = {}
  ---@type table<string, ForgeStatusQuestionCard>
  local cards = {}
  local source = {}
  local state
  local buf = replica.buffer
  local closed = false
  local scope_key, loaded_session
  local by_input = {}
  local indexed_files, indexed_revision, indexed_rows

  local function matches_scope(scope)
    return vim.deep_equal(scope, live_scope(replica))
  end

  local function locate_card(card)
    local anchor = card.anchor
    if card.session_id ~= session.active_session_id() or anchor.scope and not matches_scope(anchor.scope) then return end
    if not anchor.scope then return relocate(replica, anchor) end
    if not anchor.fingerprint then
      local model = replica.file[anchor.file]
      if model and model.record.generation == anchor.generation and model.record.path == anchor.path then
        return projected_row(replica, anchor.block, anchor.row), true
      end
      return
    end
    if indexed_files ~= replica.file or indexed_revision ~= replica.publication_revision then
      indexed_files, indexed_revision, indexed_rows = replica.file, replica.publication_revision, {}
    end
    local rows = indexed_rows[anchor.path]
    if not rows then
      rows = {}
      indexed_rows[anchor.path] = rows
      for file, model in pairs(replica.file) do
        if not model.owner and model.record.path == anchor.path and model.body then
          local fingerprint = file_fingerprint(model)
          if fingerprint then
            rows[fingerprint] = rows[fingerprint] == nil and ("file:" .. tostring(file)) or false
          end
          for block, entry in pairs(model.body.block) do
            local key = entry.metadata.diff_question_anchor
            if key then rows[key] = rows[key] == nil and block or false end
          end
        end
      end
    end
    local block = rows[anchor.fingerprint]
    if block then return projected_row(replica, block, 0), true end
  end

  local function update_answer(card, update)
    if closed then return end
    local reply = { heading = "Diff answer" }
    if update.text or update.failure then
      reply.body_lines = vim.split(update.text or ("No answer · " .. update.failure), "\n", { plain = true })
    else
      reply.status = comment_model.status(card.harness, update.model)
      if update.label then
        table.insert(reply.status, 1, require("forge.shared.keymaps").winbar_separator)
        table.insert(reply.status, 1, { text = update.label, group = "ForgeStatusHint" })
      end
    end
    if vim.deep_equal(card.annotation.replies, { reply }) then return end
    card.annotation.replies = { reply }
    if state then comments.redraw(state) end
  end

  local function mount(window)
    if state then return end
    local outer_commit, retained
    local function before_render()
      outer_commit = replica.applying
      retained = not outer_commit and state and buffer_view.capture(replica, function() return true end)
      replica.applying = true
      for _, card in pairs(cards) do
        local row, matched = locate_card(card)
        card.matched = matched
        local line = row and row + 1 or #source + 1
        card.annotation.source_line, card.annotation.end_source_line = line, line
      end
    end
    local function paint(_, _, projected)
      highlight.source(buf, namespace, source, projected)
      local ranges = highlight.ranges(projected)
      for _, win in ipairs(vim.fn.win_findbuf(buf)) do markdown.render(buf, win, ranges) end
      replica.changedtick = vim.api.nvim_buf_get_changedtick(buf)
      replica.applying = outer_commit
      if retained then buffer_view.restore(replica, retained) end
    end
    local function render_folded(snapshot)
      for index = #source, 1, -1 do source[index] = nil end
      for _, block in ipairs(snapshot.block) do
        for offset, text in ipairs(block.text) do
          source[#source + 1] = { id = block.id .. ":" .. offset, text = text, source_line = #source + 1,
            hide_annotations = block.id:match("^file:") ~= nil and require("forge.nodes").closed(replica, block.id),
            block = block.id, metadata = block.metadata, position = { row = offset - 1, column = 0 } }
        end
      end
      if state then comments.redraw(state) return end
      state = comments.attach(buf, window, {}, {}, { heading = "Diff question", popup_input = true, markdown = true,
        source_provider = function()
          local editor = replica.issues_editor
          if editor and editor.text then
            for _, row in ipairs(source) do if row.block == "status:context:issues" then row.text = editor.text break end end
          end
          return source
        end,
        source_label = function(annotation) return cards[annotation.id].anchor.path end,
        before_render = before_render, after_render = paint,
        sync_editability = function()
          if replica.issues_editor then replica.issues_editor.sync() else vim.bo[buf].modifiable = false end
        end })
      require("forge.draft_source").attach(replica, state, source)
    end
    replica.render_folded, replica.source_projected, replica.projection_owns_row_marks = render_folded, true, true
    local snapshot = { document = replica.document, revision = replica.revision, block = require("forge.node_projection").committed_blocks(replica) }
    local result = require("forge.buffer").apply_projected_snapshot(replica, snapshot, function() render_folded(snapshot) end)
    return result.kind == "Applied"
  end

  -- When only a hunk moves, both sections keep the path and the destination can
  -- be folded. Load its diff without changing the user's fold choices.
  function owner.demand(done)
    for _, card in pairs(cards) do
      if card.session_id == session.active_session_id() and not card.matched and not card.anchor.commit
        and (card.anchor.fingerprint or card.anchor.before or card.anchor.after)
        and (not card.anchor.scope or matches_scope(card.anchor.scope)) then
        for file, model in pairs(replica.file) do
          if not done[file] and file_matches(model, card.anchor)
            and (not card.anchor.fingerprint or model.record.path == card.anchor.path)
            and (card.anchor.fingerprint or file ~= card.anchor.file) then return file end
        end
      end
    end
  end

  function owner.sync(window, ready)
    local active_id, scope = session.active_session_id(), live_scope(replica)
    local key = scope and vim.json.encode({ scope.workspace, scope.base })
    if active_id == loaded_session and key == scope_key then return end
    loaded_session, scope_key = active_id, key
    if state then comments.redraw(state) end
    local harness = active_id and session.harness_by_id[active_id]
    if not harness or not scope then return end
    if not client.host_is_accepting() then
      loaded_session, scope_key = nil, nil
      return
    end
    client.request({ session_id = active_id, method = "session.status.question.list", params = scope }, function(links, failure)
      if closed or loaded_session ~= active_id or scope_key ~= key or not matches_scope(scope) then return end
      if failure then notifications.error(failure, "Forge diff questions") return end
      if #links == 0 then return end
      if not vim.api.nvim_win_is_valid(window) or vim.api.nvim_win_get_buf(window) ~= buf then
        window = vim.fn.win_findbuf(buf)[1]
      end
      if not window then loaded_session, scope_key = nil, nil return end
      if not state and not mount(window) then return end
      for _, link in ipairs(links) do
        local id = active_id .. ":" .. link.input_id
        if not by_input[id] then
          local parent = link.parent_id and by_input[active_id .. ":" .. link.parent_id]
          if not link.parent_id or parent then
            local annotation = { id = id, transient = true, body = link.body, source_line = #source + 1,
              heading = "Diff question", parent_id = parent and parent.annotation.id }
            local card = { anchor = { path = link.path, fingerprint = link.anchor, scope = scope },
              context = link.context, excerpt = link.excerpt, caption = link.context:match("\nSelection: ([^\n]+)"),
              session_id = active_id, input_id = link.input_id,
              harness = harness, parent = parent, annotation = annotation }
            cards[id], by_input[id] = card, card
            state.annotation_list[#state.annotation_list + 1] = annotation
            card.close = prompt_answer.observe(harness, link.input_id, function(update) update_answer(card, update) end)
          end
        end
      end
      comments.redraw(state)
      if ready then ready() end
    end)
  end

  function owner.open(visual, action)
    local active_id = session.active_session_id()
    local harness = active_id and session.harness_by_id[active_id]
    local window = vim.api.nvim_get_current_win()
    local first, last = vim.api.nvim_win_get_cursor(window)[1] - 1
    local selection, visual_lines
    if visual then
      local mode = vim.fn.mode()
      local start, finish = vim.fn.getpos("v"), vim.fn.getpos(".")
      local options = { type = mode }
      local positions = vim.fn.getregionpos(start, finish, options)
      if #positions == 0 then return end
      first, last = positions[1][1][2] - 1, positions[#positions][2][2] - 1
      visual_lines = vim.fn.getregion(start, finish, options)
      if mode ~= "V" then selection = visual_lines end
    else last = first end
    local anchor, context, excerpt, caption = captured_context(replica, first, last, selection)
    if not state then
      local failure = prompt_answer.unavailable(harness)
      if failure then notifications.warn(failure, "Forge diff question") return end
      if not anchor then notifications.warn("Select a file or diff line to ask about.", "Forge diff question") return end
      if not mount(window) then return end
    end
    local parent, card
    local target = comments.input_target(buf, function(annotation)
      local unavailable = prompt_answer.unavailable(harness)
      if unavailable then notifications.error(unavailable, "Forge diff question") return false end
      annotation.transient = true
      card = { anchor = anchor, annotation = annotation, context = context, excerpt = excerpt, caption = caption,
        harness = harness, parent = parent, session_id = active_id }
      cards[annotation.id] = card
      return true
    end)
    if not target then return end
    parent = target.parent and cards[target.parent.id]
    local discussion_selection
    if parent then
      anchor, context, excerpt, harness = parent.anchor, parent.context, parent.excerpt, parent.harness
      active_id = parent.session_id
      caption = parent.caption or anchor.path
      if visual_lines then discussion_selection = table.concat(visual_lines, "\n") end
    elseif not anchor then
      notifications.warn("Select a file or diff line to ask about.", "Forge diff question") return
    else
      local placement = target.placement
      target.placement = function()
        local row = relocate(replica, anchor)
        local _, indent, width = placement()
        if row and width then return replica.physical_row(row), indent, width end
      end
    end
    local failure = prompt_answer.unavailable(harness)
    if failure then notifications.warn(failure, "Forge diff question") return end
    require("forge.shared.comment_input").open(target, true, function()
      ---@type ForgeStatusDiffTarget
      local submission = { owner = "status_diff", action = action,
        context = { location = assert(context), excerpt = excerpt, quote = discussion_selection, thread = {} } }
      local ancestors, ancestor = {}, parent
      while ancestor do ancestors[#ancestors + 1] = ancestor.annotation; ancestor = ancestor.parent end
      for index = #ancestors, 1, -1 do
        local message = ancestors[index]
        local replies = {}
        for _, reply in ipairs(message.replies or {}) do
          if reply.body_lines then replies[#replies + 1] = table.concat(reply.body_lines, "\n") end
        end
        submission.context.thread[#submission.context.thread + 1] = { request = message.body, replies = replies }
      end
      card.close, card.input_id = prompt_answer.submit(harness, card.annotation.body,
        function(update) update_answer(card, update) end, function(input_id)
          card.input_id = input_id
          by_input[active_id .. ":" .. input_id] = card
          if not anchor.scope or not anchor.fingerprint then return end
          client.request({ session_id = active_id, method = "session.status.question.save", params = {
            scope = anchor.scope, path = anchor.path, anchor = anchor.fingerprint, body = card.annotation.body,
            input_id = input_id, parent_id = parent and parent.input_id, context = context, excerpt = excerpt,
          } }, function(_, failure)
            if failure then notifications.error(failure, "Save Forge diff question") end
          end)
        end, submission)
    end, harness, { heading = "Diff question", filetype = "ForgeDiffQuestionInput", session_model = true,
      source_caption = (action == "ask" and "Ask" or "Request changes") .. " · " .. caption })
  end

  function owner.close()
    closed = true
    for _, card in pairs(cards) do if card.close then card.close() end end
    if state then
      comments.detach(buf, false)
      markdown.clear(buf)
    end
  end
  return owner
end

return M
