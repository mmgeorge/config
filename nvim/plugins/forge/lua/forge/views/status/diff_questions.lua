local M = {}
local status_render = require("forge.views.status.render")
local projection = require("forge.node_projection")
local comments = require("forge.views.review.draft_comments")
local highlight = require("forge.shared.comment_highlights")
local buffer_view = require("forge.buffer_view")
local command = require("forge.command")
local notifications = require("forge.infra.notifications")
local session = require("forge.session")
local client = require("forge.client")
local diff_selection = require("forge.shared.diff_selection")
local review = require("forge.shared.review_threads")
local anchors = require("forge.views.status.discussion_anchor")

local namespace = vim.api.nvim_create_namespace("forge.status.diff_questions")

---@class ForgeStatusDiscussionScope
---@field workspace string
---@field base string
---@field checkout? string

---@return ForgeStatusDiscussionScope?
local function live_scope(replica)
  local inventory = replica.inventory
  if not inventory or not inventory.view then return end
  local context, head = inventory.context, inventory.head
  local workspace
  if inventory.view.kind == "status" and type(context) == "table" then
    workspace = context.workspace
  elseif inventory.view.kind == "comparison" then
    workspace = replica.workspace
  end

  if type(workspace) == "string" and head and type(head.object) == "string" then
    return { workspace = workspace, base = head.object, checkout = head.checkout }
  end
end

---@return ForgeReviewThreadScope?
local function review_scope(replica)
  local source = live_scope(replica)
  if not source then return end
  local view = replica.inventory.view
  if view.kind == "status" then
    return { kind = "worktree", workspace = source.workspace, head = source.base, checkout = source.checkout }
  elseif not view.worktree then
    return { kind = "commit", workspace = source.workspace, commit = source.base }
  elseif source.checkout and view.title then
    if #view.title >= 4 and source.base:sub(1, #view.title) == view.title:lower() then
      return { kind = "branch_commit", workspace = source.workspace, checkout = source.checkout, commit = source.base }
    end
    return { kind = "branch", workspace = source.workspace, checkout = source.checkout, reference = view.title }
  end
end

---@class ForgeStatusQuestionAnchor: ForgeDiffSelectionRow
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
---@field scope? ForgeStatusDiscussionScope
---@field fingerprint? string
---@field snapshot? ForgeStatusAnchorSnapshot
---@field line_range? integer[] Original one-based selection endpoints.
---@field generation? integer
---@field heading? boolean

---@class ForgeStatusQuestionCard
---@field anchor ForgeStatusQuestionAnchor
---@field annotation ForgeDraftComment
---@field context string
---@field excerpt string[]
---@field matched? boolean
---@field placement_file? integer
---@field original_text? string
---@field display_range? integer[]
---@field display_line? integer Zero-based fallback from the resolved anchor.
---@field thread ForgeReviewThread
---@field stop? fun()
---@field exchanges? ForgeInlineThreadExchange[]

local function file_fingerprint(model)
  local sequence = model.body and model.body.sequence
  local first = sequence and sequence:count() > 0 and sequence:at(0)
  return first and first.entry.metadata.diff_question_file or nil
end

local function capture(replica, row)
  local located = status_render.locate(replica, row, 0)
  if not located then return end
  local location = located.location
  local file = location and (location.kind == "file" and location.id or location.file)
  local model = file and replica.file[file]
  if not model then return end
  local entry = replica.source_entry[located.block]
  if not entry then return end
  local offset = located.position.row
  for _, gap in ipairs(entry.metadata.gaps or {}) do
    if gap.row == offset then return end
  end
  local before, after = diff_selection.coordinates(entry.metadata, offset)
  return { path = model.record.path, origin = type(model.record.origin) == "string" and model.record.origin or nil,
    commit = model.owner and model.owner.oid, file = file,
    section = model.record.section, comparison = model.owner and model.owner.oid or model.record.section,
    block = located.block, row = offset, text = entry.text[offset + 1],
    before = before, after = after, generation = model.record.generation,
    heading = location.kind == "file" or type(entry.metadata.node) == "table" or #(entry.metadata.fold or {}) > 0,
    scope = not model.owner and live_scope(replica) or nil,
    fingerprint = location.kind == "file" and file_fingerprint(model) or entry.metadata.diff_question_anchor
      or (before == nil) ~= (after == nil) and ("line:" .. (after and "new:" or "old:") .. (after or before)) or nil }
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
local function path_matches(record, anchor)
  return record.path == anchor.path or record.origin == anchor.path or record.path == anchor.origin
end

local function file_matches(model, anchor)
  return path_matches(model.record, anchor) and (model.owner and model.owner.oid) == anchor.commit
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
              local before, after = diff_selection.coordinates(entry.metadata, row - 1)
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

---Collect the selection's new-side rows as one contiguous source range, or nil
---when it spans files, gaps, a commit comparison, or only removed lines.
---@param replica ForgeStatusReplica
---@param first integer Zero-based first physical row.
---@param last integer Zero-based last physical row.
---@param workspace string
---@return string[]? fence Linked fence rows from `forge.shared.suggestion`.
local function source_selection(replica, first, last, workspace)
  local view = replica.inventory.view
  if view.kind == "comparison" and not view.worktree then return nil end
  local rows = {}
  for row = first, last do
    local current = capture(replica, row)
    if current and not current.heading and current.after ~= nil then
      rows[#rows + 1] = current
    end
  end
  local head = rows[1]
  if not head or head.commit ~= nil then return nil end
  local previous = head
  for index = 2, #rows do
    local current = rows[index]
    if current.file ~= head.file or current.after ~= previous.after + 1 then return nil end
    previous = current
  end
  local lines = {}
  for index, current in ipairs(rows) do lines[index] = current.text end
  return require("forge.shared.suggestion").source_fence({ workspace = workspace,
    path = vim.fs.joinpath(workspace, head.path), first_line = head.after + 1, lines = lines })
end

---Expose the linked-fence capture to unit tests.
---@param replica ForgeStatusReplica
---@param first integer
---@param last integer
---@param workspace string
---@return string[]?
function M._source_fence(replica, first, last, workspace)
  return source_selection(replica, first, last, workspace)
end

local function captured_context(replica, first, last, selection)
  local captured, location, anchor, line_range = diff_selection.capture(first, last, selection, function(row)
    return capture(replica, row)
  end)
  if not captured then return end
  anchor.line_range = line_range
  local repository = replica.inventory.context
  local workspace = type(repository) == "table" and repository.workspace or replica.workspace or replica.display_cwd
  local excerpt_lines = captured.excerpt
  local fence = type(workspace) == "string" and source_selection(replica, first, last, workspace) or nil
  if fence then
    excerpt_lines = vim.list_extend(vim.list_extend({}, captured.excerpt), { "", "Selected source:" })
    vim.list_extend(excerpt_lines, fence)
  end
  return anchor, "Repository: " .. tostring(workspace) .. "\nSelection: " .. location, excerpt_lines
end

local function source_label(anchor, display_line)
  local line = display_line and display_line + 1
  return diff_selection.label(anchor.path, anchor.line_range or line and { line, line })
end

---@param replica ForgeStatusReplica
---@return ForgeStatusDiffQuestions
function M.attach(replica)
  ---@class ForgeStatusDiffQuestions : ForgeCommentComposerState
  ---@field open fun(visual: boolean)
  ---@field close fun()
  ---@field archive_at_cursor fun(window: integer): boolean
  ---@field demand fun(done: table<integer|string, boolean>): integer|string?
  ---@field prepare fun(files: ForgeStatusFileRecord[], completed: table<integer, boolean>, ready: fun(targets: table))
  ---@field sync fun(window: integer, ready: fun())
  local owner = {}
  ---@type table<string, ForgeStatusQuestionCard>
  local cards = {}
  ---@type ForgeStatusQuestionCard[]
  local ordered = {}
  local source = {}
  local state
  local buf = replica.buffer
  local closed = false
  local scope_key, host_generation
  local load_token, loading_changes
  local current_scope, unsubscribe_scope
  local archiving = {}
  local indexed_rows = setmetatable({}, { __mode = "k" })

  local function matches_scope(scope)
    return vim.deep_equal(scope, live_scope(replica))
  end

  local mapping = anchors.attach(replica, function(scope)
    return not closed and matches_scope(scope)
  end, function() if state then comments.redraw(state) end end)

  function owner.prepare(files, completed, ready)
    local remaining = 1
    local function finish()
      remaining = remaining - 1
      if remaining ~= 0 then return end
      local targets = {}
      for _, card in ipairs(ordered) do
        local file = card.placement_file
        local thread = replica.status_cards and replica.status_cards.threads[card.annotation.id]
        if thread and completed[file] and matches_scope(card.anchor.scope) then
          local placement = mapping.prepared(file, card.anchor)
          if placement and placement.range then
            local target = targets[file] or {}
            targets[file] = target
            target[placement.side] = math.max(target[placement.side] or 0, placement.range[2])
          end
        end
      end
      ready(targets)
    end
    for _, record in ipairs(files) do
      local previous = replica.file[record.id]
      if completed[record.id] and (not previous or previous.record.generation ~= record.generation) then
        local selections = {}
        for _, card in ipairs(ordered) do
          local anchor = card.anchor
          if anchor.snapshot and anchor.snapshot.line_range and matches_scope(anchor.scope)
            and path_matches(record, anchor) then
            selections[#selections + 1] = anchor
          end
        end
        if #selections > 0 then
          remaining = remaining + 1
          mapping.prepare(record, selections, finish)
        end
      end
    end
    finish()
  end

  local function candidate_for(model, card)
    local anchor = card.anchor
    if anchor.fingerprint:match("^file:") then
      return { block = "file:" .. tostring(model.record.id), offset = 0, rank = 1, distance = 0, exact = true }
    end
    local placement = mapping.resolve(model, anchor)
    if placement == false then return nil, true end
    local body = model.body
    local index = indexed_rows[body]
    if not index or index.revision ~= body.revision or index.more ~= model.more then
      index = { revision = body.revision, more = model.more, rows = anchors.rows(model), matches = {} }
      indexed_rows[body] = index
    end
    local cached = index.matches[anchor]
    if cached and cached.placement == placement then return cached.candidate end
    local candidate = anchors.nearest(index.rows, anchor, placement, card.original_text or anchor.text, model.more)
    if placement then index.matches[anchor] = { placement = placement, candidate = candidate } end
    return candidate
  end

  local function locate_card(card)
    local anchor = card.anchor
    if anchor.scope and not matches_scope(anchor.scope) then return end
    if not anchor.scope then return relocate(replica, anchor) end
    local best, waiting
    for file, model in pairs(replica.file) do
      if not model.owner and file_matches(model, anchor) and model.body then
        local candidate, pending = candidate_for(model, card)
        waiting = waiting or pending
        if candidate then
          candidate.file = file
          candidate.preference = file == card.placement_file and 3 or model.record.section == anchor.section and 2
            or model.record.section == "unstaged" and 1 or 0
          if not best or candidate.rank > best.rank or candidate.rank == best.rank
            and (candidate.distance < best.distance or candidate.distance == best.distance
              and candidate.preference > best.preference) then
            best = candidate
          end
        end
      end
    end
    if not best or waiting and best.file ~= card.placement_file and not best.unchanged then return end
    if best.exact and not card.original_text then card.original_text = best.text end
    card.placement_file = best.file
    card.display_line, card.display_range = best.line, best.range
    if not best.block then return nil, false end
    -- Resolve the chosen source against this paint, even for a fold-only change.
    -- A hidden source stays attached and cannot borrow another file's screen row.
    return projected_row(replica, best.block, best.offset), best.exact or best.at_target and best.range ~= nil
  end

  local function watch_discussion(card, collapsed)
    if card.stop then card.stop() card.stop = nil end
    if collapsed then return end
    local scope = review_scope(replica)
    if not scope then return end
    card.stop = review.observe(scope, card.thread, function(exchanges, failure)
      if closed or cards[card.thread.thread_id] ~= card then return end
      if failure then notifications.error(failure, "Forge discussion") return end
      if not exchanges or vim.deep_equal(card.exchanges, exchanges) then return end
      card.exchanges = exchanges
      review.present(card.annotation, exchanges)
      for _, reply in ipairs(card.annotation.replies or {}) do
        if reply.suggestion then reply.suggestion.workspace = scope.workspace end
      end
      comments.redraw(state)
    end, function() return comments.thread_profile(state) end)
  end

  local function mount(window)
    if state then return end
    local outer_commit, retained
    local function before_render()
      outer_commit = replica.applying
      retained = not outer_commit and state and buffer_view.capture(replica, function() return true end,
        { cards_only = true, removed = {}, command = {} })
      replica.applying = true
      for _, card in ipairs(ordered) do
        local row, matched = locate_card(card)
        card.matched = matched
        local line = row and row + 1 or #source + 1
        card.annotation.source_line, card.annotation.end_source_line = line, line
      end
      return true
    end
    local function paint(_, _, projected)
      require("forge.views.status.position").cards(replica, projected)
      highlight.source(buf, namespace, source, projected)
      replica.changedtick = vim.api.nvim_buf_get_changedtick(buf)
      replica.applying = outer_commit
      if retained then buffer_view.restore(replica, retained) end
    end
    local function render_folded(snapshot)
      mapping.retire_files()
      for index = #source, 1, -1 do source[index] = nil end
      for _, block in ipairs(snapshot.block) do
        for offset, text in ipairs(block.text) do
          source[#source + 1] = { id = block.id .. ":" .. offset, text = text, source_line = #source + 1,
            hide_annotations = block.id:match("^file:") ~= nil and require("forge.nodes").closed(replica, block.id),
            block = block.id, metadata = block.metadata, position = { row = offset - 1, column = 0 } }
        end
      end
      if state then comments.redraw(state) return end
      state = comments.attach(buf, window, {}, {}, { heading = "Ask", popup_input = true, markdown = true,
        source_provider = function()
          local editor = replica.issues_editor
          if editor and editor.text then
            for _, row in ipairs(source) do if row.block == "status:context:issues" then row.text = editor.text break end end
          end
          return source
        end,
        source_label = function(annotation)
          local card = cards[annotation.id]
          if card.display_range then return diff_selection.label(card.anchor.path, card.display_range) end
          return source_label(card.anchor, card.display_line)
        end,
        thread_fold_changed = function(annotation, collapsed)
          local card = cards[annotation.id]
          if card then watch_discussion(card, collapsed) end
        end,
        before_render = before_render, after_render = paint,
        sync_editability = function()
          if replica.issues_editor then replica.issues_editor.sync() else vim.bo[buf].modifiable = false end
        end })
      require("forge.draft_source").attach(replica, state, function() return source end)
    end
    replica.render_folded, replica.source_projected, replica.projection_owns_row_marks = render_folded, true, true
    local snapshot = { document = replica.document, revision = replica.revision, block = require("forge.node_projection").committed_blocks(replica) }
    local result = require("forge.buffer").apply_projected_snapshot(replica, snapshot, function() render_folded(snapshot) end)
    return result.kind == "Applied"
  end

  local function upsert(thread, collapsed, anchor)
    local id = thread.thread_id
    local card = cards[id]
    if not card then
      local saved = thread.anchor
      anchor = anchor or { path = saved.path, fingerprint = saved.fingerprint, snapshot = saved.snapshot,
        line_range = saved.snapshot and saved.snapshot.line_range or saved.line_range, scope = live_scope(replica) }
      local annotation = { id = id, transient = true, readonly = true, source_line = #source + 1,
        heading = "Ask", body = thread.entries[1] and thread.entries[1].prompt or "" }
      card = { annotation = annotation, anchor = anchor, thread = thread, context = "", excerpt = {} }
      cards[id] = card
      ordered[#ordered + 1] = card
      state.annotation_list[#state.annotation_list + 1] = annotation
      state.folded_thread[id] = collapsed
    elseif vim.deep_equal(card.thread, thread) then
      return card
    end
    card.thread = thread
    watch_discussion(card, state.folded_thread[id])
    return card
  end

  local function prune(keep)
    if not state then return end
    for index = #ordered, 1, -1 do
      local card = ordered[index]
      local id = card.annotation.id
      if not keep[id] then
        watch_discussion(card, true)
        cards[id], state.folded_thread[id] = nil, nil
        table.remove(ordered, index)
        for position, annotation in ipairs(state.annotation_list) do
          if annotation == card.annotation then table.remove(state.annotation_list, position) break end
        end
      end
    end
  end

  local function accept_thread(thread)
    if thread.archived then
      if not cards[thread.thread_id] then return end
      local keep = {}
      for id in pairs(cards) do if id ~= thread.thread_id then keep[id] = true end end
      prune(keep)
    else
      if not state then
        local window = vim.fn.win_findbuf(buf)[1]
        if not window or not mount(window) then return end
      end
      upsert(thread, true)
    end
    comments.redraw(state)
  end

  -- When only a hunk moves, both sections keep the path and the destination can
  -- be folded. Load its diff without changing the user's fold choices.
  function owner.demand(done)
    for _, card in ipairs(ordered) do
      if not card.matched and not card.anchor.commit
        and (card.anchor.fingerprint or card.anchor.before or card.anchor.after)
        and (not card.anchor.scope or matches_scope(card.anchor.scope)) then
        for file, model in pairs(replica.file) do
          if not done[file] and file_matches(model, card.anchor)
            and not model.owner
            and (card.anchor.fingerprint or file ~= card.anchor.file) then return file end
        end
      end
    end
  end

  function owner.sync(window, ready)
    local scope, source_scope = review_scope(replica), live_scope(replica)
    local key = scope and vim.json.encode({ scope.kind, scope.workspace, scope.checkout or "",
      scope.reference or "", source_scope.base })
    local generation = client.host_get_generation()
    if key == scope_key and host_generation == generation then return end
    local same_review = vim.deep_equal(current_scope, scope) and generation == host_generation
    if same_review then
      for _, card in ipairs(ordered) do card.anchor.scope = source_scope end
    else
      prune({})
      if unsubscribe_scope then unsubscribe_scope() unsubscribe_scope = nil end
    end
    mapping.reset()
    scope_key, host_generation = key, generation
    current_scope = scope
    if state then comments.redraw(state) end
    if not scope then return end
    if not client.host_is_accepting() then
      scope_key = nil
      return
    end
    local token = {}
    load_token = token
    local published = {}
    loading_changes = published
    if not unsubscribe_scope then
      unsubscribe_scope = review.subscribe(scope, function(thread)
        if closed or not vim.deep_equal(review_scope(replica), scope) then return end
        if loading_changes then loading_changes[thread.thread_id] = thread end
        accept_thread(thread)
        if ready then ready() end
      end)
    end
    review.list(scope, function(threads, failure)
      if closed or load_token ~= token or scope_key ~= key or not vim.deep_equal(review_scope(replica), scope) then return end
      loading_changes = nil
      if failure or not threads then
        scope_key = nil
        notifications.error(failure or "Missing review threads", "Forge discussion")
        return
      end
      if not vim.api.nvim_win_is_valid(window) or vim.api.nvim_win_get_buf(window) ~= buf then
        window = vim.fn.win_findbuf(buf)[1]
      end
      if not window then scope_key = nil return end
      if #threads == 0 and not state then if ready then ready() end return end
      if not state and not mount(window) then return end
      local keep = {}
      for _, thread in ipairs(threads) do
        if not published[thread.thread_id] and not thread.archived then
          keep[thread.thread_id] = true
          upsert(thread, true)
        end
      end
      for id, thread in pairs(published) do
        if not thread.archived then keep[id] = true upsert(thread, true) end
      end
      prune(keep)
      comments.redraw(state)
      if ready then ready() end
    end)
  end

  function owner.archive_at_cursor(window)
    local annotation = comments.annotation_at_cursor(window)
    local card = annotation and cards[annotation.id]
    local scope = review_scope(replica)
    if not card or card.annotation ~= annotation or not scope then return false end
    local id = card.thread.thread_id
    if archiving[id] then return true end
    archiving[id] = true
    review.archive(scope, id, function(thread, failure)
      archiving[id] = nil
      if failure or not thread or not thread.archived then
        notifications.error(failure or "Forge did not confirm the thread archive", "Forge discussion")
        return
      end
      if closed or not vim.deep_equal(scope, review_scope(replica)) then return end
      accept_thread(thread)
    end)
    return true
  end

  function owner.open(visual)
    local active_id = session.active_session_id()
    local harness = active_id and session.harness_by_id[active_id]
    if not harness or not harness.session or harness.session.id ~= active_id then
      notifications.warn("Activate a Harness session before sending a review prompt.", "Forge discussion")
      return
    end
    local window = vim.api.nvim_get_current_win()
    local first, last, selection, visual_lines = diff_selection.region(window, visual)
    if first == nil or last == nil then return end
    local anchor, context, excerpt = captured_context(replica, first, last, selection)
    if not state then
      if not anchor then notifications.warn("Select a file or diff line to ask about.", "Forge diff question") return end
      if not mount(window) then return end
    end
    local target = comments.input_target(buf, nil, true)
    if not target then return end
    local parent = target.parent and cards[target.parent.id]
    if parent then
      anchor, context, excerpt = parent.anchor, parent.context, parent.excerpt
      if context == "" then
        local row = locate_card(parent)
        local physical = row and require("forge.buffer").physical_row(replica, row)
        if physical then
          local _, location, lines = captured_context(replica, physical, physical)
          context, excerpt = location, lines
        end
      end
    elseif anchor then
      local placement = target.placement
      target.placement = function()
        local row = relocate(replica, anchor)
        local _, indent, width = placement()
        if row and width then return require("forge.buffer").physical_row(replica, row), indent, width end
      end
    end
    local scope = review_scope(replica)
    if not anchor or not scope or not anchor.scope or not anchor.fingerprint or not context or not excerpt then
      notifications.warn("Select a changed line or a loaded file heading.", "Forge discussion")
      return
    end
    local label = parent and parent.display_range and diff_selection.label(anchor.path, parent.display_range)
      or source_label(anchor, parent and parent.display_line)
    local thread_id = parent and parent.thread.thread_id or command.identity()
    local attempt = {}
    local source_scope = parent and parent.thread.source_scope or vim.tbl_extend("force", anchor.scope, { kind = "status" })
    local function is_current()
      return not closed and matches_scope(anchor.scope) and vim.deep_equal(scope, review_scope(replica))
        and (not parent or cards[thread_id] == parent)
    end
    local function prepare(done)
      anchors.capture(replica, anchor, function(failure)
        if not failure and is_current() then mapping.remember(anchor) end
        done(failure or (not is_current() and "The reviewed source has changed." or nil))
      end)
    end
    require("forge.shared.comment_input").open(target, true, function() end, harness, {
      session_model = true, heading = "Ask", confirm_label = "Send review prompt",
      filetype = "ForgeDiffQuestionInput", source_caption = "Ask · " .. label, is_current = is_current,
      prepare_send = not parent and scope.kind ~= "commit" and prepare or nil,
      confirm = function(draft, done)
        local saved = parent and parent.thread.anchor or { kind = "status", path = anchor.path,
          fingerprint = anchor.fingerprint, line_range = anchor.line_range, snapshot = anchor.snapshot }
        local captured = { context }
        vim.list_extend(captured, excerpt)
        for index, entry in ipairs(parent and parent.thread.entries or {}) do
          local exchange = parent.exchanges and parent.exchanges[index]
          captured[#captured + 1] = "\nEarlier review prompt:\n" .. entry.prompt
          if exchange and exchange.response and exchange.response ~= "" then
            captured[#captured + 1] = "Earlier review answer:\n" .. exchange.response
          end
        end
        if parent and visual_lines then
          captured[#captured + 1] = "\nSelected thread text:"
          vim.list_extend(captured, visual_lines)
        end
        review.submit(scope, thread_id, source_scope, saved, table.concat(captured, "\n"), draft, attempt,
          function(thread, failure)
            if thread and not thread.archived and is_current() then
              local card = upsert(thread, false, anchor)
              card.context, card.excerpt = context, excerpt
              target.follow(card.annotation)
              comments.redraw(state)
            end
            done(failure)
          end)
      end,
    })
  end

  function owner.close()
    closed = true
    if unsubscribe_scope then unsubscribe_scope() end
    prune({})
    if state then
      comments.detach(buf, false)
    end
  end
  return owner
end

return M
