local rpc = require("forge.rpc")
local M = {}
local status_render = require("forge.status_render")
local projection = require("forge.node_projection")
local comments = require("forge.draft_comments")
local highlight = require("forge.shared.comment_highlights")
local buffer_view = require("forge.buffer_view")
local command = require("forge.command")
local notifications = require("forge.infra.notifications")
local session = require("forge.session")
local client = require("forge.client")
local input_rpc = require("forge.rpc.input")
local diff_selection = require("forge.shared.diff_selection")
local discussions = require("forge.shared.inline_thread")
local anchors = require("forge.views.status.discussion_anchor")

local namespace = vim.api.nvim_create_namespace("forge.status.diff_questions")

---@class ForgeStatusChangeLink
---@field session_id string
---@field exchange_id? string
---@field input_id string
---@field stream_id? string
---@field prompt string
---@field location? string Captured provider-facing source label.
---@field source ForgeStatusChangeSource

---@param write_link? ForgeInlineThreadLink
local function submit_change(destination, write_link, attempt, draft, context, done)
  local function apply(params)
    input_rpc.apply(destination, params,
      function(result, failure, detail)
        attempt.pending = type(detail) == "table" and detail.code == "outcome_unknown" and params or nil
        if not result and not failure then failure = "Harness did not acknowledge the change request" end
        local rejected = result and type(result.error) == "string" and result.error or nil
        done(failure or rejected, params.action.message.authored)
      end)
  end
  local function read_queue(reopen)
    input_rpc.get(destination,
      function(queue, failure, detail)
        if failure and reopen and type(detail) == "table" and detail.code == "session_not_active" then
          rpc.session.resume(destination, { session_id = destination },
            function(resumed, resume_failure)
              if resume_failure or not resumed then done(resume_failure or "Could not open the destination session")
              else read_queue(false) end
            end)
          return
        end
        if failure or not queue or type(queue.control_revision) ~= "number" then
          done(failure or "Harness input state is unavailable")
          return
        end
        if attempt.pending then apply(attempt.pending) return end
        local link = write_link
        if link then
          attempt.permission_id = attempt.permission_id or command.identity()
          rpc.active.permission_set(destination, {
            operation_id = attempt.permission_id, change = { kind = "enable_workspace_writes" },
          }, function(result, permission_failure, permission_detail)
            if not (result and result.state == "outcome_unknown")
              and not (type(permission_detail) == "table" and permission_detail.code == "outcome_unknown") then
              attempt.permission_id = nil
            end
            local rejected = result and type(result.error) == "string" and result.error or nil
            if permission_failure or rejected or not result or result.state ~= "completed" then
              done(permission_failure or rejected or "Harness did not enable workspace writes")
              return
            end
            link.read_only = false
            write_link = nil
            read_queue(false)
          end)
          return
        end
        apply(input_rpc.operation(queue, { kind = "submit", message = {
          id = attempt.input_id, intent = "queue", text = draft.text, attachments = draft.attachments, authored = draft,
        } }, { owner = "status_diff", action = "request_changes", context = context }))
      end)
  end
  read_queue(true)
end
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
  elseif inventory.view.kind == "comparison" and inventory.view.worktree and head and type(head.checkout) == "string" then
    workspace = replica.workspace
  end
  if type(workspace) == "string" and head and type(head.object) == "string" then
    return { workspace = workspace, base = head.object, checkout = head.checkout }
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
---@field responses? table<string, ForgeInlineThreadExchange[]>
---@field matched? boolean
---@field placement_file? integer
---@field original_text? string
---@field display_range? integer[]
---@field display_line? integer Zero-based fallback from the resolved anchor.
---@field change? ForgeStatusChangeLink
---@field handoffs? ForgeStatusChangeLink[]
---@field discussion? ForgeInlineThread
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
  ---@field open fun(visual: boolean, action: "ask"|"request_changes")
  ---@field close fun()
  ---@field archive_at_cursor fun(window: integer): boolean
  ---@field demand fun(done: table<integer|string, boolean>): integer|string?
  ---@field prepare fun(files: ForgeStatusFileRecord[], completed: table<integer, boolean>, ready: fun(targets: table))
  ---@field sync fun(window: integer, ready: fun())
  local owner = {}
  local present_discussion
  local threads = require("forge.shared.thread_view").attach(function(message)
    notifications.error(message, "Forge discussion")
  end, function(card) present_discussion(card) end)
  owner.archive_at_cursor = threads.archive_at_cursor
  ---@type table<string, ForgeStatusQuestionCard>
  local cards = threads.cards
  local source = {}
  local state
  local buf = replica.buffer
  local closed = false
  local scope_key, host_generation
  local current_scope
  local pending_change = {}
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
      for _, card in threads.each() do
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
        for _, card in threads.each() do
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

  local function present_change(card, change, nested)
    local exchanges = card.responses and card.responses[change.input_id]
    if not exchanges or not exchanges[1] then
      exchanges = { { prompt = change.prompt, prompt_stream_id = change.stream_id, exchange_id = change.exchange_id } }
    end
    local heading = change.exchange_id and "Request Changes" or "Request Changes · Queued"
    local annotation = nested and {} or card.annotation
    discussions.present(annotation, exchanges, change.session_id)
    if nested then
      local replies = card.annotation.replies
      replies[#replies + 1] = { heading = heading, body_lines = vim.split(annotation.body, "\n", { plain = true }),
        message = annotation.message }
      vim.list_extend(replies, annotation.replies)
    else
      annotation.heading = heading
    end
  end

  present_discussion = function(card)
    if card.change then return present_change(card, card.change, false) end
    local discussion_id = card.discussion.link.fork_session_id
    local exchanges = card.exchanges or {}
    local headings = {}
    for _, change in ipairs(card.handoffs or {}) do
      if change.session_id == discussion_id then headings[change.input_id] = "Request Changes" end
    end
    discussions.present(card.annotation, exchanges, discussion_id, false, headings)
    if not card.handoffs then return end
    local displayed = {}
    for _, exchange in ipairs(exchanges) do
      if exchange.input_id then displayed[exchange.input_id] = true end
    end
    for _, change in ipairs(card.handoffs) do
      if change.session_id ~= discussion_id or not displayed[change.input_id] then
        present_change(card, change, true)
      end
    end
  end

  local function watch_discussion(card, collapsed)
    threads.observe(card, state, not collapsed)
  end

  local function mount(window)
    if state then return end
    local outer_commit, retained
    local function before_render()
      outer_commit = replica.applying
      retained = not outer_commit and state and buffer_view.capture(replica, function() return true end,
        { cards_only = true, removed = {}, command = {} })
      replica.applying = true
      for _, card in threads.each() do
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
      require("forge.draft_source").attach(replica, state, source)
    end
    replica.render_folded, replica.source_projected, replica.projection_owns_row_marks = render_folded, true, true
    local snapshot = { document = replica.document, revision = replica.revision, block = require("forge.node_projection").committed_blocks(replica) }
    local result = require("forge.buffer").apply_projected_snapshot(replica, snapshot, function() render_folded(snapshot) end)
    return result.kind == "Applied"
  end

  local function add_discussion(discussion, anchor, collapsed, opening)
    local id = discussion.link.fork_session_id
    if cards[id] then return cards[id] end
    local annotation = { id = id, transient = true, readonly = true, body = opening or "",
      source_line = #source + 1, heading = "Ask" }
    local card = { anchor = anchor, annotation = annotation, discussion = discussion, context = "",
      excerpt = {} }
    threads.insert(id, card)
    state.folded_thread[id] = collapsed
    state.annotation_list[#state.annotation_list + 1] = annotation
    return card
  end

  local function attach_change(change, scope, collapsed)
    if threads.archived[change.session_id] or threads.archived[change.source.discussion_session_id] then return end
    pending_change[change.input_id] = not change.exchange_id and change or nil
    local parent_id = change.source.discussion_session_id
    local parent = parent_id and cards[parent_id]
    if parent and parent.anchor.path == change.source.path and parent.anchor.fingerprint == change.source.fingerprint then
      local pending = parent.handoffs or {}
      local index
      for candidate, item in ipairs(pending) do
        if item.input_id == change.input_id then index = candidate break end
      end
      pending[index or #pending + 1] = change
      parent.handoffs = pending
      present_discussion(parent)
      watch_discussion(parent, state.folded_thread[parent.annotation.id])
      return
    end
    local card = cards[change.input_id]
    if not card then
      local first, last
      if change.location then
        first, last = change.location:match("\nAnchor: [^\n]*:(%d+)%-(%d+)$")
        first = first or change.location:match("\nAnchor: [^\n]*:(%d+)$")
      end
      local annotation = { id = change.input_id, transient = true, readonly = true,
        source_line = #source + 1, body = change.prompt }
      card = { annotation = annotation,
        anchor = { path = change.source.path, fingerprint = change.source.fingerprint, snapshot = change.source.snapshot,
          line_range = change.source.snapshot and change.source.snapshot.line_range
            or first and { tonumber(first), tonumber(last or first) } or nil, scope = scope },
        context = "", excerpt = {} }
      threads.insert(change.input_id, card)
      state.annotation_list[#state.annotation_list + 1] = annotation
      state.folded_thread[change.input_id] = collapsed
    end
    card.change = change
    present_discussion(card)
    watch_discussion(card, state.folded_thread[card.annotation.id])
  end

  local function prune_changes(scope, keep)
    local changed = false
    for index = #state.annotation_list, 1, -1 do
      local annotation = state.annotation_list[index]
      local card = cards[annotation.id]
      if card and (not scope or vim.deep_equal(card.anchor.scope, scope)) then
        if card.handoffs then
          local count = #card.handoffs
          card.handoffs = vim.tbl_filter(keep, card.handoffs)
          if #card.handoffs ~= count then
            present_discussion(card)
            watch_discussion(card, state.folded_thread[annotation.id])
            changed = true
          end
        end
        if threads.archived[annotation.id] or card.change and not keep(card.change) then
          threads.remove(annotation.id)
          state.folded_thread[annotation.id] = nil
          table.remove(state.annotation_list, index)
          changed = true
        end
      end
    end
    return changed
  end

  local change_revision = 0
  local function read_changes(scope, generation, window, ready)
    change_revision = change_revision + 1
    local revision = change_revision
    rpc.status_change_list(vim.tbl_extend("force", scope, { kind = "status" }),
      function(changes, failure)
        if closed or revision ~= change_revision or generation ~= host_generation or not matches_scope(scope) then return end
        if failure then notifications.error(failure, "Forge change requests") return end
        if not state and (#changes == 0 or not mount(window)) then return end
        local retained = {}
        for _, change in ipairs(changes) do
          retained[change.input_id] = true
          attach_change(change, scope, true)
        end
        prune_changes(scope, function(change)
          if retained[change.input_id] then return true end
          pending_change[change.input_id] = nil
          return false
        end)
        comments.redraw(state)
        if ready then ready() end
      end)
  end

  local refreshing_changes = false
  local unsubscribe = client.session_events_subscribe(function(event, payload, session_id)
    if event ~= "activity_changed" and event ~= "input_changed" and event ~= "provider_event" then return end
    if event == "provider_event" and payload.kind ~= "turn_started" then return end
    if refreshing_changes or not current_scope then return end
    for _, change in pairs(pending_change) do
      if change.session_id == session_id then
        refreshing_changes = true
        vim.schedule(function()
          refreshing_changes = false
          local window = vim.fn.win_findbuf(buf)[1]
          if not closed and current_scope and window then read_changes(current_scope, host_generation, window) end
        end)
        return
      end
    end
  end)

  -- When only a hunk moves, both sections keep the path and the destination can
  -- be folded. Load its diff without changing the user's fold choices.
  function owner.demand(done)
    for _, card in threads.each() do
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
    local scope = live_scope(replica)
    local key = scope and vim.json.encode({ scope.workspace, scope.base, scope.checkout })
    local generation = client.host_get_generation()
    if key == scope_key and host_generation == generation then return end
    for _, card in threads.each() do
      watch_discussion(card, true)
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
    local source_scope = vim.tbl_extend("force", scope, { kind = "status" })
    rpc.thread_list(source_scope, function(links, failure)
      if closed or host_generation ~= generation or scope_key ~= key or not matches_scope(scope) then return end
      if failure then notifications.error(failure, "Forge discussions") return end
      if not vim.api.nvim_win_is_valid(window) or vim.api.nvim_win_get_buf(window) ~= buf then
        window = vim.fn.win_findbuf(buf)[1]
      end
      if not window then scope_key = nil return end
      if #links == 0 then read_changes(scope, generation, window, ready) return end
      if not state and not mount(window) then return end
      for _, link in ipairs(links) do
        if not threads.archived[link.fork_session_id] then
          local anchor = link.source_anchor
          local discussion = discussions.capture({ scope = source_scope, anchor = anchor, label = anchor.path },
            link.origin_session_id, link)
          local card = add_discussion(discussion, { path = anchor.path, fingerprint = anchor.fingerprint,
            line_range = anchor.snapshot and anchor.snapshot.line_range or anchor.line_range,
            snapshot = anchor.snapshot, scope = scope }, true)
          if not state.folded_thread[card.annotation.id] then watch_discussion(card, false) end
        end
      end
      comments.redraw(state)
      if ready then ready() end
      read_changes(scope, generation, window, ready)
    end)
  end

  function threads.archive_changed(id, archived)
    if not archived then
      scope_key = nil
      local window = vim.fn.win_findbuf(buf)[1]
      if window and current_scope then owner.sync(window) end
      return
    end
    if not state then return end
    local changed = prune_changes(nil, function(change)
      if change.session_id ~= id and change.source.discussion_session_id ~= id then return true end
      pending_change[change.input_id] = nil
      return false
    end)
    if changed then comments.redraw(state) end
  end

  function owner.open(visual, action)
    local active_id = session.active_session_id()
    local harness = active_id and session.harness_by_id[active_id]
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
    local scope = anchor and anchor.scope
    if not anchor or not scope or not anchor.fingerprint or not context or not excerpt then
      notifications.warn("Select a changed line or a loaded file heading.", "Forge discussion")
      return
    end
    local ask = action == "ask"
    local heading = ask and "Ask" or "Request Changes"
    local label = parent and parent.display_range and diff_selection.label(anchor.path, parent.display_range)
      or source_label(anchor, parent and parent.display_line)
    local function prepare(destination)
      if parent then
        destination.snapshot = anchor.snapshot
        return
      end
      return function(done)
        anchors.capture(replica, anchor, function(failure)
          if not failure then
            destination.snapshot = anchor.snapshot
            if not closed and matches_scope(anchor.scope) then mapping.remember(anchor) end
          end
          done(failure)
        end)
      end
    end
    local function open(options)
      options.heading = heading
      options.filetype = "ForgeDiffQuestionInput"
      options.source_caption = heading .. " · " .. label
      options.is_current = function() return not closed end
      require("forge.shared.comment_input").open(target, ask, function() end, harness, options)
    end
    local discussion = parent and parent.discussion
    if ask then
      if not discussion then
        discussion = discussions.capture({
          scope = vim.tbl_extend("force", scope, { kind = "status" }),
          anchor = { kind = "status", path = anchor.path, fingerprint = anchor.fingerprint, line_range = anchor.line_range },
          label = label, session_name = "diff@" .. label,
          context = context .. "\n" .. table.concat(excerpt, "\n"),
        }, active_id)
      else
        local origin = discussion.link.origin_session_id
        harness = session.harness_by_id[discussion.link.fork_session_id]
          or (origin and session.harness_by_id[origin])
      end
      open({
        discussion = discussion, discussion_quote = parent and visual_lines or nil,
        prepare_send = prepare(discussion.link.source_anchor),
        discussion_sent = function(sent)
          if closed or threads.archived[discussion.link.fork_session_id] then return end
          local accepted = add_discussion(discussion, anchor, false, sent and sent.text)
          if context then accepted.context, accepted.excerpt = context, excerpt end
          target.follow(accepted.annotation)
          watch_discussion(accepted, state.folded_thread[accepted.annotation.id])
          comments.redraw(state)
        end,
      })
      return
    end
    local discussion_selection = parent and visual_lines and table.concat(visual_lines, "\n") or nil
    local destination = active_id or (discussion and discussion.link.fork_session_id)
    if not destination then
      notifications.warn("Activate a Harness session before requesting changes.", "Request Changes")
      return
    end
    harness = session.harness_by_id[destination]
    local change_source = { workspace = scope.workspace, base = scope.base, checkout = scope.checkout, path = anchor.path,
      fingerprint = anchor.fingerprint,
      discussion_session_id = discussion and discussion.link.fork_session_id }
    local attempt = { input_id = command.identity() }
    open({
      session_model = true,
      prepare_send = prepare(change_source),
      confirm = function(draft, done)
        local function deliver(exchanges, failure)
          if failure then done(failure) return end
          local thread = {}
          discussions.handoff(exchanges or {}, target.reply_index, false, function(kind, body)
            if kind == "Question" then
              thread[#thread + 1] = { request = body, replies = {} }
            elseif thread[#thread] then
              local replies = thread[#thread].replies
              replies[#replies + 1] = kind == "Steer" and ("Steer\n" .. body) or body
            end
          end)
          if parent and parent.change then thread[1] = { request = parent.change.prompt, replies = {} } end
          local captured_context = exchanges and exchanges[1] and exchanges[1].opening_context
          local captured_excerpt = type(captured_context) == "string"
            and vim.split(captured_context, "\n", { plain = true }) or excerpt or {}
          local location = type(captured_context) == "string" and anchor.path or context
          if anchor.line_range then location = location .. "\nAnchor: " .. diff_selection.label(anchor.path, anchor.line_range) end
          submit_change(destination, not active_id and discussion and discussion.link or nil, attempt, draft, {
            location = location, excerpt = captured_excerpt,
            quote = discussion_selection, thread = thread, source = change_source }, function(send_failure, sent)
            if not send_failure and not closed then
              attach_change({ session_id = destination, input_id = attempt.input_id, prompt = sent.text,
                source = change_source, location = location }, scope, false)
              comments.redraw(state)
              read_changes(scope, host_generation, window)
            end
            if not send_failure and not vim.deep_equal(draft, sent) then
              attempt.input_id = command.identity()
              done("Harness confirmed the earlier request. Send again to queue the revised draft.")
              return
            end
            done(send_failure)
          end)
        end
        if discussion and not attempt.pending then discussions.read(discussion.link, deliver, true) else deliver({}) end
      end,
    })
  end

  function owner.close()
    closed = true
    unsubscribe()
    threads.close()
    if state then
      comments.detach(buf, false)
    end
  end
  return owner
end

return M
