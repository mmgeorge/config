local M = {}
local buffer = require("forge.buffer")
local windows = require("forge.buffer_view")
local Sequence = require("forge.block_sequence")
local nodes = require("forge.nodes")
local decorations = require("forge.decorations")
local history = require("forge.status_history")
local cooperative = require("forge.cooperative")
local empty_metadata = { target = {}, decoration = {}, editable_region = {} }
local empty_map = {}
local maximum = 9007199254740991
local section_order = { "unstaged", "staged", "conflicted", "ignored" }
local section_label = { unstaged = "Unstaged changes", staged = "Staged changes", conflicted = "Conflicted files", ignored = "Ignored changes" }

---@class ForgeStatusFileRecord
---@field id integer
---@field generation integer
---@field section string
---@field change string
---@field path string
---@field origin? string
---@field untracked boolean
---@field stats {state: string, added?: integer, deleted?: integer}
---@field header {text: string, capture: string}[]

---@class ForgeStatusFileModel
---@field record ForgeStatusFileRecord
---@field display_path string
---@field width integer
---@field header table
---@field ordinal? integer Index in the live inventory.
---@field count? string[][] Display-only suffix for this generation, empty for an unavailable count.
---@field count_display? {width: integer, count: string[][]?, chunks: string[][]}
---@field count_retry_epoch? integer Last refresh at which this file's count read was discarded.
---@field body? ForgeBufferFragment
---@field more? boolean Further source pages remain in this generation.
---@field recovering? boolean
---@field owner? ForgeStatusCommitComparison
---@field comparison_ordinal? integer Offset in a history document's file inventory.
---@field region? { blocks: table[], source: ForgeBufferFragment } Source for toggling a retained body.

---@class ForgeStatusInput
---@field document string
---@field revision integer
---@field view string
---@field sequence integer
---@field action string
---@field location table Semantic header identity or validated body-relative position.

---@class ForgeStatusReplica
---@field position_policy table
---@field advance table<integer, table>
---@field reading table<integer, table>
---@field status_cards? table
---@field view_transaction? boolean
---@field source_entry table<string, table>
---@field source_layout? boolean
---@field layout_owns_row_marks? boolean
---@field decoration_location? fun(row: integer): ForgeDraftSourceIdentity?
---@field source_fold table
---@field block_view? table
---@field presentation_regions? {head: table[], tail: table[], prefix_count?: integer, tail_count?: integer, tail_stale?: boolean}
---@field expand_region? fun(identity: string, expanded: boolean): boolean?
---@field source_block_cache? table<string, table>
---@field document string
---@field buffer integer
---@field display_cwd? string
---@field workspace? string
---@field revision? integer
---@field status string
---@field file table<integer|string, ForgeStatusFileModel>
---@field commit table<string, ForgeStatusCommitComparison>
---@field root ForgeBlockSequence
---@field sequence table
---@field block table<string, table>
---@field body_owner table<string, integer|string>
---@field stash? ForgeStashEntry[]
---@field stash_raw? table
---@field active_stash? string
---@field pending_stash? string
---@field inventory table
---@field presentation table
---@field width integer
---@field count_heading fun(model: ForgeStatusFileModel): string[][]
---@field context_width? integer
---@field row_count integer
---@field retain_removed_position boolean
---@field fold table
---@field changedtick integer
---@field publication_revision integer Advances after every committed buffer update, including body-only updates.
---@field namespace integer
---@field marks table<string, integer[]>
---@field sentinel? integer
---@field notice fun(message: string)
---@field recover_body? fun(file: integer|string, generation: integer)
---@field applying? boolean
---@field locate fun(row: integer, column: integer): table?
---@field capture fun(view: ForgeInputView, action: string): ForgeStatusInput?, string?
---@field header_text fun(row: integer): table?
---@field draw_header fun(row: integer, namespace: integer): boolean
---@field issues_editor? ForgeStatusIssuesEditor

local function counter(value)
  assert(type(value) == "number" and value >= 0 and value <= maximum and value == math.floor(value), "invalid status counter")
  return value
end

local function optional(value) return value ~= vim.NIL and value or nil end
local function identity_text(id) return type(id) == "number" and string.format("%.0f", id) or id end
local function file_key(id) return "file:" .. identity_text(id) end

local function elapsed(started) return math.floor((vim.uv.hrtime() - started) / 1000) end

local function trace(session, event, fields)
  fields.document = session.document
  require("forge.startup_log").write(event, fields)
end

local function entry(text, chunk, location, kind)
  return { text = text, chunk = chunk, location = location, kind = kind, row_count = #text,
    metadata = empty_metadata, row_layout = empty_map, source_overlay_row = empty_map }
end

local function relative_file_path(session, snapshot, path)
  local context = optional(snapshot.context)
  local workspace = context and context.workspace or session.workspace
  if type(workspace) ~= "string" or type(session.display_cwd) ~= "string" then return path end
  if workspace == session.display_cwd then return path end
  local absolute = vim.fs.normalize(vim.fs.joinpath(workspace, path), { expand_env = false })
  local base, parents = vim.fs.normalize(session.display_cwd, { expand_env = false }), 0
  local windows = vim.fn.has("win32") == 1
  local comparison = windows and absolute:lower() or absolute
  while true do
    local prefix = base:sub(-1) == "/" and base or base .. "/"
    local compared_base = windows and base:lower() or base
    local compared_prefix = windows and prefix:lower() or prefix
    if comparison == compared_base then
      return parents == 0 and "." or string.rep("../", parents):sub(1, -2)
    end
    if comparison:sub(1, #compared_prefix) == compared_prefix then
      return string.rep("../", parents) .. absolute:sub(#prefix + 1)
    end
    local parent = vim.fs.dirname(base)
    if not parent or parent == base then return absolute end
    base, parents = parent, parents + 1
  end
end

local cells = vim.fn.strdisplaywidth
local display_text = require("forge.render.display_text")
local function header_text(record, display_path, width, chunks, count)
  counter(record.id)
  counter(record.generation)
  assert(type(record.path) == "string" and not record.path:find("[\n\r%z]"), "invalid status display path")
  assert(section_label[record.section] or record.section == "untracked", "unknown status section")
  assert(type(record.header) == "table" and #record.header > 0, "missing native file header")
  local prefix, path, suffix = {}, nil, {}
  local prefix_width, suffix_width = 0, 0
  for _, segment in ipairs(record.header) do
    assert(type(segment.text) == "string" and not segment.text:find("[\n\r%z]"), "invalid file header text")
    assert(type(segment.capture) == "string", "invalid file header highlight")
    if not path and segment.capture == "ForgeStatusPath" then
      local start = assert(segment.text:find(record.path, 1, true), "missing status heading path")
      path = { segment.text:sub(1, start - 1), segment.capture }
      prefix_width = prefix_width + cells(path[1])
    elseif not path then
      prefix[#prefix + 1] = { segment.text, segment.capture }
      prefix_width = prefix_width + cells(segment.text)
    elseif not count then
      suffix[#suffix + 1] = { segment.text, segment.capture }
    end
  end
  assert(path, "missing status path segment")
  suffix = count or suffix
  for _, chunk in ipairs(suffix) do suffix_width = suffix_width + cells(chunk[1]) end
  display_path = display_path:gsub("\t", "\\t")
  local minimum_path = math.min(cells(display_path), cells("…") + 1)
  if prefix_width + suffix_width + minimum_path > width then suffix, suffix_width = {}, 0 end
  if prefix_width + minimum_path > width then prefix, prefix_width, path[1] = {}, 0, "" end
  display_path = display_text.clip_path_tail(display_path, width - prefix_width - suffix_width)
  path[1] = path[1] .. display_path
  prefix[#prefix + 1] = path
  vim.list_extend(prefix, suffix)
  local line = ""
  for _, chunk in ipairs(prefix) do
    line = line .. chunk[1]
    if chunks then chunks[#chunks + 1] = chunk end
  end
  return line
end

local compact_header = require("forge.status_collapsed").factory(header_text)
local function file_header(record, body, key, display_path, width)
  local chunk = {}
  local line = header_text(record, display_path, width, chunk)
  local header = entry({ line }, { chunk }, { kind = "file", id = key or record.id }, "file")
  header.file = key or record.id
  header.row_count = body and body.row_count > 0 and 1 + body.row_count or 2
  return header
end

local function context_entry(role, label, values, width)
  local prefix = label ~= "" and string.format("%-8s", label .. ":") or ""
  local chunk = { { prefix, "ForgeStatusLabel" } }
  vim.list_extend(chunk, values)
  local parts = {}
  for index, value in ipairs(chunk) do parts[index] = value[1] end
  local text = table.concat(parts)
  assert(not text:find("[%z\r\n]"), "invalid status context text")
  if role == "head" or role == "upstream" or role == "push" then
    local visible, retained = display_text.truncate_display_text(text, width)
    if retained < #text then
      -- Keep complete highlights and give the ellipsis the first omitted character's color.
      local offset = 0
      for index, part in ipairs(chunk) do
        if offset + #part[1] > retained then
          chunk[index] = { visible:sub(offset + 1), part[2] }
          for tail = #chunk, index + 1, -1 do chunk[tail] = nil end
          break
        end
        offset = offset + #part[1]
      end
      text = visible
    end
  end
  return entry({ text }, { chunk }, { kind = "context", role = role }, "context")
end

---@param commit ForgeRepoStatusReference
---@return string[][]
local function commit_chunks(commit)
  local chunks = {}
  for index, part in ipairs(commit.summary) do
    chunks[index] = { part.text, part.capture }
  end
  return chunks
end

local function summary_chunks(summary, failure_text)
  summary = summary or {}
  if summary.state == "generating" then
    return { { require("forge.render.generation_progress").text(summary), "ForgeStatusFetching" } }
  end
  local text = summary.text and summary.text:match("[^\n]*") or ""
  local capture = "ForgeStatusPR"
  if text == "" then
    if failure_text and (summary.state == "error" or summary.state == "unavailable") then
      return { { failure_text, "ForgeStatusObjectId" } }
    end
    text = ({ fetching = "...fetching...", error = "error", unavailable = "unavailable" })[summary.state] or "none"
    capture = summary.state == "error" and "ErrorMsg" or (summary.state == "fetching" or summary.state == "generating") and "ForgeStatusFetching" or "ForgeStatusObjectId"
  end
  if summary.state == "closed" then text = text .. " [closed]" end
  return { { text, capture } }
end

---@param summary {state:string,text:string}
---@return table[]
function M.pr_chunks(summary)
  return summary_chunks(summary, "none")
end

local function context_entries(session, context)
  local leading, recent = {}, {}
  local function append(collection, role, label, chunks)
    collection[#collection + 1] = { id = "status:context:" .. role,
      entry = context_entry(role, label, chunks, session.width) }
  end
  local head = optional(context.head)
  append(leading, "head", "Head", head and commit_chunks(head)
    or { { (optional(context.branch) or "(detached)") .. " (no commits)", "ForgeStatusPR" } })
  for _, role in ipairs({ "upstream", "push" }) do
    local commit = optional(context[role])
    local remote = session.presentation.remote_action
    if remote and role == (remote.action == "push" and "push" or "upstream") then
      append(leading, role, role == "upstream" and "Merge" or "Push", { { remote.status, "ForgeStatusFetching" } })
    elseif commit then append(leading, role, role == "upstream" and "Merge" or "Push", commit_chunks(commit)) end
  end
  append(leading, "pr", "PR", M.pr_chunks(session.presentation.pr))
  local about = session.presentation.about
  if context.merge and not vim.deep_equal(context.merge, about and about.merge) then
    about = { state = "ready", text = context.merge.subject or "Merge in progress" }
  elseif not context.merge and about and about.merge then
    about = nil
  end
  append(leading, "about", "About", summary_chunks(about))
  local issues = {}
  for _, number in ipairs(context.issues) do issues[#issues + 1] = "#" .. number end
  append(leading, "issues", "Issues", { { #issues > 0 and table.concat(issues, " ") or "none",
    #issues > 0 and "ForgeStatusPR" or "ForgeStatusObjectId" } })
  if session.issues_editor and session.issues_editor.text then
    local text = session.issues_editor.text
    leading[#leading].entry = entry({ text }, { { { text, "ForgeStatusPR" } } }, { kind = "context", role = "issues" }, "context")
  end
  for _, commit in ipairs(context.recent) do
    append(recent, "recent:" .. commit.oid, "", { { commit.oid:sub(1, 7), "ForgeStatusObjectId" },
      { "  " .. commit.reference .. " " .. commit.subject, "ForgeStatusPR" } })
  end
  return leading, recent
end

local function prepare(session, snapshot, checkpoint, totals, candidates)
  local publication_revision = session.publication_revision
  assert(snapshot.document == session.document, "status document differs")
  counter(snapshot.revision)
  assert(not session.revision or snapshot.revision >= session.revision, "stale status snapshot")
  local entries, file, block, body_owner, record, changed = {}, {}, {}, {}, {}, {}
  local function push(id, value)
    assert(not block[id], "duplicate status node")
    block[id] = value
    entries[#entries + 1] = { id = id, entry = value, boundary = {} }
    return entries[#entries]
  end
  local function fold(id, owner, start, endpoint, finish, closed)
    record[id] = { owner = owner.id, fold = { id = id, start = { row = start, column = 0 },
      ["end"] = { block = endpoint.id, position = { row = finish, column = 0 } }, closed = closed } }
    owner.boundary["start:" .. id] = { row = start, delta = 1 }
    endpoint.boundary["end:" .. id] = { row = finish, delta = -1 }
    if not session.fold or not session.fold.record[id] then changed[id] = true end
  end
  local context = optional(snapshot.context)
  local leading, recent = {}, {}
  if context then
    leading, recent = context_entries(session, context)
    for _, value in ipairs(leading) do push(value.id, value.entry) end  else
    local view, head = snapshot.view, snapshot.head
    local text
    if view.kind == "comparison" then text = view.worktree and ("Diff:   " .. view.title .. " -> working tree") or ("Commit: " .. view.title)
    elseif head.state == "unborn" then text = head.reference .. " (unborn)"
    elseif head.state == "attached" then text = head.reference .. " " .. head.object
    else text = "Detached " .. head.object end
    push("repository", entry({ text }, { { { text, "Title" } } }, nil, "label"))
    if view.kind == "comparison" and optional(view.path) then
      local path = relative_file_path(session, snapshot, view.path)
      push("comparison:path", entry({ "File:   " .. path }, { { { "File:   ", "Title" }, { path, "ForgeStatusBranch" } } }, nil, "label"))
    end
  end
  local prefix_count = #entries
  for index, value in ipairs(snapshot.file) do
    assert(not file[value.id], "duplicate status file")
    local previous = candidates and candidates[value.id] or session.file[value.id]
    local body = previous and previous.record.generation == value.generation and previous.body or nil
    local display_path = relative_file_path(session, snapshot, value.path)
    local same_header = previous and previous.header and (not totals or candidates or not previous.header.compact)
      and previous.record == value and previous.display_path == display_path and previous.width == session.width
    local header = same_header and previous.header or (candidates or not totals and previous and previous.header and previous.header.compact)
      and not body
      and (not previous or not previous.header or previous.header.compact)
      and compact_header(value, display_path, session.width, header_text(value, display_path, session.width))
      or file_header(value, body, nil, display_path, session.width)
    file[value.id] = { record = value, display_path = display_path, width = session.width, header = header, body = body, ordinal = index,
      more = body and previous.more,
      count = previous and previous.record.generation == value.generation and previous.count or nil,
      count_retry_epoch = previous and previous.record.generation == value.generation and previous.count_retry_epoch or nil,
      recovering = previous and previous.record.generation == value.generation and previous.recovering or nil }
    if checkpoint and index % 64 == 0 then checkpoint() end
  end
  local seen = {}
  local function push_file(key, model)
    local node = push(file_key(key), model.header)
    if not model.header.compact then fold(file_key(key), node, 0, node, model.header.row_count, true) end
    if model.body then
      for body_id, value in pairs(model.body.block) do block[body_id], body_owner[body_id] = value, key end
      for fold_id, value in pairs(model.body.fold.record) do record[fold_id] = value end
    end
    return node
  end
  local function push_comparison_file(owner, value, ordinal)
    local key = history.file_key(owner, value.id)
    local previous = candidates and candidates[key] or session.file[key]
    local body = previous and previous.record.generation == value.generation and previous.body or nil
    local display_path = relative_file_path(session, snapshot, value.path)
    local model = { record = value, display_path = display_path, width = session.width,
      body = body, owner = owner, comparison_ordinal = ordinal,
      header = file_header(value, body, key, display_path, session.width),
      recovering = previous and previous.record.generation == value.generation and previous.recovering or nil }
    file[key] = model
    return push_file(key, model)
  end
  for _, section in ipairs(snapshot.section) do
    assert(section_label[section.kind] and not seen[section.kind] and #section.file > 0, "invalid status section")
    seen[section.kind] = true
    local text = section_label[section.kind] .. " (" .. (totals and totals[section.kind] or #section.file) .. "):"
    if snapshot.view.kind == "comparison" then
      local label = "Commit " .. snapshot.view.title
      if snapshot.view.worktree then
        label = section.kind == "staged" and "Viewed Changes" or "Unviewed Changes"
      end
      text = label .. " (" .. (totals and totals[section.kind] or #section.file) .. "):"
    end
    local section_node = push("section:" .. section.kind, entry({ "", text }, { {}, { { text, "ForgeStatusHeader" } } },
      { kind = "section", section = section.kind }, "section"))
    local endpoint
    for _, id in ipairs(section.file) do
      local model = assert(file[id], "section refers to missing file")
      assert(model.record.section == section.kind or (section.kind == "unstaged" and model.record.section == "untracked"), "file belongs to another section")
      endpoint = push_file(id, model)
      if checkpoint and #entries % 64 == 0 then checkpoint() end
    end
    fold(section_node.id, section_node, 1, endpoint, endpoint.entry.row_count, false)
  end
  for id in pairs(file) do assert(block[file_key(id)], "status file has no section") end
  if snapshot.view.kind == "comparison" and #snapshot.file == 0 then
    push("comparison:empty", entry({ "", "No changes" }, { {}, { { "No changes", "ForgeStatusHeader" } } }, nil, "label"))
  end
  local tail_start = #entries + 1
  local stashes = session.stash or {}
  if snapshot.view.kind == "status" and #stashes > 0 then
    local text = ("Stashes (%d):"):format(#stashes)
    local header = push("status:stashes", entry({ "", text }, { {}, { { text, "ForgeStatusHeader" } } }, nil, "label"))
    local endpoint = header
    if session.pending_stash then
      local label = session.pending_stash .. "  [active, unsaved]"
      endpoint = push("status:stash-pending", entry({ label }, { { { label, "ForgeStatusLabel" } } }, nil, "label"))
    end
    for _, stash in ipairs(stashes) do
      local label = history.stash_label(stash)
      local active = stash.key == session.active_stash and "  [active]" or ""
      local row = push(stash.key, entry({ label .. active }, { {
        { label, "ForgeStatusPath" }, { active, "ForgeStatusLabel" },
      } }, { kind = "stash", entry = stash }, "label"))
      endpoint = row
      local function push_stash_section(name, sides)
        local sources, count = {}, 0
        for _, side in ipairs(sides) do
          local owner = session.commit[history.stash_comparison_key(stash, side)]
          if owner and owner.snapshot then
            sources[#sources + 1] = owner
            count = count + #owner.snapshot.file
          end
        end
        if count == 0 then return end
        local title = ("%s (%d):"):format(section_label[name], count)
        local section = push(stash.key .. ":" .. name, entry({ title }, { { { title, "ForgeStatusHeader" } } }, nil, "label"))
        for _, owner in ipairs(sources) do
          for index, value in ipairs(owner.snapshot.file) do endpoint = push_comparison_file(owner, value, index) end
        end
        fold(section.id, section, 0, endpoint, endpoint.entry.row_count, false)
      end
      push_stash_section("staged", { "staged" })
      push_stash_section("unstaged", { "unstaged", "untracked" })
      if endpoint == row then
        local complete, failure = true, nil
        for _, side in ipairs(history.stash_sides()) do
          local owner = session.commit[history.stash_comparison_key(stash, side)]
          if not owner or not owner.snapshot then complete = false end
          if owner and owner.failure then failure = owner.failure end
        end
        local placeholder = failure and ("Unable to load stash: " .. failure:gsub("[\r\n]", " "))
          or complete and "No changed files" or "Loading…"
        endpoint = push(row.id .. ":placeholder", entry({ placeholder }, { { { placeholder, "Comment" } } }, nil, "label"))
      end
      fold(row.id, row, 0, endpoint, endpoint.entry.row_count, true)
    end
    fold(header.id, header, 1, endpoint, endpoint.entry.row_count, true)
  end
  if context and #context.recent > 0 then
    local label = "Recent Commits (" .. #context.recent .. "):"
    local header = push("status:context:recent-title", entry({ "", label }, { {}, { { label, "ForgeStatusHeader" } } }, nil, "label"))
    local endpoint = header
    for _, value in ipairs(recent) do
      local commit = push(value.id, value.entry)
      local owner = session.commit[value.entry.location.role:sub(8)]
      endpoint = commit
      if owner and owner.snapshot and #owner.snapshot.file > 0 then
        for index, record_value in ipairs(owner.snapshot.file) do
          endpoint = push_comparison_file(owner, record_value, index)
        end
      else
        local text = owner and owner.failure and ("Unable to load commit: " .. owner.failure:gsub("[\r\n]", " "))
          or owner and owner.snapshot and "No changed files" or "Loading…"
        endpoint = push(value.id .. ":placeholder", entry({ text }, { { { text, "Comment" } } }, nil, "label"))
      end
      fold(value.id, commit, 0, endpoint, endpoint.entry.row_count, true)
    end
    fold("status:context:recent", header, 1, endpoint, endpoint.entry.row_count, true)
  end
  local built = vim.uv.hrtime()
  local root = Sequence.from(entries, checkpoint)
  return { root = root, entries = entries, file = file, block = block, body_owner = body_owner,
    fold = { record = record, changed = changed }, inventory = snapshot, index_us = elapsed(built),
    publication_revision = publication_revision, prefix_count = prefix_count, tail_start = tail_start }
end

local function source_blocks(session, prepared)
  local source = { document = session.document, revision = prepared.inventory.revision, block = {} }
  local source_entry = {}
  local previous = session.source_block_cache or {}
  local cache = {}
  local function append(id, entry, text)
    local retained = previous[id]
    if entry.compact then
      source_entry[id] = entry
      source.block[#source.block+1] = entry
      cache[id] = { block = entry, entry = entry, base = entry.metadata }
      return
    end
    local has_chunks = entry.chunk and #entry.chunk > 0
    local metadata = retained and retained.entry == entry and retained.base
      or (has_chunks and vim.deepcopy(entry.metadata) or vim.tbl_extend("force", {}, entry.metadata))
    metadata.fold = metadata.fold or {}
    local column
    metadata.decoration = metadata.decoration or {}
    local spans = metadata.decoration
    if entry.kind == "file" then
      metadata.visible_decoration = metadata.visible_decoration or {}
      spans = metadata.visible_decoration
    end
    for row, chunks in ipairs(not (retained and retained.entry == entry) and entry.chunk or {}) do
      column = 0
      for _, chunk in ipairs(chunks) do
        if #chunk[1] > 0 then
          spans[#spans + 1] = { range = {
            start = { row = row - 1, column = column },
            ["end"] = { row = row - 1, column = column + #chunk[1] } }, capture = chunk[2], priority = 110 }
          column = column + #chunk[1]
        end
      end
    end
    local base = metadata
    metadata = vim.tbl_extend("force", {}, base)
    metadata.fold = vim.list_slice(base.fold or {})
    source_entry[id] = entry
    source.block[#source.block + 1] = { id = id, text = text, metadata = metadata }
    cache[id] = { entry = entry, base = base }
  end
  local last_block, regions = {}, { head = {}, tail = {} }
  for index = 1, prepared.root:count() do
    if index % 64 == 0 then cooperative.checkpoint(64) end
    local node = prepared.entries and prepared.entries[index] or prepared.root:at(index - 1)
    local first = #source.block + 1
    append(node.id, node.entry, node.entry.text)
    if node.entry.kind == "file" then
      local model = prepared.file[node.entry.file]
      local body = model.body
      if body and body.row_count > 0 then
        source.block[first].metadata.complete_diff_file = not model.more
        for child = 0, body.sequence:count() - 1 do
          local item = body.sequence:at(child)
          append(item.id, item.entry, item.entry.text)
        end
      elseif not node.entry.compact then
        append(node.id .. ":placeholder", { metadata = {target={},decoration={},editable_region={}} }, {""})
      end
      last_block[node.id] = source.block[#source.block]
    end
    local region = prepared.prefix_count and (index <= prepared.prefix_count and regions.head
      or index >= prepared.tail_start and regions.tail)
    if region then
      for i = first, #source.block do region[#region + 1] = source.block[i] end
    end
  end
  local by_id = {}
  for _, block in ipairs(source.block) do by_id[block.id] = block end
  for id, record in pairs(prepared.fold.record) do
    cooperative.checkpoint()
    local owner = by_id[record.owner]
    if owner then
      local present = false
      for _, fold in ipairs(owner.metadata.fold) do if fold.id == id then present = true break end end
      if not present then
        local fold = vim.deepcopy(record.fold)
        local last = last_block[fold["end"].block]
        if last then
          -- Inventory folds end after their last logical entry, including any body or placeholder.
          fold["end"] = { block = last.id, position = { row = #last.text, column = 0 } }
        end
        owner.metadata.fold[#owner.metadata.fold+1] = fold
      end
      if source_entry[owner.id].kind == "file" or source_entry[owner.id].kind == "section"
        or source_entry[owner.id].kind == "label" or source_entry[owner.id].kind == "context" then
        owner.metadata.node_marker = {row=record.fold.start.row,capture="Normal"}
      end
    end
  end
  for _, block in ipairs(source.block) do
    local old = previous[block.id]
    if old and old.block and old.block.text == block.text and vim.deep_equal(old.block.metadata, block.metadata) then
      block.metadata = old.block.metadata
    end
    cache[block.id].block = block
  end
  regions.prefix_count = prepared.prefix_count
  regions.tail_count = prepared.tail_start and prepared.root:count() - prepared.tail_start + 1
  return source, source_entry, cache, regions
end

local function filtered(session)
  local choice = session.block_view and session.block_view.choice
  return choice and (require("forge.diff_filters").active(choice)
    or choice.excluded_files and next(choice.excluded_files) ~= nil)
end

local function file_local(session)
  return session.block_view and session.status == "Applied" and not session.render_folded
    and not filtered(session)
end

-- A continuation replaces at most the preceding exclusive marker. Include the last
-- visible row so the reverse endpoint index can move enclosing headings atomically.
local function publish_suffix(session, key, model, patch)
  local body, id = model.body, file_key(key)
  if not patch or #patch.block_edit ~= 1 or patch.base_blocks == 0 or nodes.closed(session, id)
    or not session.sequence.node[id] or not vim.deep_equal(model.header.text, session.file[key].header.text)
    or not vim.deep_equal(model.header.chunk, session.file[key].header.chunk) then return end
  local edit = patch.block_edit[1]
  if edit.start_block + edit.removed_blocks ~= patch.base_blocks or edit.removed_blocks > 1
    or patch.next_blocks <= patch.base_blocks or #patch.metadata_edit ~= #edit.inserted then return end
  local source = session.block_view.source
  local first = source.sequence:position(id) + 1
  local tail = source.sequence:at(first + patch.base_blocks - 1)
  local offset = patch.base_blocks - 1
  local continuing = {}
  if tail.entry.row_count == 0 then
    local hunk = tail.entry.metadata.content_node
    if not hunk or not body.block[tail.id] or nodes.closed(session, hunk) then return end
    continuing[tail.id] = hunk
    offset = offset - 1
  elseif edit.removed_blocks > 0 then return end
  if offset < 0 then return end
  local before, after = {}, {}
  for index = offset, patch.base_blocks - 1 do
    local old = source.sequence:at(first + index)
    if next(old.entry.metadata.fold or {}) then return end
    before[#before + 1] = session.source_block_cache[old.id].block
  end
  if not session.sequence.node[before[1].id] then return end
  for index = offset, patch.next_blocks - 1 do
    local node = body.sequence:at(index)
    local entry = node.entry
    after[#after + 1] = { id = node.id, text = entry.text, metadata = entry.metadata }
  end
  if before[1].id ~= after[1].id then return end
  require("forge.view_region").replace(session, before, after, false, before[1].id, nil, continuing)
  model.region = nil
  for _, block in ipairs(after) do
    local entry = body.block[block.id]
    session.source_entry[block.id], session.body_owner[block.id] = entry, key
    session.source_block_cache[block.id] = { entry = entry, base = entry.metadata, block = block }
    for _, fold in ipairs(block.metadata.fold or {}) do
      session.source_fold.record[fold.id] = body.fold.record[fold.id]
    end
  end
  session.source_entry[id] = model.header
  session.source_fold.record[id].fold["end"].position.row = model.header.row_count
  return #after
end

local function publish_file(session, key, model, expanded, fold_id, patch)
  local started = vim.uv.hrtime()
  local id = file_key(key)
  local owner, body = session.block_view, model.body
  if model.region and fold_id then
    local retained = model.region
    local previous = owner.choice[fold_id]
    owner.choice[fold_id] = not expanded
    local ok, failure = pcall(require("forge.view_region").replace, session, retained.blocks,
      retained.blocks, false, id, retained.source, nil, retained.cache)
    if not ok then owner.choice[fold_id] = previous error(failure, 0) end
    session.publication_revision = session.publication_revision + 1
    trace(session, "status.file.applied", { file = key, blocks = #retained.blocks, elapsed_us = elapsed(started), cached = true })
    return { kind = "Applied", revision = session.revision }
  end
  local suffix = expanded == nil and publish_suffix(session, key, model, patch)
  local header = model.header
  if not suffix then
    local first = owner.source.sequence:position(id)
    local previous_fold = owner.source.fold.record[id]
    local last = previous_fold and owner.source.sequence:position(previous_fold.fold["end"].block) or first
    local before = {}
    for index = first, last do
      before[#before + 1] = session.source_block_cache[owner.source.sequence:at(index).id].block
    end
    if header.compact then
      header = file_header(model.record, body, key, model.display_path, session.width)
      model.header = header
    end
    local outer = { owner = id, fold = { id = id, start = { row = 0, column = 0 },
      ["end"] = { block = id, position = { row = header.row_count, column = 0 } }, closed = true } }
    local records = body and vim.tbl_extend("force", {}, body.fold.record) or {}
    records[id] = outer
    local entries = { { id = id, entry = header } }
    local source, source_entry, cache = source_blocks(session, {
      entries = entries, root = Sequence.from(entries), file = { [key] = model }, fold = { record = records },
      inventory = session.inventory,
    })
    fold_id = fold_id or id
    local previous_choice = owner.choice[fold_id]
    if expanded ~= nil then owner.choice[fold_id] = not expanded end
    local ok, fragment, region_cache = pcall(require("forge.view_region").replace, session, before, source.block, false, id)
    if not ok then owner.choice[fold_id] = previous_choice error(fragment, 0) end
    model.region = { source = fragment, blocks = source.block, cache = region_cache }
    for _, block in ipairs(before) do
      session.source_entry[block.id], session.source_block_cache[block.id], session.body_owner[block.id] = nil, nil, nil
      for _, fold in ipairs(block.metadata.fold or {}) do session.source_fold.record[fold.id] = nil end
    end
    for _, block in ipairs(source.block) do
      session.source_entry[block.id], session.source_block_cache[block.id] = source_entry[block.id], cache[block.id]
      if body and body.block[block.id] then session.body_owner[block.id] = key end
    end
    for identity, record in pairs(records) do session.source_fold.record[identity] = record end
    suffix = #source.block
  end
  session.root:update(id, header)
  for identity, point in pairs(session.root.node[id].boundary or {}) do
    if point.delta < 0 then
      session.root:fold_boundary(id, identity, header.row_count, -1)
      session.source_fold.record[identity:sub(5)].fold["end"].position.row = header.row_count
    end
  end
  session.file[key] = model
  if model.owner and session.presentation_regions then session.presentation_regions.tail_stale = true end
  session.publication_revision = session.publication_revision + 1
  if session.issues_editor then session.issues_editor.sync() end
  trace(session, "status.file.applied", { file = key, blocks = suffix, elapsed_us = elapsed(started) })
  return { kind = "Applied", revision = session.revision }
end

local function adopt_prepared(session, prepared, initial)
  if session.status == "Closed" then return { kind = "Closed" } end
  if prepared.publication_revision ~= session.publication_revision
    or session.inventory and prepared.inventory.revision < session.inventory.revision then
    return { kind = "Superseded" }
  end
  local source, source_entry, cache, regions
  if initial then
    source_entry, cache, regions = initial.entries, initial.cache, initial.regions
  else
    source, source_entry, cache, regions = source_blocks(session, prepared)
  end
  local started = vim.uv.hrtime()
  session.root, session.file, session.body_owner = prepared.root, prepared.file, prepared.body_owner
  session.source_fold = prepared.fold
  session.source_entry, session.inventory = source_entry, prepared.inventory
  session.context_width = session.width
  local result
  if initial then
    session.block_view = initial.owner
    result = buffer.apply_buffer_snapshot(session, initial.visible, nil, nil, nil, initial.validated)
  else
    result = buffer.apply_snapshot(session, source)
  end
  assert(result.kind == "Applied", result.diagnostic or result.kind)
  session.publication_revision = session.publication_revision + 1
  session.source_block_cache = cache
  session.presentation_regions = regions
  if session.issues_editor then session.issues_editor.sync() end
  return { kind = "Applied", revision = session.revision, buffer_us = elapsed(started), edits = {} }
end

local function adopt(session, prepared, initial, origin)
  return windows.transaction(session, function() return adopt_prepared(session, prepared, initial) end,
    { snapshot = prepared.file, origin = origin })
end

---@param document string
---@param options table
---@return ForgeStatusReplica
function M.open(document, options)
  local session = buffer.open(document, vim.tbl_extend("force", options or {}, {
    preserve_view = true, preserve_screen_row = true, retain_removed_position = true,
  }))
  session.file, session.body_owner, session.root, session.commit = {}, {}, Sequence.new(), {}
  session.inline_removals = true
  session.presentation, session.width = { pr = { state = "fetching" }, about = { state = "none" } }, 80
  session.publication_revision = 0
  session.position_policy = require("forge.views.status.position")
  session.advance, session.reading = {}, {}
  session.count_heading = function(model)
    local cached = model.count_display
    if cached and cached.width == session.width and cached.count == model.count then return cached.chunks end
    local chunks = {}
    local text = header_text(model.record, model.display_path, session.width, chunks, model.count)
    local padding = cells(model.header.text[1]) - cells(text)
    if padding > 0 then chunks[#chunks + 1] = { string.rep(" ", padding), "ForgeStatusPath" } end
    model.count_display = { width = session.width, count = model.count, chunks = chunks }
    return chunks
  end
  session.locate = function(row, column) return M.locate(session, row, column) end
  session.capture = function(view, action) return M.capture(session, view, action) end
  session.expand_region = function(identity, expanded)
    local record = session.source_fold and session.source_fold.record[identity]
    local heading = session.source_entry and session.source_entry[record and record.owner or identity]
    local key = heading and (heading.file or session.body_owner[record.owner])
    local model = key and session.file[key]
    if not model or not file_local(session) or not record and not heading.compact
      or record and (record.fold.expand_children or record.fold.collapse_children) then return nil end
    if nodes.closed(session, identity) == (not expanded) then return true end
    local ok, result = pcall(publish_file, session, key, model, expanded, identity)
    if not ok then buffer.fail_apply(session, result) end
    return ok
  end

  return session
end

---@param session ForgeStatusReplica
---@param snapshot table
---@param started integer
---@param checkpoint? fun()
local function bulk_snapshot(session, snapshot, started, checkpoint)
  local seed, anchors, ordinal, totals = snapshot, nil, nil, nil
  if snapshot.view.kind == "status" and #snapshot.file > 0 then
    seed, anchors, ordinal = require("forge.status_collapsed").skeleton(snapshot, session)
    totals = {}
    for _, section in ipairs(snapshot.section) do totals[section.kind] = #section.file end
  end
  local prepared = prepare(session, seed, checkpoint, totals)
  local formatted = elapsed(started)
  local source, entries, cache, regions = source_blocks(session, prepared)
  local buffer_started = vim.uv.hrtime()
  local block_view = require("forge.block_view")
  local owner = block_view.new(buffer.fragment(source, true))
  owner.inline_removals = session.inline_removals
  if session.block_view then owner.choice = vim.tbl_extend("force", {}, session.block_view.choice) end
  local visible, mapping = block_view.render(owner)
  owner.blocks, owner.mapping = visible.block, mapping
  local validated = buffer.prepare_buffer_snapshot(session, visible)
  local initial = { entries = entries, cache = cache, regions = regions, owner = owner,
    visible = visible, validated = validated }
  if anchors then
    require("forge.status_collapsed").insert(snapshot, prepared, initial, anchors, ordinal, function(record, index)
      local path = relative_file_path(session, snapshot, record.path)
      local previous = session.file[record.id]
      local same = previous and previous.record.generation == record.generation
      return { record = record, display_path = path, width = session.width, ordinal = index, count = same and previous.count or nil,
        count_retry_epoch = same and previous.count_retry_epoch or nil }, header_text(record, path, session.width)
    end, compact_header)
  end
  return prepared, initial, formatted, buffer_started
end

---Validate a body before applying it to its file generation.
---@param session ForgeStatusReplica
---@param body_page table
---@param value ForgeStatusFileRecord
---@param previous? ForgeStatusFileModel
---@return table
function M.candidate(session, body_page, value, previous)
  local id = body_page.file
  assert(type(id) == "string" or value.id == id, "status update body file differs")
  assert(body_page.document == session.document and body_page.generation == value.generation, "status update body generation differs")
  local body = previous and previous.record.generation == value.generation and previous.body
  local document = "body:" .. identity_text(id) .. ":" .. identity_text(body_page.generation)
  if optional(body_page.snapshot) then
    assert(body_page.snapshot.document == document, "status update body identity differs")
    if not body or body.revision < body_page.snapshot.revision then body = buffer.fragment(body_page.snapshot) end
  elseif optional(body_page.patch) then
    assert(body and body_page.patch.document == document, "status update body patch has no base")
    if body.revision < body_page.patch.next then
      body = buffer.fork_fragment(body)
      buffer.apply_fragment_patch(body, body_page.patch, buffer.prepare_fragment_patch(body, body_page.patch))
    end
  end
  return { record = value, body = body, more = body_page.more == true,
    count = previous and previous.record.generation == value.generation and previous.count or nil }
end

---@param session ForgeStatusReplica
---@param snapshot table
---@param callback? fun(result: table)
---@param candidates? table<integer, table> Prepared replacement bodies.
---@return table?
function M.apply_snapshot(session, snapshot, callback, candidates, origin)
  local started = vim.uv.hrtime()
  if callback and not session.inventory and not session.block_view and session.revision == nil then
    local tick = vim.api.nvim_buf_get_changedtick(session.buffer)
    local revision = session.publication_revision
    local prepared, initial, formatted, buffer_started
    cooperative.run(function()
      prepared, initial, formatted, buffer_started = bulk_snapshot(session, snapshot, started, cooperative.checkpoint)
    end, function()
      return session.status ~= "Closed" and session.publication_revision == revision
        and vim.api.nvim_buf_is_valid(session.buffer) and vim.api.nvim_buf_get_changedtick(session.buffer) == tick
    end, function(_, failure, timing)
      if session.status == "Closed" then callback({ kind = "Closed" }) return end
      if session.publication_revision ~= revision then callback({ kind = "Superseded" }) return end
      if failure then callback(buffer.fail_apply(session, failure)) return end
      local apply_started = vim.uv.hrtime()
      local ok, result = pcall(adopt, session, prepared, initial)
      if not ok then callback(buffer.fail_apply(session, result)) return end
      local apply_us = elapsed(apply_started)
      trace(session, "status.semantic.applied", { files = #snapshot.file, rows = session.row_count,
        elapsed_us = elapsed(started), formatting_us = formatted - prepared.index_us, index_us = prepared.index_us,
        buffer_us = elapsed(buffer_started), work_us = math.floor(timing.work_ms * 1000) + apply_us,
        callback_count = timing.slices + 1, longest_callback_us =
          math.max(apply_us, math.floor(timing.maximum_ms * 1000)), commit_us = apply_us })
      callback(result)
    end)
    return
  end
  local budget = started
  local timing = { files = #snapshot.file, callback_count = 0, longest_callback_us = 0, work_us = 0 }
  local function prepare_snapshot()
    local checkpoint = callback and function()
      if elapsed(budget) >= 4000 then coroutine.yield() budget = vim.uv.hrtime() end
    end
    local prepared, initial
    if snapshot.view.kind == "status" and snapshot ~= session.inventory and not session.render_folded and not candidates
      and not filtered(session) then
      -- Fence the whole candidate, including the time spent choosing representatives.
      local publication = session.publication_revision
      if checkpoint then checkpoint() end
      if session.publication_revision ~= publication then return { kind = "Superseded" } end
      prepared, initial = bulk_snapshot(session, snapshot, started, checkpoint)
    else prepared = prepare(session, snapshot, checkpoint, nil, candidates) end
    local formatting_us = elapsed(started) - prepared.index_us
    local result = adopt(session, prepared, initial, origin)
    if result.kind == "Applied" then
      timing.rows, timing.formatting_us = session.row_count, formatting_us
      timing.index_us, timing.buffer_us = prepared.index_us, result.buffer_us
    end
    return result
  end
  local thread = coroutine.create(prepare_snapshot)
  local completed = false
  local function finish(result)
    if completed then return result end
    completed = true
    if result.kind == "Applied" then
      timing.elapsed_us = elapsed(started)
      trace(session, "status.semantic.applied", timing)
    end
    if callback then callback(result) end
    return result
  end
  local resume
  resume = function()
    if session.status == "Closed" then return finish({ kind = "Closed" }) end
    if session.inventory and snapshot.revision < session.inventory.revision then
      return finish({ kind = "Superseded" })
    end
    local callback_started = vim.uv.hrtime()
    local ok, result = coroutine.resume(thread)
    local callback_us = elapsed(callback_started)
    timing.callback_count = timing.callback_count + 1
    timing.longest_callback_us = math.max(timing.longest_callback_us, callback_us)
    timing.work_us = timing.work_us + callback_us
    if not ok then return finish(buffer.fail_apply(session, result)) end
    if coroutine.status(thread) ~= "dead" then vim.schedule(resume) return end
    if result.kind == "Superseded"
      and (not session.inventory or snapshot.revision > session.inventory.revision) then
      thread = coroutine.create(prepare_snapshot)
      budget = vim.uv.hrtime()
      vim.schedule(resume)
      return
    end
    return finish(result)
  end
  return resume()
end

---@param inventory table
---@param delta table
---@return table
local function delta_snapshot(inventory, delta)
    assert(delta.document == inventory.document and delta.base == inventory.revision and delta.next == delta.base + 1, "status delta revision differs")
    local snapshot = vim.tbl_extend("force", inventory, { revision = counter(delta.next) })
    local file = {}
    for _, value in ipairs(inventory.file) do file[value.id] = value end
    delta = require("forge.status_inventory").expand_moves(delta, function(id) return file[id] end)
    for _, id in ipairs(delta.removed) do file[id] = nil end
    for _, value in ipairs(delta.file) do file[value.id] = value end
    local section = {}
    for _, value in ipairs(inventory.section) do section[value.kind] = value end
    for _, value in ipairs(delta.section) do section[value.kind] = value end
    for i = #(delta.section_edit or {}), 1, -1 do
      local edit = delta.section_edit[i]
      local ids = vim.list_slice(section[edit.kind] and section[edit.kind].file or {})
      assert(edit.start + edit.removed <= #ids, "invalid section splice")
      for _ = 1, edit.removed do table.remove(ids, edit.start + 1) end
      for j = #edit.file, 1, -1 do table.insert(ids, edit.start+1, edit.file[j]) end
      section[edit.kind] = { kind = edit.kind, file = ids }
    end
    snapshot.file, snapshot.section = {}, {}
    for _, kind in ipairs(section_order) do
      local value = section[kind]
      if value and #value.file > 0 then
        snapshot.section[#snapshot.section + 1] = value
        for _, id in ipairs(value.file) do snapshot.file[#snapshot.file + 1] = assert(file[id], "delta section has missing file") end
      end
    end
    snapshot.context = optional(delta.context) or snapshot.context
    snapshot.head = optional(delta.head) or snapshot.head
    snapshot.pending = delta.pending or {}
    snapshot.diff_view = optional(delta.diff_view) or snapshot.diff_view
    return snapshot
end

---@param session ForgeStatusReplica
---@param delta table
---@return table
function M.apply_patch(session, delta)
  return M.apply_updates(session, { { document = delta.document, delta = delta, body = {} } })
end

---@param session ForgeStatusReplica
---@param update table
---@return table
function M.apply_update(session, update)
  return M.apply_updates(session, { update })
end

---@param session ForgeStatusReplica
---@param updates table[] Native transactions and queued events in revision order.
---@return table
local function apply_updates(session, updates)
  if session.status == "Closed" then return { kind = "Discarded" } end
  local previous_file, previous_inventory = session.file, session.inventory
  local previous_snapshot, candidate_file = {}, nil
  local expanded = {}
  local ok, result = pcall(function()
    -- A move can retain the heading or merge it into an already expanded destination.
    for _, update in ipairs(updates) do
      local origin = update.origin
      if update.document == session.document and update.delta.next > session.revision and origin and origin.location
        and (origin.location.kind ~= "body" or origin.action == "ignore")
        and (origin.action == "viewed" or origin.action == "unviewed" or origin.action == "ignore"
          or origin.action == "unstage" or origin.action == "stage") then
        local retired = {}
        for _, id in ipairs(update.delta.removed or {}) do
          local old = previous_file[id]
          if old then
            local path = old.record.path
            retired[path] = retired[path] or {}
            retired[path][old.record.section] = true
          end
        end
        for _, record in ipairs(update.delta.file) do
          local old = previous_file[record.id]
          local key = file_key(record.id)
          local moved = old and old.record.section ~= record.section
          for section in pairs(retired[record.path] or {}) do
            if section ~= record.section then moved = true end
          end
          if moved and session.block_view.choice[key] == false then
            expanded[key] = true
            session.block_view.choice[key] = true
          end
        end
      end
    end
    if session.status == "Applied" and session.block_view and not filtered(session)
      and (session.inventory.view.kind == "status" or (#updates == 1 and updates[1].origin
        and (updates[1].origin.action == "viewed" or updates[1].origin.action == "unviewed")))
      and session.presentation_regions and session.presentation_regions.tail_count then
      local inventory = require("forge.status_inventory")
      local candidates, main, bodies = {}, {}, {}
      local function receive(body_page, value)
        local id = body_page.file
        candidates[id] = M.candidate(session, body_page, value, candidates[id] or session.file[id])
      end
      for _, update in ipairs(updates) do
        if update.document == session.document then main[#main + 1] = update
        else
          local owner = history.owner(session, update.document)
          if owner and owner.snapshot and update.delta.next > owner.snapshot.revision then
            previous_snapshot[owner] = previous_snapshot[owner] or owner.snapshot
            owner.snapshot = delta_snapshot(owner.snapshot, update.delta)
            local records = {}
            for _, value in ipairs(owner.snapshot.file) do records[value.id] = value end
            for _, body_page in ipairs(update.body) do
              receive(history.namespace_body(session, body_page), assert(records[body_page.file], "body without comparison file"))
            end
          end
        end
      end
      local delta, validated
      if #main == 1 and main[1].delta.next > previous_inventory.revision then
        delta = inventory.expand_moves(main[1].delta, function(id) return session.file[id] and session.file[id].record end)
        for _, body_page in ipairs(main[1].body) do
          assert(not bodies[body_page.file], "duplicate status body response")
          bodies[body_page.file] = body_page
        end
      else
        delta = inventory.combine(session, main, receive)
        validated = delta.next
      end
      local children_changed = next(previous_snapshot) ~= nil
      if delta.next == previous_inventory.revision and not children_changed then return { kind = "Discarded" } end
      local plan = inventory.plan(session, delta, bodies, validated, candidates)
      if children_changed then
        plan.previous_children = {}
        for owner, snapshot in pairs(previous_snapshot) do
          local keys = {}
          for _, file in ipairs(snapshot.file) do keys[#keys + 1] = history.file_key(owner, file.id) end
          plan.previous_children[#plan.previous_children + 1] = keys
        end
      end
      for id, body_page in pairs(bodies) do receive(body_page, assert(plan.changed[id])) end
      if #plan.bands == 0 and not next(candidates) and next(plan.removed) and not next(session.commit) and not session.render_folded then
        return M.apply_snapshot(session, plan.mini)
      end
      if not children_changed and not next(plan.changed) and not next(plan.removed) and #delta.section == 0
        and #(delta.section_edit or {}) == 0 and not optional(delta.head) and not optional(delta.context)
        and not optional(delta.diff_view) then
        inventory.confirm(session, plan.confirmed)
        session.inventory = require("forge.status_inventory").snapshot(session, plan.fields)
        session.revision, session.block_view.source.revision = plan.fields.revision, plan.fields.revision
        session.publication_revision = session.publication_revision + 1
        return { kind = "Applied", revision = session.revision, edits = 0, metadata_edits = 0 }
      end
      local prepared = prepare(session, plan.mini, nil, plan.totals, candidates)
      local source, entries, cache, regions = source_blocks(session, prepared)
      local applied = require("forge.status_bands").apply(session, prepared, source, entries, cache, regions, plan)
      trace(session, "status.inventory.applied", { revision = session.revision, text_edits = applied.edits,
        metadata_edits = applied.metadata_edits })
      return applied
    end
    local inventory = previous_inventory
    local file = vim.tbl_extend("force", {}, previous_file)
    candidate_file = file
    local adopted = 0
    for _, update in ipairs(updates) do
      local owner = history.owner(session, update.document)
      local source = owner and owner.snapshot or update.document == session.document and inventory
      if source and update.delta.next > source.revision then
        local snapshot = delta_snapshot(source, update.delta)
        if owner then
          if previous_snapshot[owner] == nil then previous_snapshot[owner] = owner.snapshot end
          owner.snapshot = snapshot
        else inventory = snapshot end
        local record = {}
        for _, value in ipairs(snapshot.file) do record[owner and history.file_key(owner, value.id) or value.id] = value end
        for _, received_page in ipairs(update.body) do
          local body_page = history.namespace_body(session, received_page)
          local value = assert(record[body_page.file], "status update body has no file")
          assert(body_page.generation == value.generation, "status update body generation differs")
          file[body_page.file] = M.candidate(session, body_page, value, file[body_page.file])
        end
        adopted = adopted + 1
      end
    end
    if adopted == 0 then return { kind = "Discarded" } end
    session.file = file
    local prepared = prepare(session, inventory)
    session.file = previous_file
    local result = adopt(session, prepared)
    if result.kind == "Applied" then
      trace(session, "status.optimistic.applied", { updates = adopted, edits = #result.edits, buffer_us = result.buffer_us })
    end
    return result
  end)
  if not ok then
    for key in pairs(expanded) do session.block_view.choice[key] = false end
    for owner, snapshot in pairs(previous_snapshot) do owner.snapshot = snapshot end
    if session.file == candidate_file then session.file = previous_file end
    return buffer.fail_apply(session, result)
  end
  return result
end

---@param session ForgeStatusReplica
---@param body_page table
---@param expanded? boolean Reveal this generation in the same commit as its first body.
---@return table
local function apply_body(session, body_page, expanded)
  body_page = history.namespace_body(session, body_page)
  if body_page.document ~= session.document or session.status ~= "Applied"
    and not (session.status == "Desynchronized" and optional(body_page.snapshot)) then return { kind = "Discarded" } end
  local model = session.file[body_page.file]
  if not model or model.record.generation ~= body_page.generation then return { kind = "Discarded" } end
  local ok, result = pcall(function()
    assert(vim.api.nvim_buf_get_changedtick(session.buffer) == session.changedtick, "status buffer was changed externally")
    local body = model.body
    if optional(body_page.snapshot) then
      assert(body_page.snapshot.document == "body:" .. identity_text(body_page.file) .. ":" .. identity_text(body_page.generation), "status body identity differs")
      counter(body_page.snapshot.revision)
      if session.status == "Applied" and body and body.revision >= body_page.snapshot.revision then return { kind = "Applied" } end
      body = buffer.fragment(body_page.snapshot)
    elseif optional(body_page.patch) then
      local patch = body_page.patch
      assert(patch.document == "body:" .. identity_text(body_page.file) .. ":" .. identity_text(body_page.generation), "status body identity differs")
      assert(counter(patch.next) == counter(patch.base) + 1, "patch revision advance differs")
      if body and patch.next <= body.revision then return { kind = "Applied" } end
      if not body or patch.base ~= body.revision then
        assert(session.recover_body, "status body requires snapshot recovery")
        if not model.recovering then
          model.recovering = true
          session.recover_body(body_page.file, body_page.generation)
        end
        return { kind = "Recovering" }
      end
      local prepared = buffer.prepare_fragment_patch(body, body_page.patch)
      buffer.apply_fragment_patch(body, body_page.patch, prepared)
    else return { kind = "Applied" } end
    model = vim.tbl_extend("force", {}, model, { body = body, more = body_page.more == true })
    local record = optional(body_page.file_record)
    if record then
      assert(record.id == model.record.id and record.generation == model.record.generation
        and record.section == model.record.section and record.path == model.record.path, "body header identity differs")
      model.record = record
    end
    model.header = file_header(model.record, body, body_page.file, model.display_path, session.width)
    if record and model.owner then model.owner.snapshot.file[model.comparison_ordinal] = record end
    if file_local(session) then
      local applied = publish_file(session, body_page.file, model, expanded, nil, optional(body_page.patch))
      if record and model.ordinal and rawget(session.inventory, "file") then
        session.inventory.file[require("forge.status_inventory").rank(session, record.id)] = record
      end
      return applied
    end
    session.file[body_page.file] = model
    if record and model.ordinal then session.inventory.file[require("forge.status_inventory").rank(session, record.id)] = record end
    local prepared = prepare(session, session.inventory)
    if expanded ~= nil and session.block_view then
      return require("forge.shared.diff_view").publish({
        id = file_key(body_page.file), generation = body_page.generation, expanded = expanded, explicit = true,
      }, session.block_view, function() return adopt(session, prepared) end)
    end
    return adopt(session, prepared)
  end)
  if not ok then
    session.status = "Desynchronized"
    session.notice(tostring(result))
    if session.recover_body and not model.recovering then
      model.recovering = true
      session.recover_body(body_page.file, body_page.generation)
    end
    return { kind = "Desynchronized", diagnostic = tostring(result) }
  end
  if optional(body_page.syntax_diagnostic) then session.notice(body_page.syntax_diagnostic) end
  return result
end

---@param session ForgeStatusReplica
---@param row integer
---@param column integer
---@return table?
function M.locate(session, row, column)
  local location = buffer.display_location(session, row, column)
  local node = location and session.sequence.node[location.block]
  if not node then return nil end
  local displayed = location.position.row
  local removal
  column, removal = require("forge.inline_removals").source(node.entry.metadata, displayed, column)
  local relative = require("forge.block_view").source_position(session, node.id,
    location.position).row
  local source = session.source_entry[node.id] or node.entry
  local semantic = source.location
  local owner = session.body_owner[node.id]
  local target
  if owner then
    for _, value in ipairs(source.metadata.target) do
      local first, last = value.range.start, value.range["end"]
      if (relative > first.row or relative == first.row and column >= first.column)
        and (relative < last.row or relative == last.row and column < last.column) then target = value.id break end
    end
    local model = session.file[owner]
    semantic = { kind = "body", file = owner, generation = model.record.generation, revision = model.body.revision,
      block = node.id, position = { row = relative, column = column }, target = target }
  elseif source.kind == "file" and relative > 0 or source.kind == "section" and relative == 0 then
    semantic = nil
  elseif semantic and semantic.kind == "stash" then
    target = semantic.entry.key
  elseif semantic then
    target = semantic.kind == "file" and file_key(semantic.id) or semantic.kind == "context" and ("status:context:" .. semantic.role)
      or "section:" .. semantic.section
  end
  return { block = node.id, position = { row = relative, column = column }, target = target, location = semantic, removal = removal }
end

---@param session ForgeStatusReplica
---@param view ForgeInputView
---@param action string
---@param selection? {target: table[]}
---@return ForgeStatusInput?
---@return string?
function M.capture(session, view, action, selection)
  if session.status ~= "Applied" or session.applying or not view.active or view.document ~= session.document
    or not vim.api.nvim_win_is_valid(view.window) or vim.api.nvim_win_get_buf(view.window) ~= session.buffer then return nil, "input view is no longer current" end
  if vim.api.nvim_buf_get_changedtick(session.buffer) ~= session.changedtick then return nil, "status buffer was changed externally" end
  local cursor = vim.api.nvim_win_get_cursor(view.window)
  local located = M.locate(session, cursor[1] - 1, cursor[2])
  local location = selection and selection.target[1] or located and located.location
  if location and location.kind == "stash" and action == "navigate" then
    location = { kind = "boundary", after_files = true }
  end
  if not location and located and action == "navigate" then
    location = session.source_entry[located.block].location
      or { kind = "boundary", after_files = located.block == "status:context:recent-title" or located.block == "status:stashes" }
  end
  if not location then return nil, "status row has no target" end
  if location.kind == "body" and action ~= "navigate" and action ~= "demand" then
    local entry = session.source_entry[location.block]
    for _, gap in ipairs(entry and entry.metadata.gaps or {}) do
      if gap.row == location.position.row then return nil, "Select a source row" end
    end
  end
  local model = session.file[location.kind == "file" and location.id or location.file]
  if model and model.owner and not (model.owner.stash and action == "stash_restore")
    and action ~= "open" and action ~= "navigate" and action ~= "demand" and action ~= "source_expand" and action ~= "source_collapse" then
    return nil, "Historical commit diffs are read-only"
  end
  assert(view.sequence < maximum, "input sequence exhausted")
  view.sequence, view.cursor, view.applied_actions = view.sequence + 1, cursor, {}
  return history.input(session, { document = session.document, revision = session.revision, view = view.id, sequence = view.sequence,
    action = action, location = location })
end

---@param session ForgeStatusReplica
---@param first integer
---@param last integer
---@param action? string
---@return table
function M.selection(session, first, last, action)
  local index_lines = action == "stage" or action == "unstage" or action == "viewed" or action == "unviewed" or action == "restore_branch_index"
    or action == "stash_save" or action == "stash_restore"
  if index_lines then
    local selected = require("forge.change_selection").rows(first, last, function(row)
      local located = M.locate(session, row, 0)
      local location = located and located.location
      if not location or not located.target or location.kind == "stash" or location.kind == "context" then return end
      local file = location.kind == "file" and location.id or location.file
      local model = session.file[file]
      assert(not model or not model.owner or model.owner.stash and action == "stash_restore",
        "Historical commit diffs are read-only")
      return { kind = location.kind, file = file, key = location.kind == "body" and row or located.target, value = location }
    end)
    assert(#selected > 0, "invalid status selection size")
    return { target = selected }
  end
  local candidates, hunk_file, raw_file = {}, {}, {}
  for row = first, last do
    local located = M.locate(session, row, 0)
    if located and located.target and located.location and located.location.kind ~= "stash" then
      local location = located.location
      local model = session.file[location.kind == "file" and location.id or location.file]
      assert(not model or not model.owner or model.owner.stash and action == "stash_restore",
        "Historical commit diffs are read-only")
      candidates[#candidates + 1] = { location = location, target = located.target, row = row }
      if location.kind == "body" then
        hunk_file[location.file] = true
        if located.target:match("^hunk:") then raw_file[location.file] = true end
      end
    end
  end
  local selected, seen = {}, {}
  for _, candidate in ipairs(candidates) do
    local location = candidate.location
    local key, skip = candidate.target, false
    if candidate.row ~= first and candidate.row ~= last then
      skip = location.kind == "section" or location.kind == "file" and hunk_file[location.id]
        or location.kind == "body" and candidate.target:match("^group:") and raw_file[location.file]
    end
    if not skip and location.kind ~= "context" and not seen[key] then
      selected[#selected + 1], seen[key] = location, true
    end
  end
  assert(#selected > 0, "invalid status selection size")
  return { target = selected }
end

---Publish local context and stash changes without visiting live file headers or bodies.
---@param session ForgeStatusReplica
function M.present_sidebar(session)
  local old = session.presentation_regions
  if not old or not old.prefix_count or not session.block_view or session.render_folded
    or session.status ~= "Applied" or session.inventory.view.kind ~= "status" then
    return M.apply_snapshot(session, session.inventory)
  end
  local ok, failure = pcall(function()
    local started = vim.uv.hrtime()
    if old.tail_stale then
      local sequence = session.block_view.source.sequence
      local first = session.root:at(session.root:count() - old.tail_count)
      old.tail = {}
      for i = sequence:position(first.id), sequence:count() - 1 do
        old.tail[#old.tail + 1] = session.source_block_cache[sequence:at(i).id].block
      end
      old.tail_stale = nil
    end
    local subset = vim.tbl_extend("force", session.inventory, { file = {}, section = {} })
    local prepared = prepare(session, subset)
    local _, source_entry, cache, next_regions = source_blocks(session, prepared)
    local changed = false
    for _, band in ipairs({ "tail", "head" }) do
      local before, after = old[band], next_regions[band]
      if not vim.deep_equal(before, after) then
        local tail = band == "tail"
        require("forge.view_region").replace(session, before, after, tail)
        local count = tail and old.tail_count or old.prefix_count
        local first = tail and session.root:count() - count or 0
        local from = tail and prepared.tail_start or 1
        local last = tail and #prepared.entries or prepared.prefix_count
        local entries = {}
        for i = from, last do entries[#entries + 1] = prepared.entries[i] end
        session.root:splice(first, count, entries)
        for _, block in ipairs(before) do
          local entry = session.source_entry[block.id]
          if entry.kind == "file" then session.file[entry.file] = nil end
          session.source_entry[block.id], session.source_block_cache[block.id] = nil, nil
          session.body_owner[block.id] = nil
          for _, fold in ipairs(block.metadata.fold or {}) do session.source_fold.record[fold.id] = nil end
        end
        for _, block in ipairs(after) do
          local entry = source_entry[block.id]
          if entry.kind == "file" then session.file[entry.file] = prepared.file[entry.file] end
          session.source_entry[block.id], session.source_block_cache[block.id] = entry, cache[block.id]
          session.body_owner[block.id] = prepared.body_owner[block.id]
          for _, fold in ipairs(block.metadata.fold or {}) do
            session.source_fold.record[fold.id] = prepared.fold.record[fold.id]
          end
        end
        changed = true
      end
    end
    if changed then
      session.presentation_regions = next_regions
      session.publication_revision = session.publication_revision + 1
      if session.issues_editor then session.issues_editor.sync() end
      trace(session, "status.sidebar.applied", { elapsed_us = elapsed(started), rows = session.row_count })
    end
  end)
  if not ok then return buffer.fail_apply(session, failure) end
  return { kind = "Applied", revision = session.revision }
end

local progress_namespace = vim.api.nvim_create_namespace("ForgeStatusProgress")
local progress_mark = { push = 1, upstream = 2, about = 3 }

---Only overlay the glyph. A real progress change replaces the underlying context row.
---@param session ForgeStatusReplica
---@param role string
---@param frame string
function M.animate_context(session, role, frame)
  if session.status ~= "Applied" then return end
  local id = "status:context:" .. role
  if not session.sequence.node[id] then return end
  local chunks = session.source_entry[id].chunk[1]
  if not chunks[2] or chunks[2][2] ~= "ForgeStatusFetching" then return end
  local _, start = session.sequence:position(id)
  local row = buffer.physical_row(session, start)
  if not row then return end
  local source = session.decoration_location and session.decoration_location(row)
  if session.decoration_location and (not source or source.block ~= id) then return end
  local column = #chunks[1][1] + (source and source.display_indent or 0)
  vim.api.nvim_buf_set_extmark(session.buffer, progress_namespace, row, column, {
    id = progress_mark[role], virt_text = { { frame, "ForgeStatusFetching" } }, virt_text_pos = "overlay",
    end_col = column + #frame, invalidate = true, undo_restore = false,
  })
  require("forge.infra.command_line_redraw").request()
end

---@param session ForgeStatusReplica
---@param presentation table
function M.present_context(session, presentation)
  if session.presentation.remote_action or (session.presentation.about or {}).state == "generating" then
    vim.api.nvim_buf_clear_namespace(session.buffer, progress_namespace, 0, -1)
  end
  session.presentation = presentation
  if session.inventory and session.status == "Applied" then
    local ok, failure = pcall(function()
      local context = optional(session.inventory.context)
      if not context then return end
      if session.presentation_regions and session.presentation_regions.prefix_count
        and not session.render_folded and session.inventory.view.kind == "status" then
        M.present_sidebar(session)
        return
      end
      local leading = context_entries(session, context)
      local count = 0
      local changed = false
      while count < session.root:count() and session.root:at(count).entry.kind == "context" do
        local previous = session.root:at(count)
        local candidate = leading[count + 1]
        if not candidate or candidate.id ~= previous.id or not vim.deep_equal(candidate.entry, previous.entry) then
          changed = true
        end
        count = count + 1
      end
      if not changed and count == #leading then return end
      -- Annotation rows use their own physical coordinates. Recreate their
      -- visible blocks with the same logical prefix and tail indexes as open.
      adopt(session, prepare(session, session.inventory))
    end)
    if not ok then buffer.fail_apply(session, failure) end
  end
end

---@param session ForgeStatusReplica
---@param window integer
function M.resize(session, window)
  local width = require("forge.width").capture(window).columns
  if session.width == width then return end
  session.width = width
  if session.inventory then M.apply_snapshot(session, session.inventory) end
end

---@param session ForgeStatusReplica
---@param view ForgeInputView
---@param action table
function M.apply_action(session, view, action)
  action = history.rebase_action(session, action)
  local location = action.location
  if location and action.kind == "cursor" then
    if location.kind == "body" then
      local model = session.file[location.file]
      if not model or model.record.generation ~= location.generation or not model.body or model.body.revision ~= location.revision then return "Discarded" end
      action = vim.tbl_extend("force", action, { block = location.block, position = location.position })
    elseif location.kind == "file" then
      action = vim.tbl_extend("force", action, { block = file_key(location.id), position = { row = 0, column = 0 } })
    else return "Discarded" end
  end
  return require("forge.editor_actions").apply(session, view, action)
end

---Open the enclosing folds and align the changed row to the invoking screen row.
---@param session ForgeStatusReplica
---@param window integer
---@param location table Published Status body location.
---@param screen_row integer
function M.reveal_line(session, window, location, screen_row)
  local model = session.file[location.file]
  if not model or model.record.generation ~= location.generation or not model.body
    or model.body.revision ~= location.revision then return end

  local file = file_key(location.file)
  if not buffer.set_expansion(session, file, true) then return end
  if not session.sequence.node[location.block] then
    local view = session.block_view
    local sequence = view.source.sequence
    if not sequence.node[location.block] then return end
    local _, target = sequence:position(location.block)
    target = target + location.position.row
    local enclosing = {}
    for id, record in pairs(session.source_fold.record) do
      if require("forge.nodes").closed(session, id) then
        local _, first = sequence:position(record.owner)
        local _, last = sequence:position(record.fold["end"].block)
        first = first + record.fold.start.row
        last = last + record.fold["end"].position.row
        if first < target and target < last then enclosing[#enclosing + 1] = { id = id, row = first } end
      end
    end
    table.sort(enclosing, function(left, right) return left.row < right.row end)
    for _, fold in ipairs(enclosing) do buffer.set_expansion(session, fold.id, true) end
  end
  if not session.sequence.node[location.block] then return end
  local _, start = session.sequence:position(location.block)
  local row = buffer.physical_row(session, start + location.position.row) + 1
  vim.api.nvim_win_set_cursor(window, { row, location.position.column or 0 })
  if screen_row <= 0 then return end

  vim.api.nvim_win_call(window, function()
    local scrolloff = vim.wo[window].scrolloff
    vim.wo[window].scrolloff = 0
    local ok, failure = pcall(function()
      vim.cmd("normal! zt")
      local best = vim.fn.winsaveview()
      local best_distance = math.huge
      local top = windows.screen_top(window)
      -- Walk display rows so folds, wrapping, and the winbar affect the measurement.
      for _ = 1, vim.api.nvim_win_get_height(window) do
        local actual = top + vim.fn.winline() - 1
        if vim.api.nvim_win_get_cursor(window)[1] ~= row then break end
        local distance = math.abs(actual - screen_row)
        if distance < best_distance then best, best_distance = vim.fn.winsaveview(), distance end
        if actual >= screen_row then break end
        local previous = vim.fn.winsaveview()
        vim.cmd([[execute "normal! \<C-Y>"]])
        if vim.deep_equal(vim.fn.winsaveview(), previous) then break end
      end
      vim.fn.winrestview(best)
    end)
    vim.wo[window].scrolloff = scrolloff
    if not ok then error(failure, 0) end
  end)
end

M.close = buffer.close

---@param session ForgeStatusReplica
---@param updates table[]
---@return table
function M.apply_updates(session, updates)
  local ok, result = pcall(windows.transaction, session, function() return apply_updates(session, updates) end,
    { updates = updates })
  if not ok then return buffer.fail_apply(session, result) end
  return result
end

---@param session ForgeStatusReplica
---@param body_page table
---@param expanded? boolean
---@return table
function M.apply_body(session, body_page, expanded)
  return windows.transaction(session, function() return apply_body(session, body_page, expanded) end,
    { body = body_page })
end

return M
