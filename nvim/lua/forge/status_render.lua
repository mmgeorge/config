local M = {}
local buffer = require("forge.buffer")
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
---@field header table
---@field body? ForgeBufferFragment
---@field recovering? boolean
---@field owner? ForgeStatusCommitComparison

---@class ForgeStatusInput
---@field document string
---@field revision integer
---@field view string
---@field sequence integer
---@field action string
---@field location table Semantic header identity or validated body-relative position.

---@class ForgeStatusReplica
---@field source_entry table<string, table>
---@field source_fold table
---@field projection? table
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
---@field context_width? integer
---@field row_count integer
---@field retain_removed_position boolean
---@field fold table
---@field changedtick integer
---@field publication_revision integer Advances after every committed projection, including body-only updates.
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

local function file_header(record, body, key, display_path)
  counter(record.id)
  counter(record.generation)
  assert(type(record.path) == "string" and not record.path:find("[\n\r%z]"), "invalid status display path")
  assert(section_label[record.section] or record.section == "untracked", "unknown status section")
  assert(type(record.header) == "table" and #record.header > 0, "missing native file header")
  local chunk, path_segment_seen = {}, false
  for _, segment in ipairs(record.header) do
    assert(type(segment.text) == "string" and not segment.text:find("[\n\r%z]"), "invalid file header text")
    assert(type(segment.capture) == "string", "invalid file header highlight")
    local text = segment.text
    local is_path_segment = segment.capture == "ForgeStatusPath" and not path_segment_seen
    if segment.capture == "ForgeStatusPath" then path_segment_seen = true end
    if is_path_segment and display_path ~= record.path then
      local start = text:find(record.path, 1, true)
      if start then text = text:sub(1, start - 1) .. display_path .. text:sub(start + #record.path) end
    end
    chunk[#chunk + 1] = { text, segment.capture }
  end
  local parts = {}
  for index = 1, #chunk do parts[index] = chunk[index][1] end
  local header = entry({ table.concat(parts) }, { chunk }, { kind = "file", id = key or record.id }, "file")
  header.file = key or record.id
  header.row_count = body and body.row_count > 0 and 1 + body.row_count or 2
  return header
end

local function context_entry(role, label, values)
  local prefix = label ~= "" and string.format("%-8s", label .. ":") or ""
  local chunk = { { prefix, "ForgeStatusLabel" } }
  vim.list_extend(chunk, values)
  local parts = {}
  for index, value in ipairs(chunk) do parts[index] = value[1] end
  local text = table.concat(parts)
  assert(not text:find("[%z\r\n]"), "invalid status context text")
  return entry({ text }, { chunk }, { kind = "context", role = role }, "context")
end

local function commit_chunks(commit, role, reference_width)
  local padding = math.max(0, reference_width - vim.fn.strdisplaywidth(commit.reference))
  local chunks = { { commit.oid:sub(1, 7), "ForgeStatusObjectId" }, { " ", "ForgeStatusPR" },
    { commit.reference, role == "head" and "ForgeStatusBranch" or "ForgeStatusRemote" },
    { string.rep(" ", padding + 1) .. commit.subject, "ForgeStatusPR" } }
  local count = 0
  for _, chunk in ipairs(chunks) do count = count + vim.fn.strchars(chunk[1]) end
  if count <= 100 then return chunks end
  local result, remaining = {}, 99
  for _, chunk in ipairs(chunks) do
    local text = vim.fn.strcharpart(chunk[1], 0, remaining)
    if text ~= "" then result[#result + 1] = { text, chunk[2] } end
    remaining = remaining - vim.fn.strchars(text)
    if remaining == 0 then break end
  end
  result[#result + 1] = { "…", "ForgeStatusPR" }
  return result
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

local function context_entries(session, context)
  local leading, recent = {}, {}
  local function append(collection, role, label, chunks)
    collection[#collection + 1] = { id = "status:context:" .. role,
      entry = context_entry(role, label, chunks) }
  end
  local reference_width = 0
  for _, role in ipairs({ "head", "upstream", "push" }) do
    local commit = optional(context[role])
    if commit then reference_width = math.max(reference_width, vim.fn.strdisplaywidth(commit.reference)) end
  end
  local head = optional(context.head)
  append(leading, "head", "Head", head and commit_chunks(head, "head", reference_width)
    or { { (optional(context.branch) or "(detached)") .. " (no commits)", "ForgeStatusPR" } })
  for _, role in ipairs({ "upstream", "push" }) do
    local commit = optional(context[role])
    local remote = session.presentation.remote_action
    if remote and role == (remote.action == "push" and "push" or "upstream") then
      append(leading, role, role == "upstream" and "Merge" or "Push", { { remote.status, "ForgeStatusFetching" } })
    elseif commit then append(leading, role, role == "upstream" and "Merge" or "Push", commit_chunks(commit, role, reference_width)) end
  end
  append(leading, "pr", "PR", summary_chunks(session.presentation.pr, "none"))
  append(leading, "about", "About", summary_chunks(session.presentation.about))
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

local function prepare(session, snapshot, checkpoint)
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
  for index, value in ipairs(snapshot.file) do
    assert(not file[value.id], "duplicate status file")
    local previous = session.file[value.id]
    local body = previous and previous.record.generation == value.generation and previous.body or nil
    local display_path = relative_file_path(session, snapshot, value.path)
    local same_header = previous and previous.record == value and previous.display_path == display_path
    local header = same_header and previous.header or file_header(value, body, nil, display_path)
    file[value.id] = { record = value, display_path = display_path, header = header, body = body,
      recovering = previous and previous.record.generation == value.generation and previous.recovering or nil }
    if checkpoint and index % 64 == 0 then checkpoint() end
  end
  local seen = {}
  local function push_file(key, model)
    local node = push(file_key(key), model.header)
    fold(file_key(key), node, 0, node, model.header.row_count, true)
    if model.body then
      for body_id, value in pairs(model.body.block) do block[body_id], body_owner[body_id] = value, key end
      for fold_id, value in pairs(model.body.fold.record) do record[fold_id] = value end
    end
    return node
  end
  local function push_comparison_file(owner, value)
    local key = history.file_key(owner, value.id)
    local previous = session.file[key]
    local body = previous and previous.record.generation == value.generation and previous.body or nil
    local display_path = relative_file_path(session, snapshot, value.path)
    local model = { record = value, display_path = display_path, body = body, owner = owner,
      header = file_header(value, body, key, display_path),
      recovering = previous and previous.record.generation == value.generation and previous.recovering or nil }
    file[key] = model
    return push_file(key, model)
  end
  for _, section in ipairs(snapshot.section) do
    assert(section_label[section.kind] and not seen[section.kind] and #section.file > 0, "invalid status section")
    seen[section.kind] = true
    local text = section_label[section.kind] .. " (" .. #section.file .. "):"
    if snapshot.view.kind == "comparison" then
      text = (snapshot.view.worktree and "Changes vs " or "Commit ") .. snapshot.view.title .. " (" .. #section.file .. "):"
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
  if snapshot.view.kind == "status" and (#(session.stash or {}) > 0 or session.pending_stash) then
    local text = ("Stashes (%d):"):format(#(session.stash or {}))
    local header = push("status:stashes", entry({ "", text }, { {}, { { text, "ForgeStatusHeader" } } }, nil, "label"))
    local endpoint = header
    if session.pending_stash then
      local label = session.pending_stash .. "  [active, unsaved]"
      endpoint = push("status:stash-pending", entry({ label }, { { { label, "ForgeStatusLabel" } } }, nil, "label"))
    end
    for _, stash in ipairs(session.stash or {}) do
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
          for _, value in ipairs(owner.snapshot.file) do endpoint = push_comparison_file(owner, value) end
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
    fold(header.id, header, 1, endpoint, endpoint.entry.row_count, false)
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
        for _, record_value in ipairs(owner.snapshot.file) do
          endpoint = push_comparison_file(owner, record_value)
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
    publication_revision = publication_revision }
end

local function adopt(session, prepared)
  if session.status == "Closed" then return { kind = "Closed" } end
  if prepared.publication_revision ~= session.publication_revision
    or session.inventory and prepared.inventory.revision < session.inventory.revision then
    return { kind = "Superseded" }
  end
  local source = { document = session.document, revision = prepared.inventory.revision, block = {} }
  local starts, source_entry, rows = {}, {}, 0
  local previous = session.source_block_cache or {}
  local cache = {}
  local function append(id, entry, text)
    local retained = previous[id]
    local metadata = retained and retained.entry == entry and retained.base or vim.deepcopy(entry.metadata)
    metadata.fold = metadata.fold or {}
    local column
    for row, chunks in ipairs(not (retained and retained.entry == entry) and entry.chunk or {}) do
      column = 0
      for _, chunk in ipairs(chunks) do
        if #chunk[1] > 0 then
          metadata.decoration[#metadata.decoration + 1] = { range = {
            start = { row = row - 1, column = column },
            ["end"] = { row = row - 1, column = column + #chunk[1] } }, capture = chunk[2], priority = 110 }
          column = column + #chunk[1]
        end
      end
    end
    local base = metadata
    metadata = vim.tbl_extend("force", {}, base)
    metadata.fold = vim.list_slice(base.fold or {})
    starts[id], source_entry[id] = rows, entry
    source.block[#source.block + 1] = { id = id, text = text, metadata = metadata }
    cache[id] = { entry = entry, base = base }
    rows = rows + #text
  end
  for index = 0, prepared.root:count() - 1 do
    local node = prepared.root:at(index)
    append(node.id, node.entry, node.entry.text)
    if node.entry.kind == "file" then
      local body = prepared.file[node.entry.file].body
      if body and body.row_count > 0 then
        for child = 0, body.sequence:count() - 1 do
          local item = body.sequence:at(child)
          append(item.id, item.entry, item.entry.text)
        end
      else
        append(node.id .. ":placeholder", { metadata = {target={},decoration={},editable_region={}} }, {""})
      end
    end
  end
  local by_id = {}
  for _, block in ipairs(source.block) do by_id[block.id] = block end
  local function endpoint(row)
    for index = #source.block, 1, -1 do
      local block = source.block[index]
      if starts[block.id] < row then return { block=block.id, position={row=row-starts[block.id],column=0} } end
    end
    return {block=source.block[1].id,position={row=0,column=0}}
  end
  for id, record in pairs(prepared.fold.record) do
    local owner = by_id[record.owner]
    if owner then
      local present = false
      for _, fold in ipairs(owner.metadata.fold) do if fold.id == id then present = true break end end
      if not present then
        local fold = vim.deepcopy(record.fold)
        local end_node = prepared.root.node[fold["end"].block]
        if end_node then
          local _, start = prepared.root:position(end_node.id)
          fold["end"] = endpoint(start + fold["end"].position.row)
        end
        owner.metadata.fold[#owner.metadata.fold+1] = fold
      end
      if source_entry[owner.id].kind == "file" or source_entry[owner.id].kind == "section"
        or source_entry[owner.id].kind == "label" or source_entry[owner.id].kind == "context" then
        owner.metadata.node_marker = {row=record.fold.start.row,capture="Normal"}
      end
    end
  end
  local started = vim.uv.hrtime()
  for _, block in ipairs(source.block) do
    local old = previous[block.id]
    if old and old.block and old.block.text == block.text and vim.deep_equal(old.block.metadata, block.metadata) then
      block.metadata = old.block.metadata
    end
    cache[block.id].block = block
  end
  session.root, session.file, session.body_owner = prepared.root, prepared.file, prepared.body_owner
  session.source_fold = prepared.fold
  session.source_entry, session.inventory = source_entry, prepared.inventory
  session.context_width = session.width
  local result = buffer.apply_snapshot(session, source)
  assert(result.kind == "Applied", result.diagnostic or result.kind)
  session.publication_revision = session.publication_revision + 1
  session.source_block_cache = cache
  if session.issues_editor then session.issues_editor.sync() end
  return { kind = "Applied", revision = session.revision, buffer_us = elapsed(started), edits = {} }
end

---@param document string
---@param options table
---@return ForgeStatusReplica
function M.open(document, options)
  local session = buffer.open(document, vim.tbl_extend("force", options or {}, {
    preserve_view = true, retain_removed_position = true,
  }))
  session.file, session.body_owner, session.root, session.commit = {}, {}, Sequence.new(), {}
  session.presentation, session.width = { pr = { state = "fetching" }, about = { state = "none" } }, 80
  session.publication_revision = 0
  session.locate = function(row, column) return M.locate(session, row, column) end
  session.capture = function(view, action) return M.capture(session, view, action) end

  return session
end

---@param session ForgeStatusReplica
---@param snapshot table
---@param callback? fun(result: table)
---@return table?
function M.apply_snapshot(session, snapshot, callback)
  local started = vim.uv.hrtime()
  local budget = started
  local timing = { files = #snapshot.file, callback_count = 0, longest_callback_us = 0, work_us = 0 }
  local function prepare_snapshot()
    local prepared = prepare(session, snapshot, callback and function()
      if elapsed(budget) >= 4000 then coroutine.yield() budget = vim.uv.hrtime() end
    end)
    local formatting_us = elapsed(started) - prepared.index_us
    local result = adopt(session, prepared)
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
    for _, id in ipairs(delta.removed) do file[id] = nil end
    for _, value in ipairs(delta.file) do file[value.id] = value end
    local section = {}
    for _, value in ipairs(snapshot.section) do section[value.kind] = value end
    for _, value in ipairs(delta.section) do section[value.kind] = value end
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
  local ok, result = pcall(function()
    local snapshot = delta_snapshot(session.inventory, delta)
    return adopt(session, prepare(session, snapshot))
  end)
  if not ok then return buffer.fail_apply(session, result) end
  return result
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
function M.apply_updates(session, updates)
  if session.status == "Closed" then return { kind = "Discarded" } end
  local previous_file, previous_inventory = session.file, session.inventory
  local previous_snapshot, candidate_file = {}, nil
  local ok, result = pcall(function()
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
        for _, native_delivery in ipairs(update.body) do
          local delivery = history.delivery(session, native_delivery)
          local value = assert(record[delivery.file], "status update body has no file")
          assert(delivery.generation == value.generation, "status update body generation differs")
          local previous = file[delivery.file]
          local body = previous and previous.record.generation == value.generation and previous.body
          local document = "body:" .. identity_text(delivery.file) .. ":" .. identity_text(delivery.generation)
          if optional(delivery.snapshot) then
            assert(delivery.snapshot.document == document, "status update body identity differs")
            if not body or body.revision < delivery.snapshot.revision then body = buffer.fragment(delivery.snapshot) end
          elseif optional(delivery.patch) then
            local patch = delivery.patch
            assert(patch.document == document, "status update body identity differs")
            assert(body, "status update patch has no retained body")
            if body.revision < patch.next then
              assert(body.revision == patch.base, "status update body revision differs")
              local prepared = buffer.prepare_fragment_patch(body, patch)
              body = buffer.fork_fragment(body)
              buffer.apply_fragment_patch(body, patch, prepared)
            end
          end
          file[delivery.file] = { record = value, body = body,
            recovering = previous and previous.record.generation == value.generation and previous.recovering or nil }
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
    for owner, snapshot in pairs(previous_snapshot) do owner.snapshot = snapshot end
    if session.file == candidate_file then session.file = previous_file end
    return buffer.fail_apply(session, result)
  end
  return result
end

---@param session ForgeStatusReplica
---@param delivery table
---@return table
function M.apply_body(session, delivery)
  delivery = history.delivery(session, delivery)
  if delivery.document ~= session.document or session.status ~= "Applied"
    and not (session.status == "Desynchronized" and optional(delivery.snapshot)) then return { kind = "Discarded" } end
  local model = session.file[delivery.file]
  if not model or model.record.generation ~= delivery.generation then return { kind = "Discarded" } end
  local ok, result = pcall(function()
    assert(vim.api.nvim_buf_get_changedtick(session.buffer) == session.changedtick, "status buffer was changed externally")
    local body = model.body
    if optional(delivery.snapshot) then
      assert(delivery.snapshot.document == "body:" .. identity_text(delivery.file) .. ":" .. identity_text(delivery.generation), "status body identity differs")
      counter(delivery.snapshot.revision)
      if session.status == "Applied" and body and body.revision >= delivery.snapshot.revision then return { kind = "Applied" } end
      body = buffer.fragment(delivery.snapshot)
    elseif optional(delivery.patch) then
      local patch = delivery.patch
      assert(patch.document == "body:" .. identity_text(delivery.file) .. ":" .. identity_text(delivery.generation), "status body identity differs")
      assert(counter(patch.next) == counter(patch.base) + 1, "patch revision advance differs")
      if body and patch.next <= body.revision then return { kind = "Applied" } end
      if not body or patch.base ~= body.revision then
        assert(session.recover_body, "status body requires snapshot recovery")
        if not model.recovering then
          model.recovering = true
          session.recover_body(delivery.file, delivery.generation)
        end
        return { kind = "Recovering" }
      end
      local prepared = buffer.prepare_fragment_patch(body, delivery.patch)
      buffer.apply_fragment_patch(body, delivery.patch, prepared)
    else return { kind = "Applied" } end
    model.body = body
    model.header = file_header(model.record, body, delivery.file, model.display_path)
    return adopt(session, prepare(session, session.inventory))
  end)
  if not ok then
    session.status = "Desynchronized"
    session.notice(tostring(result))
    if session.recover_body and not model.recovering then
      model.recovering = true
      session.recover_body(delivery.file, delivery.generation)
    end
    return { kind = "Desynchronized", diagnostic = tostring(result) }
  end
  if optional(delivery.syntax_diagnostic) then session.notice(delivery.syntax_diagnostic) end
  return result
end

---@param session ForgeStatusReplica
---@param row integer
---@param column integer
---@return table?
function M.locate(session, row, column)
  local source_row = session.decoration_location and session.decoration_location(row)
  if session.decoration_location and not source_row then return nil end
  local node = source_row and session.sequence.node[source_row.block] or session.sequence:locate(row)
  if not node then return nil end
  local _, start = session.sequence:position(node.id)
  local relative = require("forge.node_projection").source_position(session, node.id,
    source_row and source_row.position or {row=row-start,column=column}).row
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
  return { block = node.id, position = { row = relative, column = column }, target = target, location = semantic }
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
  local model = session.file[location.kind == "file" and location.id or location.file]
  if model and model.owner and not (model.owner.stash and action == "stash_restore")
    and action ~= "open" and action ~= "navigate" and action ~= "demand" and action ~= "source_expand" and action ~= "source_collapse" then
    return nil, "Historical commit diffs are read-only"
  end
  assert(view.sequence < maximum, "input sequence exhausted")
  view.sequence, view.cursor, view.effect = view.sequence + 1, cursor, {}
  return history.input(session, { document = session.document, revision = session.revision, view = view.id, sequence = view.sequence,
    action = action, location = location })
end

---@param session ForgeStatusReplica
---@param first integer
---@param last integer
---@param action? string
---@return table
function M.selection(session, first, last, action)
  local index_lines = action == "stage" or action == "unstage" or action == "stash_save" or action == "stash_restore"
  local candidates, hunk_file, raw_file = {}, {}, {}
  for row = first, last do
    local folded = index_lines and vim.fn.foldclosed(row + 1) or -1
    if folded == -1 or folded == row + 1 then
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
  end
  local selected, seen = {}, {}
  for _, candidate in ipairs(candidates) do
    local location = candidate.location
    local key, skip = candidate.target, false
    if index_lines then
      if location.kind == "body" then key = candidate.row end
      skip = location.kind == "section" and first ~= last or location.kind == "file" and hunk_file[location.id]
    elseif candidate.row ~= first and candidate.row ~= last then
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

---@param session ForgeStatusReplica
---@param presentation table
function M.present_context(session, presentation)
  session.presentation = presentation
  if session.inventory and session.status == "Applied" then
    local ok, failure = pcall(function()
      local context = optional(session.inventory.context)
      if not context then return end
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
      session.root:splice(0, count, leading)
      adopt(session, { root = session.root, file = session.file, body_owner = session.body_owner,
        inventory = session.inventory, fold = session.source_fold, publication_revision = session.publication_revision })
    end)
    if not ok then buffer.fail_apply(session, failure) end
  end
end

---@param session ForgeStatusReplica
---@param window integer
function M.resize(session, window)
  local width = math.max(1, math.min(4096, vim.api.nvim_win_get_width(window)))
  if session.width == width then return end
  session.width = width
  if session.inventory then M.present_context(session, session.presentation) end
end

---@param session ForgeStatusReplica
---@param view ForgeInputView
---@param effect table
function M.apply_effect(session, view, effect)
  effect = history.effect(session, effect)
  local location = effect.location
  if location and effect.kind == "cursor" then
    if location.kind == "body" then
      local model = session.file[location.file]
      if not model or model.record.generation ~= location.generation or not model.body or model.body.revision ~= location.revision then return "Discarded" end
      effect = vim.tbl_extend("force", effect, { block = location.block, position = location.position })
    elseif location.kind == "file" then
      effect = vim.tbl_extend("force", effect, { block = file_key(location.id), position = { row = 0, column = 0 } })
    else return "Discarded" end
  end
  return require("forge.effects").apply(session, view, effect)
end

M.close = buffer.close
return M
