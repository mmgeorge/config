local MiniTest = require("mini.test")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local wait_until = dofile("nvim/plugins/forge/tests/support/wait.lua")
local buffer = dofile("nvim/plugins/forge/tests/support/buffer.lua")
local keymap = dofile("nvim/plugins/forge/tests/support/keymap.lua")
local mock_client = dofile("nvim/plugins/forge/tests/support/mock_client.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local github_image = dofile("nvim/plugins/forge/tests/support/github_image.lua")
local notify = dofile("nvim/plugins/forge/tests/support/notify.lua")
local temp = dofile("nvim/plugins/forge/tests/support/temp.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

local function review_client()
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  host:respond(rpc.harper_settings, {})
  host:respond(rpc.repository_preferences, {})
  return host
end

T["reopening a PR shows Overview and preserves the review summary"] = function()
  vim.o.columns = 100
  local repository_cache = require("github.repo_cache")
  stub(repository_cache, "enable_user_suggestions", function() end)
  stub(require("github.repo_users"), "ensure_metadata", function() end)
  stub(require("github.issue_index"), "ensure_repo", function() end)
  stub(require("forge.text"), "attach", function() end)
  local document = "review-mode-fixture"
  local summary = "Earlier\r\nfinding"
  local draft_revision = "r1"
  local batched, revision = true, 0
  local hold_review, publish_review
  local metadata = { target = {}, decoration = {}, gutter = {}, fold = {}, editable_region = {} }
  local github = require("forge.rpc").github
  local host = review_client()
  host:respond(github.actor_get, { login = "fixture" })
  host:respond(github.issue_document, { content_id = "pr-9", projects = {} })
  host:respond(github.review_document_open, { document = document, field = {} })
  host:respond(github.review_document_header_load, {})
  host:respond(github.review_document_load, {})
  host:respond(github.review_document_view_set, vim.NIL)
  host:respond(github.review_document_close, {})
  host:defer(github.review_document_batch_draft_apply)
  host:handle(github.review_document_batch_begin, function(request)
    batched = true
    request:reply({
      draft = { revision = draft_revision, summary = summary, comment = {} } })
  end)
  host:handle(github.review_document_render, function(request)
    if request.spec.params.overview then batched = false end
    revision = revision + 1
    local blocks = { { id = "title", text = { "Pull request" }, metadata = metadata } }
    if batched then
      local status = summary == "" and "none" or "saved"
      blocks[#blocks + 1] = { id = "draft", text = { "GitHub draft: " .. status }, metadata = metadata }
    else
      blocks[#blocks + 1] = { id = "overview:Activity", text = { "Last month" }, metadata = metadata }
    end
    local function publish()
      request:reply({ snapshot = { document = document, revision = revision, block = blocks },
        field = {}, comment = {}, inline_anchor = {}, draft = batched and
          { revision = draft_revision, summary = summary, comment = {} } or nil })
    end
    if batched and hold_review then publish_review = publish else publish() end
  end)
  local commands = require("forge.views.review.open")
  local review = require("forge.views.review.document")
  local pr = { number = 9, repo = "owner/project" }
  local state = commands.open_pr(pr)
  local function ready()
    return state.shown and state.view_ready and state.initial_sections_complete
      and not state.revalidating and not state.refresh_pending and not state.rendering
  end
  wait_until(ready, "PR Overview did not open")
  local buf = state.replica.buffer
  eq(vim.fn.fnamemodify(vim.api.nvim_buf_get_name(buf), ":t"), "pr-9")
  wait_until(function() return state.sidebar and state.sidebar.rows end, "Overview sidebar did not open")
  require("cursor_picker").bind_code_actions(buf, "<leader>r")
  hold_review = true
  keymap.invoke("<leader>r")
  wait_until(function() return publish_review end, "review render not requested")
  eq(vim.fn.fnamemodify(vim.api.nvim_buf_get_name(buf), ":t"), "pr-9")
  hold_review = false
  publish_review()
  wait_until(function() return state.mode == "batched" and ready() end, "PR Review did not open")
  eq(vim.fn.fnamemodify(vim.api.nvim_buf_get_name(buf), ":t"), "review-9")
  wait_until(function() return not state.sidebar end, "Review retained the Overview sidebar")
  keymap.invoke("cc")
  eq(vim.bo.filetype, "ForgeReviewFinalComment")
  eq(buffer.lines(0), { "Earlier", "finding" })
  buffer.set(0, { "New finding", "Follow-up" })
  keymap.invoke("<C-s>")
  local save = host:take(github.review_document_batch_draft_apply)
  eq(save.spec.params.revision, "r1")
  summary = "New finding\r\nFollow-up"
  draft_revision = "r2"
  eq(save.spec.params.draft, { operation = "summary", text = summary })
  save:reply({ outcome = "saved", draft = { revision = draft_revision, summary = summary, comment = {} } })
  wait_until(function() return ready() and buffer.find_row(buf, "GitHub draft: saved") end, "draft header did not refresh")
  host:expect_no_request(github.review_document_batch_submit)
  buffer.set(0, { "Discarded edit" })
  keymap.invoke("<Esc>")
  review.close(state)
  MiniTest.expect.equality(commands.open_pr(pr) == state, true)
  wait_until(function() return ready() and not state.overview_requested end, "PR did not return to Overview")
  eq(vim.fn.fnamemodify(vim.api.nvim_buf_get_name(buf), ":t"), "pr-9")
  MiniTest.expect.equality(state.mode, "overview")
  wait_until(function() return state.sidebar and state.sidebar.rows end, "Overview sidebar did not return")
  keymap.feed("or")
  wait_until(function() return state.mode == "batched" and ready() end, "PR Review did not resume")
  keymap.invoke("cc")
  eq(buffer.lines(0), { "New finding", "Follow-up" })
  keymap.invoke("<Esc>")
end

--- Opens a PR from a fixture and leaves its normal buffer mappings active.
local function open_review(presentation, configure, repository, directory)
  stub(require("forge.text.service"), "initialize", function() end)
  local markdown = require("forge.description_markdown")
  stub(markdown, "attach", function(options) return { options = options, active = true, anchor = function() end } end)
  stub(markdown, "refresh", function() end)
  stub(markdown, "detach", function(handle) if handle then handle.active = false end end)
  local state
  MiniTest.finally(function()
    if state and state.replica then
      pcall(require("github.sidebar").close, state)
      pcall(vim.api.nvim_buf_delete, state.replica.buffer, { force = true })
    end
    pcall(isolation.drain_scheduled_work)
  end)
  local initial = presentation()
  local rpc = require("forge.rpc")
  local github = rpc.github
  local host = review_client()
  host:respond(github.actor_get, { login = "viewer" })
  host:respond(github.issue_document, { content_id = "pr-7", projects = {} })
  host:respond(github.review_document_open, {
    document = initial.snapshot.document, diff_view = initial.diff_view, field = initial.field,
  })
  host:respond(github.review_document_header_load, { ready = true })
  host:respond(github.review_document_load, { diagnostic = {} })
  host:handle(github.review_document_render, function(request) request:reply(presentation()) end)
  host:respond(github.review_document_view_set, vim.NIL)
  host:respond(github.review_document_close, { closed = true })
  host:respond(rpc.review_thread_list, {})
  configure(host, github.review_document_input_apply)
  local errors = {}
  state = require("forge.views.review.document").open({
    directory = directory or vim.fn.getcwd(), number = 7,
    repository = repository or { hostname = "github.example", owner = "owner", name = "project" },
    on_error = function(message) errors[#errors + 1] = message end,
  })
  wait_until(function()
    return state.view_ready and state.initial_sections_complete and not state.rendering
  end, "review did not open", { errors = errors })
  return state, errors, host
end

local function open_field(label, column)
  local row = assert(buffer.find_row(0, label))
  vim.api.nvim_win_set_cursor(0, { row, column or 0 })
  keymap.invoke("<CR>")
  wait_until(function() return vim.bo.filetype == "ForgeInputPicker" end, "missing picker for " .. label)
  vim.cmd("stopinsert")
  return row
end

local function edit_description()
  local row = assert(buffer.find_row(0, "Initial body"))
  vim.api.nvim_win_set_cursor(0, { row, 0 })
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = vim.api.nvim_get_current_buf() })
  keymap.feed("A appended<Esc>")
  assert(buffer.find_row(0, "Initial body appended"))
  eq(vim.bo.modified, true)
  keymap.feed("gg")
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = vim.api.nvim_get_current_buf() })
end

local function open_review_choices(initial, field, choices, projects)
  local cache = require("github.repo_cache")
  stub(cache, "contributors", function() return {} end)
  stub(cache, "enable_user_suggestions", function() end)
  stub(require("github.repo_users"), "ensure_metadata", function() end)
  stub(require("github.issue_index"), "ensure_repo", function() end)
  local github = require("forge.rpc").github
  return open_review(function() return initial end, function(host)
    host:defer(github.review_document_save)
    host:handle(github.issue_document, function(request)
      if request.spec.params.operation == "projects" then
        request:reply({ content_id = "pr-7", projects = vim.deepcopy(projects or {}) })
        return
      end
      if request.spec.params.operation == "project_change" then return end
      eq(request.spec.params.operation, "choices")
      eq(request.spec.params.field, field)
      request:reply(choices)
    end)
  end, { hostname = cache.hostname(), owner = "sample", name = "project" })
end

T["a new PR conversation comment requires confirmation and declining preserves the open composer"] = function()
  local github = require("forge.rpc").github
  local state, _, host = open_review_choices(mock_client.recording("review-semantic.json").initial)
  local latest = "first"
  host:handle(github.issue_document, function(request)
    eq(request.spec.params.operation, "conversation_head")
    eq(request.spec.params.number, 7)
    request:reply({ parent_node_id = "pr", latest_id = latest, latest_created_at = "2026-01-01T00:00:00Z" })
  end)
  local posted
  host:handle(github.review_mutate, function(request)
    posted = request.spec.params.creation
    request:reply({ outcome = "submitted", record = {
      version = 1, resource = posted.resource,
      capture = { operation_id = "comment", actor = "viewer", operation = "conversation_create" },
      state = { phase = "confirmed" },
    } })
  end)
  host:defer(github.review_document_section_get)
  keymap.invoke("C")
  eq(vim.bo.filetype, "ForgeReviewCommentInput")
  vim.cmd.stopinsert()
  local editor = vim.api.nvim_get_current_buf()
  buffer.set(0, { "Reply", "", "**details**" })
  latest = "second"
  keymap.invoke("<C-s>")
  wait_until(function() return vim.bo.filetype == "ForgeConfirm" end, "missing new comment warning")
  keymap.invoke("n")
  eq(vim.api.nvim_get_current_buf(), editor)
  eq(vim.bo.modifiable, true)
  eq(buffer.lines(0), { "Reply", "", "**details**" })
  eq(posted, nil)
  keymap.invoke("<C-s>")
  wait_until(function() return vim.bo.filetype == "ForgeConfirm" end, "missing confirmation on retry")
  keymap.invoke("y")
  wait_until(function() return posted end, "PR comment not sent")
  eq(posted.parent_node_id, "pr")
  eq(posted.mutation, { operation = "conversation_create", body = "Reply\n\n**details**" })
  eq(vim.api.nvim_get_current_buf(), state.replica.buffer)
  eq(host:take(github.review_document_section_get).spec.params.section, "conversation")
end

local function open_project_review()
  local initial = mock_client.recording("review-semantic.json").initial
  local projects = { { id = "roadmap", title = "Roadmap", item_id = "card", fields = {
    { id = "note", name = "Note", kind = "text", value = "Initial note" },
  } } }
  local state, errors, host = open_review_choices(initial, nil, nil, projects)
  wait_until(function() return buffer.find_row(state.replica.buffer, "Initial note") end,
    "PR project did not load", { errors = errors })
  return host, projects, errors
end

local function expect_no_project_change(host, ...)
  isolation.drain_scheduled_work()
  local allowed = { ... }
  for _, request in ipairs(host.requests) do
    if not vim.tbl_contains(allowed, request) then
      MiniTest.expect.no_equality((request.spec.params or {}).operation, "project_change")
    end
  end
end

local function open_multi_project_review(selected)
  local initial = mock_client.recording("review-semantic.json").initial
  local projects = { { id = "roadmap", title = "Roadmap", item_id = "card", fields = {
    { id = "areas", name = "Areas", kind = "multi_select", value = selected,
      options = { { id = "client", name = "Frontend" }, { id = "server", name = "Backend" } } },
  } } }
  local state, errors, host = open_review_choices(initial, nil, nil, projects)
  wait_until(function() return buffer.find_row(state.replica.buffer, "Areas:") end,
    "PR project choices did not load", { errors = errors })
  return host
end

T["PR project multi-select preserves filtered choices and saves their IDs together"] = function()
  local host = open_multi_project_review({ "client" })
  open_field("Areas:")
  keymap.feed("ABackend<Esc><CR>")
  eq(vim.bo.filetype, "ForgeInputPicker")
  keymap.invoke("<C-s>")
  assert(buffer.find_row(0, "Frontend, Backend"))
  eq(vim.bo.modified, true)
  local request = host:take(require("forge.rpc").github.issue_document)
  eq(request.spec.params.operation, "project_change")
  eq(request.spec.params.number, 7)
  eq(request.spec.params.baseline, { "client" })
  local change = request.spec.params.change
  eq({ change.action, change.kind, change.field_id, change.value },
    { "set", "multi_select", "areas", { "client", "server" } })
  request:reply({ item_id = "card" })
  wait_until(function() return not vim.bo.modified end, "PR multi-select save did not settle")
  assert(buffer.find_row(0, "Frontend, Backend"))
end

T["PR project multi-select ignores option order and clears the last selections without a value"] = function()
  local host = open_multi_project_review({ "server", "client" })
  open_field("Areas:")
  keymap.invoke("<C-s>")
  eq(vim.bo.modified, false)
  expect_no_project_change(host)
  open_field("Areas:")
  keymap.feed("<CR>j<CR>")
  keymap.invoke("<C-s>")
  eq(buffer.find_row(0, "Frontend"), nil)
  eq(buffer.find_row(0, "Backend"), nil)
  eq(vim.bo.modified, true)
  local change = host:take(require("forge.rpc").github.issue_document).spec.params.change
  eq({ change.action, change.field_id }, { "clear", "areas" })
  eq(change.value, nil)
end

T["removing a PR project immediately sends only the membership change"] = function()
  local github = require("forge.rpc").github
  local host, projects = open_project_review()
  edit_description()
  open_field("Projects:")
  keymap.invoke("<CR>")
  eq(vim.bo.filetype, "ForgeInputPicker")
  keymap.invoke("<C-s>")
  eq(buffer.find_row(0, "Initial note"), nil)
  eq(vim.bo.modified, true)
  local request = host:take(github.issue_document)
  local change = request.spec.params.change
  eq({ change.action, change.project_id, change.item_id, change.content_id },
    { "remove", "roadmap", "card", "pr-7" })
  projects[1].item_id = nil
  request:reply({ item_id = "card" })
  expect_no_project_change(host, request)
  eq(buffer.find_row(0, "Initial note"), nil)
  assert(buffer.find_row(0, "Initial body appended"))
  eq(vim.bo.modified, true)
  host:expect_no_request(github.review_document_save)
end

T["PR refresh updates the assigned project text and clearing it submits a field deletion"] = function()
  local github = require("forge.rpc").github
  local host, projects = open_project_review()
  projects[1].fields[1].value = "Updated note"
  keymap.invoke("R")
  wait_until(function() return buffer.find_row(0, "Updated note") end, "PR project did not refresh")
  isolation.drain_scheduled_work()
  open_field("Updated note")
  eq(buffer.lines(0), { "Updated note" })
  keymap.feed("cc<Esc><CR>")
  eq(buffer.find_row(0, "Updated note"), nil)
  eq(vim.bo.modified, true)
  local change = host:take(github.issue_document).spec.params.change
  eq({ change.action, change.item_id, change.field_id }, { "clear", "card", "note" })
  host:expect_no_request(github.review_document_save)
end

T["a replaced PR project item cannot receive edits made to its predecessor"] = function()
  local host, projects, errors = open_project_review()
  local issue_document = require("forge.rpc").github.issue_document
  open_field("Initial note")
  keymap.feed("ccLocal note<Esc><CR>")
  local request = host:take(issue_document)
  eq(request.spec.params.change.item_id, "card")
  request:fail("Project write failed")
  wait_until(function() return #errors > 0 end, "missing project write diagnostic")
  local failures = #errors
  projects[1].item_id = "replacement"
  keymap.invoke("R")
  local readback = host:take(issue_document)
  eq(readback.spec.params.mode, "reconcile")
  eq(readback.spec.params.change, request.spec.params.change)
  readback:fail("Project item changed", { code = "project_change_conflict" })
  wait_until(function() return #errors > failures end, "missing project conflict diagnostic")
  assert(errors[#errors]:find("Project", 1, true))
  isolation.drain_scheduled_work()
  assert(buffer.find_row(0, "Local note"))
  expect_no_project_change(host, request, readback)
  eq(vim.bo.modified, true)
end

local function refresh_uncertain_project_edit()
  local host, projects, errors = open_project_review()
  local issue_document = require("forge.rpc").github.issue_document
  open_field("Initial note")
  keymap.feed("ccLocal note<Esc><CR>")
  local write = host:take(issue_document)
  write:fail("Project write confirmation was lost")
  wait_until(function() return #errors > 0 end, "missing lost project confirmation")
  keymap.invoke("R")
  local readback = host:take(issue_document)
  eq(readback.spec.params.mode, "reconcile")
  eq(readback.spec.params.change, write.spec.params.change)
  eq(readback.spec.params.baseline, "Initial note")
  return host, projects, write, readback
end

T["PR project refresh confirms a pending edit without another mutation"] = function()
  local host, projects, write, readback = refresh_uncertain_project_edit()
  projects[1].fields[1].value = "Local note"
  readback:reply({ item_id = "card" })
  wait_until(function() return buffer.find_row(0, "Local note") and not vim.bo.modified end,
    "confirmed project edit remained staged")
  expect_no_project_change(host, write, readback)
end

T["PR project refresh keeps an unchanged local edit staged"] = function()
  local host, _, write, unavailable = refresh_uncertain_project_edit()
  unavailable:fail("GitHub omitted project data")
  isolation.drain_scheduled_work()
  assert(buffer.find_row(0, "Local note"))
  eq(vim.bo.modified, true)
  keymap.invoke("R")
  local readback = host:take(require("forge.rpc").github.issue_document)
  eq(readback.spec.params, unavailable.spec.params)
  readback:fail("Original project state still present", { code = "project_change_unchanged" })
  isolation.drain_scheduled_work()
  assert(buffer.find_row(0, "Local note"))
  eq(vim.bo.modified, true)
  expect_no_project_change(host, write, unavailable, readback)
end

local function open_comment_review(kind, authored)
  stub(require("forge.render.markdown_preview"), "request", function(id, source, _, receive)
    if source == "## Short\n\n**Second**" then
      receive({ generation = 1, block = { id = id, text = { "Short", "", "Second" }, metadata = {} } })
      return
    end
    local uri = source:match("^!%[capture%.png%]%((forge%-image://%x+)%)$")
    if uri then
      receive({ generation = 2, link = { { target = "image", destination = uri } },
        block = { id = id, text = { "capture.png" }, metadata = { target = { {
          id = "image", range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = 11 } },
        } } } } })
      return
    end
    receive({ generation = 1, block = { id = id, text = vim.split(source, "\n", { plain = true }), metadata = {} } })
  end)
  local initial = mock_client.recording("review-semantic.json").initial
  local metadata = { target = {}, decoration = {}, gutter = {}, fold = {}, editable_region = {} }
  local comment = { region = "comment-7/body", comment = 7, text = "Existing message", revision = 2,
    sequence = 4, viewer_did_author = authored, dirty = false }
  local block = { id = "region:" .. comment.region, text = { comment.text }, metadata = metadata }
  local span = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = #comment.text } }
  if kind == "section" then
    local summary = "Author  " .. comment.text
    local heading = vim.deepcopy(metadata)
    heading.fold[1] = { id = "review:item:section:Conversation:abc", start = span.start, closed = false,
      ["end"] = { block = "section:Conversation:abc:body", position = { row = 1, column = 0 } } }
    heading.decoration[1] = { capture = "ForgeStatusPath", priority = 100,
      range = { start = span.start, ["end"] = { row = 0, column = #summary } } }
    table.insert(initial.snapshot.block, { id = "section:Conversation:abc:summary", text = { summary }, metadata = heading })
    block.id = "section:Conversation:abc:body"
  elseif kind == "conversation" or kind == "loaded" then
    if kind == "loaded" then
      local label = vim.deepcopy(metadata)
      label.fold[1] = { id = "review:comment:" .. comment.region, start = span.start, closed = true,
        ["end"] = { block = block.id, position = { row = 1, column = 0 } } }
      table.insert(initial.snapshot.block, { id = "label:" .. comment.region, text = { "Comment 7:" }, metadata = label })
    end
    metadata.editable_region[1] = { id = comment.region, revision = 2, sequence = 4, range = span }
  else
    block.id, block.text = "diff:example", { "Example source line" }
    metadata.target[1] = { id = "inline:test", range = span }
    comment.anchor = { revision = initial.comparison.head_commit, path = "example.lua", first_line = 4,
      last_line = 4, side = "right" }
    initial.inline_anchor["inline:test"] = comment.anchor
  end
  if kind == "draft" then
    initial.draft = { revision = "r1", summary = "", comment = { comment } }
  else
    initial.comment = { comment }
  end
  table.insert(initial.snapshot.block, block)
  local github = require("forge.rpc").github
  local state, errors, host = open_review(function() return initial end, function(client)
    if kind == "section" then
      client:respond(github.review_document_input_apply, { patch = {}, comment = comment })
      client:defer(github.review_document_section_get)
    end
    client:defer(github.review_document_comment)
    client:defer(github.review_document_batch_draft_apply)
    if initial.draft then
      client:respond(github.review_document_batch_begin, { draft = initial.draft })
    end
  end)
  local row = assert(buffer.find_row(state.replica.buffer, kind == "loaded" and "Comment 7:" or comment.text), table.concat(errors, "\n"))
  vim.api.nvim_win_set_cursor(0, { row, 0 })
  return host, comment, state, initial
end

local function confirm_comment(request, comment, text)
  local capture = request.spec.params.capture[1]
  request:reply({ snapshot = vim.tbl_extend("force", comment, { text = text, revision = capture.base + 1,
    sequence = capture.sequence, dirty = false }),
    remote = { outcome = "confirmed" } })
  wait_until(function() return vim.bo.filetype ~= "ForgeReviewCommentInput" end, "comment composer did not close")
end

T["a folded loaded PR message keeps its placeholder out of the editable region"] = function()
  local host, comment = open_comment_review("loaded", true)
  keymap.feed("j")
  eq(vim.api.nvim_get_current_line(), "...")
  eq(vim.bo.modifiable, false)
  keymap.invoke("<Tab>")
  eq(vim.api.nvim_get_current_line(), comment.text)
  keymap.invoke("<Tab>")
  eq(vim.api.nvim_get_current_line(), "...")
  eq(vim.bo.modified, false)
  keymap.invoke("E")
  vim.cmd.stopinsert()
  eq(buffer.lines(0), { comment.text })
  buffer.set(0, { "Edited text", "Last line" })
  keymap.invoke("<C-s>")
  local request = host:take(require("forge.rpc").github.review_document_comment)
  eq(request.spec.params.capture[1].text, "Edited text\nLast line")
  confirm_comment(request, comment, "Edited text\nLast line")
  local first = assert(buffer.find_row(0, "Edited text"))
  vim.api.nvim_win_set_cursor(0, { first + 1, 0 })
  keymap.invoke("<Tab>")
  eq(vim.api.nvim_buf_get_lines(0, first - 1, -1, false), { "..." })
  keymap.invoke("<Tab>")
  eq(vim.api.nvim_buf_get_lines(0, first - 1, -1, false), { "Edited text", "Last line" })
end

T["Tab replaces a review draft with a placeholder without changing its body"] = function()
  local host, comment, state = open_comment_review("draft", true)
  state.mode = "batched"
  keymap.invoke("<Tab>")
  eq(vim.api.nvim_get_current_line(), "...")
  eq(buffer.find_row(0, comment.text), nil)
  eq(vim.bo.modified, false)
  keymap.invoke("E")
  vim.cmd.stopinsert()
  eq(buffer.lines(0), { comment.text })
  keymap.invoke("<Esc>")
  keymap.invoke("<Tab>")
  eq(vim.api.nvim_get_current_line(), comment.text)
  host:expect_no_request(require("forge.rpc").github.review_document_batch_draft_apply)
end

T["Tab on a PR conversation body folds only that message and opens it from the placeholder"] = function()
  local _, comment = open_comment_review("section", true)
  keymap.feed("j")
  eq(vim.api.nvim_get_current_line(), comment.text)
  keymap.invoke("<Tab>")
  eq(vim.api.nvim_get_current_line(), "...")
  eq(buffer.find_row(0, comment.text), nil)
  assert(buffer.find_row(0, "Author"))
  keymap.invoke("<Tab>")
  eq(vim.api.nvim_get_current_line(), comment.text)
  eq(vim.bo.modified, false)
end

T["E publishes just the authored conversation comment and leaves a pending PR description alone"] = function()
  local github = require("forge.rpc").github
  local host, comment = open_comment_review("conversation", true)
  edit_description()
  vim.api.nvim_win_set_cursor(0, { assert(buffer.find_row(0, comment.text)), 0 })
  keymap.invoke("E")
  vim.cmd.stopinsert()
  eq(vim.bo.filetype, "ForgeReviewCommentInput")
  eq(buffer.lines(0), { comment.text })
  keymap.feed("ccEdited message<Esc>")
  host:expect_no_request(github.review_document_comment)
  keymap.invoke("<C-s>")
  local request = host:take(github.review_document_comment)
  eq(vim.bo.filetype, "ForgeReviewCommentInput")
  local params = request.spec.params
  eq(params.command, { operation = "save", action = "save", comment = 7 })
  eq(#params.capture, 1)
  eq(params.capture[1].region, comment.region)
  eq(params.capture[1].text, "Edited message")
  eq(params.capture[1].base, 2)
  confirm_comment(request, comment, "Edited message")
  assert(buffer.find_row(0, "Edited message"))
  assert(buffer.find_row(0, "Initial body appended"))
  eq(vim.bo.modified, true)
  host:expect_no_request(github.review_document_save)
end

T["E keeps a failed PR conversation edit in the composer for an explicit retry"] = function()
  local operation = require("forge.rpc").github.review_document_comment
  local errors = notify.capture({ min_level = vim.log.levels.ERROR })
  local host, comment = open_comment_review("conversation", true)
  keymap.invoke("E")
  vim.cmd.stopinsert()
  local composer = vim.api.nvim_get_current_buf()
  eq(buffer.lines(0), { "Existing message" })
  keymap.feed("ccEdited body<Esc>")
  keymap.invoke("<CR>")
  local request = host:take(operation)
  eq(request.spec.params.capture[1].text, "Edited body")
  request:fail("Comment save failed")
  wait_until(function() return vim.bo[composer].modifiable end, "composer stayed locked")
  assert(table.concat(errors:messages(), "\n"):find("Comment save failed", 1, true))
  eq(vim.api.nvim_get_current_buf(), composer)
  eq(buffer.lines(0), { "Edited body" })
  keymap.feed("A again<Esc>")
  keymap.invoke("<C-s>")
  local retry = host:take(operation)
  eq(retry.spec.params.capture[1].text, "Edited body again")
  confirm_comment(retry, comment, "Edited body again")
  assert(buffer.find_row(0, "Edited body again"))
  eq(vim.bo.modified, false)
end

T["retrying a rejected PR edit uses the acknowledged comment revision"] = function()
  local operation = require("forge.rpc").github.review_document_comment
  local errors = notify.capture({ min_level = vim.log.levels.ERROR })
  local host, comment = open_comment_review("section", true)
  keymap.invoke("E")
  wait_until(function() return vim.bo.filetype == "ForgeReviewCommentInput" end, "missing composer")
  vim.cmd.stopinsert()
  keymap.feed("ccUpdated message<Esc>")
  keymap.invoke("<C-s>")
  local rejected = vim.tbl_extend("force", comment, { text = "Updated message", revision = 3, dirty = true })
  host:take(operation):reply({ snapshot = rejected, remote = { outcome = "rejected", message = "Edit rejected" } })
  wait_until(function() return #errors > 0 end, "missing comment rejection")
  eq(vim.bo.filetype, "ForgeReviewCommentInput")
  eq(buffer.lines(0), { "Updated message" })
  keymap.invoke("<C-s>")
  local retry = host:take(operation)
  eq(retry.spec.params.capture[1].base, 3)
  eq(retry.spec.params.capture[1].text, "Updated message")
  confirm_comment(retry, comment, "Updated message")
end

T["E renders a shorter conversation summary and a longer Markdown body without losing source"] = function()
  local host, comment, _, initial = open_comment_review("section", true)
  keymap.invoke("E")
  wait_until(function() return vim.bo.filetype == "ForgeReviewCommentInput" end, "missing composer")
  vim.cmd.stopinsert()
  local markdown = { "## Short", "", "**Second**" }
  buffer.set(0, markdown)
  keymap.invoke("<C-s>")
  local request = host:take(require("forge.rpc").github.review_document_comment)
  eq(request.spec.params.capture[1].text, table.concat(markdown, "\n"))
  confirm_comment(request, comment, table.concat(markdown, "\n"))
  local refresh = host:take(require("forge.rpc").github.review_document_section_get)
  eq(refresh.spec.params.section, "conversation")
  wait_until(function() return buffer.find_row(0, "Author  Short") end, "missing formatted preview")
  initial.snapshot.revision = initial.snapshot.revision + 1
  initial.comment[1] = vim.tbl_extend("force", comment, { text = table.concat(markdown, "\n"),
    revision = comment.revision + 1, sequence = request.spec.params.capture[1].sequence })
  refresh:reply({})
  isolation.drain_scheduled_work()
  local first = assert(buffer.find_row(0, "Author  Short"))
  eq(vim.api.nvim_buf_get_lines(0, first, first + 3, false), { "Short", "", "Second" })
  vim.api.nvim_win_set_cursor(0, { first + 3, 0 })
  keymap.invoke("E")
  vim.cmd.stopinsert()
  eq(buffer.lines(0), markdown)
  keymap.invoke("<Esc>")
  wait_until(function() return not vim.bo.modified end, "conversation edit did not settle")
  eq(vim.api.nvim_buf_get_lines(0, first, first + 3, false), { "Short", "", "Second" })
end

T["a confirmed PR conversation deletion removes the posted message and refreshes its section"] = function()
  local host, comment, state, initial = open_comment_review("section", true)
  local github = require("forge.rpc").github
  keymap.invoke("E")
  wait_until(function() return vim.bo.filetype == "ForgeReviewCommentInput" end, "missing composer")
  vim.cmd.stopinsert()
  keymap.invoke("<Esc>")
  isolation.drain_scheduled_work()
  require("forge.views.review.document").sync_comment_focus(state)
  keymap.invoke("J")
  local deletion = host:take(github.review_document_comment)
  eq(deletion.spec.params.command.action, "delete")
  comment.deleted = true
  deletion:reply({ snapshot = comment, remote = { outcome = "confirmed" } })
  local refresh = host:take(github.review_document_section_get)
  eq(refresh.spec.params.section, "conversation")
  table.remove(initial.snapshot.block)
  table.remove(initial.snapshot.block)
  initial.snapshot.revision = initial.snapshot.revision + 1
  refresh:reply({})
  isolation.drain_scheduled_work()
  eq(buffer.find_row(0, comment.text), nil)
  eq(vim.bo.modified, false)
end

T["E leaves another author's PR comment read-only"] = function()
  local host, _, state = open_comment_review("conversation", false)
  keymap.invoke("E")
  eq(vim.api.nvim_get_current_buf(), state.replica.buffer)
  eq(vim.bo.modified, false)
  host:expect_no_request(require("forge.rpc").github.review_document_comment)
end

T["E updates the selected review draft by identity without publishing it"] = function()
  local github = require("forge.rpc").github
  local host, comment, state = open_comment_review("draft", true)
  state.mode = "batched"
  keymap.invoke("E")
  vim.cmd.stopinsert()
  eq(buffer.lines(0), { comment.text })
  keymap.feed("ccUpdated draft<Esc>")
  keymap.invoke("<C-s>")
  local request = host:take(github.review_document_batch_draft_apply)
  eq(request.spec.params.draft.comment, 7)
  eq(request.spec.params.draft.text, "Updated draft")
  host:expect_no_request(github.review_document_comment)
  comment.text = "Updated draft"
  request:reply({ outcome = "saved", draft = { revision = "r2", summary = "", comment = { comment } } })
  wait_until(function() return vim.api.nvim_get_current_buf() == state.replica.buffer end, "draft did not close")
  assert(buffer.find_row(0, "Updated draft"))
end

T["confirming a PR comment previews the dropped image and publishes its GitHub URL"] = function()
  local github = require("forge.rpc").github
  local placed = github_image.placements()
  local host, _, state = open_comment_review("section", true)
  state.repository = { hostname = "github.com", owner = "sample", name = "project" }
  host:defer(github.issue_document)
  keymap.invoke("E")
  wait_until(function() return vim.bo.filetype == "ForgeReviewCommentInput" end, "missing composer")
  vim.cmd.stopinsert()
  keymap.feed("dd")
  vim.paste({ '"' .. github_image.file() .. '"' }, -1)
  keymap.invoke("<C-s>")
  wait_until(function() return placed[state.replica.buffer] end, "missing PR image preview")
  eq(placed[state.replica.buffer], { 1, 1, 1 })
  local upload = host:take(github.issue_document)
  eq(upload.spec.params.operation, "upload_image")
  host:expect_no_request(github.review_document_comment)
  local url = "https://github.com/user-attachments/assets/abc-123"
  upload:reply({ url = url })
  local capture = host:take(github.review_document_comment).spec.params.capture
  eq(capture[1].text, "![capture.png](" .. url .. ")")
end

T["review submission replaces local images once and submits the rewritten draft revision"] = function()
  local github = require("forge.rpc").github
  local host, card, state = open_comment_review("draft", true)
  state.repository = { hostname = "github.com", owner = "sample", name = "project" }
  local uri = "forge-image://abcdef"
  state.staged_images = { [uri] = { uri = uri, path = "screen.png", digest = "0123" } }
  local markdown = "![screen](" .. uri .. ")"
  state.draft.comment[1].text = markdown .. "\n" .. markdown
  host:defer(github.issue_document)
  host:defer(github.review_document_batch_submit)
  keymap.invoke("oC")
  keymap.invoke("y")
  local upload = host:take(github.issue_document)
  eq(upload.spec.params.operation, "upload_image")
  host:expect_no_request(github.review_document_batch_submit)
  local url = "https://github.com/user-attachments/assets/abc-123"
  upload:reply({ url = url })
  local rewrite = host:take(github.review_document_batch_draft_apply)
  local hosted = "![screen](" .. url .. ")"
  eq(rewrite.spec.params.draft, { operation = "upsert", comment = 7, text = hosted .. "\n" .. hosted })
  card.text = rewrite.spec.params.draft.text
  rewrite:reply({ outcome = "saved", draft = { revision = "r2", summary = "", comment = { card } } })
  eq(host:take(github.review_document_batch_submit).spec.params.revision, "r2")
end

T["review verdict cancellation keeps the draft and only confirmation submits"] = function()
  local github = require("forge.rpc").github
  local host, _, state = open_comment_review("draft", true)
  state.repository = { hostname = "github.com", owner = "sample", name = "project" }
  host:defer(github.review_document_batch_submit)
  keymap.invoke("oY")
  eq(vim.bo.filetype, "ForgeConfirm")
  eq(vim.trim(vim.api.nvim_win_get_config(0).footer[1][1]), "y Send to GitHub  n Keep draft")
  assert(buffer.find_row(0, "sample/project#7: Approve"))
  assert(buffer.find_row(0, "1 inline comments"))
  keymap.invoke("n")
  host:expect_no_request(github.review_document_batch_submit)
  eq(state.draft.revision, "r1")
  keymap.invoke("oN")
  assert(buffer.find_row(0, "sample/project#7: Request changes"))
  host:expect_no_request(github.review_document_batch_submit)
  keymap.invoke("y")
  local request = host:take(github.review_document_batch_submit)
  eq(request.spec.params.verdict, "request_changes")
  eq(request.spec.params.revision, "r1")
end

--- Submit a review whose response is lost, then answer `gB` with one key.
local function answer_unconfirmed_review(key, remaining)
  local github = require("forge.rpc").github
  local host, card, state, initial = open_comment_review("draft", true)
  state.repository = { hostname = "github.com", owner = "sample", name = "project" }
  host:defer(github.review_document_batch_submit)
  host:defer(github.review_document_batch_recover)
  keymap.invoke("oC")
  keymap.invoke("y")
  initial.draft = { revision = "r2", summary = "", comment = { card },
    submission = { operation_id = "submission-1", phase = "outcome_unknown" } }
  host:take(github.review_document_batch_submit):reply({ outcome = "outcome_unknown",
    message = "connection lost", draft = initial.draft })
  wait_until(function() return state.submission_recovery end, "unknown outcome did not lock the draft")
  keymap.invoke("oC")
  local submissions = vim.iter(host.requests):filter(function(request)
    return request.spec.method == "github.review.document.batch.submit"
  end):totable()
  eq(#submissions, 1)
  keymap.invoke("gB")
  eq(vim.bo.filetype, "ForgeReviewRecovery")
  keymap.invoke(key)
  local recovery = host:take(github.review_document_batch_recover)
  eq(recovery.spec.params.operation_id, "submission-1")
  initial.draft = { revision = "r3", summary = "", comment = remaining and { card } or {} }
  recovery:reply({ draft = initial.draft })
  wait_until(function() return state.draft.revision == "r3" end, "recovery did not unlock the draft")
  eq(state.submission_recovery, nil)
  return recovery.spec.params.posted, buffer.find_row(state.replica.buffer, card.text)
end

T["answering gB that GitHub has the review clears the draft"] = function()
  local posted, row = answer_unconfirmed_review("p", false)
  eq(posted, true)
  eq(row, nil)
end

T["answering gB that GitHub lacks the review unlocks the draft"] = function()
  local posted, row = answer_unconfirmed_review("r", true)
  eq(posted, false)
  assert(row, "the unsent draft card disappeared")
end

T["PR picker anchors to the value even when opened from the label and survives help"] = function()
  vim.o.columns = 120
  local initial = mock_client.recording("review-semantic.json").initial
  open_review(function() return initial end, function() end)
  vim.cmd.redraw()
  local col = vim.fn.screenpos(0, 1, 14).col - 1
  open_field("Title:", 0)
  eq(vim.api.nvim_win_get_config(0).col, col)
  require("keyhelp").open()
  eq(vim.bo.filetype, "Keyhelp")
  isolation.drain_scheduled_work()
  keymap.invoke("<Esc>")
  isolation.drain_scheduled_work()
  eq(vim.bo.filetype, "ForgeInputPicker")
  keymap.invoke("q")
  open_field("Title:", 16)
  eq(vim.api.nvim_win_get_config(0).col, col)
  keymap.invoke("q")
end

T["PR title is read-only and cancelling the prefilled editor leaves it unchanged"] = function()
  local initial = mock_client.recording("review-semantic.json").initial
  local state = open_review(function() return initial end, function() end)
  keymap.feed("gg0")
  eq(vim.api.nvim_get_current_line(), "Title:       Initial title")
  eq(vim.bo.modifiable, false)
  open_field("Title:", 2)
  eq(buffer.lines(0), { "Initial title" })
  keymap.feed("A changed<Esc>")
  keymap.invoke("q")
  eq(vim.api.nvim_get_current_buf(), state.replica.buffer)
  eq(vim.api.nvim_win_get_cursor(0), { 1, 2 })
  eq(vim.api.nvim_get_current_line(), "Title:       Initial title")
  eq(vim.bo.modified, false)
end

local function expect_pr_tab(title)
  local tabs = vim.api.nvim_eval_statusline(vim.o.tabline, { use_tabline = true, maxwidth = 200 }).str
  assert(tabs:find(" pr:" .. title .. " ", 1, true), tabs)
end

T["narrow PRs show Head, Base and Status consecutively below the title"] = function()
  vim.o.columns = 70
  local initial = mock_client.recording("review-semantic.json").initial
  local state = open_review(function() return initial end, function() end)
  isolation.drain_scheduled_work()
  eq(state.sidebar, nil)
  vim.cmd.redraw()
  local first = vim.fn.screenpos(0, 1, 1).row
  -- Head uses a virtual label, so locate its commit in the source.
  for offset, text in ipairs({ "bbbbbbb", "Base:", "Status:" }) do
    local row = assert(buffer.find_row(0, text), text)
    eq(vim.fn.screenpos(0, row, 1).row, first + offset)
  end
end

T["wide PRs edit base from the metadata split and preserve the title cursor"] = function()
  local previous = vim.o.tabline
  vim.o.columns = 107
  local initial = mock_client.recording("review-semantic.json").initial
  local state = open_review_choices(initial, "base", { "main", "release" })
  wait_until(function() return state.sidebar and state.sidebar.rows end, "missing PR metadata split")
  eq(vim.api.nvim_win_get_width(state.sidebar.window), 21)
  eq(buffer.line(state.sidebar.buffer, 1), "Head")
  eq(buffer.find_row(state.sidebar.buffer, "Repo"), nil)
  eq(buffer.find_row(state.sidebar.buffer, "Author"), nil)
  vim.api.nvim_win_set_cursor(state.window, { 1, 14 })
  keymap.invoke("]e")
  eq(vim.bo.filetype, "ForgeGithubSidebar")
  expect_pr_tab("Initial title")
  eq(vim.api.nvim_get_current_line(), "Base")
  local row = vim.fn.line(".")
  vim.api.nvim_win_set_cursor(0, { row + 1, 0 })
  keymap.invoke("<CR>")
  vim.cmd.stopinsert()
  expect_pr_tab("Initial title")
  keymap.feed("Arel<Esc><CR>")
  wait_until(function() return vim.api.nvim_get_current_line() == "release" end, "missing new base")
  eq(vim.bo[state.replica.buffer].modified, true)
  eq(vim.api.nvim_win_get_cursor(state.window), { 1, 14 })
  keymap.invoke("[e")
  eq(vim.api.nvim_get_current_win(), state.window)
  eq(vim.api.nvim_get_current_line(), "Title:       Initial title")
  keymap.invoke("q")
  wait_until(function() return not state.sidebar end, "sidebar stayed open after closing the PR")
  isolation.drain_scheduled_work()
  eq(vim.o.tabline, previous)
end

T["accepting a filtered PR base saves only that field while the description stays unsent"] = function()
  local initial = mock_client.recording("review-semantic.json").initial
  local state, _, host = open_review_choices(initial, "base", { "main", "release" })
  edit_description()
  local row = open_field("Base:", 14)
  eq(buffer.lines(0), { "" })
  keymap.feed("Arel<Esc><CR>")
  eq(vim.api.nvim_get_current_buf(), state.replica.buffer)
  eq(vim.api.nvim_win_get_cursor(0), { row, 14 })
  eq(buffer.line(0, row), "Base:        release")
  local capture = host:take(require("forge.rpc").github.review_document_save).spec.params.capture
  eq(#capture, 1)
  eq({ capture[1].region, capture[1].text }, { "base", "release" })
  assert(buffer.find_row(0, "Initial body appended"))
  eq(vim.bo.modified, true)
end

T["saving a longer PR title preserves the cursor beyond the old title"] = function()
  local review_reply = mock_client.recording("review-semantic.json").initial
  local save = require("forge.rpc").github.review_document_save
  local state, errors, host = open_review(function() return review_reply end, function(client) client:defer(save) end)
  open_field("Title:")
  keymap.feed("A updated<Esc><CR>")
  eq(vim.api.nvim_get_current_line(), "Title:       Initial title updated")
  isolation.drain_scheduled_work()
  expect_pr_tab("Initial title up")
  keymap.feed("$")
  local cursor = vim.api.nvim_win_get_cursor(0)
  local request = host:take(save)
  local capture = request.spec.params.capture[1]
  review_reply = vim.deepcopy(review_reply)
  local title = review_reply.snapshot.block[1]
  eq(capture.text, "Initial title updated")
  title.text[1] = "Title:       " .. capture.text
  local region = title.metadata.editable_region[1]
  region.sequence, region.revision, region.range["end"].column = capture.sequence, 1, #title.text[1]
  review_reply.snapshot.revision = review_reply.snapshot.revision + 1
  local field = review_reply.field[1]
  field.text, field.baseline, field.revision, field.sequence = capture.text, capture.text, 1, capture.sequence
  request:reply({ snapshot = { field = review_reply.field }, remote = { outcome = "confirmed" } })
  wait_until(function() return not state.publishing and not state.rendering and not vim.bo.modified end,
    "title save did not settle", { errors = errors })
  eq(vim.api.nvim_get_current_line(), "Title:       Initial title updated")
  eq(vim.api.nvim_win_get_cursor(0), cursor)
end

T["clearing the last PR assignee publishes the empty value after confirmation"] = function()
  local initial = mock_client.recording("review-semantic.json").initial
  local state, _, host = open_review_choices(initial, "assignees", { "alice" })
  local row = open_field("Assignees:")
  keymap.invoke("<CR>")
  eq(vim.bo.filetype, "ForgeInputPicker")
  eq(buffer.line(state.replica.buffer, row), "Assignees:   @alice")
  keymap.invoke("<C-s>")
  wait_until(function() return vim.bo.filetype == "ForgeConfirm" end, "missing unassignment confirmation")
  assert(buffer.find_row(0, "Unassign @alice"))
  local save = require("forge.rpc").github.review_document_save
  host:expect_no_request(save)
  keymap.invoke("y")
  local capture = host:take(save).spec.params.capture
  eq({ capture[1].region, capture[1].text }, { "assignees", "" })
  eq(vim.api.nvim_get_current_buf(), state.replica.buffer)
  eq(vim.api.nvim_get_current_line(), "Assignees:   ")
  eq(vim.bo.modified, true)
end

T["PR description appends on the current line"] = function()
  local fixture = mock_client.recording("review-semantic.json")
  local state = open_review(function() return fixture.initial end, function() end)
  local row = state.replica.editable.native.anchor.body.start.row + 1
  vim.api.nvim_win_set_cursor(0, { row, 0 })
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = state.replica.buffer })
  local before = buffer.line(0, row)
  keymap.feed("A appended<Esc>")
  eq(buffer.line(0, row), before .. " appended")
end

T["PR code rows open the working file and comma returns to the review"] = function()
  local root = temp.directory("review-jump")
  local path = vim.fs.joinpath(root, "garden.txt")
  vim.fn.writefile({ "Updated herbs" }, path)
  local initial = mock_client.recording("review-semantic.json").initial
  table.insert(initial.snapshot.block, { id = "garden-diff", text = { "Herb beds" }, metadata = {
    target = {}, decoration = {}, editable_region = {},
    source_lines = { { row = 0, path = "garden.txt", line = 4, bytes = 9 } },
  } })
  local state = open_review(function() return initial end, function() end, nil, root)
  local row = assert(buffer.find_row(state.replica.buffer, "Herb beds"))
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_cursor(window, { row, 0 })
  for _, key in ipairs({ "<CR>", "." }) do
    keymap.feed(key)
    eq(vim.fs.normalize(vim.api.nvim_buf_get_name(0)), vim.fs.normalize(path))
    eq(vim.api.nvim_win_get_cursor(0), { 1, 0 })
    keymap.feed(",")
    eq(vim.api.nvim_get_current_win(), window)
    eq(vim.api.nvim_win_get_cursor(window), { row, 0 })
  end
end

T["PR reviewer confirmation names the removed user and requested team"] = function()
  local initial = mock_client.recording("review-semantic.json").initial
  for _, field in ipairs(initial.field) do
    if field.region == "assignees" then field.region = "reviewers" end
  end
  for _, block in ipairs(initial.snapshot.block) do
    if block.id == "region:assignees" then
      block.id = "region:reviewers"
      block.metadata.editable_region[1].id = "reviewers"
      block.text[1] = "Reviewers:   @alice"
    end
  end
  local save = require("forge.rpc").github.review_document_save
  local _, _, host = open_review_choices(initial, "reviewers", { "alice", "acme/ui" })
  open_field("Reviewers:   @alice")
  keymap.feed("Aalice<Esc><CR>")
  keymap.feed("ccacme<Esc><CR>")
  keymap.invoke("<C-s>")
  wait_until(function() return vim.bo.filetype == "ForgeConfirm" end, "missing reviewer confirmation")
  assert(buffer.find_row(0, "Request review from @acme/ui"))
  assert(buffer.find_row(0, "Remove review request for @alice"))
  keymap.invoke("y")
  local capture = host:take(save).spec.params.capture
  eq(vim.api.nvim_get_current_line(), "Reviewers:   @acme/ui")
  eq(capture[1].region, "reviewers")
  eq(capture[1].text, "@acme/ui")
end

T["Escape cancels the PR assignee change before staging or saving it"] = function()
  local fixture = mock_client.recording("review-semantic.json")
  local state, _, host = open_review_choices(fixture.initial, "assignees", { "alice", "sam" })
  local row = open_field("Assignees:")
  keymap.feed("Asam<Esc><CR>")
  keymap.invoke("<C-s>")
  wait_until(function() return vim.bo.filetype == "ForgeConfirm" end, "missing PR confirmation")
  assert(buffer.find_row(0, "Assign @sam"))
  keymap.invoke("<Esc>")
  eq(vim.api.nvim_get_current_buf(), state.replica.buffer)
  eq(buffer.line(0, row), "Assignees:   @alice")
  host:expect_no_request(require("forge.rpc").github.review_document_save)
  eq(vim.bo.modified, false)
end

T["starting Review leaves unsaved PR changes alone on cancel"] = function()
  local fixture = mock_client.recording("review-semantic.json")
  local state = open_review(function() return fixture.initial end, function() end)
  edit_description()
  keymap.feed("or")
  keymap.invoke("c")
  isolation.drain_scheduled_work()
  eq(vim.api.nvim_get_current_buf(), state.replica.buffer)
  assert(buffer.find_row(0, "Initial body appended"))
  eq(vim.bo.modified, true)
  eq(state.mode, "overview")
end

T["a pinned origin opens fresh and cached PRs in a separate tab"] = function()
  local cache = require("github.repo_cache")
  stub(cache, "enable_user_suggestions", function() end)
  stub(require("github.repo_users"), "ensure_metadata", function() end)
  stub(require("github.issue_index"), "ensure_repo", function() end)
  local window, origin = vim.api.nvim_get_current_win(), vim.api.nvim_get_current_buf()
  vim.wo[window].winfixbuf = true
  local repository = { hostname = cache.hostname(), owner = "owner", name = "project" }
  local fixture = mock_client.recording("review-semantic.json")
  local state, errors = open_review(function() return fixture.initial end, function() end, repository)
  local review = require("forge.views.review.document")
  local function expect_open()
    eq(vim.api.nvim_get_current_buf(), state.replica.buffer)
    eq(vim.api.nvim_win_get_buf(window), origin)
    eq(vim.wo[window].winfixbuf, true)
    eq(#vim.api.nvim_list_tabpages(), 2)
    isolation.drain_scheduled_work()
    expect_pr_tab("Initial title")
  end
  expect_open()
  keymap.invoke("q", { buffer = state.replica.buffer })
  eq(vim.api.nvim_get_current_win(), window)
  eq(#vim.api.nvim_list_tabpages(), 1)
  local options = { directory = vim.fn.getcwd(), repository = repository, number = 7 }
  eq(review.open(options), state)
  expect_open()
  vim.api.nvim_set_current_win(window)
  eq(review.open(options), state)
  expect_open()
  wait_until(function() return state.view_ready and not state.revalidating end, "retained review did not reopen", { errors = errors })
  keymap.invoke("q", { buffer = state.replica.buffer })
  isolation.drain_scheduled_work()
  options.background = true
  eq(review.open(options), state)
  isolation.drain_scheduled_work()
  eq(vim.api.nvim_get_current_win(), window)
  expect_pr_tab("Initial title")
end

T["a replaced host cannot publish a pending PR open"] = function()
  local github = require("forge.rpc").github
  local host = review_client()
  host:defer(github.review_document_open)
  local errors = notify.capture({ min_level = vim.log.levels.ERROR })
  local origin = vim.api.nvim_get_current_buf()
  require("forge.views.review.document").open({ directory = vim.fn.getcwd(), number = 7,
    repository = { hostname = "github.example", owner = "owner", name = "project" } })
  host:take(github.review_document_open):reply({ document = "retired-review", field = {} })
  host:disconnect()
  host:reconnect()
  isolation.drain_scheduled_work()
  eq(vim.api.nvim_get_current_buf(), origin)
  host:expect_no_request(github.review_document_header_load)
  eq(#errors, 1)
end

local function replay_diff_controls(recording, expanded_text, commit)
  local fixture = mock_client.recording(recording .. ".json")
  local stage, current = 0, fixture.initial
  local state, errors = open_review(function() return current end, function(host, operation)
    host:handle(operation, function(request)
      local transition = assert(fixture.transition[stage + 1], "unexpected review action")
      eq(request.spec.params.input.action, transition.action)
      stage, current = stage + 1, transition.expected
      request:reply(transition.reply)
    end)
  end)
  local replica = state.replica
  local nodes = require("forge.nodes")
  for identity, record in pairs(replica.fold.record) do
    if record.owner:match("section:Files:.*:title$") or (commit and record.owner == "section:Commits:heading") then
      nodes.set_open(replica, state.window, identity, true)
    end
  end
  wait_until(function() return not replica.update_pending end, "file sections did not open", { errors = errors })
  local function focus_source()
    local fallback
    for row, line in ipairs(buffer.lines(replica.buffer)) do
      local location = require("forge.buffer").locate(replica, row - 1, 0)
      if not commit or (location and location.block:find(commit, 1, true) == 1) then
        if line:find("pub fn visible()", 1, true) then
          vim.api.nvim_win_set_cursor(state.window, { row, 0 })
          return
        end
        if line:find(expanded_text, 1, true) then fallback = row end
      end
    end
    vim.api.nvim_win_set_cursor(state.window, { assert(fallback, "missing review source row " .. expanded_text), 0 })
  end
  local function press(key, expected)
    keymap.invoke(key, { buffer = replica.buffer })
    wait_until(function()
      return stage == expected and not state.action_running and not replica.update_pending
    end, key .. " did not settle", { errors = errors })
  end
  focus_source()
  press("<leader>x", 1)
  assert(buffer.find_row(replica.buffer, "pub fn visible()"), "semantic signature is missing")
  eq(buffer.find_row(replica.buffer, "pub fn visible() {"), nil)
  eq(buffer.find_row(replica.buffer, expanded_text), nil)
  vim.cmd("vsplit")
  wait_until(function()
    return state.window == vim.api.nvim_get_current_win() and state.view_ready
  end, "second window did not obtain its input view", { errors = errors })
  focus_source()
  press("<Tab>", 2)
  assert(vim.api.nvim_get_current_line():find("pub fn visible() {", 1, true),
    "expanding the declaration moved the cursor")
  press("<leader>v", 3)
  eq(#vim.fn.win_findbuf(replica.buffer), 2)
  eq(buffer.find_row(replica.buffer, "hidden"), nil)
  press("<leader>x", 4)
  press("<leader>v", 5)
  return buffer.text(replica.buffer)
end

T["semantic review controls preserve split windows and the declaration cursor"] = function()
  local rendered = replay_diff_controls("review-semantic", "updated()")
  assert(rendered:find("new_private()", 1, true), "restoring full visibility did not show the private declaration")
end

T["semantic controls in a commit show both commit diffs and the PR comparison"] = function()
  local rendered = replay_diff_controls("review-commit-semantic", "first_commit()", "commit:" .. string.rep("f", 40) .. ":")
  for _, text in ipairs({ "first_commit()", "first_private()", "second_commit()", "pr_current()" }) do
    assert(rendered:find(text, 1, true), "restoring full visibility lost " .. text)
  end
end

T["a file expansion preserves text and cursor changes made while the diff loads"] = function()
  local document = "draft-during-file-expansion"
  local empty = { target = {}, decoration = {}, fold = {}, editable_region = {} }
  local body = vim.tbl_extend("force", empty, { editable_region = { { id = "body", revision = 0, sequence = 0,
    range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = #"Description" } } } } })
  local file = vim.tbl_extend("force", empty, { target = { { id = "file:first",
    range = { start = { row = 0, column = 0 }, ["end"] = { row = 1, column = 0 } } } } })
  local review_reply = {
    snapshot = { document = document, revision = 1, block = {
      { id = "region:body", text = { "Description" }, metadata = body },
      { id = "first", text = { "first.ts" }, metadata = file },
    } },
    field = { { region = "body", baseline = "Description", revision = 0 } },
    comment = {}, inline_anchor = {},
  }
  local operation = require("forge.rpc").github.review_document_input_apply
  local state, errors, host = open_review(function() return review_reply end, function(client)
    client:defer(operation)
  end)
  local buf = state.replica.buffer
  vim.api.nvim_win_set_cursor(state.window, { assert(buffer.find_row(buf, "first.ts")), 0 })
  keymap.invoke("<Tab>", { buffer = buf })
  local pending = host:take(operation)
  vim.api.nvim_win_set_cursor(state.window, { 1, 0 })
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = buf })
  vim.api.nvim_buf_set_text(buf, 0, 0, 0, #"Description", { "Description", "Typed while loading" })
  vim.api.nvim_win_set_cursor(state.window, { 2, 7 })
  vim.api.nvim_exec_autocmds("TextChanged", { buffer = buf })
  pending:reply({ patch = { { document = document, base = 1, next = 2,
    base_rows = 2, next_rows = 3, base_blocks = 2, next_blocks = 3,
    text_edit = { { start_row = 2, removed_rows = 0, text = { "+ loaded" } } },
    block_edit = { { start_block = 2, removed_blocks = 0, inserted = { "diff" } } },
    metadata_edit = { { block = "diff", row_count = 1, metadata = empty } }, removed_block = {},
  } }, inline_anchor = {},
    syntax_diagnostic = "Syntax highlighting unavailable: Closed" })
  wait_until(function() return buffer.find_row(buf, "+ loaded") end, "diff did not arrive")
  eq(buffer.lines(buf), { "Description", "Typed while loading", "first.ts", "+ loaded" })
  eq(vim.api.nvim_win_get_cursor(state.window), { 2, 7 })
  eq(vim.bo[buf].modified, true)
  eq(errors, { "Syntax highlighting unavailable: Closed" })
end

--- Attach a Review document with one commentable diff row.
local function review_fixture(draft, folded)
  local host = review_client()
  stub(require("forge.text.service"), "initialize", function() end)
  stub(require("forge.markdown_preview"), "request", function() end)
  local forge_buffer = require("forge.buffer")
  local comments = require("forge.review_comments")
  host:defer(require("forge.rpc").markdown_preview)
  host:defer(require("forge.rpc").github.review_document_batch_draft_apply)
  local function metadata()
    return { target = {}, decoration = {}, visible_decoration = {}, gutter = {}, fold = {}, editable_region = {} }
  end
  local code = metadata()
  code.target = { { id = "inline:assets", range = { start = { row = 0, column = 0 }, ["end"] = { row = 1, column = 0 } } } }
  local snapshot = { document = "review-local-comments", revision = 0, block = {
    { id = "title", text = { "Original" }, metadata = metadata() },
    { id = "diff:assets", text = { "+ pub mod assets;" }, metadata = code },
  } }
  if folded then
    snapshot.block[1].metadata.fold = { { id = "title", closed = true, start = { row = 0, column = 0 },
      ["end"] = { block = "diff:assets", position = { row = 1, column = 0 } } } }
  end
  local replica = forge_buffer.open(snapshot.document, { editable = {} })
  assert(forge_buffer.apply_snapshot(replica, snapshot).kind == "Applied")
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, replica.buffer)
  local anchor = { revision = string.rep("a", 40), path = "src/assets.rs", side = "right", first_line = 44, last_line = 44 }
  if folded then draft.comment = { { comment = 12, anchor = anchor, text = "Check the label" } } end
  local state = { active = true, shown = true, document = snapshot.document, mode = "batched",
    window = window, replica = replica, view = { id = "local-view" }, draft = draft, notices = {} }
  state.notice = function(message) state.notices[#state.notices + 1] = message end
  comments.attach(state, { snapshot = snapshot, comment = {}, draft = draft,
    inline_anchor = { ["inline:assets"] = anchor } })
  MiniTest.finally(function()
    pcall(comments.detach, state)
    pcall(forge_buffer.close, replica)
  end)
  return state, host, anchor, snapshot
end

T["review patches prepare newly visible rows before drafts"] = function()
  local comments = require("forge.review_comments")
  local forge_buffer = require("forge.buffer")
  local state, _, anchor, snapshot = review_fixture({ revision = "r1", summary = "", comment = {} }, true)
  local replica, id = state.replica, "diff:assets"
  local metadata = snapshot.block[2].metadata
  metadata.gutter = { { placement = "inline", priority = 100, position = { row = 0, column = 0 },
    chunk = { { text = "8\t", capture = "ForgeAddLineNr" } } } }
  metadata.visible_decoration = { { priority = 100, capture = "@property.json",
    range = { start = { row = 0, column = 1 }, ["end"] = { row = 0, column = 6 } } } }
  local line = "\tlabel"
  eq(comments.apply_patch(state, { document = replica.document, base = 0, next = 1,
    base_rows = 2, next_rows = 2, base_blocks = 2, next_blocks = 2,
    text_edit = { { start_row = 1, removed_rows = 1, text = { line } } },
    block_edit = {}, metadata_edit = { { block = id, row_count = 1, metadata = metadata } }, removed_block = {},
  }, { ["inline:assets"] = anchor }).kind, "Applied")
  eq(replica.block[id].row_layout, nil)
  assert(forge_buffer.set_expansion(replica, "title", true))
  local row = assert(buffer.find_row(replica.buffer, "label"))
  assert(assert(buffer.find_row(replica.buffer, "Check the label")) > row)
  eq(replica.locate(row - 1, 1).position.column, 1)
  snapshot.block[2].text, snapshot.revision = { "\ttitle" }, 2
  eq(comments.apply_snapshot(state, { snapshot = snapshot, comment = {}, inline_anchor = { ["inline:assets"] = anchor } }).kind, "Applied")
  eq(#replica.block[id].row_layout[0].insertion, 1)
  assert(replica.block[id].visible_decoration)
end

local function open_agent_discussion(second)
  local rpc = require("forge.rpc")
  local state, host, anchor = review_fixture({ revision = "r1", summary = "", comment = {} })
  state.repository, state.number = { owner = "owner", name = "repo", hostname = "github.com" }, 7
  state.comparison = { base_commit = "base", head_commit = anchor.revision }
  local thread = { thread_id = "discussion", archived = false,
    source_scope = { kind = "pull_request", host = "github.com", repository = "owner/repo", number = 7,
      base = "base", head = anchor.revision },
    anchor = { kind = "pull_request", path = anchor.path, side = "head", line = anchor.last_line },
    entries = { { session_id = "session", input_id = "first", exchange_id = "1", prompt = "Why?" } } }
  local threads = { thread }
  if second then
    threads[2] = vim.tbl_extend("force", thread, { thread_id = "other-question",
      entries = { { session_id = "session", input_id = "second", exchange_id = "2", prompt = "What else?" } } })
  end
  host:respond(rpc.review_thread_list, threads)
  host:defer(rpc.review_thread_update)
  state.refresh_discussion_cards()
  local buf = state.replica.buffer
  local row = assert(buffer.find_row(buf, "pub mod assets")) + 1
  vim.api.nvim_win_set_cursor(state.window, { row, 0 })
  return state, host, buf, row
end

T["Tab on a PR agent reply folds its whole discussion without a GitHub placeholder"] = function()
  local state, host, buf, row = open_agent_discussion()
  host:respond(require("forge.rpc").thread_exchange_list, {
    { exchange_id = "1", input_id = "first", prompt = "Why?", response = "Agent reply" },
  })
  local comments = require("forge.review_comments")
  eq(comments.toggle_fold(state), true)
  assert(buffer.find_row(buf, "Why?"))
  vim.api.nvim_win_set_cursor(state.window, { assert(buffer.find_row(buf, "Agent reply")), 0 })
  eq(comments.toggle_fold(state), true)
  eq(vim.api.nvim_buf_line_count(buf), row)
  eq(buffer.line(buf, row), "")
end

T["archiving a PR discussion only removes the agent card"] = function()
  local rpc = require("forge.rpc")
  local state, host, buf = open_agent_discussion(true)
  host:respond(rpc.thread_exchange_list, {
    { exchange_id = "2", input_id = "second", prompt = "What else?", response = "Other answer" },
  })
  eq(state.discussion_cards.archive_at_cursor(state.window), true)
  local request = host:take(rpc.review_thread_update)
  eq(request.spec.params.thread_id, "discussion")
  eq(request.spec.params.action, { kind = "archive" })
  request:reply({ thread_id = "discussion", archived = true })
  local row = assert(buffer.find_row(buf, "pub mod assets")) + 1
  vim.api.nvim_win_set_cursor(state.window, { row, 0 })
  eq(require("forge.review_comments").toggle_fold(state), true)
  assert(buffer.find_row(buf, "Other answer"))
  host:expect_no_request(rpc.github.review_document_batch_draft_apply)
end

T["review_comments"] = function()
  local review = require("forge.views.review.document")
  local keymap = dofile("nvim/plugins/forge/tests/support/keymap.lua")
  local operation = require("forge.rpc").github.review_document_batch_draft_apply
  local state, host, anchor = review_fixture({ revision = "r1", summary = "", comment = {} })
  host:defer(require("forge.rpc").github.review_document_render)
  local function review_request_count()
    return #vim.tbl_filter(function(request)
      return vim.startswith(request.spec.method, "github.")
    end, host.requests)
  end
  vim.api.nvim_win_set_cursor(state.window, { 2, 0 })
  assert(review.add_comment(state), "C must open the shared composer")
  local composer = vim.api.nvim_get_current_buf()
  assert(vim.bo[composer].filetype == "ForgeReviewCommentInput")
  assert(review_request_count() == 0, "opening the composer must not send a GitHub request")
  vim.cmd("stopinsert")
  vim.api.nvim_buf_set_lines(composer, 0, -1, false, { "Draft finding" })
  keymap.invoke("<CR>", { buffer = composer })
  local request = host:take(operation)
  eq(review_request_count(), 1)
  local params = request.spec.params
  MiniTest.expect.equality(params.revision, "r1")
  MiniTest.expect.equality(params.draft.operation, "upsert")
  MiniTest.expect.equality(params.draft.text, "Draft finding")
  assert(vim.deep_equal(params.draft.anchor, anchor))
  request:fail("Fixture draft write failed")
  wait_until(function() return not state.draft_running end, "failed draft save did not settle")
  assert(vim.api.nvim_get_current_buf() == composer and buffer.line(composer, 1) == "Draft finding",
    "a failed draft save must keep the composer text")
  keymap.invoke("<CR>", { buffer = composer })
  host:take(operation):reply({ outcome = "saved", comment = 3, draft = { revision = "r2", summary = "",
    comment = { { comment = 3, anchor = anchor, text = "Draft finding" } } } })
  wait_until(function() return vim.api.nvim_get_current_buf() == state.replica.buffer end,
    "successful draft save did not close the composer")
  MiniTest.expect.equality(state.draft.revision, "r2")
  assert(buffer.find_row(state.replica.buffer, "Draft finding"), "the saved draft must draw as a card")
end

T["a conflicting final comment save keeps the editor text"] = function()
  local github = require("forge.rpc").github
  local host, _, state = open_comment_review("draft", true)
  keymap.invoke("cc")
  buffer.set(0, { "My comment" })
  keymap.invoke("<C-s>")
  host:take(github.review_document_batch_draft_apply):reply({
    outcome = "conflict", draft = { revision = "r2", summary = "Other comment", comment = {} },
  })
  wait_until(function() return not state.draft_running end, "save did not settle")
  eq(buffer.lines(0), { "My comment" })
  eq(vim.bo.modified, true)
  host:expect_no_request(github.review_document_batch_submit)
  keymap.invoke("<Esc>")
  keymap.invoke("cc")
  eq(buffer.lines(0), { "Other comment" })
  keymap.invoke("<Esc>")
end

T["submitted_cards_disappear_after_confirmation"] = function()
  local state, _, anchor = review_fixture({ revision = "r1", summary = "", comment = {} })
  require("forge.review_comments").redraw_draft_cards(state, { revision = "r1", summary = "",
    comment = { { comment = 3, anchor = anchor, text = "Card body" } } })
  assert(buffer.find_row(state.replica.buffer, "Card body"))
  require("forge.review_comments").redraw_draft_cards(state, { revision = "r2", summary = "", comment = {} })
  assert(not buffer.find_row(state.replica.buffer, "Card body"), "confirmed submission must remove draft cards")
end

T["draft_card_keeps_its_width_as_the_cursor_moves"] = function()
  local state, _, anchor = review_fixture({ revision = "r1", summary = "", comment = {} })
  require("forge.review_comments").redraw_draft_cards(state, { revision = "r1", summary = "",
    comment = { { comment = 3, anchor = anchor, text = "Card body" } } })
  local before = buffer.lines(state.replica.buffer)
  local row = assert(buffer.find_row(state.replica.buffer, "Card body"))
  vim.api.nvim_win_set_cursor(state.window, { row, 0 })
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = state.replica.buffer })
  vim.api.nvim_win_set_cursor(state.window, { 1, 0 })
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = state.replica.buffer })
  MiniTest.expect.equality(buffer.lines(state.replica.buffer), before)
end

T["reference_titles_follow_the_cursor"] = function()
  vim.o.columns, vim.o.lines = 100, 20
  local buffer = require("forge.buffer")
  local replica = buffer.open("reference-fixture", { editable = {} })
  local line = "See #4 and #7 or #99 and other/repo#4"
  local metadata = { editable_region = {}, target = {}, decoration = {}, gutter = {}, fold = {} }
  local body = vim.deepcopy(metadata)
  body.editable_region = { { id = "body", revision = 0, sequence = 0,
    range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = #line } } } }
  assert(buffer.apply_snapshot(replica, { document = "reference-fixture", revision = 1, block = {
    { id = "body", text = { line }, metadata = body },
    { id = "diff", text = { "+ #4" }, metadata = metadata },
  } }).kind == "Applied")
  vim.api.nvim_win_set_buf(0, replica.buffer)
  require("forge.review_references").attach({ replica = replica }, function(number)
    return ({ [4] = "Cached issue", [7] = "Cached pull request" })[number]
  end)
  local function screen(row)
    vim.cmd("redraw!")
    local settled = false
    vim.schedule(function() settled = true end)
    assert(vim.wait(1000, function() return settled end))
    vim.cmd("redraw!")
    local screen_row = vim.fn.screenpos(vim.api.nvim_get_current_win(), row, 1).row
    local cells = {}
    for column = 1, 100 do cells[column] = vim.fn.screenstring(screen_row, column) end
    return vim.trim(table.concat(cells))
  end
  assert(screen(1) == "See #4 (Cached issue) and #7 (Cached pull request) or #99 and other/repo#4", screen(1))
  assert(screen(2) == "+ #4", screen(2))
  vim.api.nvim_win_set_cursor(0, { 1, 5 })
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = replica.buffer })
  assert(screen(1) == "See #4 and #7 (Cached pull request) or #99 and other/repo#4", screen(1))
  vim.api.nvim_win_set_cursor(0, { 1, 11 })
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = replica.buffer })
  assert(screen(1) == "See #4 (Cached issue) and #7 or #99 and other/repo#4", screen(1))
  assert(vim.api.nvim_get_current_line() == line and not vim.bo.modified)
end

return T
