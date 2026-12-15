local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
local mock_client = dofile("nvim/lua/forge/tests/support/mock_client.lua")
local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
local notify = dofile("nvim/lua/forge/tests/support/notify.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["reopening a PR shows Overview and preserves the review summary"] = function()
  local repository_cache = require("github.repo_cache")
  stub(repository_cache, "enable_user_completion", function() end)
  stub(repository_cache, "ensure_metadata", function() end)
  stub(require("github.issue_index"), "ensure_repo", function() end)
  stub(require("forge.text"), "attach", function() end)
  local document = "review-mode-fixture"
  local summary = "Saved finding"
  local batched, revision = true, 0
  local metadata = { target = {}, decoration = {}, gutter = {}, fold = {}, editable_region = {} }
  local github = require("forge.rpc").github
  local host = mock_client.new()
  host:respond(github.actor_get, { login = "fixture" })
  host:respond(github.review_document_open, { document = document, field = {} })
  host:respond(github.review_document_header_load, {})
  host:respond(github.review_document_load, {})
  host:respond(github.review_document_view_set, vim.NIL)
  host:respond(github.review_document_close, {})
  host:handle(github.review_document_batch_begin, function(request)
    batched = true
    request:reply({ mode = "batched", viewed_file = { "file.lua" },
      draft = { revision = "r1", summary = summary, comment = {} } })
  end)
  host:handle(github.review_document_render, function(request)
    if request.spec.params.overview then batched = false end
    revision = revision + 1
    local blocks = { { id = "title", text = { "Pull request" }, metadata = metadata } }
    local fields = {}
    if batched then
      local summary_metadata = vim.deepcopy(metadata)
      summary_metadata.editable_region = { { id = "review_summary", revision = 1, sequence = 1,
        range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = #summary } } } }
      blocks[#blocks + 1] = { id = "summary", text = { summary }, metadata = summary_metadata }
      fields[1] = { region = "review_summary", baseline = summary }
    end
    request:reply({ snapshot = { document = document, revision = revision, block = blocks },
      field = fields, comment = {}, inline_anchor = {} })
  end)
  local commands = require("forge.views.commands")
  local review = require("forge.review_document")
  local pr = { number = 9, repo = "owner/project" }
  local state = commands.open_pr(pr)
  local function ready()
    return state.shown and state.view_ready and state.initial_sections_complete
      and not state.revalidating and not state.refresh_pending and not state.rendering
  end
  wait_until(ready, "PR Overview did not open")
  local buf = state.replica.buffer
  MiniTest.expect.equality(buffer.lines(buf), { "Pull request" })
  keymap.feed("or")
  wait_until(function() return state.mode == "batched" and ready() end, "PR Review did not open")
  local anchor = assert(state.replica.editable.native.anchor.review_summary)
  vim.bo[buf].modifiable = true
  vim.api.nvim_buf_set_text(buf, anchor.start.row, anchor.start.column, anchor.finish.row, anchor.finish.column,
    { "Unsaved finding", "Follow-up" })
  review.close(state)
  MiniTest.expect.equality(commands.open_pr(pr) == state, true)
  wait_until(function() return ready() and not state.overview_requested end, "PR did not return to Overview")
  MiniTest.expect.equality(state.mode, "overview")
  MiniTest.expect.equality(buffer.lines(buf), { "Pull request" })
  keymap.feed("or")
  wait_until(function() return state.mode == "batched" and ready() end, "PR Review did not resume")
  local draft = require("forge.editable").capture_draft(state.replica.editable, { review_summary = true })
  MiniTest.expect.equality(draft[1] and draft[1].text, "Unsaved finding\nFollow-up")
  MiniTest.expect.equality(state.viewed_file, { "file.lua" })
  MiniTest.expect.equality(state.draft.summary, summary)
end

--- Opens a PR from a fixture and leaves its normal buffer mappings active.
local function open_review(presentation, configure, repository)
  stub(require("forge.text.service"), "initialize", function() end)
  local markdown = require("forge.description_markdown")
  stub(markdown, "attach", function(options) return { options = options, active = true } end)
  stub(markdown, "refresh", function() end)
  stub(markdown, "detach", function(handle) if handle then handle.active = false end end)
  local state
  MiniTest.finally(function()
    if state and state.replica then pcall(vim.api.nvim_buf_delete, state.replica.buffer, { force = true }) end
    pcall(isolation.drain_scheduled_work)
  end)
  local initial = presentation()
  local rpc = require("forge.rpc")
  local github = rpc.github
  local host = mock_client.new()
  host:respond(github.actor_get, { login = "viewer" })
  host:respond(github.review_document_open, {
    document = initial.snapshot.document, diff_view = initial.diff_view, field = initial.field,
  })
  host:respond(github.review_document_header_load, { ready = true })
  host:respond(github.review_document_load, { diagnostic = {} })
  host:handle(github.review_document_render, function(request) request:reply(presentation()) end)
  host:respond(github.review_document_view_set, vim.NIL)
  host:respond(github.review_document_close, { closed = true })
  host:respond(rpc.thread_list, {})
  configure(host, github.review_document_input_apply)
  local errors = {}
  state = require("forge.review_document").open({
    directory = vim.fn.getcwd(), repository = repository,
    target = not repository and { number = 7 } or nil, number = 7,
    on_error = function(message) errors[#errors + 1] = message end,
  })
  wait_until(function()
    return state.view_ready and state.initial_sections_complete and not state.rendering
  end, "review did not open", { errors = errors })
  return state, errors, host
end

T["PR value insertion keeps the label before the first byte"] = function()
  local initial = mock_client.recording("review-semantic.json").initial
  open_review(function() return initial end, function() end)
  keymap.feed("gg0iNew <Esc>")
  vim.cmd("redraw!")
  local row = vim.fn.screenpos(0, 1, 1).row
  local cells = {}
  for col = 1, vim.o.columns do cells[col] = vim.fn.screenstring(row, col) end
  eq(vim.trim(table.concat(cells)), "Title:       New Initial title")
  eq(vim.api.nvim_get_current_line(), "New Initial title")
end

T["PR field guards preserve remapped motion and insert keys"] = function()
  vim.keymap.set("n", "i", "l")
  vim.keymap.set("n", "u", "i")
  vim.keymap.set("n", "d", "a")
  vim.keymap.set("n", "j", "d")
  local initial = mock_client.recording("review-semantic.json").initial
  open_review(function() return initial end, function() end)
  keymap.feed("gg0iu!<Esc>")
  eq(vim.api.nvim_get_current_line(), "I!nitial title")
  keymap.feed("jj")
  eq(vim.api.nvim_get_current_line(), "")
  eq(vim.fn.line("."), 1)
  eq(vim.bo.modified, true)
  keymap.feed("dnew<Esc>")
  eq(vim.api.nvim_get_current_line(), "new")
end

T["saving a longer PR title preserves the cursor beyond the old title"] = function()
  local delivery = mock_client.recording("review-semantic.json").initial
  local save = require("forge.rpc").github.review_document_save
  local state, errors, host = open_review(function() return delivery end, function(client) client:defer(save) end)
  keymap.feed("ggA updated<Esc>")
  local cursor = vim.api.nvim_win_get_cursor(0)
  keymap.invoke("<C-s>")
  local request = host:take(save)
  local capture = request.spec.params.capture[1]
  delivery = vim.deepcopy(delivery)
  local title = delivery.snapshot.block[1]
  title.text[1] = capture.text
  local region = title.metadata.editable_region[1]
  region.sequence, region.revision, region.range["end"].column = capture.sequence, 1, #capture.text
  delivery.snapshot.revision = delivery.snapshot.revision + 1
  local field = delivery.field[1]
  field.text, field.baseline, field.revision, field.sequence = capture.text, capture.text, 1, capture.sequence
  request:reply({ snapshot = { field = delivery.field }, remote = { outcome = "confirmed" } })
  wait_until(function() return not state.saving and not state.rendering and not vim.bo.modified end,
    "title save did not settle", { errors = errors })
  eq(vim.api.nvim_get_current_line(), "Initial title updated")
  eq(vim.api.nvim_win_get_cursor(0), cursor)
end

T["clearing a PR assignee without entering Insert keeps an unsaved edit"] = function()
  local initial = mock_client.recording("review-semantic.json").initial
  local state = open_review(function() return initial end, function() end)
  local row = state.replica.editable.native.anchor.assignees.start.row + 1
  keymap.feed(row .. "G0dd")
  vim.api.nvim_exec_autocmds("TextChanged", { buffer = state.replica.buffer })
  eq(vim.api.nvim_get_current_line(), "")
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

T["PR reviewer confirmation names the removed user and requested team"] = function()
  local initial = mock_client.recording("review-semantic.json").initial
  for _, field in ipairs(initial.field) do
    if field.region == "assignees" then field.region = "reviewers" end
  end
  for _, block in ipairs(initial.snapshot.block) do
    if block.id == "region:assignees" then
      block.id = "region:reviewers"
      block.metadata.editable_region[1].id = "reviewers"
      block.metadata.gutter[1].chunk[1].text = "Reviewers:   "
    end
  end
  local save = require("forge.rpc").github.review_document_save
  local state, _, host = open_review(function() return initial end, function(client) client:defer(save) end)
  local row = state.replica.editable.native.anchor.reviewers.start.row + 1
  vim.api.nvim_win_set_cursor(0, { row, 0 })
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = state.replica.buffer })
  keymap.feed("0C@acme/ui<Esc><C-s>")
  wait_until(function() return vim.bo.filetype == "ForgeChoicePopup" end, "missing reviewer confirmation")
  assert(buffer.find_row(0, "Request review from @acme/ui"))
  assert(buffer.find_row(0, "Remove review request for @alice"))
  keymap.invoke("y")
  local capture = host:take(save).spec.params.capture
  eq(capture[1].region, "reviewers")
  eq(capture[1].text, "@acme/ui")
end

T["PR assignee confirmation keeps the draft on Escape"] = function()
  local fixture = mock_client.recording("review-semantic.json")
  local state = open_review(function() return fixture.initial end, function(host)
    host:defer(require("forge.rpc").github.review_document_save)
  end)
  local row = state.replica.editable.native.anchor.assignees.start.row + 1
  vim.api.nvim_win_set_cursor(0, { row, 0 })
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = state.replica.buffer })
  keymap.feed("A, @sam<Esc><C-s>")
  wait_until(function() return vim.bo.filetype == "ForgeChoicePopup" end, "missing PR confirmation")
  assert(buffer.find_row(0, "Assign @sam"))
  keymap.invoke("<Esc>")
  eq(vim.api.nvim_get_current_buf(), state.replica.buffer)
  eq(buffer.line(0, row), "@alice, @sam")
  eq(vim.bo.modified, true)
end

T["starting Review leaves unsaved PR changes alone on cancel"] = function()
  local fixture = mock_client.recording("review-semantic.json")
  local state = open_review(function() return fixture.initial end, function() end)
  local title = buffer.line(0, 1)
  keymap.feed("ggA draft<Esc>")
  keymap.invoke("<leader>gv")
  keymap.invoke("c")
  isolation.drain_scheduled_work()
  eq(vim.api.nvim_get_current_buf(), state.replica.buffer)
  eq(buffer.line(0, 1), title .. " draft")
  eq(vim.bo.modified, true)
  eq(state.mode, "overview")
end

T["a pinned origin opens fresh and cached PRs in a separate tab"] = function()
  local cache = require("github.repo_cache")
  stub(cache, "enable_user_completion", function() end)
  stub(cache, "ensure_metadata", function() end)
  stub(require("github.issue_index"), "ensure_repo", function() end)
  local window, origin = vim.api.nvim_get_current_win(), vim.api.nvim_get_current_buf()
  vim.wo[window].winfixbuf = true
  local repository = { hostname = cache.hostname(), owner = "owner", name = "project" }
  local fixture = mock_client.recording("review-semantic.json")
  local state, errors = open_review(function() return fixture.initial end, function() end, repository)
  local review = require("forge.review_document")
  local function expect_open()
    eq(vim.api.nvim_get_current_buf(), state.replica.buffer)
    eq(vim.api.nvim_win_get_buf(window), origin)
    eq(vim.wo[window].winfixbuf, true)
    eq(#vim.api.nvim_list_tabpages(), 2)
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
end

T["a replaced host cannot publish a pending PR open"] = function()
  local github = require("forge.rpc").github
  local host = mock_client.new()
  host:defer(github.review_document_open)
  local errors = notify.capture({ min_level = vim.log.levels.ERROR })
  local origin = vim.api.nvim_get_current_buf()
  require("forge.review_document").open({ directory = vim.fn.getcwd(), number = 7,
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
      request:reply(transition.delivery)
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
        if line:find("pub fn visible() {", 1, true) then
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
  assert(buffer.find_row(replica.buffer, "{ … 1 change }"), "semantic summary is missing")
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
  local delivery = {
    snapshot = { document = document, revision = 1, block = {
      { id = "region:body", text = { "Description" }, metadata = body },
      { id = "first", text = { "first.ts" }, metadata = file },
    } },
    field = { { region = "body", baseline = "Description", revision = 0 } },
    comment = {}, inline_anchor = {},
  }
  local operation = require("forge.rpc").github.review_document_input_apply
  local state, errors, host = open_review(function() return delivery end, function(client)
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
  } }, inline_anchor = {} })
  wait_until(function() return buffer.find_row(buf, "+ loaded") end, "diff did not arrive", { errors = errors })
  eq(buffer.lines(buf), { "Description", "Typed while loading", "first.ts", "+ loaded" })
  eq(vim.api.nvim_win_get_cursor(state.window), { 2, 7 })
  eq(vim.bo[buf].modified, true)
end

--- Attaches a Review document with one published thread on the diff row, without a host.
local function review_fixture(draft)
  stub(require("forge.markdown_preview"), "request", function() end)
  local forge_buffer = require("forge.buffer")
  local comments = require("forge.review_comments")
  local host = mock_client.new()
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
  local replica = forge_buffer.open(snapshot.document, { editable = {} })
  assert(forge_buffer.apply_snapshot(replica, snapshot).kind == "Applied")
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, replica.buffer)
  local anchor = { revision = string.rep("a", 40), path = "src/assets.rs", side = "right", first_line = 44, last_line = 44 }
  local state = { active = true, shown = true, explicit_repository = true, document = snapshot.document, mode = "batched",
    window = window, replica = replica, view = { id = "local-view" }, draft = draft, notices = {} }
  state.notice = function(message) state.notices[#state.notices + 1] = message end
  comments.attach(state, { snapshot = snapshot, comment = {}, draft = draft,
    inline_anchor = { ["inline:assets"] = anchor } })
  MiniTest.finally(function()
    pcall(comments.detach, state)
    pcall(forge_buffer.close, replica)
  end)
  return state, host, anchor
end

T["archiving a PR discussion only removes the agent card"] = function()
  local rpc = require("forge.rpc")
  local state, host, anchor = review_fixture({ revision = "r1", summary = "", comment = {} })
  state.repository, state.number = { owner = "owner", name = "repo", hostname = "github.com" }, 7
  state.comparison = { base_commit = "base", head_commit = anchor.revision }
  host:respond(rpc.thread_list, { { fork_session_id = "discussion", opening_input_id = "first",
    source_anchor = { kind = "pull_request", path = anchor.path, side = "head", line = anchor.last_line } } })
  host:defer(rpc.thread_archive)
  state.discussion_projection()
  local buf = state.replica.buffer
  local row = assert(buffer.find_row(buf, "pub mod assets")) + 1
  vim.api.nvim_win_set_cursor(state.window, { row, 0 })
  eq(state.discussion_cards.archive_at_cursor(state.window), true)
  local request = host:take(rpc.thread_archive)
  eq(request.spec.session_id, "discussion")
  request:reply({ archived = true })
  eq(vim.api.nvim_buf_line_count(buf), row - 1)
  host:expect_no_request(rpc.github.review_document_batch_draft_apply)
end

T["review_comments"] = function()
  local review = require("forge.review_document")
  local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
  local operation = require("forge.rpc").github.review_document_batch_draft_apply
  local state, host, anchor = review_fixture({ revision = "r1", summary = "", comment = {} })
  vim.api.nvim_win_set_cursor(state.window, { 2, 0 })
  assert(review.add_comment(state), "C must open the shared composer")
  local composer = vim.api.nvim_get_current_buf()
  assert(vim.bo[composer].filetype == "ForgeReviewCommentInput")
  assert(#host.requests == 0, "opening the composer must not contact the host")
  vim.cmd("stopinsert")
  vim.api.nvim_buf_set_lines(composer, 0, -1, false, { "Draft finding" })
  keymap.invoke("<CR>", { buffer = composer })
  local request = host:take(operation)
  eq(#host.requests, 1)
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

T["review_save_keys_save_the_summary_locally"] = function()
  local review = require("forge.review_document")
  local operation = require("forge.rpc").github.review_document_batch_draft_apply
  local state, host = review_fixture({ revision = "r1", summary = "", comment = {} })
  state.parked_review_summary = { revision = 0, text = { "Local summary" } }
  assert(review.save(state))
  local request = host:take(operation)
  MiniTest.expect.equality(#host.requests, 1)
  MiniTest.expect.equality(request.spec.params.draft, { operation = "summary", text = "Local summary" })
end

T["submitted_cards_disappear_after_confirmation"] = function()
  local state, _, anchor = review_fixture({ revision = "r1", summary = "", comment = {} })
  require("forge.review_comments").project_drafts(state, { revision = "r1", summary = "",
    comment = { { comment = 3, anchor = anchor, text = "Card body" } } })
  assert(buffer.find_row(state.replica.buffer, "Card body"))
  require("forge.review_comments").project_drafts(state, { revision = "r2", summary = "", comment = {} })
  assert(not buffer.find_row(state.replica.buffer, "Card body"), "confirmed submission must remove draft cards")
end

T["draft_card_keeps_its_width_as_the_cursor_moves"] = function()
  local state, _, anchor = review_fixture({ revision = "r1", summary = "", comment = {} })
  require("forge.review_comments").project_drafts(state, { revision = "r1", summary = "",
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
