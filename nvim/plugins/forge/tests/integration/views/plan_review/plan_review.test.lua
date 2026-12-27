local finish_input = dofile("nvim/plugins/forge/tests/support/plan_comment_input.lua")
local MiniTest = require("mini.test")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local buffer = dofile("nvim/plugins/forge/tests/support/buffer.lua")
local keymap = dofile("nvim/plugins/forge/tests/support/keymap.lua")
local notify = dofile("nvim/plugins/forge/tests/support/notify.lua")
local mock_client = dofile("nvim/plugins/forge/tests/support/mock_client.lua")
local temp = dofile("nvim/plugins/forge/tests/support/temp.lua")
local encode_review_reply = dofile("nvim/plugins/forge/tests/support/plan_response.lua")
local wait_until = dofile("nvim/plugins/forge/tests/support/wait.lua")

local T = MiniTest.new_set({ hooks = isolation.hooks() })

local function plan_client()
  local host = mock_client.new({ wrap_callback = encode_review_reply })
  local rpc = require("forge.rpc")
  host:respond(rpc.review_thread_list, {})
  host:respond(rpc.harper_settings, {})
  host:handle("markdown.preview", function(request)
    local params = request.spec.params
    request:reply({ generation = params.generation,
      block = { id = params.id, text = vim.split(params.source, "\n", { plain = true }), metadata = {} } })
  end)
  return host
end

T["plan_optimistic_edit"] = function()
  local preview = require("forge.views.plan_review.test_preview")
  local source = {
    { block = "unrelated", text = "src/first.rs" },
    { block = "plan:section:tests", text = " Tests · 2 new · 1 modified · 1 removed · 1 reused ", test_summary = { new = 2, modified = 1, removed = 1, reused = 1 } },
    { block = "plan:tests:file:first", text = "Modified src/first.rs", test_file = "src/first.rs" },
  }
  local selected = {}
  local function test(file, name, change)
    local selection = { file = file, name = name }
    source[#source + 1] = { block = file .. name, text = name, test = selection, test_change = change }
    source[#source + 1] = { block = file .. name .. ":description", text = "  Description", test = selection, test_change = change }
    return selection
  end
  local function counts(row, summary)
    row.test_summary = summary
    row.text = row.text .. " +" .. summary.new .. " -" .. summary.removed
    local column = assert(row.text:find("+", 1, true)) - 1
    row.metadata = { decoration = {
      { range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = column } }, capture = "ForgeStatusPath", priority = 100 },
      { range = { start = { row = 0, column = column }, ["end"] = { row = 0, column = column + 2 } }, capture = "ForgeAddRange", priority = 100 },
    } }
  end
  counts(source[3], { new = 1, modified = 1, removed = 0, reused = 0 })
  selected[#selected + 1] = test("src/first.rs", "first", "new")
  selected[#selected + 1] = test("src/first.rs", "second", "modified")
  source[#source + 1] = { block = "plan:tests:file:second", text = "New tests/second.rs", test_file = "tests/second.rs" }
  counts(source[#source], { new = 1, modified = 0, removed = 1, reused = 1 })
  local retained = test("tests/second.rs", "keep", "new")
  selected[#selected + 1] = test("tests/second.rs", "third", "removed")
  selected[#selected + 1] = test("tests/second.rs", "fourth", "reused")
  for index, row in ipairs(source) do row.source_line = index row.position = { row = 0, column = 0 } end
  local baseline = vim.deepcopy(source)
  local preview_rows = preview.render(source, selected)
  assert(vim.deep_equal(source, baseline), "preview mutated the canonical source")
  assert(preview_rows[2].text == " Tests · 1 new ", preview_rows[2].text)
  local heading = preview_rows[2]
  for _, span in ipairs(heading.metadata.decoration) do
    local text = heading.text:sub(span.range.start.column + 1, span.range["end"].column)
    if span.capture == "ForgeMarkdownH1" then assert(text == " Tests ", "counts retained the section background") end
    if text == "1 new" then assert(span.capture == "ForgeAddRange", "new count lost its foreground color") end
  end
  assert(preview_rows[3].hidden and not preview_rows[1].hidden, "empty file removal hid unrelated text")
  assert(preview_rows[8].text == "New tests/second.rs +1 -0", "file counts included descriptions or modified tests")
  assert(preview_rows[8].test_summary.removed == 0, "file summary did not update")
  for index, row in ipairs(preview_rows) do
    assert(row.source_line == source[index].source_line and row.block == source[index].block, "preview changed source identity")
    if row.test and row.test.name ~= "keep" then assert(row.hidden, "deleted test description remained visible") end
  end
  selected[#selected + 1] = retained
  preview_rows = preview.render(source, selected)
  assert(preview_rows[2].text == " Tests · None planned ", preview_rows[2].text)
  assert(preview_rows[2].metadata.decoration[3].capture == "Comment", "empty inventory must use neutral text")
  assert(preview_rows[8].hidden, "last test deletion retained its empty file heading")

  local folded = vim.deepcopy(source)
  folded[2].test_summary.reused = 8
  local with_folded = preview.render(folded, selected)
  assert(with_folded[2].text == " Tests · 7 reused ", "deletion lost tests inside collapsed files")

  local rename = require("forge.views.plan_review.entity_rename")
  local popup = require("forge.infra.popup_window")
  local native = buffer.scratch({ "Original", "use Original" })
  vim.api.nvim_win_set_buf(0, native)
  local window = vim.api.nvim_get_current_win()
  vim.wo[window].conceallevel, vim.wo[window].concealcursor = 1, "n"
  local review = { buf = native, win = window, owner = {
    document = "rename-preview", has_view = vim.api.nvim_win_is_valid,
    replica = { physical_row = function(row) return row end,
      sequence = { node = { first = { entry = { row_count = 1 } }, second = { entry = { row_count = 1 } } },
        position = function(_, block) return 0, block == "first" and 0 or 1 end } },
  } }
  local selection = { symbol = "original", name = "Original", expected_version = 1, existing_names = { "Original" },
    preview = { { block = "first", column = 0, length = 8 }, { block = "second", column = 4, length = 8 } } }
  local input, answer, finish, committed
  popup.incremental_input = function(options, callback) input, answer = options, callback end
  -- The reviewer confirms each rename as soon as the confirmation opens.
  require("forge.infra.confirm").open = function(_, on_yes) on_yes() end
  local namespace = vim.api.nvim_create_namespace("ForgePlanRename")
  local function marks() return vim.api.nvim_buf_get_extmarks(native, namespace, 0, -1, { details = true }) end
  local function commit(name, settle) committed, finish = name, settle end
  rename.proposed(review, selection, commit)
  input.on_change("Renamed ")
  answer("Renamed ")
  assert(committed == "Renamed" and #marks() == 2, "confirmation cleared the pending semantic preview")
  assert(marks()[1][4].virt_text[1][1] == "Renamed", "pending preview did not normalize the submitted name")
  assert(vim.wo[window].conceallevel == 2 and vim.wo[window].concealcursor == "nvic")
  assert(buffer.line(native, 1) == "Original", "preview changed canonical bytes")
  finish()
  finish()
  assert(#marks() == 0 and vim.wo[window].conceallevel == 1 and vim.wo[window].concealcursor == "n",
    "rollback did not restore display options")

  committed = nil
  rename.proposed(review, selection, commit)
  input.on_change("Cancelled")
  answer(nil)
  assert(not committed and #marks() == 0, "cancellation submitted or retained a preview")
  rename.proposed(review, selection, commit)
  input.on_change("Original ")
  answer("Original ")
  assert(not committed and #marks() == 0, "unchanged normalized name was submitted")

  local notices = notify.capture()
  rename.proposed(review, selection, commit)
  input.on_change("Stale")
  review.owner.replica.sequence.node.second = nil
  vim.api.nvim_win_set_cursor(window, { 2, 0 })
  answer("Stale")
  MiniTest.expect.equality(committed, "Stale")
  MiniTest.expect.equality(#marks(), 1)
  finish()
  review.owner.replica.sequence.node.second = { entry = { row_count = 1 } }
  rename.proposed(review, selection, function() error("submission failed") end)
  input.on_change("Broken")
  answer("Broken")
  assert(#marks() == 0 and notices[#notices].message:find("submission failed", 1, true), "submission error stranded preview")
  rename.proposed(review, selection, commit)
  input.on_change("Pending")
  answer("Pending")
  assert(#marks() == 2)
  vim.api.nvim_buf_delete(native, { force = true })
  finish()
  assert(vim.wo[window].conceallevel ~= 2 and vim.wo[window].concealcursor ~= "nvic", "buffer wipe stranded conceal options")
end

T["code block highlighting failure is reported as in Status"] = function()
  local notices = notify.capture({ notifications = true })
  local message = "Syntax highlighting unavailable: Deadline"
  dofile("nvim/plugins/forge/tests/support/plan_review_host.lua").start({ lines = { "fn greet() {}" }, syntax_diagnostic = message }).open()
  MiniTest.expect.equality(notices:messages(), { message })
  MiniTest.expect.equality(notices[1].level, vim.log.levels.ERROR)
end

T["recovery"] = function()
  local rpc = require("forge.rpc")
  local host = plan_client()
  local pending = {}
  local function hold(request) pending[#pending + 1] = request end
  host:handle(rpc.active.document, hold)
  host:handle(rpc.active.plan_changes_request, hold)
  local native_buffer = buffer.scratch(nil, { name = temp.file("review.md") })
  vim.api.nvim_win_set_buf(0, native_buffer)
  vim.bo[native_buffer].bufhidden = "hide"
  local owner
  owner = require("forge.views.plan_review.document").attach({ session_id = "session", buffer = native_buffer,
    window = vim.api.nvim_get_current_win(), plan = { id = "plan", review_digest = "canonical" },
    notice = error,
  }, function(value, error_message) assert(not error_message, error_message) owner = value end)
  local source = {}
  for row = 1, 105 do
    source[row] = { id = "source:" .. row, target = "source:" .. row, text = "Source row " .. row, source_line = row,
      block = "plan:source", position = { row = row - 1, column = 0 }, metadata = {} }
  end
  local text = {}
  for _, row in ipairs(source) do text[#text + 1] = row.text end
  pending[1]:reply({ saved_source_digest = "saved", annotation = {}, source_row = source,
    snapshot = { document = owner.document, revision = 0, block = {
      { id = "plan:source", text = text, metadata = { target = {}, editable_region = {}, decoration = {} } },
    } } })
  vim.api.nvim_win_set_cursor(0, { 44, 0 })
  owner.action("comment", function() end)

  finish_input({ "draft", "λ\r", "" })
  local comments = require("forge.views.review.draft_comments")
  local function draft_bodies()
    return vim.tbl_map(function(draft) return draft.source.body end, comments.capture(native_buffer))
  end
  local plan = { id = "plan", review_digest = "canonical", working_path = vim.api.nvim_buf_get_name(native_buffer) }
  local harness = require("forge.session").harness
  harness.session = { id = "replacement-session" }
  local previous = { plan = plan, owner = owner, buf = native_buffer, win = vim.api.nvim_get_current_win(),
    tab = vim.api.nvim_get_current_tabpage() }
  harness.plan_review = previous
  local before = buffer.lines(native_buffer)
  owner.saving = true
  vim.cmd("write")
  assert(owner.pending_operation[1] and owner.pending_operation[1].capture[1].source.body == "draft\nλ\r\n")
  host.generation = 2
  require("forge.views.plan_review").open(plan)
  assert(#pending == 2)
  assert(vim.deep_equal(buffer.lines(native_buffer), before),
    "recovery replaced the retained draft before host validation")
  assert(vim.bo[native_buffer].modified, "recovery cleared dirty state before host validation")
  comments.add(native_buffer, { id = "newer", source_line = 45, body = "newer draft" })
  local replacement = harness.plan_review
  local response = { saved_source_digest = "saved", annotation = {}, source_row = source,
    public_only = true, snapshot = { document = pending[2].spec.params.document, revision = 0, block = {
      { id = "plan:source", text = text, metadata = { target = {}, editable_region = {}, decoration = {} } },
    } } }
  pending[2]:reply(response)
  assert(replacement.owner.ready)
  assert(vim.deep_equal(draft_bodies(), { "draft\nλ\r\n", "newer draft" }),
    "recovery restored an older capture instead of the current drafts")
  assert(vim.bo[native_buffer].modified, "recovered draft became its own saved baseline")
  assert(replacement.owner.document ~= owner.document)
  assert(#pending == 3 and pending[3].spec.params.operation == "plan_save_annotations", vim.inspect(pending))
  assert(#pending[3].spec.params.annotation == 1 and pending[3].spec.params.annotation[1].source.body == "draft\nλ\r\n",
    "recovery added a newer draft to the pending save")
  pending[3]:reply({})
  assert(vim.deep_equal(draft_bodies(), { "draft\nλ\r\n", "newer draft" }))
  assert(vim.bo[native_buffer].modified)

  local retained_text = buffer.lines(native_buffer)
  local notices = notify.capture()
  host.generation = 3
  require("forge.views.plan_review").open(plan)
  assert(#pending == 4)
  pending[4]:fail("physical source conflict")
  assert(harness.plan_review == replacement, "failed rebind discarded the retained owner")
  assert(vim.deep_equal(buffer.lines(native_buffer), retained_text), "failed rebind changed draft text")
  assert(vim.bo[native_buffer].modified)
  assert(notices[#notices] and notices[#notices].message:find("physical source conflict", 1, true))
  host.generation = 2
  replacement.owner.annotation_saving, replacement.owner.saving = true, true
  local submitted
  replacement.owner.submit(rpc.active.plan_changes_request, { comment = "Revision requested" }, function(result, failure)
    assert(result and not failure, failure)
    submitted = true
  end)
  assert(replacement.owner.pending_operation[1])
  local frozen = vim.deepcopy(replacement.owner.pending_operation[1].params)
  host.generation = 4
  require("forge.views.plan_review").open(plan)
  assert(#pending == 5)
  local submission_owner = harness.plan_review.owner
  local reopened = vim.deepcopy(response)
  reopened.snapshot.document = pending[5].spec.params.document
  pending[5]:reply(reopened)
  assert(#pending == 6 and pending[6].spec.method == "session.active.plan.changes.request")
  local recovered_submission = pending[6].spec.params
  assert(recovered_submission.review.document == submission_owner.document)
  assert(recovered_submission.review.view == submission_owner.view.id)
  assert(recovered_submission.review.revision == submission_owner.replica.revision)
  assert(vim.deep_equal(recovered_submission.draft_annotation, frozen.draft_annotation))
  assert(recovered_submission.comment == frozen.comment)
  pending[6]:reply({})
  assert(submitted and not submission_owner.submission_pending)
  comments.add(native_buffer, { id = "closing", source_line = 46, body = "Save before this buffer closes" })
  vim.cmd("write")
  assert(pending[7].spec.params.operation == "plan_save_annotations" and submission_owner.saving)
  vim.api.nvim_buf_delete(native_buffer, { force = true })
  pending[7]:reply({ saved = true })
  assert(not submission_owner.saving,
    "closed review retained a completed annotation save")
  assert(submission_owner.close(), "invalid review buffer prevented owner cleanup")
end

local function test_plan(version)
  local host = plan_client()
  local state = require("forge.session").harness
  state.session = { id = "tests-session" }
  state.active_plan = { id = "unrelated-current-plan" }
  state.transcript_win = vim.api.nvim_get_current_win()
  local notices = notify.capture()
  local path = temp.file("plan.md", { "canonical fixture" })
  local plan = { state = state, notices = notices }
  local heading = "Tests"
  local tests = {
    { file = "src/game.rs", name = "first" }, { file = "src/game.rs", name = "second" },
    { file = "tests/game.rs", name = "first" }, { file = "tests/game.rs", name = "fourth" },
    { file = "tests/game.rs", name = "keep" },
  }
  if version == 2 then tests = { tests[5] } end
  local opened, closed = 0, 0
  local function presentation(document)
    local source, blocks = {}, {}
    local function row(text, test)
      local id = test and test.file .. ":" .. test.name .. ":" .. text
        or text:find(".rs", 1, true) and "plan:tests:file:" .. text or text
      local metadata = { decoration = {}, editable_region = {}, target = {
        { id = id, range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = #text } } },
      } }
      source[#source + 1] = { id = id, text = text, test = test, test_file = not test and text:find(".rs", 1, true) and text or nil, source_line = #source + 1,
        block = id, target = id, position = { row = 0, column = 0 }, metadata = metadata }
      blocks[#blocks + 1] = { id = id, text = { text }, metadata = metadata }
    end
    row(heading)
    local file
    for _, test in ipairs(tests) do
      if file ~= test.file then file = test.file row(file) end
      row("  " .. test.name, test)
      row("    Expected result", test)
    end
    return { version = version, saved_source_digest = "saved:" .. version, annotation = {}, source_row = source,
      snapshot = { document = document, revision = version - 1, block = blocks } }
  end
  local function hold(request)
    plan.pending = request
  end
  host:handle("session.active.plan.test.delete", hold)
  host:handle("session.active.plan.entity.rename", hold)
  host:handle("session.active.document", function(request)
    local params = request.spec.params
    if params.operation == "plan_action" then
      request:reply({ rename = { symbol = "tests", name = heading, existing_names = { heading }, expected_version = version,
        preview = { { block = heading, column = 0, length = #heading } } } })
      return
    end
    if params.operation == "plan_save_annotations" then
      assert(params.saved_source_digest == "saved:" .. version, "queued save used a stale source digest")
      assert(params.annotation[1].source.start_line == 1 and params.annotation[1].source.body == "Keep this new feedback",
        "queued save lost or misplaced the newer draft")
      request:reply({})
    elseif params.operation == "plan_close" then
      closed = closed + 1
      request:reply({})
    elseif params.operation == "plan_view" then
      request:reply({})
    else
      assert(params.operation == "plan_open", "unexpected plan document operation " .. tostring(params.operation))
      opened = opened + 1
      request:reply(presentation(params.document))
    end
  end)
  local native = require("forge.views.plan_review")
  native.open({ id = "plan", state = "awaiting_review", document_version = version,
    working_path = path, review_digest = "digest:" .. version })
  assert(state.plan_review, table.concat(notices:messages(), "\n"))
  local review = state.plan_review
  function plan.select()
    vim.api.nvim_win_set_cursor(review.win, { 3, 0 })
    vim.cmd("normal! V8j")
    assert(vim.fn.mode() == "V")
    keymap.invoke("j", { mode = "x" })
    assert(vim.bo.filetype == "ForgeConfirm", "selection did not open confirmation")
    local text = buffer.text(0)
    assert(text:find("Delete 4 planned tests?", 1, true), text)
    assert(plan.pending == nil, "deletion started before confirmation")
  end
  function plan.kept_document()
    return opened == 1 and closed == 0
  end
  function plan.commit(next_version, next_heading)
    version = next_version
    if next_heading then
      heading = next_heading
    else
      tests = vim.list_slice(tests, #plan.pending.spec.params.tests + 1)
    end
    local request = plan.pending
    plan.pending = nil
    request:reply({
      plan = { id = "plan", state = "awaiting_review", document_version = version,
        working_path = path, review_digest = "digest:" .. version },
      review = presentation(review.owner.document),
    })
  end
  return review, plan
end

T["current_plan_review_binds_abort"] = function()
  local review = test_plan(1)
  local mapping = keymap.get("<leader>r", { buffer = review.buf })
  MiniTest.expect.equality({ mapping.buffer, mapping.desc }, { 1, "Abort this active plan and exit Plan mode" })
end

T["review decisions send comments after the plan buffer changes"] = function()
  local fixture = dofile("nvim/plugins/forge/tests/support/plan_review_host.lua").start({ lines = { "Scoreboard" } })
  local review = fixture.open()
  local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
  local submit
  stub(require("forge.views.plan_review.decision"), "open", function(_, receive) submit = receive end)
  local function redraw()
    vim.bo[review.buf].modifiable = true
    vim.api.nvim_buf_set_text(review.buf, 0, 1, 0, 2, { "c" })
  end
  local comment = "Review the scoring rules"
  keymap.invoke("oN", { buffer = review.buf })
  redraw()
  submit({ text = comment })
  local changes = fixture.requests[1]
  MiniTest.expect.equality(changes.spec.method, "session.active.plan.changes.request")
  MiniTest.expect.equality(changes.spec.params.comment, comment)
  changes:fail("Review unavailable")

  keymap.invoke("oY", { buffer = review.buf })
  redraw()
  submit({ text = comment })
  local approval = fixture.requests[2]
  MiniTest.expect.equality(approval.spec.method, "session.active.plan.accept")
  MiniTest.expect.equality(approval.spec.params.comment, comment)
  approval:fail("Workspace changed", { code = "plan_stale", data = { paths = { "src/game.rs" } } })
  MiniTest.expect.equality(vim.bo.filetype, "ForgeConfirm")
  redraw()
  keymap.invoke("y")
  local refresh = fixture.requests[3]
  MiniTest.expect.equality(refresh.spec.method, "session.active.plan.changes.request")
  MiniTest.expect.equality(refresh.spec.params.comment,
    comment .. "\n\nRefresh and resubmit the plan against the current workspace.")
end

T["plan_test_delete"] = function()
  local review, plan = test_plan(1)
  assert(vim.fn.maparg("j", "n", false, true).buffer ~= 1, "normal navigation was replaced")
  plan.select()
  keymap.invoke("n")
  assert(plan.pending == nil, "cancel requested deletion")
  plan.select()
  review.owner.view.sequence = review.owner.view.sequence + 1
  keymap.invoke("y")
  MiniTest.expect.equality(#plan.pending.spec.params.tests, 4)
end

T["failed_deletion_restores_tests_and_preserves_new_feedback"] = function()
  local review, plan = test_plan(1)
  plan.select()
  keymap.invoke("y")
  assert(plan.pending and #plan.pending.spec.params.tests == 4)
  assert(plan.pending.spec.params.expected_version == 1 and plan.pending.spec.params.draft_source_digest == "saved:1")
  assert(plan.pending.spec.params.tests[1].file == "src/game.rs" and plan.pending.spec.params.tests[3].file == "tests/game.rs",
    "same-name tests from separate files were conflated")
  local original_source = review.owner.source
  local optimistic = buffer.text(review.buf)
  assert(not optimistic:find("fourth", 1, true) and not optimistic:find("src/game.rs", 1, true)
    and optimistic:find("keep", 1, true), "test deletion waited for the provider")
  assert(review.owner.version == 1 and review.owner.source == original_source, "preview changed the canonical version")
  local comments = require("forge.views.review.draft_comments")
  comments.add(review.buf, { id = "rollback-feedback", source_line = 1, body = "Feedback typed while deleting" })
  vim.api.nvim_win_set_cursor(review.win, { assert(buffer.find_row(review.buf, "Feedback typed while deleting")), 0 })
  local comment_line = vim.api.nvim_get_current_line()
  plan.pending:fail("test deletion failed")
  assert(not require("forge.views.harness.activity").busy(plan.state) and review.owner.attached(), "failed deletion stranded the review")
  assert(comments.capture(review.buf)[1].source.body == "Feedback typed while deleting", "rollback lost newer feedback")
  assert(vim.api.nvim_get_current_line() == comment_line, "rollback moved the current comment cursor")
  comments.delete_at_cursor(review.buf)
  assert(vim.deep_equal(buffer.lines(review.buf),
    vim.tbl_map(function(row) return row.text end, review.owner.source)), "failed deletion did not roll back")
end

T["deletion_commits_without_reopening_or_redrawing_the_review"] = function()
  local review, plan = test_plan(1)
  plan.select()
  keymap.invoke("y")
  local owner, window, tab = review.owner, review.win, review.tab
  local writes = {}
  vim.api.nvim_buf_attach(review.buf, false, { on_lines = function(_, _, _, first, last, next_last)
    writes[#writes + 1] = { first, last, next_last }
  end })
  vim.api.nvim_win_set_cursor(window, { 3, 2 })
  plan.commit(2)
  assert(owner.version == 2, table.concat(plan.notices:messages(), "\n"))
  assert(not require("forge.views.harness.activity").busy(plan.state))
  assert(plan.state.plan_review == review and review.owner == owner and owner.attached(), "deletion replaced the document owner")
  assert(review.win == window and review.tab == tab and vim.api.nvim_get_current_win() == window, "deletion reopened the view")
  assert(plan.kept_document(), "deletion reopened the native document")
  assert(#writes == 0, "success rewrote an already correct optimistic deletion")
  assert(vim.api.nvim_get_current_line():find("keep", 1, true), "cursor must follow the retained test")
  local rendered = buffer.text(plan.state.plan_review.buf)
  assert(rendered:find("keep", 1, true) and not rendered:find("fourth", 1, true), rendered)
end

local function rename_tests(review)
  local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
  local popup = require("forge.infra.popup_window")
  local confirm = require("forge.infra.confirm")
  local original = stub(confirm, "open", function(_, on_yes) on_yes() end)
  stub(popup, "incremental_input", function(options, callback)
    options.on_change("ReviewedTests")
    callback("ReviewedTests")
  end)
  review.command_set.action_by_id.rename_entity.run({})
  confirm.open = original
end

T["rename_retries_without_replacing_the_review"] = function()
  local review, plan = test_plan(2)
  local owner = review.owner
  rename_tests(review)
  assert(plan.pending and plan.pending.spec.method == "session.active.plan.entity.rename" and plan.pending.spec.params.name == "ReviewedTests")
  local namespace = vim.api.nvim_create_namespace("ForgePlanRename")
  local function rename_marks() return vim.api.nvim_buf_get_extmarks(review.buf, namespace, 0, -1, { details = true }) end
  assert(#rename_marks() == 1 and rename_marks()[1][4].virt_text[1][1] == "ReviewedTests",
    "confirmed rename lost its optimistic preview")
  assert(buffer.line(review.buf, 1) == "Tests", "preview mutated canonical rename text")
  plan.pending:fail("rename failed")
  assert(#rename_marks() == 0 and not require("forge.views.harness.activity").busy(plan.state), "failed rename did not roll back")
  assert(buffer.line(review.buf, 1) == "Tests")
  rename_tests(review)
  assert(#rename_marks() == 1, "retry did not preview rename")
  plan.commit(3, "ReviewedTests")
  assert(plan.state.plan_review == review and review.owner == owner and owner.version == 3,
    "rename replaced the review instead of updating it")
  assert(buffer.line(review.buf, 1) == "ReviewedTests")
  assert(#rename_marks() == 0, "successful rename retained its overlay")
  assert(plan.kept_document(), "rename reopened the native document")
  assert(plan.state.active_plan.id == "unrelated-current-plan", "editing a review changed the current plan")
end

T["deleting_last_test_after_rename_queues_feedback_against_latest_revision"] = function()
  local review, plan = test_plan(2)
  local owner, window = review.owner, review.win
  local comments = require("forge.views.review.draft_comments")
  rename_tests(review)
  plan.commit(3, "ReviewedTests")
  vim.api.nvim_win_set_cursor(window, { 3, 0 })
  vim.cmd("normal! V")
  keymap.invoke("j", { mode = "x" })
  keymap.invoke("y")
  assert(plan.pending and plan.pending.spec.params.expected_version == 3 and plan.pending.spec.params.draft_source_digest == "saved:3",
    "the next deletion used the previous plan revision")
  assert(not buffer.text(review.buf):find("tests/game.rs", 1, true),
    "last test deletion retained its file heading while waiting")
  comments.add(review.buf, { id = "late", source_line = 1, body = "Keep this new feedback" })
  vim.cmd("stopinsert")
  vim.cmd("write")
  assert(owner.pending_operation, "the save should queue behind deletion")
  local card = owner.comment_state.range_list[1]
  assert(vim.api.nvim_win_get_cursor(window)[1] == card.first_row + 1,
    "comment fixture did not select the boxed feedback")
  plan.commit(4)
  assert(owner.version == 4 and owner.attached(), table.concat(plan.notices:messages(), "\n"))
  assert(comments.capture(review.buf)[1].source.body == "Keep this new feedback", "deletion lost newer typing")
  assert(vim.iter(owner.comment_state.range_list):any(function(range)
    return tostring(range.annotation.id) == "late"
  end), "the queued save lost the feedback card")
  local cursor_row = vim.api.nvim_win_get_cursor(window)[1] - 1
  local cursor_card = vim.iter(owner.comment_state.range_list):find(function(range)
    return cursor_row >= range.first_row and cursor_row <= range.last_row
  end)
  MiniTest.expect.equality(cursor_card and cursor_card.annotation.source_line, 1,
    { fail_reason = "the queued save moved the cursor away from the comment's source line" })
  assert(not vim.bo[review.buf].modified, "the queued save did not settle")
  assert(plan.kept_document(), "subsequent deletion reopened the native document")
end

T["J archives a folded plan question without changing plan feedback"] = function()
  local rpc = require("forge.rpc")
  local plan = dofile("nvim/plugins/forge/tests/support/plan_review_host.lua").start({
    lines = { "First", "Next" },
    review_threads = { { thread_id = "plan-thread", archived = false,
      source_scope = { kind = "plan_review", plan = "plan", revision = "saved:1" },
      anchor = { kind = "plan_review", source_line = 1 },
      entries = { { session_id = "plan-fork", input_id = "ask", prompt = "Why?" } } } },
  })
  plan.client:defer(rpc.review_thread_update)
  local review = plan.open()
  vim.api.nvim_win_set_cursor(review.win, { 2, 0 })
  keymap.invoke("J", { buffer = review.buf })
  local request = plan.client:take(rpc.review_thread_update)
  MiniTest.expect.equality(request.spec.params.thread_id, "plan-thread")
  MiniTest.expect.equality(request.spec.params.action, { kind = "archive" })
  request:reply({ thread_id = "plan-thread", archived = true })
  MiniTest.expect.equality(buffer.lines(review.buf), { "First", "Next" })
  MiniTest.expect.equality(plan.saves, 0)
end

local function orchard_review()
  return dofile("nvim/plugins/forge/tests/support/plan_review_host.lua").start({
    lines = { "Orchard layout", "Watering schedule" },
    review_threads = { { thread_id = "orchard-thread", archived = false,
      source_scope = { kind = "plan_review", plan = "plan", revision = "saved:1" },
      anchor = { kind = "plan_review", source_line = 1 },
      entries = { { session_id = "orchard-discussion", input_id = "spacing", exchange_id = "layout",
        prompt = "How far apart are the rows?" } } } },
    discussion_exchanges = { { input_id = "spacing", exchange_id = "layout",
      prompt = "How far apart are the rows?", response = "Allow room for a cart." } },
  })
end

T["a change request captures the visible question and answer in order"] = function()
  local plan = orchard_review()
  require("forge.views.plan_review").open(plan.plan, { target = { thread_id = "orchard-thread", reply_index = 1 } })
  local review = assert(require("forge.session").harness.plan_review)
  keymap.invoke("C", { buffer = review.buf })
  finish_input({ "Leave a path between the beds." }, "<C-s>")
  MiniTest.expect.equality(#plan.annotation, 1)
  local source = plan.annotation[1].source
  MiniTest.expect.equality(source.body, "Leave a path between the beds.")
  MiniTest.expect.equality(source.review.thread_id, "orchard-thread")
  MiniTest.expect.equality(source.review.messages, {
    { kind = "prompt", body = "How far apart are the rows?", reply_index = 0 },
    { kind = "response", body = "Allow room for a cart.", reply_index = 1 },
  })
end

---Open a review whose first row holds a saved comment and its follow-up.
local function garden_review()
  local plan = dofile("nvim/plugins/forge/tests/support/plan_review_host.lua").start({ lines = { "Beds", "Paths" } })
  plan.annotation = {
    { id = "beds", source = { start_line = 1, end_line = 1, body = "See [File #1] for widths." },
      attachments = { "D:/garden/widths.txt" } },
    { id = "paths", source = { start_line = 2, end_line = 2, body = "Add gravel." } },
    { id = "soil", parent_id = "beds", source = { start_line = 1, end_line = 1, body = "Test the soil." } },
  }
  return plan, plan.open()
end

local function edit_comment(review, id)
  assert(require("forge.views.review.draft_comments").reveal(review.buf, id))
  keymap.invoke("<CR>", { buffer = review.buf })
  local composer = vim.api.nvim_get_current_buf()
  assert(composer ~= review.buf, "Enter did not open the comment composer")
  vim.cmd("stopinsert")
  return composer
end

T["Enter edits a plan comment with its attachments and keeps its place"] = function()
  local plan, review = garden_review()
  local expected = vim.deepcopy(plan.annotation)
  local composer = edit_comment(review, "beds")
  MiniTest.expect.equality(buffer.lines(composer), { "See [File #1] for widths." })
  vim.api.nvim_buf_set_lines(composer, -1, -1, false, { "Leave a margin." })
  keymap.invoke("<C-s>", { buffer = composer })
  wait_until(function() return not vim.api.nvim_buf_is_valid(composer) end, "the edited comment did not save")
  expected[1].source.body = "See [File #1] for widths.\nLeave a margin."
  MiniTest.expect.equality(plan.annotation, expected)

  edit_comment(review, "soil")
  finish_input({ "Test the soil twice." })
  expected[3].source.body = "Test the soil twice."
  MiniTest.expect.equality(plan.annotation, expected)
  assert(buffer.find_row(review.buf, "Test the soil twice."), "the card kept its old text")
  assert(not vim.bo[review.buf].modified, "a saved edit left the review modified")
end

T["a refused plan comment edit stays in the composer and leaves the card unchanged"] = function()
  local notices = notify.capture({ notifications = true })
  local plan, review = garden_review()
  local saved = vim.deepcopy(plan.annotation)
  plan.save_refusal = "This comment was already sent. Add a follow-up instead."
  local composer = edit_comment(review, "paths")
  vim.api.nvim_buf_set_lines(composer, 0, -1, false, { "Add bark." })
  keymap.invoke("<CR>", { buffer = composer })
  wait_until(function() return #notices > 0 end, "the refusal was not reported")
  MiniTest.expect.equality(notices:messages(), { plan.save_refusal })
  MiniTest.expect.equality(buffer.lines(composer), { "Add bark." })
  assert(vim.bo[composer].modifiable, "the refused text cannot be changed")
  MiniTest.expect.equality(plan.annotation, saved)
  assert(buffer.find_row(review.buf, "Add gravel."), "the refused edit changed the card")
end

T["opening a historical review reveals the requested discussion reply"] = function()
  local plan = orchard_review()
  plan.annotation = { { id = "water", kind = "comment",
    source = { start_line = 2, end_line = 2, body = "Keep the hose by the gate." } } }
  plan.plan.historical_revision = 1
  require("forge.views.plan_review").open(plan.plan, { target = { thread_id = "orchard-thread", reply_index = 1 } })
  local review = assert(require("forge.session").harness.plan_review)
  wait_until(function()
    local row = buffer.find_row(review.buf, "Allow room for a cart.")
    return row ~= nil and vim.api.nvim_win_get_cursor(review.win)[1] == row
  end, "the archived review did not reveal the targeted answer")
  require("forge.views.plan_review").open(plan.plan, { target = { annotation_id = "water" } })
  MiniTest.expect.equality(vim.api.nvim_win_get_cursor(review.win)[1],
    buffer.find_row(review.buf, "Keep the hose by the gate."))
  assert(not vim.bo[review.buf].modified, "revealing an archived discussion changed the review")
end

T["walkthrough head supports a local discussion and plan feedback"] = function()
  local plan = dofile("nvim/plugins/forge/tests/support/plan_review_host.lua").start({
    lines = { "fn setup();", "Walkthrough" },
    block_id = { "plan:source:1", "plan:walkthrough:1" },
    walkthrough = { [2] = { heading = "1/1 Setup", body = "Explain setup" } },
  })
  local review = plan.open()
  MiniTest.expect.equality(buffer.find_row(review.buf, "Explain setup"), nil)
  vim.api.nvim_win_set_cursor(review.win, { 2, 0 })
  keymap.invoke("A", { buffer = review.buf })
  assert(buffer.find_row(review.buf, "Explain setup"), "the composer kept its source collapsed")
  local composer = vim.api.nvim_get_current_buf()
  vim.api.nvim_buf_set_lines(composer, 0, -1, false, { "Why this setup?" })
  keymap.invoke("<C-s>", { buffer = composer })
  wait_until(function() return plan.discussion_submission ~= nil end, "walkthrough question did not submit")
  MiniTest.expect.equality(plan.discussion_opening.params.reservation.anchor.walkthrough,
    { version = "saved:1", step = 1 })
  assert(plan.discussion_submission.params.action.message.text:find("Explain setup", 1, true))
  MiniTest.expect.equality(vim.api.nvim_get_current_buf(), review.buf)
  vim.api.nvim_win_set_cursor(review.win, { assert(buffer.find_row(review.buf, "Explain setup")), 0 })
  keymap.invoke("J", { buffer = review.buf })
  keymap.invoke("C", { buffer = review.buf })
  finish_input({ "Clarify the setup." }, "<C-s>")
  MiniTest.expect.equality(#plan.annotation, 1)
  MiniTest.expect.equality(plan.annotation[1].source.thread_context, "Walkthrough\nExplain setup")
end

T["card navigation and native visual selection exclude the frame"] = function()
  require("forge.shared.prompt").setup_controls(require("forge.views.harness.commands").prompt_controls)
  vim.o.columns, vim.o.lines = 72, 28
  vim.api.nvim__inspect_cell(1, 0, 0)
  local host = mock_client.new()
  host:respond(require("forge.rpc").harper_settings, {})
  host:handle("text.initialize", function(request)
    request:reply({ profile = request.spec.params.profile, profile_revision = 1 })
  end)
  host:handle("markdown.preview", function(request)
    local params = request.spec.params
    request:reply({ generation = params.generation,
      block = { id = params.id, text = vim.split(params.source, "\n", { plain = true }), metadata = {} } })
  end)
  vim.api.nvim_set_hl(0, "Normal", { fg = 0xffffff, bg = 0x000000 })
  vim.api.nvim_set_hl(0, "Visual", { bg = 0x123456 })
  local buf, win = vim.api.nvim_get_current_buf(), vim.api.nvim_get_current_win()
  local comments = require("forge.views.review.draft_comments")
  local comment_input = require("forge.shared.comment_input")
  comments.attach(buf, win, {
    { id = "1", source_line = 1, body = "Why café?", replies = {
      { heading = "Thought for 3 seconds", body_lines = { "Because.", "", "Last line." } },
    } },
  }, { markdown = true, source_provider = function() return { { id = "source:1", text = "plan", source_line = 1 } } end })
  MiniTest.finally(function() pcall(comments.detach, buf) end)

  vim.api.nvim_win_set_cursor(win, { 3, 0 })
  local content_column = vim.fn.wincol()
  keymap.feed("j0")
  MiniTest.expect.equality(vim.fn.wincol(), content_column)
  for _, motion in ipairs({ "h", "l", "$", "0" }) do
    keymap.feed(motion)
    MiniTest.expect.equality(vim.fn.wincol(), content_column, { fail_reason = "blank row after " .. motion })
  end
  keymap.feed("vy")
  MiniTest.expect.equality(vim.fn.getreg('"'), "\n")
  keymap.feed("Vy")
  MiniTest.expect.equality(vim.fn.getreg('"', 1, true), { "" })
  keymap.feed("vjy")
  MiniTest.expect.equality(vim.fn.getreg('"', 1, true), { "", "L" })
  vim.api.nvim_win_set_cursor(win, { 3, 4 })
  keymap.feed("jj")
  MiniTest.expect.equality(vim.api.nvim_win_get_cursor(win), { 5, 4 })
  MiniTest.expect.equality(vim.wo[win].virtualedit, "")
  keymap.feed("kv")
  comment_input.open(assert(comments.input_target(buf)), false, function() end)
  MiniTest.expect.equality(vim.api.nvim_buf_get_lines(0, 0, -1, true), { ">", "", "" })
  keymap.feed("<C-c>")
  MiniTest.expect.equality(vim.api.nvim_get_current_win(), win)

  vim.api.nvim_win_set_cursor(win, { 2, 0 })
  keymap.feed("0h")
  MiniTest.expect.equality(vim.api.nvim_win_get_cursor(win), { 2, 0 })
  keymap.feed("Vj")
  vim.cmd("redraw!")
  local position = vim.fn.screenpos(win, 2, 1)
  local function cell(line, column)
    local value = vim.api.nvim__inspect_cell(1, line - 1, column - 1)
    assert(value and value[2], vim.inspect({ position, line, column, value }))
    return value
  end
  local painted = {
    body = cell(position.row, position.curscol)[2].background,
    border = cell(position.row, position.curscol - 2)[2].background == 0x123456,
    padding = cell(position.row, position.curscol + 12)[2].background == 0x123456,
    divider = cell(position.row + 1, position.curscol)[2].background == 0x123456,
  }
  MiniTest.expect.equality(painted, { body = 0x123456, border = false, padding = false, divider = false })
  keymap.feed("y")
  MiniTest.expect.equality(vim.fn.getreg('"', 1, true), { "Why café?", "Because." })
  keymap.feed("0wvey")
  MiniTest.expect.equality(vim.fn.getreg('"'), "café")

  -- A reversed character selection captures exactly its UTF-8 bytes for the popup.
  keymap.feed("evb")
  local harness = {
    session = { id = "review", provider = "mock", model = "mock-model", effort = "high", service_tier = "fast" },
    model_provider = "mock", model_list = { { id = "mock-model", label = "Review model" } }, capability = {},
  }
  comment_input.open(assert(comments.input_target(buf)), true, function() end, harness)
  MiniTest.expect.equality(vim.api.nvim_buf_get_lines(0, 0, -1, true), { "> café", "", "" })
  MiniTest.expect.equality(vim.api.nvim_win_get_cursor(0), { 3, 0 })
  vim.cmd("redraw!")
  local last = vim.fn.screenpos(win, 5, 1)
  local popup = vim.api.nvim_win_get_position(0)
  local footer = vim.api.nvim__inspect_cell(1, last.row, last.curscol - 3)
  MiniTest.expect.equality({ footer[1], popup[1] - last.row, popup[2] - (last.curscol - 3) }, { "╰", 1, 0 })

  local function painted_header()
    vim.cmd("redraw!")
    local origin = vim.fn.screenpos(vim.api.nvim_get_current_win(), 1, 1)
    local row, column = origin.row - 1, origin.col - 1
    local width = vim.api.nvim_win_get_width(0)
    local chunks = {}
    for index = column, column + width + 1 do
      chunks[#chunks + 1] = vim.fn.screenstring(row, index)
    end
    return { line = table.concat(chunks), width = width,
      first_body = vim.fn.screenstring(row + 1, column + 1) }
  end
  local function check_header(header)
    local left, right = "─ Ask ", " 󱐌 Review model high ─"
    local rule = ("─"):rep(header.width - vim.fn.strdisplaywidth(left .. right))
    MiniTest.expect.equality(header.line, "╭" .. left .. rule .. right .. "╮")
  end
  local header = painted_header()
  check_header(header)
  MiniTest.expect.equality(header.first_body, ">")
  vim.o.columns = 52
  local resized = painted_header()
  assert(resized.width < header.width, "review composer did not resize")
  check_header(resized)
  vim.o.columns = 26
  local narrow = painted_header()
  assert(vim.startswith(narrow.line, "╭─ Ask ") and vim.endswith(narrow.line, "… ─╮"), narrow.line)
end

T["plan discussions use source sections and file coordinates in session names"] = function()
  local file = "plan:design:file:fixture"
  local host = dofile("nvim/plugins/forge/tests/support/plan_review_host.lua").start({
    lines = { "Overview detail", "Another detail", "Flow detail", "Modified file", "First change", "Second change" },
    block_id = { "plan:metadata:overview:0", "plan:metadata:overview:1",
      "plan:metadata:flows:0", file, file .. ":hunk:0:row:0", file .. ":hunk:0:row:1" },
    file_path = { [4] = "src/lantern.ts" },
    metadata = {
      [5] = { source_anchor = { owner = "src/lantern.ts", after = { start = 1, ["end"] = 2 } } },
      [6] = { source_anchor = { owner = "src/lantern.ts", after = { start = 2, ["end"] = 3 } } },
    },
  })
  local review = host.open()
  for _, case in ipairs({
    { source = "Overview detail", visual = true, name = "plan@overview:1-2" },
    { source = "Flow detail", name = "plan@flow:3" },
    { source = "Modified file", name = "plan-diff@lantern.ts" },
    { source = "First change", visual = true, name = "plan-diff@lantern.ts:2-3" },
  }) do
    host.discussion_submission = nil
    vim.api.nvim_win_set_cursor(review.win, { assert(buffer.find_row(review.buf, case.source)), 0 })
    if case.visual then vim.cmd("normal! Vj") end
    keymap.invoke("A", { buffer = review.buf, mode = case.visual and "x" or "n" })
    finish_input({ "Why this change?" }, "<C-s>")
    wait_until(function() return host.discussion_submission end, "Plan discussion did not submit")
    MiniTest.expect.equality(host.discussion_opening.params.source_label, case.name)
  end
end

T["a plan diff comment captures the visible sides outside its body"] = function()
  local host = dofile("nvim/plugins/forge/tests/support/plan_review_host.lua").start({
    lines = { "files: File[]", "count: number" },
    metadata = {
      { source_anchor = { owner = "source.ts", before = { start = 323, ["end"] = 324 } } },
      { source_anchor = { owner = "source.ts", after = { start = 195, ["end"] = 196 } } },
    },
  })
  local review = host.open()
  vim.api.nvim_win_set_cursor(review.win, { 2, 0 })
  vim.cmd("normal! Vk")
  keymap.invoke("C", { buffer = review.buf, mode = "x" })
  MiniTest.expect.equality(buffer.lines(vim.api.nvim_get_current_buf()), { "" })
  local location = "source.ts · old line 324, new line 196"
  assert(vim.inspect(vim.api.nvim_win_get_config(0).title):find(location, 1, true))
  finish_input({ "Why count instead?" })
  local captured = require("forge.views.review.draft_comments").capture(review.buf)[1].source
  MiniTest.expect.equality(captured.body, "Why count instead?")
  MiniTest.expect.equality(captured.diff.caption, location)
  MiniTest.expect.equality(captured.diff.excerpt, {
    "File: source.ts (plan revision 1)", "- old:324 | files: File[]", "+ new:196 | count: number",
  })
  MiniTest.expect.equality(review.owner.comment_state.source_label(review.owner.comment_state.annotation_list[1]), location)
end

T["visual S and U prefer selected body rows over their file heading"] = function()
  local a, b, c = "plan:design:file:a", "plan:design:file:b", "plan:design:file:c"
  local host = dofile("nvim/plugins/forge/tests/support/plan_review_host.lua").start({
    lines = { "Unviewed", "A", "A body", "B", "Viewed", "C" },
    block_id = { "plan:section:changes:unviewed", a, a .. ":hunk:1:row:1", b, "plan:section:changes:viewed", c },
    metadata = { [2] = { change_scope = { kind = "file", file = a } },
      [3] = { change_scope = { kind = "line", file = a } }, [4] = { change_scope = { kind = "file", file = b } } },
  })
  local review = host.open()
  vim.api.nvim_win_set_cursor(review.win, { 2, 0 })
  vim.cmd("normal! V2j")
  keymap.invoke("S", { buffer = review.buf, mode = "x" })
  MiniTest.expect.equality(host.actions[1].spec.params.selected_blocks, { a .. ":hunk:1:row:1", b })
  host.complete_move(1, { 1, 5, 2, 3, 4, 6 })
  vim.api.nvim_win_set_cursor(review.win, { 5, 0 })
  vim.cmd("normal! v2k")
  keymap.invoke("U", { buffer = review.buf, mode = "x" })
  MiniTest.expect.equality(host.actions[2].spec.params.selected_blocks, { a .. ":hunk:1:row:1", b })
  MiniTest.expect.equality(#host.actions, 2)
end

T["marking a file viewed keeps the next file in place on screen"] = function()
  local lines = vim.tbl_map(function(row) return ("File %02d"):format(row) end, vim.fn.range(1, 75))
  local ids = vim.tbl_map(function(row) return "plan:design:file:" .. row end, vim.fn.range(1, #lines))
  lines[65], ids[65] = "Viewed Changes", "plan:section:changes:viewed"
  local host = dofile("nvim/plugins/forge/tests/support/plan_review_host.lua").start({ lines = lines, block_id = ids })
  local review = host.open()
  vim.wo[review.win].scrolloff = 0
  vim.fn.winrestview({ lnum = 23, col = 2, topline = 18 })
  keymap.invoke("S", { buffer = review.buf })
  -- The user can scroll while the host is moving the file.
  vim.fn.winrestview({ lnum = 23, topline = 20 })
  local before = vim.fn.winsaveview().topline
  local order = vim.fn.range(1, #lines)
  table.insert(order, 70, table.remove(order, 23))
  host.complete_move(1, order)
  vim.cmd("redraw!")
  MiniTest.expect.equality(vim.api.nvim_get_current_line(), "File 24")
  MiniTest.expect.equality(vim.api.nvim_win_get_cursor(review.win), { 23, 2 })
  MiniTest.expect.equality(vim.fn.winsaveview().topline, before)

  -- If the moved file is the top row, anchoring the viewport to its identity would follow it.
  vim.fn.winrestview({ lnum = 70, topline = 70 })
  keymap.invoke("U", { buffer = review.buf })
  host.complete_move(2, vim.fn.range(1, #lines))
  vim.cmd("redraw!")
  MiniTest.expect.equality(vim.api.nvim_get_current_line(), "File 70")
  MiniTest.expect.equality(vim.fn.winsaveview().topline, 70)
end

T["a walkthrough moving with a file does not take the cursor with it"] = function()
  local a, b = "plan:design:file:a", "plan:design:file:b"
  local host = dofile("nvim/plugins/forge/tests/support/plan_review_host.lua").start({
    lines = { "Unviewed Changes", "A", "Read this declaration", "B", "Next change", "Viewed Changes" },
    block_id = { "plan:section:changes:unviewed", a, "plan:walkthrough:1", b, b .. ":hunk:0", "plan:section:changes:viewed" },
  })
  local review = host.open()
  vim.api.nvim_win_set_cursor(review.win, { 2, 0 })
  keymap.invoke("S", { buffer = review.buf })
  vim.api.nvim_win_set_cursor(review.win, { 3, 2 })
  host.complete_move(1, { 1, 4, 5, 6, 2, 3 })
  MiniTest.expect.equality(vim.api.nvim_win_get_cursor(review.win), { 3, 2 })
  MiniTest.expect.equality(vim.api.nvim_get_current_line(), "Next change")
end

T["Enter opens modified and deleted files from their plan headings"] = function()
  local modified = temp.file("modified.rs", { "pub fn modified() {}" })
  local deleted = temp.file("deleted.rs", { "pub fn deleted() {}" })
  local first, second = "plan:design:file:modified", "plan:design:file:deleted"
  local host = dofile("nvim/plugins/forge/tests/support/plan_review_host.lua").start({
    lines = { "Modified modified.rs", "Deleted deleted.rs" }, block_id = { first, second },
    open_path = { [first] = modified, [second] = deleted },
  })
  local review = host.open()
  for row, path in ipairs({ modified, deleted }) do
    vim.api.nvim_set_current_win(review.win)
    vim.api.nvim_win_set_cursor(review.win, { row, 0 })
    keymap.invoke("<CR>", { buffer = review.buf })
    local destination = vim.api.nvim_get_current_buf()
    MiniTest.expect.equality(vim.fs.normalize(vim.api.nvim_buf_get_name(destination)), vim.fs.normalize(path))
    MiniTest.expect.equality(vim.api.nvim_win_get_cursor(0), { 1, 0 })
    MiniTest.expect.equality(vim.api.nvim_win_get_buf(review.win), review.buf)
    vim.cmd("tabclose")
  end
end

T["a submitted revision reanchors an unsaved comment without shifting focus"] = function()
  local declaration = "pub fn requested_change();"
  local fixture = dofile("nvim/plugins/forge/tests/support/plan_review_host.lua").start({ lines = { declaration } })
  local review = fixture.open()
  vim.api.nvim_win_set_cursor(review.win, { assert(buffer.find_row(review.buf, declaration)), 0 })
  keymap.invoke("C", { buffer = review.buf })
  finish_input({ "Keep this draft across the revision." })
  vim.api.nvim_set_current_tabpage(review.return_tab)
  local previous_window = vim.api.nvim_get_current_win()

  local revision = fixture.revise({ "Overview", "", declaration })
  require("forge.views.plan_review").observe(revision)
  local reopened = require("forge.session").harness.plan_review
  local draft = require("forge.views.review.draft_comments").capture(reopened.buf)[1].source
  MiniTest.expect.equality(vim.api.nvim_get_current_win(), previous_window)
  MiniTest.expect.equality(vim.api.nvim_win_get_buf(review.win), reopened.buf)
  MiniTest.expect.equality({ draft.body, draft.start_line }, { "Keep this draft across the revision.", 3 })
end

T["reference previews survive a redraw and restore the picker departure point"] = function()
  local fixture = dofile("nvim/plugins/forge/tests/support/plan_review_host.lua").start({
    lines = { "Route", "Departure", "Arrival" },
  })
  local review = fixture.open()
  local document = require("forge.rpc").active.document
  fixture.client:defer(document)
  local picker
  local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
  stub(require("forge.views.picker"), "open", function(options) picker = options end)
  keymap.invoke("or", { buffer = review.buf })
  local request = fixture.client:take(document)
  vim.api.nvim_win_set_cursor(review.win, { 2, 1 })
  request:reply({ references = { { id = "stop", path = "route.lua", line = 3, name = "stop",
    owner = "route", text = "stop()", text_highlight = {} } } })
  picker.on_change({ preview_height = 5, option = picker.page_list[1].option_list[1] })
  local preview = fixture.client:take(document)
  vim.bo[review.buf].modifiable = true
  vim.api.nvim_buf_set_text(review.buf, 0, 1, 0, 2, { "o" })
  preview:reply({ jump = { block = "plan:3", position = { row = 0, column = 0 } } })
  MiniTest.expect.equality(vim.api.nvim_win_get_cursor(review.win), { 3, 0 })
  picker.on_close()
  MiniTest.expect.equality(vim.api.nvim_win_get_cursor(review.win), { 2, 1 })
end

T["a delayed plan jump records the cursor position at departure"] = function()
  local fixture = dofile("nvim/plugins/forge/tests/support/plan_review_host.lua").start({
    lines = { "Schedule", "Departures", "Station" },
  })
  local review = fixture.open()
  local document = require("forge.rpc").active.document
  fixture.client:defer(document)
  keymap.invoke(".", { buffer = review.buf })
  local request = fixture.client:take(document)
  vim.api.nvim_win_set_cursor(review.win, { 2, 1 })
  request:reply({ jump = { block = "plan:3", position = { row = 0, column = 0 } } })
  MiniTest.expect.equality(vim.api.nvim_win_get_cursor(review.win), { 3, 0 })
  keymap.feed("<C-o>")
  MiniTest.expect.equality(vim.api.nvim_win_get_cursor(review.win), { 2, 1 })
end

T["workspace definition maps tsx to the native client filetype"] = function()
  local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
  local workspace = temp.directory("garden")
  local path = vim.fs.joinpath(workspace, "flower.tsx")
  local text = "export const flower = <span />"
  vim.fn.writefile({ text }, path, "b")
  local server = { id = 19, root_dir = workspace, config = { filetypes = { "typescriptreact" } } }
  function server:is_stopped() return false end
  function server:supports_method(method) return method == "textDocument/definition" end
  function server:request(_, _, reply)
    vim.schedule(function() reply(nil, nil) end)
    return true, 1
  end
  local attached, done, failure
  stub(vim.lsp, "get_clients", function() return { server } end)
  stub(vim.lsp, "buf_is_attached", function() return false end)
  stub(vim.lsp, "buf_attach_client", function(buf, id)
    attached = { id, vim.bo[buf].filetype }
    return true
  end)
  require("forge.views.plan_review.workspace_definition").request({
    path = path, digest = vim.fn.sha256(text), language = "tsx", line = 1, column = 13,
  }, function() return true end, function(_, err) done, failure = true, err end)
  wait_until(function() return done end, "definition did not finish")
  MiniTest.expect.equality(failure, nil)
  MiniTest.expect.equality(attached, { server.id, "typescriptreact" })
end

T["workspace symbol definition opens the file at the symbol and supports jump back"] = function()
  local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
  local workspace = temp.directory("plan-definition")
  local path = vim.fs.joinpath(workspace, "health.rs")
  vim.fn.writefile({ "/* é */ struct Health;" }, path)
  local server = { name = "fixture", root_dir = workspace, config = {}, offset_encoding = "utf-16" }
  function server:is_stopped() return false end
  function server:supports_method(method) return method == "workspace/symbol" end
  function server:cancel_request() end
  function server:request(_, _, reply)
    vim.schedule(function()
      reply(nil, { { name = "Health", kind = 23, location = { uri = vim.uri_from_fname(path),
        range = { start = { line = 0, character = 15 }, ["end"] = { line = 0, character = 21 } } } } })
    end)
    return true, 1
  end
  stub(vim.lsp, "get_clients", function() return { server } end)

  local fixture = dofile("nvim/plugins/forge/tests/support/plan_review_host.lua").start({
    lines = { "Use Health" },
    workspace_symbol = { name = "Health", workspace = workspace, excluded = {} },
  })
  local review = fixture.open()
  local origin = { assert(buffer.find_row(review.buf, "Use Health")), 4 }
  vim.api.nvim_win_set_cursor(review.win, origin)
  keymap.invoke(".", { buffer = review.buf })
  origin = { origin[1], 1 }
  vim.api.nvim_win_set_cursor(review.win, origin)
  wait_until(function()
    return vim.fs.normalize(vim.api.nvim_buf_get_name(0)) == path
  end, "workspace symbol did not open")
  MiniTest.expect.equality(vim.api.nvim_win_get_cursor(0), { 1, 16 })

  keymap.feed("<C-o>")
  MiniTest.expect.equality(vim.api.nvim_get_current_buf(), review.buf)
  MiniTest.expect.equality(vim.api.nvim_win_get_cursor(0), origin)
end

T["behavior-only signature occupies one display row and keeps baseline comments"] = function()
  local marks = vim.json.decode(table.concat(vim.fn.readfile(
    "nvim/plugins/forge/tests/fixtures/protocol/plan-review-behavior-signature.json"), "\n"))
  local host = dofile("nvim/plugins/forge/tests/support/plan_review_host.lua").start({
    lines = { "Changed file", "pub fn app() -> App;", "pub fn app() -> App;", "Install the plugin.", "" },
    metadata = { [2] = { conceal = marks.baseline }, [3] = { gutter = marks.signature }, [5] = { gutter = marks.signature } },
  })
  host.annotation = { { id = "original", kind = "comment",
    source = { start_line = 2, end_line = 2, body = "Keep this entry point." } } }
  local review = host.open()
  vim.api.nvim_win_set_cursor(review.win, { 1, 0 })
  vim.cmd("redraw!")
  local rows = vim.api.nvim_buf_get_lines(review.buf, 0, -1, false)
  MiniTest.expect.equality(#vim.tbl_filter(function(text) return text:find("pub fn app() -> App;", 1, true) end, rows), 1)
  local proposed = assert(buffer.find_row(review.buf, "pub fn app() -> App;")) - 1
  MiniTest.expect.equality(vim.api.nvim_win_text_height(review.win, {
    start_row = proposed, start_vcol = 0, end_row = proposed,
  }).all, 1)
  MiniTest.expect.equality(review.owner.comment_state.range_list[1].annotation.body, "Keep this entry point.")
  vim.api.nvim_win_call(review.win, function() vim.cmd("normal! j") end)
  MiniTest.expect.equality(vim.api.nvim_win_get_cursor(review.win)[1], review.owner.comment_state.range_list[1].first_row + 1)

  local source_row = proposed + 1
  local gutter = assert(require("forge.gutter").bounds(review.owner.replica, source_row))
  vim.api.nvim_win_set_cursor(review.win, { source_row, 0 })
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = review.buf })
  MiniTest.expect.equality(vim.api.nvim_win_get_cursor(review.win), { source_row, gutter.width })
  keymap.invoke("W", { buffer = review.buf })
  MiniTest.expect.equality(vim.api.nvim_get_mode().mode, "V")
  MiniTest.expect.equality(vim.api.nvim_win_get_cursor(review.win), { source_row, 0 })
  keymap.feed("<Esc>", "nx")
  MiniTest.expect.equality(vim.api.nvim_win_get_cursor(review.win), { source_row, gutter.width })

  local blank_row = assert(buffer.find_row(review.buf, "Install the plugin.")) + 1
  local virtualedit = vim.wo[review.win].virtualedit
  vim.api.nvim_win_set_cursor(review.win, { blank_row, 0 })
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = review.buf })
  MiniTest.expect.equality(vim.api.nvim_win_get_cursor(review.win), { blank_row, gutter.width })
  MiniTest.expect.equality(vim.wo[review.win].virtualedit, virtualedit)
end

T["flow titles fold independently and b browses the flow under the cursor"] = function()
  local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
  stub(require("forge.infra.config").options.text_correction, "enabled", false)
  local plan_review_host = dofile("nvim/plugins/forge/tests/support/plan_review_host.lua")
  local lines = { "Flows", "## First & <flow>", "First description.", "```mermaid", "sequenceDiagram", "A->>B: Start", "```", "",
    "## Second flow", "Second description.", "```mermaid", "flowchart TD", "b --> c", "```", "Next section" }
  local section, metadata = {}, {}
  for index in ipairs(lines) do
    section[index] = index > 1 and index < #lines and "plan:metadata:flows:" .. (index - 2) or "plan:section:" .. index
  end
  for _, pair in ipairs({ { 2, 7 }, { 9, 14 } }) do
    local first, last = unpack(pair)
    metadata[first] = {
      fold = { { id = section[first], start = { row = 0, column = 0 },
        ["end"] = { block = section[last], position = { row = 1, column = 0 } }, closed = true } },
    }
  end
  local fixture = plan_review_host.start({ lines = lines, block_id = section, markdown = true, metadata = metadata })
  local review = fixture.open()
  local function on(text, key)
    vim.api.nvim_win_set_cursor(review.win, { assert(buffer.find_row(review.buf, text)), 0 })
    keymap.invoke(key, { buffer = review.buf })
  end
  local function expect_first_heading(icon)
    vim.cmd.redraw({ bang = true })
    local row = assert(buffer.find_row(review.buf, "First & <flow>"))
    local screen_row = vim.fn.screenpos(review.win, row, 1).row
    local cells = {}
    for column = 1, vim.api.nvim_win_get_width(review.win) do
      cells[#cells + 1] = vim.fn.screenstring(screen_row, column)
    end
    MiniTest.expect.equality(table.concat(cells):find(icon, 1, true) ~= nil, true)
  end

  local opened, rendered = {}, {}
  vim.ui.open = function(uri)
    local path = vim.uri_to_fname(uri)
    opened[#opened + 1] = table.concat(vim.fn.readfile(path), "\n")
    vim.fn.delete(path)
  end
  fixture.client:handle("plan.diagram.render", function(request)
    local params = request.spec.params
    rendered[#rendered + 1] = { source = params.source, inline = params.grid ~= nil }
    local png = "\137PNG\r\n\26\n\0\0\0\13IHDR" .. string.char(0, 0, 0, 64, 0, 0, 0, 32)
    request:reply({ png_base64 = vim.base64.encode(png) })
  end)

  expect_first_heading("▸")
  MiniTest.expect.equality(buffer.find_row(review.buf, "First description."), nil)
  MiniTest.expect.equality(buffer.find_row(review.buf, "Second description."), nil)
  on("First & <flow>", "b")
  wait_until(function() return #opened == 1 end, "b on the folded title did not open the diagram")
  assert(opened[1]:find("<title>First &amp; &lt;flow&gt;</title>", 1, true))
  assert(opened[1]:find("data:image/png;base64,", 1, true))
  assert(opened[1]:find("Actual size", 1, true))

  on("First & <flow>", "<Tab>")
  expect_first_heading("▾")
  assert(buffer.find_row(review.buf, "First description."), "opening the first flow hid its description")
  MiniTest.expect.equality(buffer.find_row(review.buf, "Second description."), nil)
  on("First & <flow>", "<Tab>")
  expect_first_heading("▸")
  local first = assert(buffer.find_row(review.buf, "First & <flow>"))
  local second = assert(buffer.find_row(review.buf, "Second flow"))
  MiniTest.expect.equality(second, first + 2)
  MiniTest.expect.equality(buffer.line(review.buf, first + 1), "")
  local first_screen = vim.fn.screenpos(review.win, first, 1).row
  local second_screen = vim.fn.screenpos(review.win, second, 1).row
  assert(first_screen > 0, "first flow heading is offscreen")
  MiniTest.expect.equality(second_screen, first_screen + 2)
  vim.api.nvim_win_set_cursor(review.win, { first, 0 })
  vim.cmd.normal({ args = { "v2j$" }, bang = true })
  MiniTest.expect.equality(vim.api.nvim_get_mode().mode, "v")
  expect_first_heading("▸")
  vim.cmd.normal({ args = { "\27" }, bang = true })
  on("Second flow", "<Tab>")
  MiniTest.expect.equality(buffer.find_row(review.buf, "First description."), nil)
  on("First & <flow>", "<Tab>")
  on("First description.", "b")
  on("A->>B: Start", "b")
  MiniTest.expect.equality(#opened, 3)
  on("Second description.", "b")
  wait_until(function() return #opened == 4 end, "b inside the second flow did not open its diagram")
  assert(opened[4]:find("<title>Second flow</title>", 1, true))
  MiniTest.expect.equality(rendered, {
    { source = "sequenceDiagram\nA->>B: Start", inline = false },
    { source = "flowchart TD\nb --> c", inline = false },
  })
  on("Next section", "b")
  MiniTest.expect.equality(#opened, 4)

  local terminal = require("forge.render.terminal_image")
  local placed
  stub(vim.api, "nvim_ui_send", function(bytes)
    if bytes:find("\027_Ga=p,", 1, true) then placed = bytes end
  end)
  terminal.probe = function(callback) callback(true) end
  terminal.measure = function(callback) callback(8, 16) end
  vim.api.nvim_win_set_cursor(review.win, { 1, 0 })
  vim.api.nvim_exec_autocmds("UIEnter", { group = "ForgePlanDiagrams" .. review.buf })
  wait_until(function() return placed ~= nil end, "the cell-sized diagram did not reach the terminal")
  MiniTest.expect.equality(rendered[3], { source = "sequenceDiagram\nA->>B: Start", inline = true })
  MiniTest.expect.equality(placed:find(",c=8,r=2,", 1, true) ~= nil, true)
  local body = assert(buffer.find_row(review.buf, "sequenceDiagram"))
  vim.api.nvim_win_set_cursor(review.win, { body, 0 })
  vim.cmd.redraw({ bang = true })
  local screen_row = vim.fn.screenpos(review.win, body, 1).row
  local cells = {}
  for column = 1, vim.api.nvim_win_get_width(review.win) do
    cells[column] = vim.fn.screenstring(screen_row, column)
  end
  MiniTest.expect.equality(table.concat(cells):find("sequenceDiagram", 1, true), nil)
  on("sequenceDiagram", "b")
  MiniTest.expect.equality(#opened, 5)
  assert(opened[5]:find("<title>First &amp; &lt;flow&gt;</title>", 1, true))
end

T["closing a diagram view cancels its outstanding render and ignores the result"] = function()
  local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
  local host = mock_client.new()
  host:defer("plan.diagram.render")
  host:defer("plan.diagram.cancel")
  stub(require("forge.client"), "cancel_before_send", function() return "sent" end)
  local opened = false
  stub(require("forge.views.plan_review.flow_browser"), "open", function() opened = true end)
  local view = require("forge.views.plan_review.diagrams").attach(vim.api.nvim_get_current_buf())
  MiniTest.finally(function() pcall(view.close) end)
  local heading = "plan:metadata:flows:0"
  view.update({
    { block = heading, text = "## Sort parcels" },
    { block = "plan:metadata:flows:1", text = "```mermaid" },
    { block = "plan:metadata:flows:2", text = "flowchart TD\nParcel --> Shelf" },
    { block = "plan:metadata:flows:3", text = "```" },
  }, { source_record_list = {} })
  view.open(heading)
  local pending = host:take("plan.diagram.render")
  view.close()
  local cancellation = host:take("plan.diagram.cancel")
  MiniTest.expect.equality(cancellation.spec.params, { id = pending.spec.params.id })
  cancellation:reply({})
  local png = "\137PNG\r\n\26\n\0\0\0\13IHDR" .. string.char(0, 0, 0, 8, 0, 0, 0, 16)
  pending:reply({ png_base64 = vim.base64.encode(png) })
  local settled = false
  vim.schedule(function() settled = true end)
  wait_until(function() return settled end, "Diagram reply did not settle")
  MiniTest.expect.equality(opened, false)
end

T["acceptance questions wait for the Harness tab"] = function()
  local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
  local plan_host = dofile("nvim/plugins/forge/tests/support/plan_review_host.lua").start({
    lines = { "pub fn requested_change();" }, use_live_harness = true,
  })
  local state = require("forge.session").harness
  local picker = require("forge.views.picker")
  local elicitation = { plan_id = plan_host.plan.id, elicitation = {
    revision = 1, answer_revision = 0, current_index = 0, answer = {},
    question_set = { id = "execution", questions = { {
      id = "approval_mode", header = "Tool approval", question = "Which mode?",
      options = { { label = "Allow" }, { label = "Deny" }, { label = "Ask" } },
    } } },
  } }
  plan_host.client:respond("session.active.state.get", {
    session = state.session, status = { kind = "awaiting_input" }, active_elicitation = elicitation,
  })
  plan_host.client:respond("session.active.input.get", { revision = 0, messages = {}, suspended = false })
  stub(require("forge.views.harness.winbar"), "render", function() end)
  stub(require("forge.views.harness.pane_lock"), "attach", function() end)
  state.transcript_buf = vim.api.nvim_get_current_buf()
  vim.cmd("belowright split")
  state.composer_win, state.composer_buf = vim.api.nvim_get_current_win(), buffer.scratch()
  vim.api.nvim_win_set_buf(state.composer_win, state.composer_buf)
  require("forge.views.harness.session_sync").attach(require("forge.session").harness, require("forge.views.harness.commands").bind)
  local review = plan_host.open()
  keymap.invoke("oY", { buffer = review.buf })
  keymap.invoke("<CR>", { buffer = vim.api.nvim_get_current_buf(), mode = "i" })
  wait_until(function() return plan_host.requests[1] end, "Plan decision did not submit")

  plan_host.client:publish("question", elicitation, state.session.id)
  local reconciled = false
  vim.schedule(function() reconciled = true end)
  wait_until(function() return reconciled end, "Question presentation did not settle")
  MiniTest.expect.equality(picker.is_open("plan_question"), false)
  MiniTest.expect.equality(vim.api.nvim_get_current_win(), review.win)

  plan_host.complete_request(1)
  wait_until(function() return picker.is_open("plan_question") end, "Tool approval picker did not open after acceptance")
  MiniTest.expect.equality(vim.api.nvim_get_current_tabpage(), review.return_tab)
  MiniTest.expect.equality(vim.api.nvim_tabpage_is_valid(review.tab), false)
end

local function deferred_catalog()
  local host = plan_client()
  local native = buffer.scratch(nil, { name = temp.file("catalog-review.md") })
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(window, native)
  local file, code = "plan:design:file:catalog", "catalog:statement"
  local next_file, next_code = "plan:design:file:index", "index:statement"
  local function heading(id, title, last, closed)
    return { id = id, text = { title }, metadata = { fold = {
      { id = id, start = { row = 0, column = 0 }, ["end"] = { block = last, position = { row = 1, column = 0 } },
        closed = closed },
    } } }
  end
  local open
  host:handle(require("forge.rpc").active.document, function(request)
    local params = request.spec.params
    if params.operation == "plan_open" then
      open = request
    elseif params.operation == "plan_body" then
      local first = params.file == file
      assert(first or params.file == next_file)
      local active_file, active_code = first and file or next_file, first and code or next_code
      local deferred = active_file .. ":hunk:deferred"
      local index = first and 1 or 3
      local line = first and ("    café " .. string.rep("title ", 18) .. "index") or "    barcode"
      local function span(capture, priority, first, last)
        return { capture = capture, priority = priority,
          range = { start = { row = 0, column = first }, ["end"] = { row = 0, column = last } } }
      end
      local metadata = { target = { { id = active_code .. ":target",
        range = { start = { row = 0, column = 0 }, ["end"] = { row = 1, column = 0 } } } },
        gutter = { { placement = "inline", priority = 100, position = { row = 0, column = 0 },
          chunk = {
            { text = "  7 ", capture = "ForgeAddLineNr" },
            { text = "+", capture = "ForgeAddLineNr" },
            { text = " ", capture = "ForgeAddLineNr" },
          } } },
        decoration = { { capture = "ForgeAddBg", priority = 100,
          range = { start = { row = 0, column = 0 }, ["end"] = { row = 1, column = 0 } } } },
        visible_decoration = {
          span("@property.json", 100, 4, 4 + #"café"),
          span("ForgeInlineAddBg", 200, 4, 4 + #"café"),
        } }
      request:reply({ patch = { document = params.document, base = first and 1 or 2, next = first and 2 or 3,
        base_rows = 4, next_rows = 4, base_blocks = 4, next_blocks = 4,
        text_edit = { { start_row = index, removed_rows = 1, text = { line } } },
        block_edit = { { start_block = index, removed_blocks = 1, inserted = { active_code } } },
        metadata_edit = { { block = active_file, row_count = 1,
          metadata = heading(active_file, "", active_code, false).metadata },
          { block = active_code, row_count = 1, metadata = metadata } }, removed_block = { deferred },
      }, source_edit = { upsert = { { id = active_code .. ":0", source_line = first and 7 or 14 } },
        remove = { deferred .. ":0" } } })
    else
      assert(params.operation == "plan_view" or params.operation == "plan_close", params.operation)
      request:reply({})
    end
  end)
  local owner = require("forge.views.plan_review.document").attach({
    session_id = "catalog", buffer = native, window = window, notice = error,
    plan = { id = "catalog", review_digest = "catalog" },
  }, function(value, problem) assert(value, problem) end)
  MiniTest.finally(function() pcall(owner.close) end)
  local blocks, rows = {}, {}
  for index, id in ipairs({ file, next_file }) do
    local deferred = id .. ":hunk:deferred"
    local title = index == 1 and "Modified catalog.rs" or "Modified index.rs"
    blocks[#blocks + 1] = heading(id, title, deferred, true)
    blocks[#blocks + 1] = { id = deferred, text = { "" }, metadata = {} }
    rows[#rows + 1] = { block = id, text = title, position = { row = 0, column = 0 }, source_line = index == 1 and 1 or 8 }
    rows[#rows + 1] = { block = deferred, text = "", position = { row = 0, column = 0 }, source_line = 0 }
  end
  open:reply({ version = 1, annotation = {}, saved_source_digest = "catalog", source_row = rows,
    snapshot = { document = owner.document, revision = 1, block = blocks },
  })
  assert(owner.ready)
  assert(owner.replica.block[file] ~= owner.replica.block_view.source.block[file])
  assert(owner.replica.node_action(file, true))
  return owner, file, code, next_file
end

T["deferred diff rows are complete before the first resize"] = function()
  vim.o.columns, vim.o.lines = 55, 24
  local owner = deferred_catalog()
  vim.api.nvim_set_hl(0, "@property.json", { fg = 0xFFAA88 })
  vim.api.nvim_set_hl(0, "ForgeInlineAddBg", { bg = 0x005800 })
  local function colors()
    vim.cmd("redraw!")
    local row = assert(buffer.find_row(owner.replica.buffer, "café"))
    local raw = buffer.line(owner.replica.buffer, row)
    local column = assert(raw:find("café", 1, true))
    MiniTest.expect.equality(column, 11)
    local point = vim.fn.screenpos(owner.view.window, row, column)
    local cell = vim.api.nvim__inspect_cell(1, point.row - 1, point.col - 1)
    assert(vim.api.nvim_win_text_height(owner.view.window, { start_row = row - 1, end_row = row - 1 }).all > 1)
    MiniTest.expect.equality(vim.fn.screenstring(point.row + 1, point.col - 6), "+")
    return { cell[1], cell[2].foreground, cell[2].background }
  end
  local expected = { "c", 0xFFAA88, 0x005800 }
  MiniTest.expect.equality(colors(), expected)
  vim.o.columns = 69
  MiniTest.expect.equality(colors(), expected)
end

T["a second body response preserves source coordinates"] = function()
  local owner, file, code, next_file = deferred_catalog()
  local replica = owner.replica
  local buffer_module = require("forge.buffer")
  local first_row = assert(buffer.find_row(replica.buffer, "café"))
  vim.api.nvim_win_set_cursor(owner.view.window, { first_row, 10 })
  owner.action("comment", function() end)
  finish_input({ "Check this title" })
  assert(buffer_module.set_expansion(replica, file, false))
  assert(buffer_module.set_expansion(replica, file, true))
  assert(replica.node_action(next_file, true))
  assert(buffer.find_row(replica.buffer, "barcode"))
  local row = assert(buffer.find_row(replica.buffer, "café"))
  vim.api.nvim_win_set_cursor(owner.view.window, { row, 10 })
  keymap.feed("V")
  local selected = require("forge.document_selection").selection_lines(replica)
  keymap.feed("<Esc>", "nx")
  MiniTest.expect.equality(selected, replica.block[code].text)
  local drafts = require("forge.views.review.draft_comments").capture(replica.buffer)
  MiniTest.expect.equality({ drafts[1].source.start_line, drafts[1].source.body }, { 7, "Check this title" })
end

return T
