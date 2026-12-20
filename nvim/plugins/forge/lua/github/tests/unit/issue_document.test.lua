-- Unit tests for `github.issue_document` (issue_document.lua).
local MiniTest = require("mini.test")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local wait_until = dofile("nvim/plugins/forge/tests/support/wait.lua")
local buffer = dofile("nvim/plugins/forge/tests/support/buffer.lua")
local keymap = dofile("nvim/plugins/forge/tests/support/keymap.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

-- Record host requests other than the description renderer's styling, which these cases leave unanswered.
local function record_requests()
  return dofile("nvim/plugins/forge/tests/support/mock_client.lua").record({
    unrecorded = { ["markdown.source_style"] = true },
  })
end

T["description_preview_uses_authored_draft"] = function()
  local adapter = require("github.issue_document")
  local requests = record_requests()
  local source = "**before**"
  local author_window = vim.api.nvim_get_current_win()
  local capture
  adapter._set_runner_for_test(function(_, params, reply)
    if params.operation == "open" then
      reply({ snapshot = { document = params.document, revision = 0, block = {
        { id = "region:body", text = { source }, metadata = { target = {}, decoration = {}, editable_region = {
          { id = "body", revision = 0, sequence = 0,
            range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = #source } } },
        } } },
      } } })
    elseif params.operation == "save" then
      capture = params.capture
    elseif params.operation == "close" then
      reply({ collected = true })
    else
      reply()
    end
  end)
  local state = adapter.open({ repository = { hostname = "github.com", owner = "a", name = "b" },
    number = 7, on_error = error })
  wait_until(function() return state.shown end, "the issue did not open")
  eq(adapter.preview(state), true)
  local preview = assert(state.preview)
  local first = requests[1]
  eq(first.spec.params.source, source)
  local function reply(request, row)
    local params = request.spec.params
    request.callback({ generation = params.generation, block = {
      id = params.id, text = { row }, metadata = {},
    } })
  end
  vim.api.nvim_set_current_win(author_window)
  local author = state.replica.buffer
  local newer = "**after** [guide](https://example.org)"
  vim.bo[author].modifiable = true
  vim.api.nvim_buf_set_text(author, 0, 0, 0, #source, { newer })
  vim.api.nvim_exec_autocmds("TextChanged", { buffer = author })
  local current = requests[#requests]
  eq(current.spec.params.source, newer)
  reply(current, "after guide")
  reply(first, "before")
  eq(buffer.line(preview.buffer, 1), "after guide")
  eq(buffer.line(author, 1), newer)
  eq(adapter.save(state), true)
  eq(capture[1].text, newer)
end

T["embedded_code_ranges_follow_issue_body_edits"] = function()
  local adapter = require("github.issue_document")
  local requests = record_requests()
  local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
  local rows = { "```lua", "π.", "```" }
  local transport, completion
  stub(vim.lsp, "start", function(config)
    transport = config.cmd()
    return 1
  end)
  stub(vim.lsp, "get_client_by_id", function() return nil end)
  stub(vim.lsp, "get_clients", function(options)
    if vim.bo[options.bufnr].filetype ~= "lua" then return {} end
    return { {
      offset_encoding = "utf-16",
      request = function(_, method, params, callback)
        eq(method, "textDocument/completion")
        eq(params.position, { line = 1, character = 2 })
        completion = callback
        return true
      end,
    } }
  end)
  adapter._set_runner_for_test(function(_, params, callback)
    if params.operation == "open" then
      callback({ snapshot = { document = params.document, revision = 0, block = {
        { id = "region:body", text = rows, metadata = { target = {}, decoration = {}, editable_region = {
          { id = "body", revision = 0, sequence = 0,
            range = { start = { row = 0, column = 0 }, ["end"] = { row = 2, column = 3 } } },
        } } },
      } } })
    elseif params.operation == "close" then
      callback({ collected = true })
    else
      callback()
    end
  end)
  local state = adapter.open({ repository = { hostname = "github.com", owner = "a", name = "b" },
    number = 7, on_error = error })
  MiniTest.finally(function()
    if state.code_owner then pcall(require("forge.embedded_markdown").close, state.code_owner) end
  end)
  wait_until(function() return #requests == 1 end, "the opening fence was not requested")
  local function reply(index, language)
    local params = requests[index].spec.params
    local start = #("```" .. language .. "\n")
    local position = { row = 1, column = 0 }
    requests[index].callback({ generation = params.generation, block = { id = params.id,
      text = { language, rows[2] }, metadata = { markdown_segment = { {
        display = { start = position, ["end"] = { row = 1, column = #rows[2] } },
        source = { start = start, ["end"] = start + #rows[2] },
      } } } }, code = { { language = language, row = { { position = position, text = rows[2] } } } } })
  end
  reply(1, "lua")
  local owner = state.code_owner
  local mirror = assert(owner.document.lua).buffer
  eq(buffer.line(mirror, 2), rows[2])
  local namespace = vim.api.nvim_create_namespace("FakeIssueDiagnostics")
  vim.diagnostic.set(namespace, mirror, { { lnum = 1, col = 0, end_col = 2, message = "test" } })
  eq(vim.diagnostic.get(state.replica.buffer)[1].lnum, 1)
  local received
  transport.request("textDocument/completion", { position = { line = 1, character = #rows[2] } },
    function(_, result) received = result or false end)
  wait_until(function() return completion ~= nil end, "completion did not reach the fence's language client")
  vim.bo[state.replica.buffer].modifiable = true
  vim.api.nvim_buf_set_text(state.replica.buffer, 0, 3, 0, 6, { "python" })
  vim.api.nvim_exec_autocmds("TextChanged", { buffer = state.replica.buffer })
  wait_until(function() return #requests == 2 end, "the changed fence was not requested")
  completion(nil, { { label = "Old" } })
  eq(received, false)
  reply(2, "python")
  eq(owner.document.lua, nil)
  eq(buffer.line(assert(owner.document.python).buffer, 2), rows[2])
  eq(vim.diagnostic.get(state.replica.buffer), {})
end

T["issue_document"] = function()
  record_requests()
  local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
  stub(require("github.issue_index"), "after_save", function() end)
  local adapter = require("github.issue_document")
  local editable = require("forge.editable")
  local pending, closed, saves, resolves, views, errors = {}, {}, 0, {}, {}, {}
  local revision, text = 0, "initial"
  local opening, captured
  local browse_input, browsed_url
  vim.ui.open = function(url) browsed_url = url end
  local function metadata(value, accepted)
    return { target = {}, decoration = {}, visible_decoration = {}, fold = {}, gutter = {},
      editable_region = { { id = "body", revision = accepted, sequence = 100,
        range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = #value } } } } }
  end
  adapter._set_runner_for_test(function(method, params, callback)
    eq(method, "github.issue.document")
    if params.operation == "open" then
      captured = vim.deepcopy(params)
      local result = { snapshot = { document = params.document, revision = revision,
        block = { { id = "body", text = { text }, metadata = metadata(text, revision) } } },
        fields = { { region = "body", revision = revision, sequence = 100 } } }
      if params.number == 8 then opening = function() callback(result) end else callback(result) end
    elseif params.operation == "edit" then error("typing must not send an edit request")
    elseif params.operation == "act" then
      browse_input = params.input
      local effect = vim.deepcopy(params.input)
      effect.id, effect.kind, effect.url = "issue-browse-test", "browser", "https://enterprise.example/owner/other/issues/7"
      callback(effect)
    elseif params.operation == "save" then
      saves = saves + 1
      pending[#pending + 1] = { capture = vim.deepcopy(params.capture), document = params.document, callback = callback }
    elseif params.operation == "snapshot" then
      callback({ snapshot = { document = params.document, revision = revision,
        block = { { id = "body", text = { text }, metadata = metadata(text, revision) } } },
        fields = { { region = "body", revision = revision, sequence = 100 } } })
    elseif params.operation == "resolve" then
      resolves[#resolves + 1] = vim.deepcopy(params)
      callback({ fields = {}, recovery = { capture = { operation_id = params.operation_id },
        state = { phase = "user_closed_unknown" } }, fresh_required = true })
    elseif params.operation == "refresh" then callback({ fields = {}, fresh_required = false })
    elseif params.operation == "view" then views[#views + 1] = vim.deepcopy(params) callback(vim.NIL)
    elseif params.operation == "close_view" then callback(vim.NIL)
    elseif params.operation == "close" then closed[#closed + 1] = params.document callback({ collected = true })
    else error("unexpected operation " .. params.operation) end
  end)
  local options = { repository = { hostname = "enterprise.example", owner = "owner", name = "other" },
    number = 7, on_error = function(message) errors[#errors + 1] = message end }
  vim.wo[0].number = true
  vim.o.columns = 48
  vim.wo[0].statuscolumn = "%l %=%s"
  vim.wo[0].winbar = "origin"
  local state = adapter.open(options)
  options.repository.name = "changed"
  wait_until(function() return state.shown end, "native issue was not shown")
  assert(vim.bo[state.replica.buffer].modifiable, "issue field remained read-only on entry")
  assert(vim.startswith(vim.api.nvim_buf_get_name(state.replica.buffer), "Issue://"),
    "issue buffer lacks a name for native write commands")
  assert(captured.repository.name == "other" and captured.repository.hostname == "enterprise.example")
  assert(captured.database:gsub("\\", "/"):find("enterprise.example/repos/owner/other/issues/issues.sqlite", 1, true))
  eq(vim.b[state.replica.buffer].github_user_completion, true, { fail_reason = "native issue did not enable assignee completion" })
  eq(vim.b[state.replica.buffer].github_repo, "owner/other", { fail_reason = "native issue completion lost repository identity" })
  eq(vim.bo[state.replica.buffer].filetype, "ForgeGithubIssue", { fail_reason = "native issue lost the issue filetype" })
  assert(vim.wo[0].wrap and vim.wo[0].linebreak and vim.wo[0].breakindent, "native issue lost wrapped display options")
  assert(vim.wo[0].number and vim.wo[0].statuscolumn == "%l %=%s", "native issue lost inherited editor columns")
  assert(vim.wo[0].winbar:find("Issue #7", 1, true) and not vim.wo[0].winbar:find("? help", 1, true),
    "removing local help should leave room for the issue title")
  assert(vim.wo[0].winbar:find("<C-s> sync", 1, true) and vim.wo[0].winbar:find("q close", 1, true),
    "native issue command bar omitted its save and close actions")
  eq(keymap.get("<C-s>", { mode = "i" }).desc, "Save issue", { fail_reason = "native issue lost insert save" })
  eq(keymap.get("<CR>", { mode = "i" }).expr, 1, { fail_reason = "native issue lost scalar newline guard" })
  local help = keymap.find("?")
  assert(not help or help.buffer == 0, "issue shadows global Keyhelp")
  wait_until(function() return #views >= 1 end, "native issue did not register its input view")
  eq(keymap.get("R").desc, "Refresh GitHub document")
  eq(keymap.get("<leader>R").desc, "Resolve save recovery")
  local selected
  stub(require("github.pr_worktree"), "scan_issues", function(directory, items, done)
    done({}, { [items[1].url] = directory })
  end)
  stub(require("github.issue_actions"), "open", function(directory, item, alive)
    selected = { directory, item.url, alive() }
  end)
  keymap.invoke("<leader>o")
  eq(selected, { state.directory, "https://enterprise.example/owner/other/issues/7", true })
  keymap.invoke("b")
  wait_until(function() return browsed_url ~= nil end, "issue browse did not open a URL")
  assert(browse_input.action == "browse" and not browse_input.target, "issue browse required a row target")
  eq(browsed_url, "https://enterprise.example/owner/other/issues/7")
  vim.cmd("vsplit")
  local split_window = vim.api.nvim_get_current_win()
  wait_until(function() return state.view[split_window] ~= nil and #views >= 2 end, "native issue did not register the split view")
  assert(vim.wo[split_window].wrap and vim.wo[split_window].linebreak and vim.wo[split_window].breakindent,
    "native issue did not apply display options to the split view")
  vim.api.nvim_win_close(split_window, true)
  state.recovery = { capture = { operation_id = "uncertain-save" }, state = { phase = "outcome_unknown" } }
  assert(adapter.resolve(state, { resolution = "close_unknown" }), "issue recovery did not submit an explicit decision")
  assert(#resolves == 1 and resolves[1].operation_id == "uncertain-save")
  eq(resolves[1].resolution.resolution, "close_unknown", { fail_reason = "issue recovery changed the selected decision" })
  wait_until(function() return state.fresh_required == true end, "closed unknown outcome did not require a fresh observation")
  assert(adapter.save(state) == false and saves == 0, "fresh-source gate replayed an uncertain save")
  assert(adapter.refresh(state), "issue refresh did not start after CloseUnknown")
  wait_until(function() return state.fresh_required == false end, "fresh issue observation did not clear the save gate")
  local function type_text(value)
    vim.bo[state.replica.buffer].modifiable = true
    local previous = buffer.line(state.replica.buffer, 1)
    vim.api.nvim_buf_set_text(state.replica.buffer, 0, 0, 0, #previous, { value })
    editable.capture(state.replica.editable, "body")
    assert(#editable.capture_draft(state.replica.editable) > 0, "native typing must remain locally captured")
  end
  local function confirm(index)
    local selected = assert(pending[index])
    local edit = assert(selected.capture[1])
    text, revision = edit.text, revision + 1
    selected.callback({ fields = { { region = "body", revision = revision, sequence = edit.sequence } } })
  end
  vim.cmd("normal! gg0c$captured")
  assert(buffer.line(state.replica.buffer, 1) == "captured",
    "normal issue editing required a forced modifiable option")
  eq(#pending, 0, { fail_reason = "native typing sent an edit request" })
  vim.cmd("write")
  assert(pending[1].capture[1].sequence > 100, "restored draft reused an earlier edit sequence")
  eq(pending[1].capture[1].text, "captured")
  type_text("newer\r")
  adapter.save(state)
  assert(buffer.line(state.replica.buffer, 1) == "newer\r",
    "issue save changed raw carriage return text")
  eq(saves, 1)
  type_text("unsaved after second save")
  confirm(1)
  wait_until(function() return #pending == 2 end, "queued issue save was not submitted after the first confirmation")
  eq(pending[2].capture[1].text, "newer\r", { fail_reason = "queued issue save recaptured newer typing" })
  eq(pending[2].capture[1].base, 1, { fail_reason = "queued capture did not use the accepted revision" })
  confirm(2)
  wait_until(function() return not state.saving end, "second issue save did not settle")
  eq(buffer.line(state.replica.buffer, 1), "unsaved after second save")
  assert(vim.bo[state.replica.buffer].modified, "save cleared newer typing")
  adapter.close(state)
  assert(#closed == 0 and state.active)
  assert(state.hidden and vim.api.nvim_get_current_buf() == state.origin, "close did not hide the unsaved issue")
  local reopened = adapter.open({ repository = state.repository, number = 7, on_error = error })
  assert(reopened == state and vim.api.nvim_get_current_buf() == state.replica.buffer, "reopening discarded the native draft")
  adapter.save(state)
  confirm(3)
  wait_until(function() return not state.saving and not vim.bo[state.replica.buffer].modified end, "confirmed issue save did not leave the buffer clean")
  adapter.close(state)
  wait_until(function() return not state.active end, "closing a saved issue did not release it")
  assert(closed[1] == state.document)
  eq(vim.wo[0].winbar, "origin", { fail_reason = "native issue close did not restore the invoking winbar" })
  eq(vim.wo[0].statuscolumn, "%l %=%s", { fail_reason = "native issue close did not restore the status column" })
  local late = adapter.open({ repository = options.repository, number = 8, on_error = error })
  adapter.close(late)
  opening()
  wait_until(function() return not late.active end, "closing a still-opening issue did not release it")
  assert(closed[2] == late.document and not late.replica)
  local is_current = true
  local stale = adapter.open({ repository = options.repository, number = 8,
    is_current = function() return is_current end, on_error = error })
  is_current = false
  opening()
  wait_until(function() return not stale.active end, "stale issue open did not release it")
  assert(closed[3] == stale.document and not stale.replica)
  assert(#errors == 2 and errors[1]:find("closed without confirmation", 1, true)
    and errors[2]:find("fresh remote observation", 1, true), table.concat(errors, "\n"))
  adapter._set_runner_for_test(nil)
end

T["issue_rebind"] = function()
  record_requests()
  local adapter = require("github.issue_document")
  local editable = require("forge.editable")
  local pending, closed, saves, resolves, views, errors = {}, {}, 0, {}, {}, {}
  local revision, text = 0, "initial"
  local opening, captured
  local browse_input, browsed_url
  vim.ui.open = function(url) browsed_url = url end
  local function metadata(value, accepted)
    return { target = {}, decoration = {}, visible_decoration = {}, fold = {}, gutter = {},
      editable_region = { { id = "body", revision = accepted, sequence = 100,
        range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = #value } } } } }
  end
  adapter._set_runner_for_test(function(method, params, callback)
    eq(method, "github.issue.document")
    if params.operation == "open" then
      captured = vim.deepcopy(params)
      local result = { snapshot = { document = params.document, revision = revision,
        block = { { id = "body", text = { text }, metadata = metadata(text, revision) } } },
        fields = { { region = "body", revision = revision, sequence = 100 } } }
      if params.number == 8 then opening = function() callback(result) end else callback(result) end
    elseif params.operation == "edit" then error("typing must not send an edit request")
    elseif params.operation == "act" then
      browse_input = params.input
      local effect = vim.deepcopy(params.input)
      effect.id, effect.kind, effect.url = "issue-browse-test", "browser", "https://enterprise.example/owner/other/issues/7"
      callback(effect)
    elseif params.operation == "save" then
      saves = saves + 1
      pending[#pending + 1] = { capture = vim.deepcopy(params.capture), document = params.document, callback = callback }
    elseif params.operation == "snapshot" then
      callback({ snapshot = { document = params.document, revision = revision,
        block = { { id = "body", text = { text }, metadata = metadata(text, revision) } } },
        fields = { { region = "body", revision = revision, sequence = 100 } } })
    elseif params.operation == "resolve" then
      resolves[#resolves + 1] = vim.deepcopy(params)
      callback({ fields = {}, recovery = { capture = { operation_id = params.operation_id },
        state = { phase = "user_closed_unknown" } }, fresh_required = true })
    elseif params.operation == "refresh" then callback({ fields = {}, fresh_required = false })
    elseif params.operation == "view" then views[#views + 1] = vim.deepcopy(params) callback(vim.NIL)
    elseif params.operation == "close_view" then callback(vim.NIL)
    elseif params.operation == "close" then closed[#closed + 1] = params.document callback({ collected = true })
    else error("unexpected operation " .. params.operation) end
  end)
  local options = { repository = { hostname = "enterprise.example", owner = "owner", name = "other" },
    number = 7, on_error = function(message) errors[#errors + 1] = message end }
  vim.wo[0].number = true
  vim.o.columns = 120
  vim.wo[0].statuscolumn = "%l %=%s"
  vim.wo[0].winbar = "origin"
  local state = adapter.open(options)
  options.repository.name = "changed"
  wait_until(function() return state.shown end, "native issue was not shown")

  local client = require("forge.client")
  local original_generation = client.host_get_generation
  local generation = original_generation()
  client.host_get_generation = function() return generation end
  vim.bo[state.replica.buffer].modifiable = true
  vim.api.nvim_buf_set_text(state.replica.buffer, 0, 0, 0, 7, { "retained draft" })
  adapter.save(state)
  eq(#pending, 1)
  vim.api.nvim_buf_set_text(state.replica.buffer, 0, 0, 0, 14, { "newer retained draft" })
  adapter.save(state)
  local accepted = state.replica.editable.region.body.revision
  generation = generation + 1
  pending[1].callback({ fields = {}, outcome = "confirmed" })
  wait_until(function() return not state.saving end, "retained issue save did not settle after the host changed")
  assert(state.replica.editable.region.body.revision == accepted)
  eq(editable.capture_draft(state.replica.editable)[1].text, "newer retained draft")
  eq(buffer.line(state.replica.buffer, 1), "newer retained draft")
  assert(errors[#errors]:find("host changed", 1, true))
  client.host_get_generation = original_generation

  state.fields = { { region = "body", baseline = "initial", revision = 0 } }
  local original_document, original_buffer = state.document, state.replica.buffer
  local original_origin = state.origin
  adapter._set_runner_for_test(function(_, params, callback)
    if params.operation == "open" then
      opening = function()
        callback({ snapshot = { document = params.document, revision = 0, block = {
          { id = "body", text = { "initial" }, metadata = metadata("initial", 0) },
        } }, fields = { { region = "body", baseline = "initial", revision = 0 } } })
      end
    elseif params.operation == "view" then callback(vim.NIL)
    else error("rebind sent unexpected operation " .. params.operation) end
  end)
  local recovered
  assert(adapter.rebind(state, function(value, failure) assert(not failure, failure) recovered = value end))
  eq(buffer.line(original_buffer, 1), "newer retained draft")
  vim.api.nvim_buf_set_text(original_buffer, 0, 0, 0, 20, { "latest rebind typing", "λ\r", "" })
  opening()
  wait_until(function() return recovered ~= nil end, "issue rebind did not recover")
  assert(state.document ~= original_document and state.replica.buffer == original_buffer)
  assert(state.origin == original_origin, "recovery replaced the original return buffer")
  assert(state.active and not state.hidden and state.view[state.window], "recovery did not attach the retained view")
  eq(editable.capture_draft(state.replica.editable)[1].text, "latest rebind typing\nλ\r\n")
  eq(state.save_pending[1].text, "newer retained draft")
  assert(state.save_pending[1].document == state.document)
  assert(state.save_pending[1].sequence < editable.capture_draft(state.replica.editable)[1].sequence)
  assert(vim.bo[original_buffer].modified, "rebind cleared retained dirty text")

  local retained_text = buffer.lines(original_buffer)
  local retained_document = state.document
  adapter._set_runner_for_test(function(_, params, callback)
    if params.operation == "close" then
      closed[#closed + 1] = params.document
      callback({ collected = true })
      return
    end
    eq(params.operation, "open")
    callback({ snapshot = { document = params.document, revision = 0, block = {
      { id = "body", text = { "remote changed" }, metadata = metadata("remote changed", 0) },
    } }, fields = { { region = "body", baseline = "remote changed", revision = 0 } } })
  end)
  local conflict
  assert(adapter.rebind(state, function(value, failure) assert(not value) conflict = failure end))
  wait_until(function() return conflict ~= nil end, "rebind against a changed remote did not report a conflict")
  assert(state.document == retained_document)
  assert(#closed == 1 and closed[1] ~= retained_document, "rejected replacement document leaked")
  eq(buffer.lines(original_buffer), retained_text)
  assert(vim.bo[original_buffer].modified)

  state.save_pending = { { document = state.document, region = "missing", base = 0, sequence = 200, text = "queued" } }
  state.fields[#state.fields + 1] = { region = "missing", baseline = "queued baseline", revision = 0 }
  local before_close_count = #closed
  adapter._set_runner_for_test(function(_, params, callback)
    if params.operation == "close" then
      closed[#closed + 1] = params.document
      callback({ collected = true })
      return
    end
    eq(params.operation, "open")
    callback({ snapshot = { document = params.document, revision = 0, block = {
      { id = "body", text = { "initial" }, metadata = metadata("initial", 0) },
    } }, fields = { { region = "body", baseline = "initial", revision = 0 } } })
  end)
  conflict = nil
  assert(adapter.rebind(state, function(value, failure) assert(not value) conflict = failure end))
  wait_until(function() return conflict ~= nil end, "rebind with a missing queued field did not report a conflict")
  assert(conflict:find("missing", 1, true), "recovery did not validate the queued-only field")
  assert(#closed == before_close_count + 1)
  assert(state.document == retained_document and state.save_pending[1].text == "queued")
  eq(buffer.lines(original_buffer), retained_text)
end

--- An opened issue attaches rendered Markdown to its `body` region with cursor
--- reveal, opens its window with `conceallevel=2` and an empty `concealcursor`,
--- and releases the attachment on rebind and close.
T["issue_description_renders_markdown_with_cursor_reveal"] = function()
  vim.o.columns = 120
  local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
  local markdown = require("forge.description_markdown")
  local attached, detached = {}, {}
  stub(markdown, "attach", function(options)
    local handle = { options = options, active = true }
    attached[#attached + 1] = handle
    return handle
  end)
  stub(markdown, "detach", function(handle) if handle then detached[#detached + 1] = handle end end)
  stub(markdown, "refresh", function() end)
  local adapter = require("github.issue_document")
  local source = "## Heading"
  local function snapshot(document)
    return { snapshot = { document = document, revision = 0, block = {
      { id = "region:body", text = { source }, metadata = { target = {}, decoration = {}, editable_region = {
        { id = "body", revision = 0, sequence = 0,
          range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = #source } } },
      } } },
    } }, fields = { { region = "body", baseline = source, revision = 0 } } }
  end
  adapter._set_runner_for_test(function(_, params, reply)
    if params.operation == "open" then reply(snapshot(params.document))
    elseif params.operation == "close" then reply({ collected = true })
    else reply(vim.NIL) end
  end)
  MiniTest.finally(function() adapter._set_runner_for_test(nil) end)
  local state = adapter.open({ repository = { hostname = "github.com", owner = "a", name = "b" },
    number = 7, on_error = error })
  wait_until(function() return state.shown end, "the issue did not open")
  assert(vim.startswith(vim.wo[state.window].winbar, "Issue #7%="), "issue winbar did not show the issue title")
  eq(#attached, 1)
  local options = attached[1].options
  eq({ options.buffer, options.region, options.reveal_cursor, options.editable },
    { state.replica.buffer, "body", true, state.replica.editable })
  eq(options.id, state.document .. ":description")
  eq({ vim.wo[state.window].conceallevel, vim.wo[state.window].concealcursor }, { 2, "" })

  local recovered
  assert(adapter.rebind(state, function(value, failure) assert(not failure, failure) recovered = value end))
  wait_until(function() return recovered ~= nil end, "issue rebind did not recover")
  eq(#attached, 2)
  eq(detached[#detached], attached[1])
  eq(attached[2].options.editable, state.replica.editable)

  -- A dirty issue hides on close and keeps its renderer; a clean one is released.
  vim.bo[state.replica.buffer].modified = false
  adapter.close(state)
  wait_until(function() return detached[#detached] == attached[2] end, "closing did not release the renderer")
end

return T
