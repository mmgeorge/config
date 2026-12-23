local MiniTest = require("mini.test")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local wait_until = dofile("nvim/plugins/forge/tests/support/wait.lua")
local buffer = dofile("nvim/plugins/forge/tests/support/buffer.lua")
local keymap = dofile("nvim/plugins/forge/tests/support/keymap.lua")
local notify = dofile("nvim/plugins/forge/tests/support/notify.lua")
local status_fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
local mock_client = dofile("nvim/plugins/forge/tests/support/mock_client.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["diff refresh keeps a surviving cursor on its screen row when context wraps"] = function()
  local replica = require("forge.buffer")
  local owner = replica.open("garden-comparison", { preserve_screen_row = true })
  MiniTest.finally(function() pcall(replica.close, owner) end)
  vim.api.nvim_set_current_buf(owner.buffer)
  local window = vim.api.nvim_get_current_win()
  vim.wo[window].wrap, vim.wo[window].linebreak, vim.wo[window].scrolloff = true, false, 0
  local metadata = { target = {}, decoration = {}, editable_region = {} }
  local function refresh(revision, context)
    eq(replica.apply_snapshot(owner, { document = owner.document, revision = revision, block = {
      { id = "garden-context", text = { "Garden", context }, metadata = metadata },
      { id = "garden-edit", text = { "+ Plant thyme", "Water herbs" }, metadata = metadata },
    } }).kind, "Applied")
  end
  refresh(1, "Prepare the bed")
  vim.cmd("normal! ggzt")
  vim.api.nvim_win_set_cursor(0, { 3, 2 })
  vim.cmd("normal! v2l")
  MiniTest.finally(function() vim.cmd("normal! \27") end)
  vim.cmd("redraw")
  local screen_row = vim.fn.winline()

  refresh(2, string.rep("x", vim.api.nvim_win_get_width(0) + 1))
  vim.cmd("redraw")
  eq({ vim.fn.mode(), vim.fn.line("v"), vim.fn.col("v") }, { "v", 3, 3 })
  eq(vim.api.nvim_win_get_cursor(0), { 3, 4 })
  eq(vim.fn.winline(), screen_row)
end

T["replaying_a_row_append_preserves_cursor_and_extmark"] = function()
  local rpc = require("forge.rpc")
  local source = require("forge.source_document")
  local state
  MiniTest.finally(function() if state then pcall(source.close, state) end end)
  local host = mock_client.new()
  local metadata = { target = {}, decoration = {}, editable_region = {} }
  host:handle(rpc.repository_source_document, function(request)
    local params = request.spec.params
    if params.operation == "open" then
      request:reply({ title = "HEAD", object = "HEAD", more = true, snapshot = {
        document = params.document, revision = 0,
        block = { { id = "source", text = { "λ" }, metadata = metadata } },
      } })
    elseif params.operation ~= "demand" then
      assert(params.operation == "close" or params.operation == "close_view", params.operation)
      request:reply({})
    end
  end)
  state = source.open({ workspace = vim.fn.getcwd(), path = "append.txt", revision = "HEAD" })
  local pending = host:take(rpc.repository_source_document)
  local bufnr = vim.api.nvim_get_current_buf()
  eq(buffer.lines(bufnr), { "λ" })
  vim.api.nvim_win_set_cursor(0, { 1, 0 })
  local namespace = vim.api.nvim_create_namespace("forge-test-row-append")
  local mark = vim.api.nvim_buf_set_extmark(bufnr, namespace, 0, 0, { right_gravity = true })
  pending:reply({ more = false, patch = {
    document = pending.spec.params.input.document, base = 0, next = 1, base_rows = 1, next_rows = 2,
    base_blocks = 1, next_blocks = 1, removed_block = {}, block_edit = {},
    text_edit = mock_client.recording("buffer-row-append.json"),
    metadata_edit = { { block = "source", row_count = 2, metadata = metadata } },
  } })
  wait_until(function() return buffer.line(bufnr, 2) == "next" end, "recorded row append did not render")
  eq(buffer.lines(bufnr), { "λ🦀", "next" })
  eq(vim.api.nvim_win_get_cursor(0), { 1, 0 })
  eq(vim.api.nvim_buf_get_extmark_by_id(bufnr, namespace, mark, {}), { 0, 0 })
end

T["saved edit opens the closest position in an unsaved buffer"] = function()
  local rpc = require("forge.rpc")
  local source = require("forge.source_document")
  local host = mock_client.new()
  local initial = mock_client.recording("saved-diff-controls.json").initial
  local block = initial.snapshot.block[1]
  block.text = { "--- a/old.txt", "+++ b/file.txt", "@@ -8,3 +7,3 @@", "-blue", "+\tgreen  ", " }", " tail" }
  block.metadata = { target = {}, decoration = {}, editable_region = {},
    source_lines = mock_client.recording("saved-diff-lines.json") }
  initial.snapshot.block, initial.more = { block }, false
  host:handle(rpc.active.document, function(request)
    initial.snapshot.document = request.spec.params.document
    request:reply(initial)
  end)
  host:handle(rpc.repository_source_document, function(request) request:reply({}) end)
  local directory = vim.fn.tempname()
  vim.fn.mkdir(directory)
  local path = vim.fs.joinpath(directory, "file.txt")
  local state, destination
  MiniTest.finally(function()
    if destination then pcall(vim.api.nvim_buf_delete, destination, { force = true }) end
    if state then pcall(source.close, state) end
    pcall(vim.fn.delete, directory, "rf")
  end)
  vim.fn.writefile({ "unrelated", "", "", "", "", "", "\tgreen  ", "}", "changed" }, path)
  state = source.open_harness_diff({ session_id = "jump-fixture", source_workspace = directory, input = {} })
  wait_until(function() return vim.api.nvim_get_current_buf() == state.replica.buffer end, "saved diff did not open")
  vim.api.nvim_win_set_cursor(0, { 5, 3 })
  keymap.feed("<CR>")
  destination = vim.api.nvim_get_current_buf()
  eq(vim.api.nvim_buf_get_name(destination), vim.fn.fnamemodify(path, ":p"))
  eq(vim.api.nvim_win_get_cursor(0), { 7, 2 })
  vim.api.nvim_buf_set_lines(destination, 1, -1, true, { "λ" })
  keymap.feed(",")
  eq(vim.api.nvim_get_current_buf(), state.replica.buffer)
  eq(vim.api.nvim_win_get_cursor(0), { 5, 3 })
  vim.api.nvim_win_set_cursor(0, { 6, 1 })
  keymap.feed(".")
  eq(vim.api.nvim_get_current_buf(), destination)
  eq(vim.api.nvim_win_get_cursor(0), { 2, 0 })
  eq(vim.bo[destination].modified, true)
end

T["inline edit warns for a missing file and opens a changed deletion at the recorded position"] = function()
  local replica = require("forge.buffer")
  local actions = require("forge.shared.diff_jump")
  local owner = replica.open("inline-edit", { source_projected = true })
  local directory = vim.fn.tempname()
  vim.fn.mkdir(directory)
  local path = vim.fs.joinpath(directory, "old.txt")
  MiniTest.finally(function()
    pcall(replica.close, owner)
    pcall(vim.fn.delete, directory, "rf")
  end)
  vim.api.nvim_set_current_buf(owner.buffer)
  local metadata = { target = {}, decoration = {}, editable_region = {},
    source_lines = mock_client.recording("saved-diff-lines.json") }
  eq(replica.apply_snapshot(owner, { document = owner.document, revision = 1, block = {
    { id = "inline", text = { "file", "hunk", "", "     blue", "     \tgreen  ", "     }", "     tail" }, metadata = metadata },
  } }).kind, "Applied")
  vim.api.nvim_win_set_cursor(0, { 1, 0 })
  eq(actions.open_diff_line(owner, directory), false)
  local notices = notify.capture({ notifications = true })
  vim.api.nvim_win_set_cursor(0, { 4, 7 })
  eq(actions.open_diff_line(owner, directory), true)
  eq(vim.api.nvim_get_current_buf(), owner.buffer)
  eq(#notices, 1)
  vim.fn.writefile({ "", "", "", "", "", "", "", "other", "blue" }, path)
  eq(actions.open_diff_line(owner, directory), true)
  local target = vim.api.nvim_get_current_buf()
  MiniTest.finally(function() pcall(vim.api.nvim_buf_delete, target, { force = true }) end)
  eq(vim.api.nvim_buf_get_name(target), vim.fn.fnamemodify(path, ":p"))
  eq(vim.api.nvim_win_get_cursor(0), { 8, 2 })
end

T["saved diff opens a captured gap through the revisioned source document"] = function()
  local rpc = require("forge.rpc")
  local source = require("forge.source_document")
  local host = mock_client.new()
  local initial = mock_client.recording("saved-diff-controls.json").initial
  local gap = mock_client.recording("timeline-gap.json")
  local block = initial.snapshot.block[1]
  block.text = { "" }
  block.metadata.gaps = { gap }
  block.metadata.gutter = { { position = { row = 0, column = 0 }, placement = "inline", priority = 100,
    chunk = { { text = "↑ ", capture = "ForgeDiffGapArrow" }, { text = "22", capture = "ForgeDiffGapCount" } } } }
  host:handle(rpc.active.document, function(request)
    initial.snapshot.document = request.spec.params.document
    request:reply(initial)
  end)
  host:handle(rpc.repository_source_document, function(request)
    if request.spec.params.operation ~= "demand" then request:reply({}) end
  end)
  local state = source.open_harness_diff({ session_id = "gap-fixture", input = {} })
  MiniTest.finally(function() pcall(source.close, state) end)
  wait_until(function() return vim.api.nvim_get_current_buf() == state.replica.buffer end, "saved diff did not open")
  keymap.feed("<CR>")
  local request = host:take(rpc.repository_source_document)
  local input = request.spec.params.input
  eq({ input.action, input.block, input.revision, input.position }, {
    "source_gap:up:22:timeline:gap", block.id, initial.snapshot.revision, { row = 0, column = 0 } })
  request:reply({ more = false, patch = vim.NIL })
end

T["saved_diff_controls_preserve_each_split_cursor_during_delivery"] = function()
  vim.o.columns = 160
  local rpc = require("forge.rpc")
  local source = require("forge.source_document")
  local state
  MiniTest.finally(function() if state then pcall(source.close, state) end end)
  local host = mock_client.new()
  local fixtures = mock_client.recording("saved-diff-controls.json")
  local controls, notices = 0, notify.capture()
  host:handle(rpc.active.document, function(request)
    eq(request.spec.params.operation, "open_diff")
    fixtures.initial.snapshot.document = request.spec.params.document
    request:reply(fixtures.initial)
  end)
  host:handle(rpc.repository_source_document, function(request)
    local operation = request.spec.params.operation
    if operation == "demand" then
      controls = controls + 1
    else
      assert(operation == "close" or operation == "close_view", operation)
      request:reply({})
    end
  end)
  state = source.open_harness_diff({ session_id = "saved-fixture", input = {} })
  local bufnr = state.replica.buffer
  wait_until(function() return vim.api.nvim_get_current_buf() == bufnr end, "saved diff did not open")
  local first = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_cursor(first, { 3, 0 })
  vim.cmd("split")
  local second = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_cursor(second, { 4, 0 })

  local revision = fixtures.initial.snapshot.revision
  for index, key in ipairs({ "<leader>x", "<leader>v", "<leader>x", "<leader>v" }) do
    keymap.invoke(key)
    local control, transition = host:take(rpc.repository_source_document), fixtures.transition[index]
    local input = control.spec.params.input
    eq(input.action, transition.action)
    eq(input.revision, revision)
    if index == 1 then
      keymap.invoke("<leader>v")
      keymap.invoke("<leader>v")
      vim.api.nvim_win_set_cursor(second, { 5, 0 })
    end
    local delivery = transition.delivery
    if delivery.patch ~= vim.NIL then delivery.patch.document = input.document end
    control:reply(delivery)
    wait_until(function() return not state.pending end, "saved diff control did not settle")
    revision = transition.expected.revision
    eq(state.diff_view, delivery.diff_view)
    eq(vim.api.nvim_get_current_win(), second)
    eq(vim.api.nvim_get_current_line(), "+after();")
    eq(buffer.line(bufnr, vim.api.nvim_win_get_cursor(first)[1]), "@@ -20 +20 @@")
  end
  eq(controls, 4)
  eq(buffer.lines(bufnr), { "--- a/source.rs", "+++ b/source.rs", "@@ -20 +20 @@", "-before();", "+after();" })
  notices:assert_none()
end

T["document_host_generation"] = function()
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  host:respond(rpc.editor_preferences, {})
  local notices = notify.capture()
  host:handle(rpc.repository_status_document, function(request)
    local params = request.spec.params
    if params.operation == "open" then
      request:reply(status_fixture.snapshot(params.document, { revision = 1 }))
    elseif params.operation == "close_view" then
      request:reply(nil)
    elseif params.operation ~= "refresh" then
      assert(params.operation == "stash_list" or params.operation == "close" or params.operation == "demand",
        params.operation)
      request:reply({})
    end
  end)
  host:handle(rpc.repository_source_document, function(request)
    local params = request.spec.params
    eq(params.operation, "open")
    local snapshot = { document = params.document, revision = 1, block = {
      { id = "source", text = { "captured source" }, metadata = { target = {}, decoration = {}, editable_region = {} } },
    } }
    request:reply({ title = "HEAD", object = "HEAD", revision = "HEAD", snapshot = snapshot, more = false })
  end)
  local status = require("forge.views.status")
  local source = require("forge.source_document")
  local parent = status.open({ workspace = vim.fn.getcwd() })
  wait_until(function() return parent.replica.status == "Applied" and not parent.request_active end,
    "status document did not apply its first snapshot")
  local child = source.open({ workspace = vim.fn.getcwd(), path = "history.txt", revision = "HEAD" })
  wait_until(function() return vim.api.nvim_get_current_buf() == child.replica.buffer end,
    "source document did not become the current buffer")
  host:disconnect()
  local before = #host.requests
  source.close(child)
  wait_until(function() return vim.api.nvim_get_current_buf() == parent.replica.buffer end,
    "closing the source did not redisplay the status document")
  local settled = false
  vim.schedule(function() settled = true end)
  wait_until(function() return settled end, "source close did not settle")
  assert(#host.requests == before, "source close or status redisplay contacted a dead host")
  notices:assert_none()
  host:reconnect()
  status.demand(parent)
  status.refresh(parent)
  wait_until(function() return #notices > 0 end, "stale status refresh did not report the replaced host")
  assert(notices[#notices].message:find("refresh or reopen", 1, true))
  assert(#host.requests == before, "stale status request reached the replacement host")
  local notice_count = #notices
  status.action(parent, "open")
  assert(#notices == notice_count + 1 and notices[#notices].message:find("refresh or reopen", 1, true))
  status.close(parent)
  wait_until(function() return not parent.request_active end, "closing the stale status did not settle")
  local replacement = status.open({ workspace = vim.fn.getcwd() })
  wait_until(function() return replacement.replica.status == "Applied" and not replacement.request_active end,
    "replacement status document did not apply its snapshot")
  assert(replacement.host_generation == 2)
  status.refresh(replacement)
  local delayed = host:take(rpc.repository_status_document)
  eq(delayed.spec.params.operation, "refresh")
  -- Deliver the old transport's reply after the generation changes.
  host.generation = 3
  delayed:reply({ document = replacement.document, base = 1, next = 2 })
  wait_until(function() return not replacement.request_active end, "old-generation refresh response did not settle")
  assert(replacement.replica.revision == 1, "old-generation response modified the replica")
  status.close(replacement)
  wait_until(function() return not replacement.request_active end, "closing the replacement status did not settle")
  local late_source = source.open({ workspace = vim.fn.getcwd(), path = "late.txt", revision = "HEAD" })
  host.generation = 4
  wait_until(function() return not late_source.active end, "late source open did not settle after host collection")
  assert(late_source.replica.status == "Closed", "late source open remained usable after host collection")
  assert(not vim.iter(host.subscribers):any(function(subscription) return subscription.callback ~= nil end),
    "closed status retained its document subscription")
end

local function diff_selection(overlay, header, omitted)
  vim.o.columns, vim.o.lines = 64, 16
  vim.api.nvim__inspect_cell(1, 0, 0)
  local replica = require("forge.buffer")
  local owner = replica.open("diff-selection")
  local commands = require("forge.document_commands")
  local selection = commands.attach_selection(owner, { normalize = not overlay })
  MiniTest.finally(function()
    pcall(keymap.feed, "<Esc>")
    pcall(selection.close)
    pcall(replica.close, owner)
  end)
  vim.api.nvim_set_current_buf(owner.buffer)
  vim.wo.number, vim.wo.signcolumn, vim.wo.foldcolumn = false, "no", "0"
  vim.wo.virtualedit = ""
  vim.api.nvim_set_hl(0, "Normal", { fg = 0xffffff, bg = 0x000000 })
  vim.api.nvim_set_hl(0, "Visual", { bg = 0x123456 })
  vim.api.nvim_set_hl(0, "ForgeContextLineNr", { fg = 0x777777 })
  vim.api.nvim_set_hl(0, "ForgeHunkHeader", { fg = 0xaaaaaa })
  local lines = { "alpha", "", header or "@@ -1,2 +1,2 @@", "@@ source" }
  local metadata = { target = {}, editable_region = {}, gutter = {}, decoration = {
    { capture = "ForgeHunkHeader", priority = 100,
      range = { start = { row = 2, column = 0 }, ["end"] = { row = 2, column = #lines[3] } } },
  } }
  if omitted then
    lines[3], lines[4] = "    ...", "..."
    metadata.decoration = {}
    metadata.visible_decoration = { { capture = "ForgeHunkBoundary", priority = 100,
      range = { start = { row = 2, column = 0 }, ["end"] = { row = 2, column = #lines[3] } } } }
  end
  for _, row in ipairs(omitted and { 0, 1, 2, 3 } or { 0, 1, 3 }) do
    metadata.gutter[#metadata.gutter + 1] = { placement = overlay and "overlay" or "inline",
      priority = 100, position = { row = row, column = overlay and 2 or 0 },
      chunk = { { text = "  1   ", capture = "ForgeContextLineNr" } } }
    if overlay then lines[row + 1] = string.rep(" ", 8) .. lines[row + 1] end
  end
  eq(replica.apply_snapshot(owner, { document = owner.document, revision = 1, block = {
    { id = "source", text = lines, metadata = metadata },
  } }).kind, "Applied")
  local function move(keys)
    keymap.feed(keys)
    vim.api.nvim_exec_autocmds("CursorMoved", { buffer = owner.buffer })
    vim.cmd("redraw!")
  end
  move("gg0")
  return owner, selection, move
end

local function selected(row, column)
  return vim.api.nvim__inspect_cell(1, row - 1, column - 1)[2].background == 0x123456
end

local function gap_document(keys)
  vim.o.columns, vim.o.lines = 90, 24
  vim.api.nvim__inspect_cell(1, 0, 0)
  require("forge.infra.highlights").setup()
  local replica = require("forge.buffer")
  local owner = replica.open("diff-gaps")
  local commands, requests, ordinary = nil, {}, {}
  MiniTest.finally(function()
    pcall(keymap.feed, "<Esc>")
    if commands then pcall(commands.close) end
    pcall(replica.close, owner)
  end)
  vim.api.nvim_set_current_buf(owner.buffer)
  vim.wo.number, vim.wo.signcolumn, vim.wo.foldcolumn = false, "no", "0"
  local source = mock_client.recording("buffer-diff-gaps.json")
  local revision = 0
  local function publish()
    revision = revision + 1
    eq(replica.apply_snapshot(owner, { document = owner.document, revision = revision, block = { source } }).kind, "Applied")
  end
  publish()
  commands = require("forge.document_commands").attach(owner, {
    view = "diff", winbar = false, keymaps = keys,
    handler = {
      open = function() ordinary[#ordinary + 1] = "open" end,
      toggle = function() ordinary[#ordinary + 1] = "toggle" end,
    },
    expand_gap = function(request, block, done)
      requests[#requests + 1] = { request = request, block = block.id, done = done }
    end,
  })
  return owner, source, requests, ordinary, publish
end

T["gap keys prefer opposite edges and preserve other open bindings"] = function()
  local _, _, requests, ordinary = gap_document({ open = { "<CR>", ".", "o" } })
  for index, expected in ipairs({ { "up", "up" }, { "down", "up" }, { "down", "down" } }) do
    vim.api.nvim_win_set_cursor(0, { index * 2 + 1, 0 })
    for key, binding in ipairs({ "<CR>", "<Tab>" }) do
      keymap.feed(binding)
      local sent = requests[(index - 1) * 2 + key]
      eq({ sent.block, sent.request.remaining, sent.request.direction }, { "source", 19, expected[key] })
      sent.done(false)
    end

  end
  keymap.feed("o.gg<CR><Tab>")
  eq(ordinary, { "open", "open", "open", "toggle" })
end

T["semantic import toggle shows original rows without adding a heading"] = function()
  local buffer = require("forge.buffer")
  local owner = buffer.open("semantic-imports")
  vim.api.nvim_set_current_buf(owner.buffer)
  local commands = require("forge.document_commands").attach(owner, {
    view = "diff", winbar = false, handler = { toggle_presentation = function() end },
  })
  MiniTest.finally(function() pcall(commands.close) pcall(buffer.close, owner) end)
  local function row(id, text, import)
    return { id = id, text = { text }, metadata = { import_row = import, target = {}, decoration = {}, editable_region = {} } }
  end
  local blocks = { row("a", "import A", true), row("method", "method()") }
  local function publish(revision)
    eq(buffer.apply_snapshot(owner, { document = owner.document, revision = revision, block = blocks }).kind, "Applied")
  end
  publish(1)
  eq(vim.api.nvim_buf_get_lines(owner.buffer, 0, -1, false), { "method()" })
  keymap.invoke("<leader>i")
  blocks[3] = row("b", "import B", true)
  publish(2)
  eq(vim.api.nvim_buf_get_lines(owner.buffer, 0, -1, false), { "import A", "method()", "import B" })
  keymap.invoke("<leader>i")
  eq(vim.api.nvim_buf_get_lines(owner.buffer, 0, -1, false), { "method()" })
end

T["semantic separators follow surviving declarations across combined filters"] = function()
  local buffer = require("forge.buffer")
  local owner = buffer.open("semantic-spacing")
  vim.api.nvim_set_current_buf(owner.buffer)
  local commands = require("forge.document_commands").attach(owner, { view = "diff", winbar = false })
  MiniTest.finally(function() pcall(commands.close) pcall(buffer.close, owner) end)
  local blocks, range = {}, { start = 1, ["end"] = 2 }
  local function append(id, text, meta)
    blocks[#blocks + 1] = { id = id, text = { text }, metadata = vim.tbl_extend("force",
      { target = {}, decoration = {}, editable_region = {} }, meta or {}) }
  end
  for _, name in ipairs({ "removed", "added", "modified", "deleted" }) do
    local anchor = { owner = "file", before = name ~= "added" and range or nil,
      after = (name == "added" or name == "modified") and range or nil }
    append(name .. ":blank:omission", "…")
    append(name .. ":blank", "", { source_anchor = anchor })
    append(name, name, { source_anchor = anchor, section = { { id = name, open = false, more = false, revision = 0 } },
      fold = { { id = name, closed = true, start = { row = 0, column = 0 },
        ["end"] = { block = name .. ":end", position = { row = 1, column = 0 } } } } })
    append(name .. ":end", "", { content_node = name })
  end
  eq(buffer.apply_snapshot(owner, { document = owner.document, revision = 1, block = blocks }).kind, "Applied")
  for _, step in ipairs({ { "r", { "added", "", "modified" } }, { "a", { "modified" } },
    { "a", { "added", "", "modified" } }, { "m", { "added" } } }) do
    keymap.invoke("<leader>" .. step[1])
    eq(vim.api.nvim_buf_get_lines(owner.buffer, 0, -1, false), step[2])
  end
end

T["diff filters independently toggle marked rows, source comments and types"] = function()
  local buffer = require("forge.buffer")
  local owner = buffer.open("diff-filters")
  vim.api.nvim_set_current_buf(owner.buffer)
  vim.keymap.set("n", "<leader>tn", function() error("unexpected test runner mapping") end)
  MiniTest.finally(function() pcall(vim.keymap.del, "n", "<leader>tn") end)
  local commands = require("forge.document_commands").attach(owner, {
    view = "diff", winbar = false,
  })
  MiniTest.finally(function() pcall(commands.close) pcall(buffer.close, owner) end)
  local blocks = {}
  for i, sample in ipairs({ { "+", "ForgeAddLineNr", "addition" }, { "-", "ForgeDeleteLineNr", "removal" },
    { "~", "ForgeModifyLineNr", "edited" }, { "+", "ForgeAddLineNr", "// note" }, { "+", "ForgeAddLineNr", "type T = number" } }) do
    blocks[i] = { id = "row:" .. i, text = { sample[3] }, metadata = { target = {}, decoration = {}, editable_region = {},
      type_row = i == 5, gutter = { { position = { row = 0, column = 0 }, priority = 100, chunk = { { text = sample[1], capture = sample[2] } } } },
      visible_decoration = i == 4 and { { capture = "@comment.typescript", priority = 100,
        range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = 7 } } } } or {} } }
  end

  T["semantic filters keep enclosing class for a matching method"] = function()
    local buffer = require("forge.buffer")
    local owner = buffer.open("semantic-filters")
    vim.api.nvim_set_current_buf(owner.buffer)
    local commands = require("forge.document_commands").attach(owner, {
      view = "diff", winbar = false, handler = { toggle_presentation = function() end },
    })
    MiniTest.finally(function() pcall(commands.close) pcall(buffer.close, owner) end)
    local function decl(id, last, before, after)
      local range = { start = 0, ["end"] = 1 }
      return { id = id, text = { id }, metadata = { target = {}, decoration = {}, editable_region = {},
        source_anchor = { owner = "source", before = before and range or nil, after = after and range or nil },
        section = { { id = id, open = true, more = false, revision = 0 } },
        fold = { { id = id, start = { row = 0, column = 0 }, ["end"] = { block = last, position = { row = 1, column = 0 } }, closed = false } } } }
    end
    local blocks = { decl("Class", "edited", true, true), decl("added", "added", false, true),
      decl("removed", "removed", true, false), decl("edited", "edited", true, true) }
    eq(buffer.apply_snapshot(owner, { document = owner.document, revision = 1, block = blocks }).kind, "Applied")
    keymap.invoke("<leader>a")
    keymap.invoke("<leader>r")
    eq(vim.api.nvim_buf_get_lines(owner.buffer, 0, -1, false), { "Class", "edited" })
    keymap.invoke("<leader>a")
    keymap.invoke("<leader>m")
    eq(vim.api.nvim_buf_get_lines(owner.buffer, 0, -1, false), { "Class", "added" })
  end
  eq(buffer.apply_snapshot(owner, { document = owner.document, revision = 1, block = blocks }).kind, "Applied")
  for _, key in ipairs({ "a", "r" }) do keymap.invoke("<leader>" .. key) end
  local function lines() return vim.api.nvim_buf_get_lines(owner.buffer, 0, -1, false) end
  eq(lines(), { "edited" })
  for _, key in ipairs({ "m", "a", "c" }) do keymap.invoke("<leader>" .. key) end
  keymap.feed("<leader>t")
  eq(lines(), { "addition" })
  keymap.invoke("<leader>c")
  eq(lines(), { "addition", "// note" })
end

T["hiding comments before switching to Semantic keeps the fold on its signature"] = function()
  local buffer = require("forge.buffer")
  local owner = buffer.open("filtered-heading")
  vim.api.nvim_set_current_buf(owner.buffer)
  local doc = { id = "method", text = { "/** doc */", "method()" }, metadata = {
    target = {}, decoration = {}, editable_region = {}, visible_decoration = { { capture = "@comment.typescript",
      priority = 100, range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = 10 } } } },
    gutter = { { position = { row = 0, column = 0 }, priority = 100, chunk = { { text = "+", capture = "ForgeAddLineNr" } } } },
  } }
  local function publish(revision)
    local import = { id = "import", text = { "import A" }, metadata = { target = {}, decoration = {},
      editable_region = {}, import_row = revision == 2 } }
    local result = buffer.apply_snapshot(owner, { document = owner.document, revision = revision, block = { import, doc } })
    eq(result.kind, "Applied", { fail_reason = result.diagnostic })
  end
  local commands = require("forge.document_commands").attach(owner, { view = "diff", winbar = false, handler = {
    toggle_presentation = function()
      doc.metadata.fold = { { id = doc.id, start = { row = 1, column = 0 }, closed = true,
        heading_start = { block = doc.id, position = { row = 0, column = 0 } },
        ["end"] = { block = doc.id, position = { row = 2, column = 0 } } } }
      publish(2)
    end,
  } })
  MiniTest.finally(function() pcall(commands.close) pcall(buffer.close, owner) end)
  publish(1)
  keymap.invoke("<leader>c")
  keymap.invoke("<leader>x")
  eq(vim.api.nvim_buf_get_lines(owner.buffer, 0, -1, false), { "method()" })
  eq(owner.fold.record.method.fold.heading_start.position.row, 0)
  keymap.invoke("<leader>i")
  eq(vim.api.nvim_buf_get_lines(owner.buffer, 0, -1, false), { "import A", "method()" })
  keymap.invoke("<leader>c")
  eq(owner.fold.record.method.fold.start.row, 1)
  keymap.invoke("<leader>i")
  eq(vim.api.nvim_buf_get_lines(owner.buffer, 0, -1, false), { "/** doc */", "method()" })
end

T["gap repeats follow the same interval through publication and stop on removal"] = function()
  local _, source, requests, _, publish = gap_document({ open = "gO", toggle = "gt" })
  keymap.feed("5GgOgtgO")
  eq(#requests, 1)
  eq(requests[1].request, { id = "pair:both", remaining = 19, direction = "down" })
  source.metadata.gaps[2].remaining = 9
  source.metadata.gutter[2].chunk[2].text = "9"
  publish()
  keymap.feed("7G")
  requests[1].done(true)
  requests[1].done(true)
  eq(#requests, 2)
  eq(requests[2].request, { id = "pair:both", remaining = 9, direction = "up" })
  table.remove(source.metadata.gaps, 2)
  table.remove(source.metadata.gutter, 2)
  source.text[5] = "revealed"
  publish()
  requests[2].done(true)
  eq(#requests, 2)
  eq(vim.fn.line("."), 7)
end

T["failed gap expansion drops queued repeats without swallowing a retry"] = function()
  local _, _, requests = gap_document()
  keymap.feed("5G<Tab><CR>")
  requests[1].done(false)
  eq(#requests, 1)
  keymap.feed("<Tab>")
  eq(requests[2].request, requests[1].request)
  requests[2].done(false)
end

T["a replacement comparison cannot receive queued presses from the previous interval"] = function()
  local _, source, requests, _, publish = gap_document()
  keymap.feed("5G<CR><Tab>")
  source.metadata.gaps[2].id = "replacement"
  source.metadata.gaps[2].remaining = 9
  source.metadata.gutter[2].chunk[2].text = "9"
  publish()
  requests[1].done(true)
  eq(#requests, 1)
end

T["ordinary selection and yanks omit bars while W keeps each control once"] = function()
  local owner = gap_document()
  local commands = require("forge.document_commands")
  keymap.feed("ggV5j")
  vim.cmd("redraw!")
  eq(commands.selection_lines(owner), { "alpha", "", "...", "beta" })
  eq(vim.api.nvim__inspect_cell(1, 4, 20)[2].background, 0x101010)
  keymap.feed("y")
  eq(vim.fn.getreg('"', 1, true), { "alpha", "", "...", "beta" })
  keymap.feed("ggW6j")
  eq(commands.selection_lines(owner), { "alpha", "", "↑ 19", "...", "↑ 19 ↓", "beta", "↓ 19" })
end

T["gap colors and focus follow each window and retain single arrow spacing"] = function()
  local _, source, _, _, publish = gap_document()
  local first = vim.api.nvim_get_current_win()
  keymap.feed("5G")
  vim.cmd("vsplit")
  local second = vim.api.nvim_get_current_win()
  keymap.feed("gg")
  local function cell(window, column)
    local origin = vim.api.nvim_win_get_position(window)
    return vim.api.nvim__inspect_cell(1, origin[1] + 4, origin[2] + column)
  end
  local function label(length)
    local origin = vim.api.nvim_win_get_position(first)
    local text = {}
    for column = 1, length do text[column] = vim.fn.screenstring(origin[1] + 5, origin[2] + column) end
    return table.concat(text)
  end
  vim.cmd("redraw!")
  eq(label(6), "↑ 19 ↓")
  eq(cell(first, 0)[2].foreground, 0x7D8590)
  eq(cell(first, 2)[2].foreground, 0x606060)
  eq(cell(first, 27)[2].background, 0x1C1C1C)
  eq(cell(second, 27)[2].background, 0x101010)
  source.metadata.gaps[2].remaining = 9
  source.metadata.gutter[2].chunk[2].text = "9"
  publish()
  vim.cmd("redraw!")
  eq(label(5), "↑ 9 ↓")
end

T["ordinary diff selection skips headers and gutter cells in both directions"] = function()
  local owner, selection, move = diff_selection(false)
  eq(vim.fn.wincol(), 7)
  for _, mode in ipairs({ "V", "v" }) do
    move(mode .. "j")
    eq(vim.fn.wincol(), 7)
    move("j")
    eq(vim.fn.line("."), 4)
    move("$")
    eq({ selected(1, 3), selected(1, 7), selected(2, 3), selected(3, 1), selected(3, 20), selected(4, 3) },
      { false, true, false, false, false, false })
    eq(require("forge.document_commands").selection_lines(owner), { "alpha", "", "@@ source" })
    move("k")
    eq(vim.fn.line("."), 2)
    eq(vim.fn.wincol(), 7)
    move("<Esc>gg0")
    eq(vim.wo.virtualedit, "")
  end
  selection.start()
  move("2j")
  eq({ vim.fn.line("."), selected(2, 3), selected(3, 1) }, { 3, true, true })
  eq(require("forge.document_commands").selection_lines(owner), { "  1   alpha", "  1   ", "@@ -1,2 +1,2 @@" })
  move("y")
  eq(vim.fn.getreg('"', 1, true), { "  1   alpha", "  1   ", "@@ -1,2 +1,2 @@" })
end

T["ordinary Visual skips omitted context but keeps a literal ellipsis in source"] = function()
  local owner, selection, move = diff_selection(false, nil, true)
  for _, mode in ipairs({ "v", "V" }) do
    move(mode .. "2j")
    eq(vim.fn.line("."), 4)
    move("$")
    eq({ selected(3, 2), selected(3, 11), selected(4, 7) }, { false, false, true })
    eq(require("forge.document_commands").selection_lines(owner), { "alpha", "", "..." })
    move("k")
    eq(vim.fn.line("."), 2)
    move("<Esc>gg0")
  end
  selection.start()
  move("2j")
  eq({ vim.fn.line("."), selected(3, 11) }, { 3, true })
  eq(require("forge.document_commands").selection_lines(owner)[3], "  1       ...")
end

T["timeline omitted context leaves both padding and dots unselected"] = function()
  local owner, _, move = diff_selection(true, nil, true)
  move("V3j")
  eq({ selected(3, 1), selected(3, 6), selected(3, 13), selected(4, 9) }, { false, false, false, true })
  eq(require("forge.document_commands").selection_lines(owner), { "alpha", "", "..." })
end

T["timeline selections exclude physical padding and keep empty source rows"] = function()
  local owner, _, move = diff_selection(true)
  eq(vim.fn.wincol(), 9)
  for _, mode in ipairs({ "v", "V" }) do
    move(mode .. "j0")
    eq(vim.fn.wincol(), 9)
    move("2j$")
    eq({ selected(2, 1), selected(2, 5), selected(3, 4), selected(4, 5) }, { false, false, false, false })
    eq(require("forge.document_commands").selection_lines(owner), { "alpha", "", "@@ source" })
    move("y")
    eq(vim.fn.getreg('"', 1, true), { "alpha", "", "@@ source" })
    move("gg0")
  end
end

T["blank inline diff rows have a display cursor but no selected whitespace"] = function()
  local owner, _, move = diff_selection(false)
  move("j")
  eq(vim.fn.wincol(), 7)
  move("V")
  eq(require("forge.document_commands").selection_lines(owner), { "" })
  move("y")
  eq(vim.fn.getreg('"', 1, true), { "" })
  move("k0v")
  move("j")
  eq(require("forge.document_commands").selection_lines(owner), { "alpha", "" })
  move("y")
  eq(vim.fn.getreg('"', 1, true), { "alpha", "" })
end

T["wrapped saved hunk headings stay unselected across screen lines"] = function()
  local header = "@@ -1,2 +1,2 @@ " .. string.rep("context ", 9)
  local _, selection, move = diff_selection(false, header)
  vim.wo.wrap, vim.wo.linebreak = true, true
  move("V3j")
  eq({ selected(3, 2), selected(4, 2) }, { false, false })
  move("<Esc>gg")
  selection.start()
  move("3j")
  eq({ selected(3, 2), selected(4, 2) }, { true, true })
end

T["visual_line_with_gutter_highlights_wrapped_diff_padding"] = function()
  vim.o.columns, vim.o.lines = 48, 16
  vim.api.nvim__inspect_cell(1, 0, 0)
  local source = "    nested " .. string.rep("word ", 10) .. "tail"
  local prefix = "    8  +    "
  local replica = require("forge.buffer")
  local owner = replica.open("selected-diff")
  local selection
  MiniTest.finally(function()
    pcall(keymap.feed, "<Esc>")
    if selection then pcall(selection.close) end
    pcall(replica.close, owner)
  end)
  owner.materialized_prefix = true
  vim.api.nvim_set_current_buf(owner.buffer)
  vim.wo.number, vim.wo.signcolumn, vim.wo.foldcolumn = false, "no", "0"
  vim.wo.wrap, vim.wo.linebreak, vim.wo.breakindent = true, true, true
  vim.wo.breakindentopt = "shift:0"
  vim.api.nvim_set_hl(0, "Normal", { fg = 0xffffff, bg = 0x000000 })
  vim.api.nvim_set_hl(0, "Visual", { bg = 0x123456 })
  vim.api.nvim_set_hl(0, "ForgeAddBg", { bg = 0x002800 })
  vim.api.nvim_set_hl(0, "ForgeAddLineNr", { fg = 0x00ff00, bg = 0x002800 })
  local metadata = { target = {}, editable_region = {}, gutter = {}, decoration = {} }
  for row = 0, 1 do
    local position = { row = row, column = 0 }
    metadata.gutter[#metadata.gutter + 1] = { position = position, priority = 100,
      chunk = { { text = prefix, capture = "ForgeAddLineNr" } } }
    metadata.decoration[#metadata.decoration + 1] = { capture = "ForgeAddBg", priority = 90,
      range = { start = position, ["end"] = { row = row + 1, column = 0 } } }
  end
  assert(replica.apply_snapshot(owner, { document = owner.document, revision = 1, block = {
    { id = "source", text = { string.rep(" ", #prefix) .. source, string.rep(" ", #prefix) .. "unselected" },
      metadata = metadata },
  } }).kind == "Applied")
  owner.decoration_location = function(row)
    local location = replica.locate(owner, row, 0)
    if location then location.display_indent = #prefix end
    return location
  end
  local commands = require("forge.document_commands")
  vim.api.nvim_win_set_cursor(0, { 1, #prefix })
  selection = commands.attach_selection(owner, { normalize = true })
  selection.start()
  assert(vim.deep_equal(commands.selection_lines(owner), { prefix .. source }))

  local function backgrounds()
    vim.cmd("redraw!")
    local function background(row, column)
      return vim.api.nvim__inspect_cell(1, row - 1, column - 1)[2].background or -1
    end
    return { background(1, 6), background(1, 14), background(1, 18),
      background(2, 14), background(2, 45), background(3, 14) }
  end
  local visual, added = 0x123456, 0x002800
  MiniTest.expect.equality(backgrounds(), { visual, visual, visual, visual, visual, added })
  keymap.feed("<Esc>")
  MiniTest.expect.equality(backgrounds(), { added, added, added, added, added, added })
  keymap.feed("V")
  local native = backgrounds()
  MiniTest.expect.equality({ native[1], native[2], native[3], native[4], native[6] }, { added, visual, visual, visual, added })
  eq(selected(2, 6), false)
end

local function prefix_metadata(text, indent, source_indent)
  local result = { target = {}, decoration = {}, editable_region = {},
    layout = { indent = indent, source_indent = source_indent }, gutter = {} }
  for row = 0, #text - 1 do
    result.gutter[#result.gutter + 1] = { position = { row = row, column = 0 }, priority = 100,
      chunk = { { text = "  8 ", capture = "LineNr" }, { text = "+ ", capture = "DiffAdd" } } }
  end
  return result
end

local function inline_marks(owner)
  local result = {}
  for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(owner.buffer, owner.namespace, 0, -1, { details = true })) do
    if mark[4].virt_text_pos == "inline" then result[mark[2]] = (result[mark[2]] or 0) + 1 end
  end
  return result
end

local function prefix_selection()
  local replica = require("forge.buffer")
  local commands = require("forge.document_commands")
  local owner = replica.open("row-prefix")
  local selection, clipboard
  vim.g.clipboard = { name = "Prefix fixture", copy = {
    ["+"] = function(lines) clipboard = lines end, ["*"] = function() end,
  }, paste = { ["+"] = function() return { {}, "V" } end, ["*"] = function() return { {}, "V" } end } }
  MiniTest.finally(function()
    if selection then pcall(selection.close) end
    pcall(replica.close, owner)
  end)
  vim.api.nvim_set_current_buf(owner.buffer)
  vim.wo.virtualedit = "all"
  selection = commands.attach_selection(owner, { normalize = true })
  return owner, selection, function() return clipboard end
end

T["row_prefix"] = function()
  local replica = require("forge.buffer")
  local gutter = require("forge.gutter")
  local owner, selection, copied = prefix_selection()
  local text = { "pub struct Player;", "    let nested = 1;", "", "\tlet tabbed = 2;", 'let 名字 = "🙂";' }
  for _, indent in ipairs({ 2, 4, 6 }) do
    local revision = indent
    assert(replica.apply_snapshot(owner, { document = owner.document, revision = revision, block = {
      { id = "source", text = text, metadata = prefix_metadata(text, indent) },
    } }).kind == "Applied")
    local expected = string.rep(" ", indent - 2) .. "  8 + "
    local marks = inline_marks(owner)
    for row, source in ipairs(text) do
      local bounds = assert(gutter.bounds(owner, row))
      assert(bounds.width == #expected and bounds.column == 0, "prefix width omitted timeline indentation")
      assert(#bounds.insertion == 1 and marks[row - 1] == 1, "prefix has competing inline decorations")
      local insertion = bounds.insertion[1]
      assert(insertion.chunk[#insertion.chunk].capture == "DiffAdd", "gutter capture was replaced")
      if indent > 2 then assert(insertion.chunk[1].capture == "Normal", "outer indentation inherited diff color") end
      vim.api.nvim_win_set_cursor(0, { row, 0 })
      gutter.normalize(owner, false)
      assert(vim.fn.getcurpos()[4] == #expected, "cursor geometry differs from prefix")
      vim.cmd("normal! yy")
      assert(vim.fn.getreg('"') == source .. "\n", "ordinary yank included UI decoration")
      selection.start()
      keymap.invoke("<Space>l", { mode = "x" })
      assert(vim.deep_equal(copied(), { expected .. source, "" }), "copy omitted or duplicated prefix")
    end
    assert(vim.deep_equal(vim.api.nvim_buf_get_lines(owner.buffer, 0, -1, true), text), "layout changed source bytes")
  end
end

T["patch_replaces_indented_prefix_and_keeps_sign_out_of_copy"] = function()
  local replica = require("forge.buffer")
  local gutter = require("forge.gutter")
  local owner, selection, copied = prefix_selection()
  local text = { "  already indented", "tail" }
  local details = prefix_metadata(text, 4, 2)
  details.gutter[#details.gutter + 1] = { position = { row = 0, column = 2 }, priority = 100,
    chunk = { { text = "→ ", capture = "Comment" } } }
  details.gutter[#details.gutter + 1] = { position = { row = 0, column = 0 }, priority = 200,
    placement = "sign", chunk = { { text = "▾", capture = "Comment" } } }
  assert(replica.apply_snapshot(owner, { document = owner.document, revision = 8, block = {
    { id = "source", text = text, metadata = details },
  } }).kind == "Applied")
  local bounds = gutter.bounds(owner, 1)
  assert(bounds.width == 6 and #bounds.insertion == 2, "materialized indentation or sign counted twice")
  assert(bounds.insertion[2].position.column == 2 and bounds.insertion[2].width == 2)
  vim.api.nvim_win_set_cursor(0, { 1, 0 })
  selection.start()
  keymap.invoke("<Space>l", { mode = "x" })
  assert(copied()[1] == "  8 +   → already indented", "nonzero source insertion moved")

  local updated = prefix_metadata({ "tail", "more" }, 6)
  assert(replica.apply_patch(owner, { document = owner.document, base = 8, next = 9,
    base_rows = 2, next_rows = 2, base_blocks = 1, next_blocks = 1, block_edit = {}, removed_block = {},
    text_edit = { { start_row = 0, removed_rows = 2, text = { "tail", "more" } } },
    metadata_edit = { { block = "source", row_count = 2, metadata = updated } },
  }).kind == "Applied")
  assert(gutter.bounds(owner, 1).width == 10 and inline_marks(owner)[0] == 1, "replacement retained stale prefix")
end

T["fold_restores_one_prefix_per_source_line"] = function()
  local replica = require("forge.buffer")
  local gutter = require("forge.gutter")
  local owner = replica.open("folded-prefix")
  MiniTest.finally(function() pcall(replica.close, owner) end)
  local updated = prefix_metadata({ "tail", "more" }, 6)
  vim.api.nvim_set_current_buf(owner.buffer)
  local heading = { target = {}, decoration = {}, editable_region = {}, fold = {
    { id = "body", start = { row = 0, column = 0 },
      ["end"] = { block = "source", position = { row = 2, column = 0 } }, closed = false },
  } }
  local applied = replica.apply_snapshot(owner, { document = owner.document, revision = 10, block = {
    { id = "heading", text = { "Source" }, metadata = heading },
    { id = "source", text = { "tail", "more" }, metadata = updated },
  } })
  assert(applied.kind == "Applied", vim.inspect(applied))
  assert(replica.set_expansion(owner, "body", false))
  assert(owner.row_count == 1)
  assert(replica.set_expansion(owner, "body", true))
  assert(owner.row_count == 3 and gutter.bounds(owner, 2).width == 10 and inline_marks(owner)[1] == 1,
    "fold rematerialization lost the shared prefix")
end

local function screen_line(row, width)
  local cells = {}
  for column = 1, width do
    cells[column] = vim.fn.screenstring(row, column)
  end
  return table.concat(cells)
end

T["wrapped_source_does_not_repeat_line_number"] = function()
  vim.o.columns, vim.o.lines = 44, 16
  vim.o.laststatus, vim.o.showtabline, vim.o.showmode, vim.o.ruler = 0, 0, false, false
  local replica = require("forge.buffer")
  local fixture = replica.open("render-prefix")
  MiniTest.finally(function() pcall(replica.close, fixture) end)
  vim.api.nvim_set_current_buf(fixture.buffer)
  vim.wo.number, vim.wo.relativenumber, vim.wo.signcolumn, vim.wo.foldcolumn = false, false, "no", "0"
  vim.wo.linebreak, vim.wo.breakindent = true, true
  vim.api.nvim_set_hl(0, "Normal", { fg = 0xffffff, bg = 0x000000 })
  vim.api.nvim_set_hl(0, "DiffAdd", { fg = 0x00ff00, bg = 0x002800 })
  for _, width in ipairs({ 32, 60 }) do
    vim.o.columns = width
    for _, wrapped in ipairs({ false, true }) do
      for _, indent in ipairs({ 2, 4, 6 }) do
        vim.wo.wrap = wrapped
        local text = { "pub struct Player;", "    nested source line with several words and a long wrapped ending" }
        local metadata = { target = {}, editable_region = {}, decoration = {},
          layout = { indent = indent }, gutter = {} }
        for row = 0, 1 do
          metadata.gutter[#metadata.gutter + 1] = { position = { row = row, column = 0 }, priority = 100,
            chunk = { { text = "  8 + ", capture = "DiffAdd" } } }
          metadata.decoration[#metadata.decoration + 1] = { priority = 90, capture = "DiffAdd",
            range = { start = { row = row, column = 0 }, ["end"] = { row = row + 1, column = 0 } } }
        end
        assert(replica.apply_snapshot(fixture, { document = fixture.document,
          revision = (fixture.revision or 0) + 1, block = { { id = "source", text = text, metadata = metadata } } }).kind == "Applied")
        vim.cmd("normal! gg0")
        vim.cmd("redraw!")
        local screen = {}
        for row = 1, 4 do screen[row] = screen_line(row, width) end
        assert(vim.trim(screen[1]) == "8 + pub struct Player;", "gutter split source from indentation: " .. vim.inspect(screen))
        assert(screen[1]:sub(1, indent + 4) == string.rep(" ", indent - 2) .. "  8 + ",
          "outer indentation followed the gutter: " .. screen[1])
        if wrapped then
          assert(not screen[3]:find("8 +", 1, true), "wrapped continuation repeated line number")
        end
      end
    end
  end
end

T["wrapped_transcript_diff_gutter"] = function()
  vim.o.columns, vim.o.lines = 56, 16
  local replica = require("forge.buffer")
  local layout = require("forge.views.harness.layout")
  local owner = replica.open("wrapped-transcript-diff")
  local selection
  MiniTest.finally(function()
    pcall(keymap.feed, "<Esc>")
    if selection then pcall(selection.close) end
    pcall(replica.close, owner)
  end)
  vim.api.nvim_set_current_buf(owner.buffer)
  layout.configure_transcript_buffer(owner.buffer)
  vim.wo.number, vim.wo.relativenumber, vim.wo.signcolumn, vim.wo.foldcolumn = false, false, "yes:1", "0"
  vim.wo.wrap, vim.wo.linebreak, vim.wo.breakindent = true, true, layout.transcript_wrapping.indent
  vim.wo.breakindentopt = layout.transcript_wrapping.options
  vim.o.laststatus, vim.o.showtabline, vim.o.showmode, vim.o.ruler = 0, 0, false, false
  vim.api.nvim_set_hl(0, "Normal", { fg = 0xffffff, bg = 0x000000 })
  vim.api.nvim_set_hl(0, "ForgeAddLineNr", { fg = 0x00ff00, bg = 0x002800 })
  vim.api.nvim_set_hl(0, "ForgeAddBg", { bg = 0x002800 })
  vim.api.nvim_set_hl(0, "ForgeInlineAddBg", { bg = 0x005800 })
  vim.api.nvim_set_hl(0, "@property.json", { fg = 0xcc55ff })
  local indent = 8
  local gutter = "       19  + "
  local source = "    START " .. string.rep("word ", 17)
  local line = string.rep(" ", indent + #gutter) .. source
  local code = indent + #gutter + 4
  local function span(capture, priority, columns)
    return { capture = capture, priority = priority,
      range = { start = { row = 0, column = code }, ["end"] = { row = 0, column = code + columns } } }
  end
  assert(replica.apply_snapshot(owner, { document = owner.document, revision = 1, block = {
    { id = "diff-row", text = { line }, metadata = {
      target = {}, editable_region = {},
      layout = { indent = indent + 2, source_indent = indent },
      gutter = { { placement = "overlay", priority = 100, position = { row = 0, column = indent },
        chunk = { { text = gutter, capture = "ForgeAddLineNr" } } } },
      decoration = { { priority = 90, capture = "ForgeAddBg",
        range = { start = { row = 0, column = indent + #gutter }, ["end"] = { row = 1, column = 0 } } } },
      visible_decoration = { span("@property.json", 100, #"START"), span("ForgeInlineAddBg", 200, #"START word") },
    } },
  } }).kind == "Applied")
  local commands = require("forge.document_commands")
  selection = commands.attach_selection(owner, { normalize = true })
  vim.api.nvim_win_set_cursor(0, { 1, 0 })
  selection.start()
  assert(commands.selection_lines(owner)[1] == string.rep(" ", indent) .. gutter .. source)
  selection.close()
  vim.cmd("normal! \27")
  for _, width in ipairs({ 56, 80 }) do
    vim.o.columns = width
    vim.cmd("redraw!")
    local first = screen_line(1, width)
    local continuation = screen_line(2, width)
    local code_column = assert(first:find("START", 1, true), first)
    assert(first:find("19  +", 1, true), first)
    assert(continuation:find("word", 1, true) == code_column, first .. "\n" .. continuation)
    assert(not continuation:find("19  +", 1, true), continuation)
    local syntax_with_background = vim.fn.screenattr(1, code_column)
    local intraline_background = vim.fn.screenattr(1, code_column + #"START ")
    local line_background = vim.fn.screenattr(1, code_column + #"START word ")
    assert(vim.fn.screenattr(1, code_column - 1) == vim.fn.screenattr(2, code_column - 1),
      "wrapped padding lost its diff background")
    assert(syntax_with_background ~= intraline_background, "intraline background hid the syntax color")
    assert(intraline_background ~= line_background, "missing intraline background")
  end
end

T["patch_hot_path_skips_diff_and_metadata_clone_while_preserving_recovery"] = function()
  local replica = require("forge.buffer")
  local recovered = 0
  local owner = replica.open("hot-path", {
    source_projected = true,
    recover = function() recovered = recovered + 1 end,
  })
  MiniTest.finally(function() pcall(replica.close, owner) end)
  local empty = { target = {}, decoration = {}, editable_region = {} }
  eq(replica.apply_snapshot(owner, { document = owner.document, revision = 0, block = {
    { id = "body", text = { "one", "two" }, metadata = empty },
  } }).kind, "Applied")
  local diff_calls, rollback_calls = 0, 0
  stub(vim.text, "diff", function(...) diff_calls = diff_calls + 1 return {} end)
  local orig_rollback = owner.sequence.rollback
  stub(owner.sequence, "rollback", function(seq) rollback_calls = rollback_calls + 1 return orig_rollback(seq) end)
  local updated = { target = {}, decoration = {}, editable_region = {} }
  local applied = replica.apply_patch(owner, {
    document = owner.document, base = 0, next = 1, base_rows = 2, next_rows = 3,
    base_blocks = 1, next_blocks = 1, block_edit = {}, removed_block = {},
    text_edit = { { start_row = 0, removed_rows = 2, text = { "alpha", "beta", "gamma" } } },
    metadata_edit = { { block = "body", row_count = 3, metadata = updated } },
  })
  eq(applied.kind, "Applied")
  eq(vim.api.nvim_buf_get_lines(owner.buffer, 0, -1, false), { "alpha", "beta", "gamma" })
  eq(owner.block.body.metadata == updated, true)
  eq({ diff_calls, rollback_calls }, { 0, 0 })
  local failed = replica.apply_patch(owner, {
    document = owner.document, base = 1, next = 2, base_rows = 3, next_rows = 4,
    base_blocks = 1, next_blocks = 1, block_edit = {}, removed_block = {},
    text_edit = { { start_row = 0, removed_rows = 3, text = { "a", "b", "c", "d" } } },
    metadata_edit = { { block = "body", row_count = 2, metadata = empty } },
  })
  eq(failed.kind, "Desynchronized")
  eq({ rollback_calls, owner.sequence:rows(), recovered }, { 1, 3, 1 })
end

T["live_clocks_tick_locally_on_visible_rows_without_mutating_text"] = function()
  local replica = require("forge.buffer")
  local datetime = require("forge.integrations.datetime")
  local current_sec = 100
  local tick
  stub(datetime, "now_override", function() return current_sec end)
  stub(require("forge.infra.render_loop"), "every", function(interval, callback)
    eq(interval, 1000)
    tick = callback
    return function() tick = nil end
  end)
  vim.o.lines = 6
  local owner = replica.open("live-clocks", { source_projected = true })
  MiniTest.finally(function() pcall(replica.close, owner) end)
  vim.api.nvim_set_current_buf(owner.buffer)
  local padding = {}
  for index = 1, 20 do padding[index] = ("line %d"):format(index) end
  local blocks = {
    { id = "heading", text = { "● Thinking │ 0/1 tools" }, metadata = {
      target = {}, decoration = {}, editable_region = {},
      clocks = {
        { row = 0, column = #"● Thinking", started_at_ms = 95000, base_elapsed_ms = 0, prefix = " ", capture = "ForgeHarnessThinking" },
        { row = 0, column = #"● Thinking │ 0/1 tools", started_at_ms = 98000, base_elapsed_ms = 0, prefix = " · ", capture = "ForgeHarnessThinking" },
      },
    } },
    { id = "tool", text = { "• cargo test" }, metadata = {
      target = {}, decoration = {}, editable_region = {},
      clocks = {
        { row = 0, column = #"• ", started_at_ms = 98000, base_elapsed_ms = 0, suffix = " ", width = 5, capture = "Normal" },
      },
    } },
    { id = "pad", text = padding, metadata = { target = {}, decoration = {}, editable_region = {} } },
    { id = "offscreen", text = { "▸ Tools · 0/1" }, metadata = {
      target = {}, decoration = {}, editable_region = {},
      clocks = {
        { row = 0, column = #"▸ Tools · 0/1", started_at_ms = 90000, base_elapsed_ms = 0, prefix = " · ", capture = "Normal" },
      },
    } },
  }
  eq(replica.apply_snapshot(owner, { document = owner.document, revision = 0, block = blocks }).kind, "Applied")
  vim.api.nvim_win_set_cursor(0, { 1, 0 })
  vim.cmd("redraw!")
  -- Buffer text never receives clock characters; extmarks live in the dedicated clock namespace.
  eq(vim.api.nvim_buf_get_lines(owner.buffer, 0, 2, false), { "● Thinking │ 0/1 tools", "• cargo test" })
  local function clock_texts()
    local result = {}
    for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(owner.buffer, owner.clock_namespace, 0, -1, { details = true })) do
      result[#result + 1] = { mark[2], mark[3], mark[4].virt_text[1][1], mark[4].virt_text_pos }
    end
    return result
  end
  eq(clock_texts(), {
    { 0, #"● Thinking", " 5s", "inline" },
    { 0, #"● Thinking │ 0/1 tools", " · 2s", "inline" },
    { 1, #"• ", "   2s ", "inline" },
    { 22, #"▸ Tools · 0/1", " · 10s", "inline" },
  })
  assert(type(tick) == "function", "expected 1-second clock loop")
  current_sec = 104
  tick()
  -- Visible rows advance; off-screen row 22 stays untouched until visible.
  eq(clock_texts(), {
    { 0, #"● Thinking", " 9s", "inline" },
    { 0, #"● Thinking │ 0/1 tools", " · 6s", "inline" },
    { 1, #"• ", "   6s ", "inline" },
    { 22, #"▸ Tools · 0/1", " · 10s", "inline" },
  })
  -- Settling drops all clocks and stops the clock loop.
  local settled = replica.apply_snapshot(owner, { document = owner.document, revision = 1, block = {
    { id = "heading", text = { "● Thought 9s │ 1/1 tools · 6s" }, metadata = { target = {}, decoration = {}, editable_region = {} } },
  } })
  eq(settled.kind, "Applied")
  eq(clock_texts(), {})
  eq(tick, nil)
end

T["folded source entries prepare only on reveal"] = function()
  local forge_buffer = require("forge.buffer")
  local projection = require("forge.node_projection")
  local session = forge_buffer.open("catalog-fold")
  MiniTest.finally(function() pcall(forge_buffer.close, session) end)
  local source = forge_buffer.fragment({ document = session.document, revision = 1, block = {
    { id = "catalog", text = { "Catalog" }, metadata = { fold = { {
      id = "catalog", closed = true, start = { row = 0, column = 0 },
      ["end"] = { block = "catalog:code", position = { row = 1, column = 0 } },
    } } } },
    { id = "catalog:code", text = { "  price" }, metadata = {} },
  } }, true)
  session.block, session.sequence = source.block, source.sequence
  session.projection = projection.new(source)
  session.project_source = function() forge_buffer.prepare_source_view(session) return true end
  session.project_source()
  local heading = assert(session.block.catalog.row_layout)
  eq(session.block["catalog:code"].row_layout, nil)
  assert(forge_buffer.set_expansion(session, "catalog", true))
  assert(session.block["catalog:code"].row_layout)
  assert(rawequal(session.block.catalog.row_layout, heading))
end

return T
