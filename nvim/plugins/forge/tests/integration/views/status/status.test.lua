local MiniTest = require("mini.test")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local wait_until = dofile("nvim/plugins/forge/tests/support/wait.lua")
local buffer = dofile("nvim/plugins/forge/tests/support/buffer.lua")
local keymap = dofile("nvim/plugins/forge/tests/support/keymap.lua")
local temp = dofile("nvim/plugins/forge/tests/support/temp.lua")
local notify = dofile("nvim/plugins/forge/tests/support/notify.lua")
local mock_client = dofile("nvim/plugins/forge/tests/support/mock_client.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local git_repository = dofile("nvim/plugins/forge/tests/support/git_repository.lua")

local T = MiniTest.new_set({ hooks = isolation.hooks({
  pre_case = function()
    -- Keep local configuration outside the view fixture.
    local rpc = require("forge.rpc")
    rpc.harper_settings = function(_, reply) reply({}) end
    rpc.repository_preferences = function(_, reply) reply({}) end
  end,
}) })
local eq = MiniTest.expect.equality

T["ok_opens_status_from_an_editor_buffer"] = function()
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local host = mock_client.new()
  host:handle(require("forge.rpc").repository_status_document, function(request)
    local params = request.spec.params
    if params.operation == "open" then
      request:reply(fixture.snapshot(params.document))
    else
      request:reply(nil)
    end
  end)
  stub(package.loaded, "lazy", { load = function() end })
  local plugin = require("plugins.forge")[1]
  plugin.init()
  require("forge.infra.config").setup({ keymaps = { status = { ignore = false } } })
  local mapping = assert(vim.iter(plugin.keys):find(function(key) return key[1] == "ok" end), "missing Status shortcut")
  vim.keymap.set("n", mapping[1], mapping[2])

  local origin = vim.api.nvim_get_current_tabpage()
  keymap.feed("ok")
  wait_until(function() return buffer.find_row(vim.api.nvim_get_current_buf(), "Unstaged changes (1)") end,
    "ok did not open Status")
  assert(vim.api.nvim_get_current_tabpage() ~= origin)
  eq(vim.fn.fnamemodify(vim.api.nvim_buf_get_name(0), ":t"), "Status")
  local function visible_winbar()
    local rendered = vim.api.nvim_eval_statusline(vim.wo.winbar, { use_winbar = true }).str
    return vim.trim((rendered:gsub(" +", " ")))
  end
  eq(visible_winbar(), "Status")
  vim.cmd("vsplit")
  vim.api.nvim_win_set_width(0, 15)
  vim.cmd("redraw")
  eq(visible_winbar(), "Status")
  local maps = require("keyhelp.mappings").collect(0, "n")
  assert(maps.S.desc:find("Stage hunk, file", 1, true))
  assert(maps.j.desc:find("Discard changes", 1, true))
  assert(not maps.I or not maps.I.local_map)
  assert(not maps["?"] or not maps["?"].local_map)
  require("keyhelp").open()
  eq(vim.bo.filetype, "Keyhelp")
  keymap.invoke("<F2>")
  assert(buffer.text(0):match("S +stage"))
  keymap.invoke("<Esc>")
end

T["open_places_cursor_on_first_staged_or_unstaged_heading"] = function()
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  local sections
  host:handle(rpc.repository_status_document, function(request)
    local params = request.spec.params
    if params.operation == "open" or params.operation == "snapshot" then
      local snapshot = fixture.snapshot(params.document)
      snapshot.file, snapshot.section = {}, {}
      for index, kind in ipairs(sections) do
        local file = fixture.file(kind .. ".txt", index)
        file.section = kind
        snapshot.file[index] = file
        snapshot.section[index] = { kind = kind, file = { index } }
      end
      request:reply(snapshot)
    elseif params.operation == "stash_list" then
      request:reply({ { message = "saved work", target = { object = string.rep("a", 40), position = 0 } } })
    elseif params.operation == "refresh" or params.operation == "close" or params.operation == "close_view"
      or params.operation == "line_counts" or params.operation == "demand" then
      request:reply(nil)
    else
      error("Unexpected Status operation: " .. params.operation)
    end
  end)

  local forge = require("forge")
  local status = require("forge.views.status")
  local origin = vim.api.nvim_get_current_tabpage()
  for _, case in ipairs({
    { sections = { "unstaged", "staged" }, heading = "Unstaged changes (1):" },
    { sections = { "staged" }, heading = "Staged changes (1):" },
    { sections = { "conflicted", "ignored" } },
    { sections = {} },
  }) do
    sections = case.sections
    local state = forge.open()
    MiniTest.finally(function() pcall(status.close, state) end)
    wait_until(function()
      return state.ready and buffer.find_row(state.replica.buffer, "Stashes (1)")
    end, "Status and its stashes did not open")
    local row = case.heading and assert(buffer.find_row(state.replica.buffer, case.heading)) or 1
    MiniTest.expect.equality(vim.api.nvim_win_get_cursor(0), { row, 0 })
    local moved = { case.heading and 1 or assert(buffer.find_row(state.replica.buffer, "Stashes (1)")), 0 }
    vim.api.nvim_win_set_cursor(0, moved)
    local refresh_epoch = state.refresh_epoch
    vim.api.nvim_set_current_tabpage(origin)
    MiniTest.expect.equality(forge.open(), state)
    wait_until(function() return not state.refresh_active end, "Status refocus did not settle")
    MiniTest.expect.equality(state.refresh_epoch, refresh_epoch)
    MiniTest.expect.equality(vim.api.nvim_win_get_cursor(0), moved)
    vim.cmd.tabclose()
    MiniTest.expect.equality(forge.open(), state)
    wait_until(function() return not state.refresh_active end, "Status reopen did not settle")
    MiniTest.expect.equality(vim.api.nvim_win_get_cursor(0), { row, 0 })
    status.close(state)
  end
end

T["open_reveals_exact_changed_line_at_invoking_screen_row"] = function()
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local status = require("forge.views.status")
  local root = temp.directory("status-reveal")
  local lines = {}
  for index = 1, 120 do lines[index] = "line " .. index end
  local path = root .. "/source.txt"
  vim.fn.writefile(lines, path)
  vim.api.nvim_cmd({ cmd = "edit", args = { path } }, {})
  local source = vim.api.nvim_get_current_win()
  vim.fn.winrestview({ lnum = 100, topline = 81 })
  local screen_row = vim.fn.screenpos(source, 100, 1).row
  MiniTest.expect.equality(screen_row > 1, true)
  local received, finished = {}, false
  local host = mock_client.new()
  host:handle("repository.status.document", function(request)
    local params = request.spec.params
    if params.operation == "stash_list" then request:reply({}) return end
    if params.operation == "open" or params.operation == "snapshot" then
      request:reply(fixture.snapshot(params.document))
    elseif params.operation == "reveal_line" then
      received[#received + 1] = { params.filename, params.line }
      if params.line == 99 and params.filename == path then
        request:reply({ body = fixture.body(params.input.document, lines),
          location = { kind = "body", file = 1, generation = 1, revision = 1,
            block = "body:1", position = { row = 99, column = 0 } } })
      else
        finished = true
        request:reply({})
      end
    else
      request:reply(nil)
    end
  end)
  local forge = require("forge")
  local state = forge.open()
  wait_until(function() return state.ready end, "Status did not open")
  wait_until(function() return #received > 0 end, "Status did not request the source line")
  wait_until(function() return vim.api.nvim_get_current_line() == "line 100" end, "Status did not reveal the changed line")
  local window = vim.api.nvim_get_current_win()
  local row = vim.api.nvim_win_get_cursor(window)[1]
  local actual = vim.fn.screenpos(window, row, 1).row
  assert(actual == screen_row, ("Status screen row was %d, expected %d"):format(actual, screen_row))

  local other = root .. "/outside-diff.txt"
  vim.fn.writefile({ "unchanged" }, other)
  vim.api.nvim_set_current_win(source)
  vim.api.nvim_cmd({ cmd = "edit", args = { other } }, {})
  MiniTest.expect.equality(forge.open(), state)
  assert(vim.wait(1000, function() return finished and not state.request_active end),
    ("Unmatched lookup did not finish: %d requests, current window %d, target window %d, request active %s, refreshing %s")
      :format(#received, vim.api.nvim_get_current_win(), window, tostring(state.request_active), tostring(state.refresh_active)))
  assert(vim.api.nvim_win_get_cursor(window)[1] == row, "Unmatched lookup moved Status cursor")
  assert(vim.deep_equal(received, { { path, 99 }, { other, 0 } }), "Unexpected source captures: " .. vim.inspect(received))
end

T["discard_section_and_stage_do_not_touch_unrelated_staged_rows"] = function()
    local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
    local render = require("forge.views.status.render")
    local replica = render.open("sparse-refresh", { notice = error })
    MiniTest.finally(function() pcall(render.close, replica) end)
    vim.api.nvim_set_current_buf(replica.buffer)
    local value = fixture.snapshot(replica.document)
    value.section[2] = { kind = "staged", file = {} }
    for i = 2, 15941 do
      local file = fixture.file("tracked-" .. i, i)
      file.section = "staged"
      value.file[i], value.section[2].file[i-1] = file, i
    end
    local opened
    render.apply_snapshot(replica, value, function(result) opened = result end)
    wait_until(function() return opened end, "initial inventory did not open", 5000)
    local held = replica.file[15000]
    local raw = replica.block["file:15000"]
    local _, row = replica.sequence:position("file:15000")
    vim.api.nvim_win_set_cursor(0, { row + 1, 0 })
    local delta = { document = replica.document, base = 0, next = 1, removed = { 1 }, file = {},
      section_edit = { { kind = "unstaged", start = 0, removed = 1, file = {} } }, pending = {} }
    local start = vim.uv.hrtime()
    local physical = require("forge.buffer")
    local publish = physical.apply_buffer_patch
    local allowed = {}
    physical.apply_buffer_patch = function(session, patch)
      for _, change in ipairs(patch.metadata_edit) do
        local id = change.block:match("^file:(%d+)")
        assert(not id or allowed[tonumber(id)], "rewrote unrelated metadata: " .. change.block)
      end
      for _, change in ipairs(patch.text_edit) do
        for offset = 0, change.removed_rows - 1 do
          local id = session.sequence:locate(change.start_row + offset).id:match("^file:(%d+)")
          assert(not id or allowed[tonumber(id)], "rewrote unrelated text: " .. tostring(id))
        end
      end
      return publish(session, patch)
    end
    MiniTest.finally(function() physical.apply_buffer_patch = publish end)
    allowed[1] = true
    local applied = render.apply_update(replica, { document = replica.document, delta = delta, body = {} })
    assert(applied.kind == "Applied", applied.diagnostic)
    local elapsed = (vim.uv.hrtime() - start) / 1e6
    assert(replica.file[15000] == held and replica.block["file:15000"] == raw, "discard rebuilt unchanged staged rows")
    assert(not replica.file[1] and not replica.sequence.node["section:unstaged"])
    assert(vim.api.nvim_get_current_line() == "Modified tracked-15000")
    local timings = { discard_ms = elapsed, files = #value.file, metadata_edits = applied.metadata_edits }
    local function update(phase, files, removed, edits, body)
      local base = replica.inventory.revision
      local started = vim.uv.hrtime()
      local result = render.apply_update(replica, { document = replica.document, phase = phase, body = body or {}, delta = {
        document = replica.document, base = base, next = base + 1, removed = removed, file = files,
        section_edit = edits, pending = phase == "accepted" and { 42 } or {} } })
      assert(result.kind == "Applied", result.diagnostic)
      assert(replica.file[15000] == held and replica.block["file:15000"] == raw)
      assert(vim.api.nvim_get_current_line() == "Modified tracked-15000")
      return (vim.uv.hrtime() - started) / 1e6
    end
    local function settle()
      local tick = vim.api.nvim_buf_get_changedtick(replica.buffer)
      update("settled", {}, {}, {})
      assert(vim.api.nvim_buf_get_changedtick(replica.buffer) == tick, "matching settlement changed text")
    end
    local path, id = "tracked-5000", 5000
    allowed[id], allowed[16000], allowed[16001] = true, true, true
    timings.unstage_ms = update("accepted", { fixture.file(path, 16000) }, { id }, {
      { kind = "staged", start = id - 2, removed = 1, file = {} },
      { kind = "unstaged", start = 0, removed = 0, file = { 16000 } } })
    settle()
    local staged = fixture.file(path, 16001)
    staged.section = "staged"
    local unstaged = fixture.file(path, 16000)
    unstaged.generation = 2
    local hunk = fixture.body(replica.document, { "remaining hunk" })
    hunk.file, hunk.generation, hunk.snapshot.document = 16000, 2, "body:16000:2"
    timings.hunk_ms = update("accepted", { unstaged, staged }, {}, {
      { kind = "staged", start = id - 2, removed = 0, file = { 16001 } } }, { hunk })
    settle()
    staged = vim.deepcopy(staged)
    staged.generation = 2
    timings.stage_ms = update("accepted", { staged }, { 16000 }, {
      { kind = "unstaged", start = 0, removed = 1, file = {} } })
    settle()
    update("settled", {}, { 16001 }, { { kind = "staged", start = id - 2, removed = 1, file = {} } })
    MiniTest.add_note(vim.inspect(timings))
    require("forge.startup_log").write("status.fixture.discard_section", timings)
end

T["large_inventory_cursor_and_sidebar_updates"] = function()
  local log = require("forge.startup_log")
  local path = temp.directory("status-timing") .. "/timing.jsonl"
  stub(log, "path", function() return path end)
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local render = require("forge.views.status.render")
  local replica = render.open("large-status", {})
  MiniTest.finally(function() pcall(render.close, replica) end)
  vim.api.nvim_set_current_buf(replica.buffer)
  local value = fixture.snapshot(replica.document, { context = { workspace = vim.fn.getcwd(),
    branch = "main", recent = {}, issues = {} } })
  for id = 1, 15941 do
    value.file[id] = fixture.file("file-" .. id, id)
    value.section[1].file[id] = id
  end
  local start = vim.uv.hrtime()
  MiniTest.expect.equality(render.apply_snapshot(replica, value).kind, "Applied")
  local opened = vim.uv.hrtime()
  local _, row = replica.sequence:position("file:1200")
  vim.api.nvim_win_set_cursor(0, { row + 1, 0 })
  local visits = replica.sequence.visits
  local cursor_started = vim.uv.hrtime()
  for offset = 0, 49 do
    local record = require("forge.nodes").at(replica, row + offset)
    assert(record and record.fold.id == "file:" .. (1200 + offset))
  end
  local lookup_ms = (vim.uv.hrtime() - cursor_started) / 1e6
  assert(replica.sequence.visits - visits < 10000, "viewport lookup visited off-screen file folds")
  local held = replica.block["file:1200"]
  -- The context changed at the top and the stash section appeared after the files.
  replica.presentation.pr = { state = "ready", text = "new PR" }
  replica.stash = { { key = "stash:1", message = "saved work", target = { object = string.rep("a", 40), position = 0 } } }
  local refresh_started = vim.uv.hrtime()
  MiniTest.expect.equality(render.present_sidebar(replica).kind, "Applied")
  local sidebar_ms = (vim.uv.hrtime() - refresh_started) / 1e6
  log.write("status.fixture.large_inventory", { files = #value.file, open_ms = (opened - start) / 1e6,
    lookup_50_ms = lookup_ms, sidebar_ms = sidebar_ms })
  wait_until(function()
    local last = vim.fn.filereadable(log.path()) == 1 and vim.fn.readfile(log.path(), "", -1)[1]
    return last and last:find("status.fixture.large_inventory", 1, true)
  end, "fixture timing log did not flush")
  assert(held == replica.block["file:1200"], "unrelated changes replaced the middle file metadata")
  MiniTest.expect.equality(vim.api.nvim_win_get_cursor(0), { row + 1, 0 })
  assert(buffer.find_row(replica.buffer, "new PR") and buffer.find_row(replica.buffer, "Stashes (1)"))
  assert(require("forge.nodes").set_open(replica, 0, "status:stashes", true))
  assert(buffer.find_row(replica.buffer, "saved work"))
  replica.stash = {}
  MiniTest.expect.equality(render.present_sidebar(replica).kind, "Applied")
  assert(not buffer.find_row(replica.buffer, "Stashes (") and not buffer.find_row(replica.buffer, "saved work"))
end

T["initial_status_prepares_folds_before_atomic_publication"] = function()
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local render = require("forge.views.status.render")
  local decorations = require("forge.decorations")
  local replica = render.open("sliced-status", {})
  MiniTest.finally(function() pcall(render.close, replica) end)
  local value = fixture.snapshot(replica.document)
  for i = 1, 2000 do
    value.file[i] = fixture.file("source-" .. i, i)
    value.section[1].file[i] = i
  end
  local original, queued, yielded, done = decorations.prepare_display, false, false, nil
  decorations.prepare_display = function(...)
    if not queued then
      queued = true
      vim.schedule(function() yielded = replica.inventory == nil and replica.revision == nil end)
    end
    return original(...)
  end
  MiniTest.finally(function() decorations.prepare_display = original end)
  render.apply_snapshot(replica, value, function(result) done = result.kind end)
  wait_until(function() return done end, "initial publication did not complete", 5000)
  MiniTest.expect.equality(done, "Applied")
  assert(yielded, "building folds and decorations blocked until the file list appeared")
end

T["collapsed_inventory_opens_without_building_file_bodies"] = function()
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local render = require("forge.views.status.render")
  local replica = render.open("collapsed-inventory", {})
  MiniTest.finally(function() pcall(render.close, replica) end)
  vim.api.nvim_set_current_buf(replica.buffer)
  local snapshot = fixture.snapshot(replica.document)
  for index = 1, 2000 do
    snapshot.file[index] = fixture.file("searchable-" .. index, index)
    snapshot.section[1].file[index] = index
  end
  local done
  render.apply_snapshot(replica, snapshot, function(result) done = result end)
  wait_until(function() return done end, "collapsed list did not open")
  assert(done.kind == "Applied", done.diagnostic)
  assert(not replica.block_view.source.block["file:1999:placeholder"], "allocated an unloaded file body before first paint")
  local row = vim.fn.search("searchable-1999$", "w")
  assert(row > 0 and render.locate(replica, row - 1, 0).location.id == 1999)
  local body_page = fixture.body(replica.document, { "inside 1999" })
  body_page.file, body_page.snapshot.document = 1999, "body:1999:1"
  assert(render.apply_body(replica, body_page, true).kind == "Applied")
  MiniTest.expect.equality(vim.api.nvim_buf_get_lines(replica.buffer, row, row + 2, true),
    { "inside 1999", "Modified searchable-2000" })
end

local function measure_file_expansion_visits(size)
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local render = require("forge.views.status.render")
  local buffer_api = require("forge.buffer")
  local replica = render.open("local-expansion-" .. size, {})
  MiniTest.finally(function() pcall(render.close, replica) end)
  vim.api.nvim_set_current_buf(replica.buffer)
  local inventory = fixture.snapshot(replica.document)
  for index = 1, size do
    inventory.file[index] = fixture.file("source-" .. index, index)
    inventory.section[1].file[index] = index
  end
  assert(render.apply_snapshot(replica, inventory).kind == "Applied")
  local root, source = replica.root, replica.block_view.source
  local function visits() return root.visits + source.sequence.visits + replica.sequence.visits end
  local first_visit = visits()
  for _, file in ipairs({ 1, math.floor(size / 2), size }) do
    local body_page = fixture.body(replica.document, { "before", "after" }, { block = "hunk:" .. file })
    body_page.file, body_page.snapshot.document = file, "body:" .. file .. ":1"
    local record = fixture.file("source-" .. file, file)
    record.stats, record.header = { state = "exact", added = 1, deleted = 1 }, fixture.header(record.path, 1, 1)
    body_page.file_record = record
    assert(render.apply_body(replica, body_page, true).kind == "Applied")
    assert(root == replica.root and source == replica.block_view.source, "body response rebuilt the inventory")
    local _, row = replica.sequence:position("file:" .. file)
    MiniTest.expect.equality(vim.api.nvim_buf_get_lines(replica.buffer, row, row + 3, true),
      { "Modified source-" .. file .. " +1 -1", "before", "after" })
    for _, expanded in ipairs({ false, true, false }) do
      assert(buffer_api.set_expansion(replica, "file:" .. file, expanded))
      MiniTest.expect.equality(replica.sequence.node["hunk:" .. file] ~= nil, expanded)
    end
  end
  local file_visits = visits() - first_visit
  assert(buffer_api.set_expansion(replica, "section:unstaged", false))
  assert(not replica.sequence.node["file:" .. size])
  assert(buffer_api.set_expansion(replica, "section:unstaged", true))
  assert(replica.sequence.node["file:" .. size] and not replica.sequence.node["hunk:" .. size])
  return file_visits
end

T["file_body_and_header_updates_keep_the_inventory_index"] = function()
  local small = measure_file_expansion_visits(32)
  local large = measure_file_expansion_visits(2000)
  assert(large < 4 * small, "file expansion work grew with the whole inventory")
end

T["effort keys target the active editor session"] = function()
  local eq = MiniTest.expect.equality
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
  local status = require("forge.views.status")
  local host = mock_client.new()
  host:handle("repository.status.document", function(request)
    local params = request.spec.params
    if params.operation == "stash_list" then request:reply({}) return end
    if params.operation == "open" then request:reply(fixture.snapshot(params.document))
    else request:reply(nil) end
  end)
  local view = status.open({ workspace = vim.fn.getcwd() })
  MiniTest.finally(function() pcall(status.close, view) end)
  wait_until(function() return view.ready end, "Status did not open")

  local session = require("forge.session")
  local harness = session.new_harness_state()
  harness.session = { id = "editor", provider = "mock", model = "first", effort = "low" }
  session.register_harness("editor", harness)
  session.activate_session("editor", "first low")
  local selected = session.selected_harness()
  selected.session = { id = "other", provider = "mock", model = "first", effort = "low" }

  local rpc = require("forge.rpc")
  host:defer(rpc.active.provider_model_list)
  host:defer(rpc.provider_model_jumplist_get)
  host:defer(rpc.active.configure)
  local settle
  local defer = vim.defer_fn
  stub(vim, "defer_fn", function(callback, delay)
    if delay == 400 then settle = callback else return defer(callback, delay) end
  end)

  keymap.invoke("<M-.>", { buffer = view.replica.buffer })
  local catalog = host:take(rpc.active.provider_model_list)
  eq(catalog.spec.session_id, "editor")
  catalog:reply({ { id = "first", reasoning = { "low", "high" } } })
  host:take(rpc.provider_model_jumplist_get):reply({})
  eq(session.active_session_status().model_status, "first high*")
  host:expect_no_request(rpc.active.configure)
  settle()
  local configure = host:take(rpc.active.configure)
  eq(configure.spec.session_id, "editor")
  eq(configure.spec.params, { effort = "high" })
  harness.session.effort = "high"
  configure:reply({})
  eq(session.active_session_status().model_status, "first high")

  keymap.invoke("<M-,>", { buffer = view.replica.buffer })
  host:take(rpc.provider_model_jumplist_get):reply({})
  eq(session.active_session_status().model_status, "first low*")
  harness.runtime_epoch = "reopened"
  settle()
  eq(#vim.tbl_filter(function(request) return request.spec.method == rpc.method_name(rpc.active.configure) end,
    host.requests), 1)
  eq(session.harness, selected)
end

T["cursor_gates_count_pages"] = function()
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local status = require("forge.views.status")
  local requests, state = {}, nil
  local host = mock_client.new()
  host:handle("repository.status.document", function(request)
    local params = request.spec.params
    if params.operation == "stash_list" then request:reply({}) return end
    if params.operation == "open" then
      local snapshot = fixture.snapshot(params.document)
      snapshot.cursor_counts = true
      for id = 1, 420 do
        snapshot.file[id] = fixture.file("path-" .. id, id)
        snapshot.section[1].file[id] = id
      end
      request:reply(snapshot)
    elseif params.operation == "line_counts" then
      requests[#requests + 1] = request
    else request:reply(nil) end
  end)
  state = status.open({ workspace = vim.fn.getcwd() })
  MiniTest.finally(function() pcall(status.close, state) end)
  wait_until(function() return state.ready end, "file list waited for counts")
  wait_until(function() return requests[1] end, "first count page never requested")
  MiniTest.expect.equality(#requests[1].spec.params.files, 100)
  MiniTest.expect.equality(requests[1].spec.params.files[1].id, 1)
  local function move(id)
    local _, row = state.replica.sequence:position("file:" .. id)
    vim.api.nvim_win_set_cursor(0, { row + 1, 0 })
    vim.api.nvim_exec_autocmds("CursorMoved", { buffer = state.replica.buffer })
  end
  -- Jump over a page while the first read is still outstanding.
  move(300)
  MiniTest.expect.equality(#requests, 1)
  local tick = vim.api.nvim_buf_get_changedtick(state.replica.buffer)
  requests[1]:reply({ { id = 1, generation = 1, stats = { state = "exact", added = 3, deleted = 2 },
    suffix = vim.list_slice(fixture.header("path-1", 3, 2), 3) } })
  wait_until(function() return requests[2] end, "jump did not prioritize the cursor page")
  MiniTest.expect.equality(requests[2].spec.params.files[1].id, 201)
  MiniTest.expect.equality(state.replica.file[1].count, {
    { " ", "ForgeStatusPath" }, { "+3", "ForgeAddRange" }, { " ", "ForgeStatusPath" }, { "-2", "ForgeDeleteRange" },
  })
  MiniTest.expect.equality(vim.api.nvim_buf_get_changedtick(state.replica.buffer), tick)
  requests[2]:reply({})
  wait_until(function() return requests[3] end, "nearby page did not prefetch")
  MiniTest.expect.equality(requests[3].spec.params.files[1].id, 301)
  requests[3]:reply({})
  wait_until(function() return not state.count_pending and not state.scheduled end, "count reads did not settle")
  MiniTest.expect.equality(#requests, 3) -- Page 401 is still 101 physical lines away.
  move(301)
  wait_until(function() return requests[4] end, "page exactly 100 lines ahead was not prefetched")
  MiniTest.expect.equality(requests[4].spec.params.files[1].id, 401)
  MiniTest.expect.equality(#requests[4].spec.params.files, 20)
end

T["branch review paints counts on a collapsed heading after opening"] = function()
  local status, rpc = require("forge.views.status"), require("forge.rpc")
  local host = mock_client.new()
  local recording = mock_client.recording("branch-review-counts.json")
  local snapshot, page = recording[1], recording[2]
  local pending
  host:respond(rpc.review_thread_list, {})
  host:handle(rpc.repository_status_document, function(item)
    local params = item.spec.params
    if params.operation == "comparison" then
      snapshot.document = params.document
      item:reply(snapshot)
    elseif params.operation == "line_counts" then pending = item
    else item:reply(nil) end
  end)
  local state = status.open_comparison({ workspace = vim.fn.getcwd(), reference = snapshot.view.title, worktree = true })
  MiniTest.finally(function() pcall(status.close, state) end)
  wait_until(function() return state.ready and pending end, "missing branch count request")
  local row = assert(buffer.find_row(state.replica.buffer, "Modified sample.txt"))
  local tick = vim.api.nvim_buf_get_changedtick(state.replica.buffer)
  pending:reply(page)
  wait_until(function() return not state.count_pending end, "branch counts did not settle")
  vim.cmd("redraw")
  local position = vim.fn.screenpos(0, row, 1)
  local cells = {}
  for column = position.col, vim.api.nvim_win_get_width(0) do
    cells[#cells + 1] = vim.fn.screenstring(position.row, column)
  end
  eq(vim.trim(table.concat(cells)), "Modified sample.txt +3 -1")
  eq(vim.api.nvim_buf_get_changedtick(state.replica.buffer), tick)
end

T["visual_line_highlights_file_path_and_counts"] = function()
  vim.o.columns, vim.o.lines = 80, 16
  local keymap = dofile("nvim/plugins/forge/tests/support/keymap.lua")
  vim.api.nvim__inspect_cell(1, 0, 0)
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local buffer = dofile("nvim/plugins/forge/tests/support/buffer.lua")
  local render = require("forge.views.status.render")
  local replica = render.open("status-visual-heading")
  vim.api.nvim_set_current_buf(replica.buffer)
  vim.api.nvim_set_hl(0, "Visual", { bg = 0x123456 })
  vim.api.nvim_set_hl(0, "ForgeStatusPath", { fg = 0xffffff, bg = 0x202020 })
  vim.api.nvim_set_hl(0, "ForgeAddRange", { fg = 0x00ff00, bg = 0x002800 })
  local snapshot = fixture.snapshot(replica.document)
  snapshot.cursor_counts = true
  assert(render.apply_snapshot(replica, snapshot).kind == "Applied")
  replica.file[1].count = { { " ", "ForgeStatusPath" }, { "+1", "ForgeAddRange" } }
  local row = assert(buffer.find_row(replica.buffer, "Modified source.txt"))
  vim.api.nvim_win_set_cursor(0, { row, 0 })

  local function heading_cells()
    vim.cmd("redraw")
    local position = vim.fn.screenpos(0, vim.fn.line("."), 1)
    local function cell(offset)
      local column = position.col + offset
      local highlight = vim.api.nvim__inspect_cell(1, position.row - 1, column - 1)[2]
      return { vim.fn.screenstring(position.row, column), highlight.foreground, highlight.background }
    end
    return { cell(#"Modified "), cell(#"Modified source.txt ") }
  end

  local normal = { { "s", 0xffffff, 0x202020 }, { "+", 0x00ff00, 0x002800 } }
  local selected = { { "s", 0xffffff, 0x123456 }, { "+", 0x00ff00, 0x123456 } }
  MiniTest.expect.equality(heading_cells(), normal)
  keymap.feed("V")
  MiniTest.expect.equality(heading_cells(), selected)
  keymap.feed("<Esc>")
  MiniTest.expect.equality(heading_cells(), normal)
end

local function standalone_discussion()
  require("forge").setup()
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  host:defer(rpc.settings_get)
  host:defer(rpc.thread_open)
  dofile("nvim/plugins/forge/tests/support/stub.lua")(require("forge.text"), "attach", function() end)
  local workspace = temp.directory("standalone-diff")
  local discussion = require("forge.shared.inline_thread").capture({
    scope = { kind = "status", workspace = workspace, base = "abc" },
    anchor = { kind = "status", path = "source.txt", fingerprint = "raw:new:0" }, label = "source.txt",
  })
  require("forge.shared.comment_input").open({
    window = vim.api.nvim_get_current_win(), state = {},
    placement = function() return 0, 0, 64 end, expand = function() return false end,
  }, true, function() end, nil, { discussion = discussion, filetype = "ForgeDiffQuestionInput" })
  local window = vim.api.nvim_get_current_win()
  MiniTest.finally(function() pcall(vim.api.nvim_win_close, window, true) end)
  local editor = assert(require("forge.shared.prompt").get(vim.api.nvim_get_current_buf()))
  local request = host:take(rpc.settings_get)
  eq(request.spec.params, { workspace = workspace, include_models = true })
  eq(request.spec.session_id, nil)
  return host, editor, request, function()
    local title = vim.api.nvim_win_get_config(window).title
    return table.concat(vim.tbl_map(function(chunk) return chunk[1] end, title))
  end
end

T["standalone diff discussion displays provider settings without starting a session"] = function()
  local host, editor, request, title = standalone_discussion()
  eq(title():find("Resolving model", 1, true), nil)
  local models = { { id = "mock-model", label = "First", reasoning = { "low", "high" }, default_reasoning = "high" } }
  local initial = mock_client.recording("initial-model.json")
  request:reply({ selected_provider = "mock", provider = { model = "different", effort = "high" },
    model_catalog = { capability = { model_selection = true }, models = models, initial_model = initial } })
  local timeline = require("forge.views.harness.winbar").session_model_status({
    session = vim.tbl_extend("force", initial, { provider = "mock" }), model_provider = "mock", model_list = models,
  })
  eq(vim.endswith(title(), timeline .. " ─"), true)
  eq(editor.target.selection_changed, nil)
  eq(editor.target.provider, "mock")
  host:expect_no_request(require("forge.rpc").thread_open)
end

T["standalone discussion uses provider defaults when the host omits the workspace preview"] = function()
  local _, editor, request, title = standalone_discussion()
  request:reply({ selected_provider = "mock", provider = { model = "first", effort = "low" },
    model_catalog = { models = { { id = "first", label = "First" } } } })
  eq(vim.endswith(title(), "First low ─"), true)
  eq(editor.target.selection_changed, nil)
end

T["discussion effort keys follow the Harness jumplist and typed commands update the draft"] = function()
  local host, editor, request, title = standalone_discussion()
  local rpc = require("forge.rpc")
  local prompt = require("forge.shared.prompt")
  local first = { model = "first", effort = "low", service_tier = "default" }
  local second = { model = "second", effort = "high", service_tier = "fast", context_window = "large" }
  local models = {
    { id = "first", label = "First", reasoning = { "low", "high" } },
    { id = "second", label = "Second", reasoning = { "low", "high" },
      service_tiers = { "fast" }, context_window = { { id = "small" }, { id = "large" } } },
  }
  request:reply({ selected_provider = "mock", model_catalog = { initial_model = first, models = models,
    capability = { model_selection = true, effort_selection = true, fast_mode = true } } })
  host:respond(rpc.provider_model_jumplist_get, { first, second })
  keymap.invoke("<M-.>", { buffer = editor.buffer })
  eq(prompt.selection(editor), second)
  eq(vim.endswith(title(), "Second high ─"), true)
  keymap.invoke("<M-.>", { buffer = editor.buffer })
  eq(prompt.selection(editor), second)
  keymap.invoke("<M-,>", { buffer = editor.buffer })
  eq(prompt.selection(editor).model, "first")
  local function command(line)
    eq(prompt.supports_command(editor, line), true)
    vim.api.nvim_set_current_line(line)
    eq(prompt.run_command(editor), true)
    eq(vim.api.nvim_get_current_line(), "")
  end
  command("/model Second high")
  command("/model default default")
  eq(prompt.selection(editor).model, "first")
  eq(prompt.selection(editor).effort, "low")
  eq(vim.endswith(title(), "First low ─"), true)
  command("/model Second high")
  command("/effort default")
  eq(prompt.selection(editor).effort, "low")
  command("/effort low")
  command("/fast")
  eq(vim.endswith(title(), "Second low ─"), true)
  eq(prompt.selection(editor).service_tier, "fast")
  host:expect_no_request(rpc.thread_open)
end

T["standalone config refreshes the draft without targeting a chat"] = function()
  local host, editor, request, title = standalone_discussion()
  local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
  stub(require("forge.views.picker.origin"), "present_from_prompt", function(_, show) show() end)
  local source
  stub(require("forge.views.harness.global_settings"), "open", function(_, target) source = target end)
  request:reply({ selected_provider = "mock", model_catalog = { models = {}, initial_model = {
    model = "first", effort = "high", service_tier = "default",
  } } })
  vim.api.nvim_set_current_line("/config")
  keymap.invoke("<CR>", { buffer = editor.buffer })
  eq(source.provider, "mock")
  eq(source.workspace, request.spec.params.workspace)
  source.on_model_change()
  host:take(require("forge.rpc").settings_get):reply({ selected_provider = "mock", model_catalog = {
    models = { { id = "second", label = "Second", is_default = true } },
    initial_model = { model = "default", effort = "low", service_tier = "default" },
  } })
  eq(vim.endswith(title(), "Second low ─"), true)
end

T["standalone provider choice owns the catalog and the first send"] = function()
  local host, editor, request, title = standalone_discussion()
  local rpc = require("forge.rpc")
  local picker = require("forge.views.picker")
  local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
  dofile("nvim/plugins/forge/tests/support/provider_catalog.lua").install()
  stub(require("forge.views.picker.origin"), "present_from_prompt", function(_, show) show() end)
  local choices
  stub(picker, "open", function(spec) choices = spec end)
  vim.api.nvim_set_current_line("/provider")
  eq(require("forge.shared.prompt").run_command(editor), true)
  eq(choices.page_list[1].title, "Select Harness")
  choices.on_confirm({ option = { value = "fixture_beta" } })
  local next_catalog = host:take(rpc.settings_get)
  eq(next_catalog.spec.params.provider, "fixture_beta")
  next_catalog:reply({ selected_provider = "fixture_beta", model_catalog = {
    initial_model = { model = "second", effort = "high", service_tier = "default" },
    models = { { id = "second", label = "Second" } },
  } })
  request:reply({ selected_provider = "mock", model_catalog = { models = {} } })
  eq(vim.endswith(title(), "Second high ─"), true)
  vim.api.nvim_set_current_line("Explain this change")
  keymap.invoke("<C-s>", { buffer = editor.buffer })
  eq(host:take(rpc.thread_open).spec.params.provider, "fixture_beta")
end

T["a delayed discussion catalog labels an explicit model without overriding it"] = function()
  local _, editor, request, title = standalone_discussion()
  local prompt = require("forge.shared.prompt")
  prompt.configure(editor, { model = "other", effort = "high" })
  request:reply({ selected_provider = "mock", provider = { model = "first", effort = "low" },
    model_catalog = { capability = {}, models = { { id = "other", label = "Other" } },
      initial_model = mock_client.recording("initial-model.json") } })
  eq(vim.endswith(title(), "Other high ─"), true)
  eq(prompt.selection(editor), { model = "other", effort = "high", service_tier = "default" })
end

T["a closed discussion ignores a late model catalog"] = function()
  local _, editor, request = standalone_discussion()
  keymap.invoke("<C-c>", { buffer = editor.buffer })
  request:reply({ selected_provider = "mock", provider = { model = "first" },
    model_catalog = { capability = {}, models = { { id = "first", label = "First" } } } })
  eq(editor.model_catalog, nil)
  eq(editor.target.selection, nil)
end

local function discussion_status(host, path, comparison)
  host:defer(require("forge.rpc").markdown_preview)
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
  stub(require("forge.text"), "attach", function() end)
  local session = require("forge.session")
  local origin = session.harness
  origin.session = { id = "origin", provider = "mock", workspace = temp.directory("diff-discussion"),
    model = "mock-model", effort = "low" }
  session.harness_by_id.origin = origin
  session.activate_session("origin", "Mock model")
  local render = require("forge.views.status.render")
  local replica = render.open("status-discussion", {})
  local questions = require("forge.views.status.diff_questions").attach(replica)
  MiniTest.finally(function()
    pcall(questions.close)
    pcall(render.close, replica)
  end)
  vim.api.nvim_set_current_buf(replica.buffer)
  local snapshot = fixture.snapshot(replica.document, {
    path = path, context = { workspace = origin.session.workspace, issues = {}, recent = {} },
  })
  if comparison then
    replica.workspace = origin.session.workspace
    snapshot.context = nil
    snapshot.view = { kind = "comparison", title = "topic", worktree = true, path = path }
    snapshot.head = { state = "detached", object = "abc", checkout = "refs/heads/topic" }
  end
  local applied = render.apply_snapshot(replica, snapshot)
  eq(applied.kind, "Applied", { fail_reason = applied.diagnostic })
  local body = fixture.body(replica.document, { "new content" })
  local metadata = body.snapshot.block[1].metadata
  metadata.diff_question_anchor = "raw:new:0"
  metadata.source_anchor = { owner = "fixture", after = { start = 0, ["end"] = 1 } }
  eq(render.apply_body(replica, body).kind, "Applied")
  require("forge.buffer").set_expansion(replica, "file:1", true)
  return replica, questions, origin.session.workspace
end

local function replace_rows(replica, rows, revision, anchor)
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local body_page = fixture.body(replica.document, rows)
  body_page.snapshot.revision = revision
  local block = body_page.snapshot.block[1]
  block.metadata.source_anchor = { owner = "version" .. revision, after = { start = 0, ["end"] = #rows } }
  block.metadata.diff_question_anchor = anchor
  local result = require("forge.views.status.render").apply_body(replica, body_page)
  eq(result.kind, "Applied", { fail_reason = result.diagnostic })
end

local function saved_thread(workspace, anchor, id, input_id, exchange_id)
  return { thread_id = id or "discussion", archived = false,
    source_scope = { kind = "status", workspace = workspace, base = "abc" },
    anchor = anchor or { kind = "status", path = "source.txt", fingerprint = "raw:new:0" },
    entries = { { session_id = "origin", input_id = input_id or "opening", exchange_id = exchange_id or "1",
      prompt = "Why?" } } }
end

T["refresh holds the predecessor still when three rows disappear around the cursor"] = function()
  local replica = discussion_status(mock_client.new())
  local prefix = vim.tbl_map(function(i) return "earlier " .. i end, vim.fn.range(1, 30))
  local function lines(middle)
    return vim.list_extend(vim.list_extend(vim.list_extend({}, prefix), middle), { "below", "later", "tail", "end" })
  end
  replace_rows(replica, lines({ "before", "target", "after" }), 2)
  local target = assert(buffer.find_row(replica.buffer, "target"))
  vim.fn.winrestview({ lnum = target, col = 2, topline = target - 8 })
  local top = vim.fn.line("w0")
  replace_rows(replica, lines({}), 3)
  eq({ vim.api.nvim_get_current_line(), vim.fn.col("."), vim.fn.line("w0") }, { "below", 3, top })
end

T["a discussion follows its line when adjacent additions change the hunk"] = function()
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  local replica, questions, workspace = discussion_status(host)
  local thread = saved_thread(workspace)
  thread.anchor.line_range = { 1, 1 }
  host:respond(rpc.review_thread_list, { thread })
  host:respond(rpc.thread_exchange_list, { { exchange_id = "1", input_id = "opening", prompt = "Why?", response = "Still here" } })
  local window = vim.api.nvim_get_current_win()
  questions.sync(window)
  vim.api.nvim_win_set_cursor(window, { assert(buffer.find_row(replica.buffer, "new content")) + 1, 0 })
  require("forge.views.review.draft_comments").toggle_thread_fold(replica.buffer, window)
  local function visible()
    local answer = buffer.find_row(replica.buffer, "Still here")
    eq(answer ~= nil, true)
    return answer
  end
  local initial = visible()
  replace_rows(replica, { "above", "new content" }, 2, "changed:new:0")
  eq(visible(), initial + 1)
  replace_rows(replica, { "above", "new content", "below" }, 3, "again:new:0")
  eq(visible(), initial + 1)
end

local function restored_pair(host, questions, workspace, ask_snapshot, change_snapshot)
  local rpc = require("forge.rpc")
  local snapshot = mock_client.recording("status-discussion-snapshot.json")
  snapshot.line_range = { 1, 1 }
  local first = saved_thread(workspace)
  first.anchor.snapshot = ask_snapshot or snapshot
  local second = saved_thread(workspace, nil, "request", "request")
  second.anchor.snapshot = change_snapshot or snapshot
  host:respond(rpc.review_thread_list, { first, second })
  host:defer(rpc.repository_status_discussion)
  questions.sync(vim.api.nvim_get_current_win())
  return first.thread_id
end

local function next_mapping(host)
  local request = host:take(require("forge.rpc").repository_status_discussion)
  eq(request.spec.params.operation, "map_discussion")
  return request
end

T["a file-filtered branch comparison restores a saved discussion on its source row"] = function()
  local host = mock_client.new()
  local replica, questions, workspace = discussion_status(host, "source.txt", true)
  local id = restored_pair(host, questions, workspace)
  next_mapping(host):reply({ side = "new", unchanged = true, ranges = { { 1, 1 } } })
  local cards = replica.status_cards
  local row = cards.rows[cards.threads[id].header].source
  eq(vim.api.nvim_buf_get_lines(replica.buffer, row, row + 1, false), { "new content" })
end

T["file folds hide both discussions during placement and restore them only on reopen"] = function()
  local host = mock_client.new()
  local replica, questions, workspace = discussion_status(host)
  local id = restored_pair(host, questions, workspace)
  local request = next_mapping(host)
  local view = require("forge.buffer")
  assert(view.set_expansion(replica, "file:1", false))
  request:reply({ side = "new", unchanged = true, ranges = { { 1, 1 } } })
  eq(replica.status_cards.threads, {})
  assert(view.set_expansion(replica, "file:1", true))
  eq(type(replica.status_cards.threads[id]), "table")
  eq(type(replica.status_cards.threads.request), "table")
  assert(view.set_expansion(replica, "file:1", false))
  eq(replica.status_cards.threads, {})
end

local function attached_text(replica, id)
  local cards = replica.status_cards
  local thread = cards.threads[id]
  if not thread then return nil end
  local row = cards.rows[thread.header].source
  return vim.api.nvim_buf_get_lines(replica.buffer, row, row + 1, false)[1]
end

T["an unmappable range does not shift the remaining results in the batch"] = function()
  local host = mock_client.new()
  local replica, questions, workspace = discussion_status(host)
  replace_rows(replica, { "first", "second" }, 2)
  local missing = mock_client.recording("status-discussion-snapshot.json")
  missing.line_range = { 9, 10 }
  local id = restored_pair(host, questions, workspace, missing)
  next_mapping(host):reply({ side = "new", unchanged = false, ranges = { vim.NIL, { 2, 2 } } })
  eq(attached_text(replica, id), nil)
  eq(attached_text(replica, "request"), "second")
end

T["old and new sides at the same line stay separate when replies arrive in reverse order"] = function()
  local host = mock_client.new()
  local replica, questions, workspace = discussion_status(host)
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local body_page = fixture.body(replica.document, { "removed" })
  body_page.snapshot.revision = 2
  body_page.snapshot.block[1].metadata.source_anchor = { owner = "old", before = { start = 0, ["end"] = 1 } }
  local added = fixture.metadata("added", 1)
  added.source_anchor = { owner = "new", after = { start = 0, ["end"] = 1 } }
  body_page.snapshot.block[2] = { id = "added", text = { "inserted" }, metadata = added }
  eq(require("forge.views.status.render").apply_body(replica, body_page).kind, "Applied")
  local old = { blob = string.rep("b", 40), side = "old", line_range = { 1, 1 } }
  local id = restored_pair(host, questions, workspace, old)
  local first, second = next_mapping(host), next_mapping(host)
  for _, request in ipairs({ second, first }) do
    local side = request.spec.params.source.side
    request:reply({ side = side, unchanged = true, ranges = { { 1, 1 } } })
  end
  eq({ attached_text(replica, id), attached_text(replica, "request") }, { "removed", "inserted" })
end

T["an expanded Ask answer arriving inside a closed file waits for reopen"] = function()
  local host, rpc = mock_client.new(), require("forge.rpc")
  local replica, questions, workspace = discussion_status(host)
  host:defer(rpc.thread_exchange_list)
  local id = restored_pair(host, questions, workspace)
  next_mapping(host):reply({ side = "new", unchanged = true, ranges = { { 1, 1 } } })
  local window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_cursor(window, { replica.status_cards.threads[id].header + 1, 0 })
  require("forge.views.review.draft_comments").toggle_thread_fold(replica.buffer, window)
  local read = host:take(rpc.thread_exchange_list)
  local view = require("forge.buffer")
  assert(view.set_expansion(replica, "file:1", false))
  read:reply({ { exchange_id = "1", input_id = "opening", prompt = "Why?", response = "Delayed answer" } })
  eq(replica.status_cards.threads, {})
  eq(buffer.find_row(replica.buffer, "Delayed answer"), nil)
  assert(view.set_expansion(replica, "file:1", true))
  eq(type(buffer.find_row(replica.buffer, "Delayed answer")), "number")
  eq(attached_text(replica, "request"), "new content")
end

T["leaving and returning to HEAD rejects the earlier mapping even on the same file handle"] = function()
  local host, rpc = mock_client.new(), require("forge.rpc")
  local replica, questions, workspace = discussion_status(host)
  replace_rows(replica, { "added", "original" }, 2)
  local id = restored_pair(host, questions, workspace)
  local old = next_mapping(host)
  replica.inventory.head.object = "other"
  host:respond(rpc.review_thread_list, {})
  questions.sync(vim.api.nvim_get_current_win())
  eq(replica.status_cards.threads, {})
  replica.inventory.head.object = "abc"
  restored_pair(host, questions, workspace)
  next_mapping(host):reply(mock_client.recording("status-discussion-placement.json"))
  old:reply({ side = "new", unchanged = true, ranges = { { 1, 1 } } })
  eq({ attached_text(replica, id), attached_text(replica, "request") }, { "original", "original" })
end

T["an unchanged snapshot waits for its own line instead of moving to another visible line"] = function()
  local host = mock_client.new()
  local replica, questions, workspace = discussion_status(host)
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local body_page = fixture.body(replica.document, { "different line" })
  body_page.snapshot.revision = 2
  body_page.snapshot.block[1].metadata.source_anchor = { owner = "later", after = { start = 5, ["end"] = 6 } }
  eq(require("forge.views.status.render").apply_body(replica, body_page).kind, "Applied")
  restored_pair(host, questions, workspace)
  local request = next_mapping(host)
  eq(replica.status_cards.threads, {})
  request:reply({ side = "new", unchanged = true, ranges = { { 1, 1 } } })
  eq(replica.status_cards.threads, {})
  replace_rows(replica, { "new content", "different line" }, 3)
  eq(type(replica.status_cards.threads.request), "table")
end

T["a mapped range beyond a partial page waits for its source without a second comparison"] = function()
  local host = mock_client.new()
  local replica, questions, workspace = discussion_status(host)
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local body_page = fixture.body(replica.document, { "above" }, { more = true })
  body_page.snapshot.revision = 2
  body_page.snapshot.block[1].metadata.source_anchor = { owner = "partial", after = { start = 0, ["end"] = 1 } }
  eq(require("forge.views.status.render").apply_body(replica, body_page).kind, "Applied")
  restored_pair(host, questions, workspace)
  next_mapping(host):reply(mock_client.recording("status-discussion-placement.json"))
  eq(replica.status_cards.threads, {})
  replace_rows(replica, { "above", "new content", "below" }, 3)
  eq(buffer.find_row(replica.buffer, "below") - buffer.find_row(replica.buffer, "new content"), 3)
end

local function discussion_update(replica, generation)
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local file = fixture.file()
  file.generation = generation
  local body = fixture.body(replica.document, { "above", "new content", "below" })
  body.generation, body.snapshot.document = generation, "body:1:" .. generation
  body.snapshot.block[1].metadata.source_anchor = { owner = "new", after = { start = 0, ["end"] = 3 } }
  return { document = replica.document, phase = "settled", body = { body },
    delta = { document = replica.document, base = replica.revision, next = replica.revision + 1,
      file = { file }, removed = {} } }
end

T["two selections sharing a checkpoint translate independently and return to their original ranges"] = function()
  local host = mock_client.new()
  local replica, questions, workspace = discussion_status(host)
  replace_rows(replica, { "added", "first", "middle", "last" }, 2)
  local snapshot = mock_client.recording("status-discussion-snapshot.json")
  snapshot.line_range = { 2, 3 }
  local id = restored_pair(host, questions, workspace, nil, snapshot)
  local request = next_mapping(host)
  eq(request.spec.params.ranges, { { 1, 1 }, { 2, 3 } })
  request:reply({ side = "new", unchanged = false, ranges = { { 2, 2 }, { 3, 4 } } })
  eq({ attached_text(replica, id), attached_text(replica, "request") }, { "first", "last" })
  local reverted = discussion_update(replica, 2)
  reverted.body[1].snapshot.block[1].text = { "first", "middle", "last" }
  eq(require("forge.views.status.render").apply_update(replica, reverted).kind, "Applied")
  local retry = next_mapping(host)
  eq(retry.spec.params.ranges, { { 1, 1 }, { 2, 3 } })
  retry:reply({ side = "new", unchanged = true, ranges = { { 1, 1 }, { 2, 3 } } })
  eq({ attached_text(replica, id), attached_text(replica, "request") }, { "first", "last" })
end

T["a replacement keeps the old cards until the new source and placement publish together"] = function()
  local host = mock_client.new()
  local replica, questions, workspace = discussion_status(host)
  local id = restored_pair(host, questions, workspace)
  next_mapping(host):reply({ side = "new", unchanged = true, ranges = { { 1, 1 } } })
  local original = replica.status_cards.threads[id].header
  local update = discussion_update(replica, 2)
  local state = { replica = replica, document = replica.document, diff_questions = questions }
  require("forge.views.status.replacement").prepare(state, update.delta, update.body, error, error, function()
    local result = require("forge.views.status.render").apply_update(replica, update)
    eq(result.kind, "Applied", { fail_reason = result.diagnostic })
  end)
  local placement = next_mapping(host)
  eq(replica.status_cards.threads[id].header, original)
  eq(buffer.find_row(replica.buffer, "above"), nil)
  vim.api.nvim_win_set_cursor(0, { assert(buffer.find_row(replica.buffer, "new content")), 2 })
  placement:reply(mock_client.recording("status-discussion-placement.json"))
  eq({ vim.api.nvim_get_current_line(), vim.fn.col(".") }, { "new content", 3 })
  eq(buffer.find_row(replica.buffer, "below") - buffer.find_row(replica.buffer, "new content"), 3)
end

T["a refresh keeps visible discussions until the replacement page reaches their line"] = function()
  local host = mock_client.new()
  local replica, questions, workspace = discussion_status(host)
  local id = restored_pair(host, questions, workspace)
  next_mapping(host):reply({ side = "new", unchanged = true, ranges = { { 1, 1 } } })
  local update = discussion_update(replica, 2)
  local full = vim.deepcopy(update.body[1])
  local page = update.body[1]
  page.more, page.snapshot.block[1].text = true, { "above" }
  page.snapshot.block[1].metadata.source_anchor.after["end"] = 1
  page.snapshot.block[1].metadata.target[1].range["end"].row = 1
  local state = { replica = replica, document = replica.document, diff_questions = questions }
  local receive
  require("forge.views.status.replacement").prepare(state, update.delta, update.body, function(params, callback)
    eq(params.operation, "demand")
    receive = callback
  end, function() return { sequence = 0, id = "view" } end, function()
    local result = require("forge.views.status.render").apply_update(replica, update)
    eq(result.kind, "Applied", { fail_reason = result.diagnostic })
  end)
  next_mapping(host):reply(mock_client.recording("status-discussion-placement.json"))
  eq(type(replica.status_cards.threads[id]), "table")
  eq(buffer.find_row(replica.buffer, "above"), nil)
  receive(full)
  eq(buffer.find_row(replica.buffer, "below") - buffer.find_row(replica.buffer, "new content"), 3)
end

T["a file leaving and returning to the diff under a new handle ignores the old mapping"] = function()
  local host = mock_client.new()
  local replica, questions, workspace = discussion_status(host)
  local id = restored_pair(host, questions, workspace)
  local previous = next_mapping(host)
  local render = require("forge.views.status.render")
  local snapshot = vim.deepcopy(replica.inventory)
  snapshot.revision, snapshot.file, snapshot.section = 1, {}, {}
  eq(render.apply_snapshot(replica, snapshot).kind, "Applied")
  eq(replica.status_cards.threads, {})
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local restored = fixture.snapshot(replica.document, { revision = 2, context = snapshot.context })
  restored.file[1].id, restored.section[1].file = 2, { 2 }
  eq(render.apply_snapshot(replica, restored).kind, "Applied")
  local body = fixture.body(replica.document, { "inserted", "survivor" })
  body.file, body.snapshot.document = 2, "body:2:1"
  body.snapshot.block[1].metadata.source_anchor = { owner = "restored", after = { start = 0, ["end"] = 2 } }
  eq(render.apply_body(replica, body, true).kind, "Applied")
  local current = next_mapping(host)
  eq(current.spec.params.source.file, 2)
  previous:reply({ side = "new", unchanged = true, ranges = { { 1, 1 } } })
  eq(replica.status_cards.threads, {})
  current:reply(mock_client.recording("status-discussion-placement.json"))
  eq({ attached_text(replica, id), attached_text(replica, "request") }, { "survivor", "survivor" })
end

T["an old placement arriving last cannot move cards in a replacement generation"] = function()
  local host = mock_client.new()
  local replica, questions, workspace = discussion_status(host)
  restored_pair(host, questions, workspace)
  local old = next_mapping(host)
  local result = require("forge.views.status.render").apply_update(replica, discussion_update(replica, 2))
  eq(result.kind, "Applied", { fail_reason = result.diagnostic })
  next_mapping(host):reply(mock_client.recording("status-discussion-placement.json"))
  old:reply({ side = "new", unchanged = true, ranges = { { 1, 1 } } })
  eq(buffer.find_row(replica.buffer, "below") - buffer.find_row(replica.buffer, "new content"), 3)
end

T["a failed comparison can retry on the same generation after a fold"] = function()
  local host = mock_client.new()
  local replica, questions, workspace = discussion_status(host)
  local warnings = notify.capture({ notifications = true })
  restored_pair(host, questions, workspace)
  next_mapping(host):fail("Mapping unavailable")
  eq(#warnings, 1)
  local view = require("forge.buffer")
  assert(view.set_expansion(replica, "file:1", false))
  assert(view.set_expansion(replica, "file:1", true))
  next_mapping(host):reply({ side = "new", unchanged = true, ranges = { { 1, 1 } } })
  eq(type(replica.status_cards.threads.request), "table")
end

local function staged_pair()
  local host = mock_client.new()
  local replica, questions, workspace = discussion_status(host)
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local file = fixture.file("source.txt", 2)
  file.section = "staged"
  local staged = fixture.body(replica.document, { "index text" }, { block = "index" })
  staged.file, staged.snapshot.document = 2, "body:2:1"
  staged.snapshot.block[1].metadata.source_anchor = { owner = "index", after = { start = 0, ["end"] = 1 } }
  replica.block_view.choice["file:2"] = false
  local applied = require("forge.views.status.render").apply_update(replica, {
    document = replica.document, phase = "settled", body = { staged },
    delta = { document = replica.document, base = 0, next = 1, removed = {}, file = { file },
      section_edit = { { kind = "staged", start = 0, removed = 0, file = { 2 } } } },
  })
  eq(applied.kind, "Applied", { fail_reason = applied.diagnostic })
  local id = restored_pair(host, questions, workspace)
  local first, second = next_mapping(host), next_mapping(host)
  if first.spec.params.source.file == 2 then first, second = second, first end
  return replica, id, first, second, staged
end

T["an identical staged copy owns both cards even when its fold is closed"] = function()
  local replica, id, first, second = staged_pair()
  first:reply({ side = "new", unchanged = false, ranges = { { 1, 1 } } })
  eq(replica.status_cards.threads, {})
  second:reply({ side = "new", unchanged = true, ranges = { { 1, 1 } } })
  eq(replica.status_cards.threads[id].header, buffer.find_row(replica.buffer, "index text"))
  assert(require("forge.buffer").set_expansion(replica, "file:2", false))
  eq(replica.status_cards.threads, {})
end

T["an unchanged staged anchor cannot jump to the worktree when its line is filtered out"] = function()
  local replica, id, working, index, staged = staged_pair()
  index:reply({ side = "new", unchanged = true, ranges = { { 1, 1 } } })
  eq(replica.status_cards.threads[id].header, buffer.find_row(replica.buffer, "index text"))
  working:reply({ side = "new", unchanged = false, ranges = { { 1, 1 } } })
  eq(replica.status_cards.threads[id].header, buffer.find_row(replica.buffer, "index text"))
  local filtered = vim.deepcopy(staged)
  filtered.snapshot.revision = 2
  filtered.snapshot.block[1].text = { "later index line" }
  filtered.snapshot.block[1].metadata.source_anchor.after = { start = 5, ["end"] = 6 }
  local render = require("forge.views.status.render")
  eq(render.apply_body(replica, filtered).kind, "Applied")
  eq(replica.status_cards.threads, {})
  staged.snapshot.revision = 3
  eq(render.apply_body(replica, staged).kind, "Applied")
  eq(replica.status_cards.threads[id].header, buffer.find_row(replica.buffer, "index text"))
  eq(type(replica.status_cards.threads.request), "table")
end

T["closing a preceding hunk shifts the card with its source and closing its own hunk hides it"] = function()
  local host = mock_client.new()
  local replica, questions, workspace = discussion_status(host)
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local body_page = fixture.body(replica.document, {})
  body_page.snapshot.revision = 2
  for i, text in ipairs({ "first hunk", "preceding", "second hunk", "new content", "tail" }) do
    local metadata = fixture.metadata(nil, 1)
    if i == 1 or i == 3 then
      metadata.fold = { { id = text, start = { row = 0, column = 0 }, closed = false,
        ["end"] = { block = "test:" .. (i + 1), position = { row = 1, column = 0 } } } }
    else
      local line = i == 5 and 2 or i / 2 - 1
      metadata.source_anchor = { owner = "text", after = { start = line, ["end"] = line + 1 } }
    end
    body_page.snapshot.block[i] = { id = "test:" .. i, text = { text }, metadata = metadata }
  end
  local result = require("forge.views.status.render").apply_body(replica, body_page)
  eq(result.kind, "Applied", { fail_reason = result.diagnostic })
  local id = restored_pair(host, questions, workspace)
  next_mapping(host):reply(mock_client.recording("status-discussion-placement.json"))
  local view = require("forge.buffer")
  assert(view.set_expansion(replica, "first hunk", false))
  eq(replica.status_cards.threads[id].header, buffer.find_row(replica.buffer, "new content"))
  assert(view.set_expansion(replica, "second hunk", false))
  eq(replica.status_cards.threads, {})
  assert(view.set_expansion(replica, "second hunk", true))
  eq(buffer.find_row(replica.buffer, "tail") - buffer.find_row(replica.buffer, "new content"), 3)
end

T["restored Ask and Request Changes share a snapshot mapping after a hunk rewrite"] = function()
  local host = mock_client.new()
  local replica, questions, workspace = discussion_status(host)
  replace_rows(replica, { "above", "replacement", "below" }, 2, "changed:new:0")
  restored_pair(host, questions, workspace)
  local blob = string.rep("a", 40)
  local request = next_mapping(host)
  local params = request.spec.params
  eq({ params.operation, params.source.side, params.blob, params.ranges },
    { "map_discussion", "new", blob, { { 1, 1 } } })
  request:reply(mock_client.recording("status-discussion-placement.json"))
  local buf = replica.buffer
  local upper, lower = buffer.find_row(buf, "replacement"), buffer.find_row(buf, "below")
  eq(lower - upper, 3)
  eq(#vim.tbl_filter(function(item) return item.spec.params.operation == "map_discussion" end, host.requests), 1)
end

T["a new HEAD hides the previous discussion and resumes at the following line"] = function()
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  local replica, questions, workspace = discussion_status(host)
  replace_rows(replica, { "new content", "following", "tail", "end" }, 2, "raw:new:0")
  host:respond(rpc.review_thread_list, { saved_thread(workspace) })
  host:respond(rpc.thread_exchange_list, { { exchange_id = "1", input_id = "opening", prompt = "Why?", response = "Answer text" } })
  local window = vim.api.nvim_get_current_win()
  questions.sync(window)
  vim.api.nvim_win_set_cursor(window, { assert(buffer.find_row(replica.buffer, "new content")) + 1, 0 })
  require("forge.views.review.draft_comments").toggle_thread_fold(replica.buffer, window)
  vim.api.nvim_win_set_cursor(window, { assert(buffer.find_row(replica.buffer, "Answer text")), 2 })
  replica.inventory.head.object = "next-commit"
  replace_rows(replica, { "following", "tail", "end" }, 3)
  eq(vim.api.nvim_win_get_cursor(window), { assert(buffer.find_row(replica.buffer, "following")), 0 })
end

T["Ask shows the basename and selected lines"] = function()
  local replica, questions = discussion_status(mock_client.new(), "nested/source.txt")
  require("forge.session").harness.session.name = "Hidden destination"
  replace_rows(replica, { "first", "second", "third" }, 2, "raw:new:0")
  local window = vim.api.nvim_get_current_win()
  local row = assert(buffer.find_row(replica.buffer, "first"))
  vim.api.nvim_win_set_cursor(window, { row, 0 })
  vim.cmd("normal! Vj")
  questions.open(true)
  local editor = vim.api.nvim_get_current_win()
  MiniTest.finally(function() pcall(vim.api.nvim_win_close, editor, true) end)
  local config = vim.api.nvim_win_get_config(editor)
  eq(config.title[2][1], " Ask · source.txt:1-2 ")
  eq(config.bufpos[1], row)
end

T["a saved change suggestion restores its source and asks before applying from the heading"] = function()
  vim.api.nvim__inspect_cell(1, 0, 0)
  local added, removed = 0x002800, 0x280000
  vim.api.nvim_set_hl(0, "ForgeAddBg", { bg = added })
  vim.api.nvim_set_hl(0, "ForgeDeleteBg", { bg = removed })
  vim.api.nvim_set_hl(0, "ForgeAddLineNr", { fg = 0x00ff00, bg = added })
  vim.api.nvim_set_hl(0, "ForgeDeleteLineNr", { fg = 0xff0000, bg = removed })
  local host, rpc = mock_client.new(), require("forge.rpc")
  local replica, questions, workspace = discussion_status(host, "arena.rs")
  -- Resolve the window's text offset before the first preview measures its width.
  vim.cmd("redraw")
  local source = { path = "arena.rs", fingerprint = "raw:new:0", workspace = workspace, base = "abc" }
  local change = { session_id = "origin", input_id = "request", exchange_id = "42", stream_id = "prompt",
    prompt = "Simplify", source = source }
  local opening = "```rust arena.rs#L1-L1\nfn old() {}\n```"
  local replacement = "fn new() {} // " .. ("café 界 "):rep(13) .. "end"
  local response = "```suggestion 1-1\n" .. replacement .. "\n\n```"
  local thread = saved_thread(workspace, { kind = "status", path = source.path, fingerprint = source.fingerprint },
    "discussion", change.input_id, change.exchange_id)
  thread.entries[1].prompt = change.prompt
  host:respond(rpc.review_thread_list, { thread })
  host:handle(rpc.thread_exchange_list, function(request)
    eq(request.spec.params.input_id, "request")
    request:reply({ { exchange_id = "42", input_id = "request", prompt = change.prompt, response = response, response_stream_id = "answer",
      opening_context = request.spec.params.include_handoff and opening or nil } })
  end)
  local preview
  host:handle(rpc.markdown_preview, function(request)
    if request.spec.params.source == response then preview = request end
  end)
  local window = vim.api.nvim_get_current_win()
  questions.sync(window)
  vim.api.nvim_win_set_cursor(window, { assert(buffer.find_row(replica.buffer, "new content")) + 1, 0 })
  require("forge.views.review.draft_comments").toggle_thread_fold(replica.buffer, window)
  wait_until(function() return preview end, "missing suggestion preview")
  local params = preview.spec.params
  eq(params.suggestion, { request = change.prompt, opening = opening, workspace = workspace })
  local heading = "arena.rs +2 -1"
  local hunk = "@@ -1,1 +1,2 @@"
  preview:reply({ generation = params.generation, block = { id = params.id,
    text = { "Simplified version", "suggestion 1-1", heading, hunk, "fn old() {}", replacement, "", "Explanation" }, metadata = {
    fold = {
      { id = "file", heading_marker = true, start = { row = 2, column = 0 }, ["end"] = { position = { row = 7, column = 0 } } },
      { id = "hunk", heading_marker = true, start = { row = 3, column = 0 }, ["end"] = { position = { row = 7, column = 0 } } },
    },
    gutter = {
      { position = { row = 4, column = 0 }, priority = 100, chunk = { { text = " 1 - ", capture = "ForgeDeleteLineNr" } } },
      { position = { row = 5, column = 0 }, priority = 100, chunk = { { text = " 1 + ", capture = "ForgeAddLineNr" } } },
      { position = { row = 6, column = 0 }, priority = 100, chunk = { { text = " 2 + ", capture = "ForgeAddLineNr" } } },
    },
    decoration = {
      { capture = "ForgeDeleteBg", priority = 90,
        range = { start = { row = 4, column = 0 }, ["end"] = { row = 5, column = 0 } } },
      { capture = "ForgeAddBg", priority = 90,
        range = { start = { row = 5, column = 0 }, ["end"] = { row = 6, column = 0 } } },
      { capture = "ForgeAddBg", priority = 90,
        range = { start = { row = 6, column = 0 }, ["end"] = { row = 7, column = 0 } } },
    },
    visible_decoration = {
      { capture = "@comment.rust", priority = 110,
        range = { start = { row = 5, column = 12 }, ["end"] = { row = 5, column = #replacement } } },
      { capture = "@keyword.rust", priority = 110,
        range = { start = { row = 5, column = 0 }, ["end"] = { row = 5, column = 2 } } },
    } } }, suggestion = { target = "preview", rows = { start = 2, ["end"] = 7 },
      edit = { path = "arena.rs", first_line = 1, original = { "fn old() {}" },
        start_line = 1, end_line = 1, replacement = { replacement, "" } } } })
  wait_until(function() return buffer.find_row(replica.buffer, heading) end, "missing preview heading")
  local row = buffer.find_row(replica.buffer, "fn new() {}") - 1
  local marks = vim.api.nvim_buf_get_extmarks(replica.buffer, -1, { row, 0 }, { row, -1 }, { details = true })
  eq(vim.iter(marks):any(function(mark) return mark[4].hl_group == "@keyword.rust" end), true)
  vim.cmd("redraw")
  local function displayed(line)
    local screen = vim.fn.screenpos(window, line, 1).row
    local cells = {}
    for column = 1, vim.api.nvim_win_get_width(window) do cells[column] = vim.fn.screenstring(screen, column) end
    return table.concat(cells)
  end
  local border = assert(displayed(row):match("^(.-│ )"))
  eq(vim.startswith(displayed(row - 2), border .. heading), true)
  eq(vim.startswith(displayed(row - 1), border .. hunk), true)
  eq(vim.startswith(displayed(row + 1), border .. " 1 + fn new() {}"), true)
  local blank = assert(buffer.find_row(replica.buffer, "Explanation")) - 1
  eq(buffer.line(replica.buffer, blank), "")
  local last = blank - 1
  eq(last > row + 1, true)
  local left = vim.fn.strdisplaywidth(border)
  local right = left + params.width.columns
  for index = row, blank do
    local screen = vim.fn.screenpos(window, index, 1).row - 1
    local background = index == row and removed or added
    for column = left, right - 1 do
      eq(vim.api.nvim__inspect_cell(1, screen, column)[2].background, background,
        { fail_reason = ("diff background at line %d, column %d"):format(index, column) })
    end
    eq(vim.api.nvim__inspect_cell(1, screen, left - 1)[2].background == background, false)
    eq(vim.api.nvim__inspect_cell(1, screen, right)[2].background == background, false)
  end
  local lines = buffer.lines(replica.buffer)
  eq(table.concat(lines, "", row + 1, last), replacement)
  for index = row + 2, last do
    eq(vim.startswith(displayed(index), border .. "     " .. lines[index]), true)
    local continuation = vim.api.nvim_buf_get_extmarks(replica.buffer, -1, { index - 1, 0 }, { index - 1, -1 }, { details = true })
    eq(vim.iter(continuation):any(function(mark)
      return mark[4].hl_group == "@comment.rust" and mark[3] == 0 and mark[4].end_col == #lines[index]
    end), true)
  end
  local path = vim.fs.joinpath(workspace, "arena.rs")
  vim.fn.writefile({ "fn old() {}" }, path)
  local status = require("forge.views.status")
  local commands = require("forge.document_commands").attach(replica, {
    view = "status", winbar = false,
    handler = { open = function(visual) status.action({ replica = replica }, "open", visual) end },
  })
  MiniTest.finally(function() pcall(commands.close) end)
  vim.api.nvim_set_hl(0, "Visual", { bg = 0x123456 })
  vim.api.nvim_win_set_cursor(window, { row + 1, 0 })
  keymap.feed("Vy")
  eq(vim.fn.getreg('"', 1, true), { lines[row + 1] })
  keymap.invoke("W")
  keymap.feed("j")
  vim.cmd("redraw!")
  local selected = require("forge.document_selection").selection_lines(replica)
  eq(selected, { " 1 + " .. lines[row + 1], "     " .. lines[row + 2] })
  local screen = vim.fn.screenpos(window, row + 1, 1).row
  local sign = vim.fn.strdisplaywidth(border) + 3
  eq(vim.api.nvim__inspect_cell(1, screen - 1, sign)[2].background, 0x123456)
  keymap.feed("y")
  eq(vim.fn.getreg('"', 1, true), selected)
  for _, label in ipairs({ hunk, heading }) do
    local line = assert(buffer.find_row(replica.buffer, label))
    vim.api.nvim_win_set_cursor(window, { line, 0 })
    local comments = require("forge.views.review.draft_comments")
    eq(comments.toggle_thread_fold(replica.buffer, window), true)
    eq(preview.spec.params.width, params.width)
    eq(buffer.find_row(replica.buffer, "fn new() {}"), nil)
    vim.cmd("redraw")
    eq(vim.startswith(displayed(line), border .. label), true)
    eq(comments.toggle_thread_fold(replica.buffer, window), true)
    eq(buffer.find_row(replica.buffer, "fn new() {}"), row + 1)
  end
  local jumps = {}
  require("forge.views.harness")
  stub(require("forge.views.harness.session_navigation"), "resume", function(id)
    local address = require("forge.views.review.draft_comments").message_at_cursor(window)
    eq(id, address.session_id)
    jumps[#jumps + 1] = address.stream_id
  end)
  for _, key in ipairs({ "<CR>", "." }) do
    jumps = {}
    for _, line in ipairs({ "Simplified version", "Explanation" }) do
      vim.api.nvim_win_set_cursor(window, { assert(buffer.find_row(replica.buffer, line)), 0 })
      keymap.invoke(key)
    end
    eq(jumps, { "answer", "answer" })
    for line = assert(buffer.find_row(replica.buffer, "suggestion 1-1")), blank do
      vim.api.nvim_win_set_cursor(window, { line, 0 })
      keymap.invoke(key)
      eq(jumps, { "answer", "answer" })
      eq(vim.bo.filetype, "ForgeConfirm")
      keymap.invoke("n")
    end
  end
  eq(vim.fn.bufloaded(path), 0)
  local written = {}
  local autocmd = vim.api.nvim_create_autocmd("BufWritePost", {
    callback = function(event) written[#written + 1] = event.buf end,
  })
  MiniTest.finally(function() pcall(vim.api.nvim_del_autocmd, autocmd) end)
  vim.api.nvim_win_set_cursor(window, { assert(buffer.find_row(replica.buffer, "suggestion 1-1")), 0 })
  keymap.invoke("<CR>")
  keymap.invoke("y")
  local target = vim.fn.bufnr(path)
  eq(buffer.lines(target), { replacement, "" })
  eq(vim.fn.readfile(path), { replacement, "" })
  eq(written, { target })
  eq(vim.bo[target].modified, false)
  eq(vim.api.nvim_get_current_buf(), replica.buffer)
end

T["an expanded review thread follows its active exchange through live and saved answers"] = function()
  local host, rpc = mock_client.new(), require("forge.rpc")
  local replica, questions, workspace = discussion_status(host)
  local snapshot = mock_client.recording("status-discussion-snapshot.json")
  snapshot.line_range = { 1, 1 }
  host:defer(rpc.repository_status_discussion)
  local anchor = { kind = "status", path = "source.txt", fingerprint = "raw:new:0", snapshot = snapshot }
  local thread = saved_thread(workspace, anchor, "request", "request", "42")
  host:respond(rpc.review_thread_list, { thread })
  host:defer(rpc.thread_exchange_list)
  host:defer(rpc.thread_status_get)
  local window = vim.api.nvim_get_current_win()
  questions.sync(window)
  next_mapping(host):reply({ side = "new", unchanged = true, ranges = { { 1, 1 } } })
  vim.api.nvim_win_set_cursor(window, { assert(buffer.find_row(replica.buffer, "new content")) + 1, 0 })
  local comments = require("forge.views.review.draft_comments")
  comments.toggle_thread_fold(replica.buffer, window)
  local read = host:take(rpc.thread_exchange_list)
  eq(read.spec.session_id, "origin")
  eq(read.spec.params, { input_id = "request", exchange_id = "42" })
  local exchange = { exchange_id = "42", input_id = "request", prompt = "Fix it", prompt_stream_id = "prompt",
    active_state = "running" }
  read:reply({ exchange })
  local block = mock_client.recording("discussion-progress.json")
  local reply = mock_client.recording("discussion-response.json")
  host:take(rpc.thread_status_get):reply({ exchange_id = "41", block = block, response = reply })
  local refresh = host:take(rpc.thread_exchange_list)
  eq(refresh.spec.params, { input_id = "request", exchange_id = "42" })
  refresh:reply({ exchange })
  eq(buffer.find_row(replica.buffer, reply.text), nil)
  host:publish("document_changed", { status = { kind = "working" } }, "origin")
  host:take(rpc.thread_status_get):reply({ exchange_id = "42", block = block })
  vim.api.nvim_win_set_cursor(window, { assert(buffer.find_row(replica.buffer, block.text[1])), 0 })
  eq(comments.message_at_cursor(window).target, "summary")
  host:publish("document_changed", { status = { kind = "working" } }, "origin")
  host:take(rpc.thread_status_get):reply({ exchange_id = "42", block = block,
    response = { stream_id = reply.stream_id, text = " \n" } })
  eq(buffer.find_row(replica.buffer, "Answer"), nil)
  eq(vim.fn.line("."), buffer.find_row(replica.buffer, block.text[1]))
  host:publish("document_changed", { status = { kind = "working" } }, "origin")
  local stream = host:take(rpc.thread_status_get)
  local view = require("forge.buffer")
  assert(view.set_expansion(replica, "file:1", false))
  eq(require("forge.views.status.render").apply_update(replica, discussion_update(replica, 2)).kind, "Applied")
  stream:reply({ exchange_id = "42", block = block, response = reply })
  next_mapping(host):reply(mock_client.recording("status-discussion-placement.json"))
  eq(buffer.find_row(replica.buffer, reply.text), nil)
  assert(view.set_expansion(replica, "file:1", true))
  eq(attached_text(replica, "request"), "new content")
  eq(buffer.find_row(replica.buffer, block.text[1]), nil)
  vim.api.nvim_win_set_cursor(window, { assert(buffer.find_row(replica.buffer, reply.text)), 0 })
  eq(comments.message_at_cursor(window), { session_id = "origin", exchange_id = "42", stream_id = reply.stream_id })
  host:publish("document_changed", { status = { kind = "idle" } }, "origin")
  exchange.active_state, exchange.response_stream_id, exchange.response = nil, reply.stream_id, "Saved answer"
  host:take(rpc.thread_exchange_list):reply({ exchange })
  eq(buffer.find_row(replica.buffer, block.text[1]), nil)
  eq(buffer.find_row(replica.buffer, reply.text), nil)
  eq(vim.fn.line("."), buffer.find_row(replica.buffer, "Saved answer"))
end

T["diff_discussion_keeps_a_failed_draft_and_closes_after_success"] = function()
  local blob = string.rep("a", 40)
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  host:defer(rpc.review_thread_update)
  host:handle(rpc.repository_status_discussion, function(request)
    local params = request.spec.params
    if params.operation == "capture_discussion" then
      eq(params.source.side, "new")
      request:reply(mock_client.recording("status-discussion-snapshot.json"))
    else
      eq(params.operation, "map_discussion")
      request:reply({ side = "new", ranges = params.ranges })
    end
  end)
  host:defer(rpc.active.input_get)
  host:defer(rpc.active.input_apply)
  host:defer(rpc.thread_exchange_list)
  local replica, questions = discussion_status(host)
  vim.api.nvim_win_set_cursor(0, { assert(buffer.find_row(replica.buffer, "new content")), 0 })
  questions.open(false)
  local composer = vim.api.nvim_get_current_buf()
  eq(vim.bo[composer].filetype, "ForgeDiffQuestionInput")
  eq(vim.wo.winhighlight:find("FloatBorder:", 1, true), nil)
  eq(vim.api.nvim_win_get_config(0).title[2][1], " Ask · source.txt:1 ")
  local session = require("forge.session")
  local other = session.new_harness_state()
  other.session = { id = "other", provider = "mock" }
  session.harness_by_id.other = other
  session.select_harness(other)
  session.activate_session("other", "Other model")
  vim.api.nvim_buf_set_lines(composer, 0, -1, false, { "Explain this diff." })
  keymap.invoke("<C-s>", { buffer = composer })
  local queue = host:take(rpc.active.input_get)
  eq(queue.spec.session_id, "other")
  queue:reply({ control_revision = 0 })
  local opening = host:take(rpc.active.input_apply)
  session.select_harness(session.harness_by_id.origin)
  opening:fail("Could not queue the prompt")
  eq(vim.api.nvim_get_current_buf(), composer)
  eq(buffer.line(composer, 1), "Explain this diff.")
  session.select_harness(other)
  keymap.invoke("<C-s>", { buffer = composer })
  local input = host:take(rpc.active.input_get)
  input:reply({ control_revision = 0 })
  local submit = host:take(rpc.active.input_apply)
  eq(submit.spec.session_id, "other")
  eq(submit.spec.params.action.message.authored.text, "Explain this diff.")
  eq(submit.spec.params.action.message.text:match("Selected source:\n```[^\n ]* (.*)$"),
    "source.txt#L1-L1\nnew content\n```")
  submit:reply({})
  local append = host:take(rpc.review_thread_update)
  session.select_harness(session.harness_by_id.origin)
  local action = append.spec.params.action
  eq(action.anchor.fingerprint, "raw:new:0")
  eq(action.anchor.snapshot, { blob = blob, side = "new", line_range = { 1, 1 } })
  append:reply({ thread_id = append.spec.params.thread_id, source_scope = action.source_scope,
    anchor = action.anchor, entries = { action.entry }, archived = false })
  eq(vim.api.nvim_get_current_buf(), replica.buffer)
  eq(vim.api.nvim_buf_is_valid(composer), false)
  eq(type(buffer.find_row(replica.buffer, "Explain this diff.")), "number")
end

T["saved_diff_discussion_loads_messages_only_on_expansion"] = function()
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  host:defer(rpc.review_thread_list)
  host:defer(rpc.thread_exchange_list)
  local replica, questions, workspace = discussion_status(host)
  local thread = saved_thread(workspace, nil, "discussion", "opening", "42")
  thread.anchor.line_range = { 12, 14 }
  local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
  questions.sync(vim.api.nvim_get_current_win())
  eq(#host.requests, 1)
  local list = host:take(rpc.review_thread_list)
  eq(list.spec.params, { scope = { kind = "worktree", workspace = workspace, head = "abc" } })
  eq(list.spec.session_id, nil)
  list:reply({ thread })
  local row = assert(buffer.find_row(replica.buffer, "new content")) + 1
  local namespace = vim.api.nvim_get_namespaces().ForgeDraftComments
  local header = vim.api.nvim_buf_get_extmarks(replica.buffer, namespace, { row - 1, 0 }, { row - 1, -1 },
    { details = true })
  assert(vim.iter(header):any(function(mark)
    return vim.iter(mark[4].virt_text or {}):any(function(segment)
      return segment[1]:find("Ask • source.txt:12-14", 1, true) ~= nil
    end)
  end), "restored diff card omitted its saved line range")
  host:expect_no_request(rpc.thread_exchange_list)
  vim.api.nvim_win_set_cursor(0, { row, 0 })
  eq(require("forge.views.review.draft_comments").toggle_thread_fold(replica.buffer, vim.api.nvim_get_current_win()), true)
  local exchanges = host:take(rpc.thread_exchange_list)
  eq(exchanges.spec.session_id, "origin")
  eq(exchanges.spec.params, { input_id = "opening", exchange_id = "42" })
  exchanges:reply({ { exchange_id = "42", input_id = "opening", prompt = "Saved prompt", prompt_stream_id = "question",
    response = "Saved answer", response_stream_id = "answer" } })
  eq(type(buffer.find_row(replica.buffer, "Saved prompt")), "number")
  local answer = assert(buffer.find_row(replica.buffer, "Saved answer"))
  vim.api.nvim_win_set_cursor(0, { answer, 0 })
  local address
  require("forge.views.harness")
  stub(require("forge.views.harness.session_navigation"), "resume", function(id)
    eq(id, "origin")
    address = require("forge.views.review.draft_comments").message_at_cursor(vim.api.nvim_get_current_win())
  end)
  eq(require("forge.shared.inline_thread").jump(vim.api.nvim_get_current_win()), true)
  eq(address, { session_id = "origin", exchange_id = "42", stream_id = "answer" })
end

T["cross_session_reply_survives_the_next_turn"] = function()
  local host, rpc = mock_client.new(), require("forge.rpc")
  local replica, questions, workspace = discussion_status(host)
  local thread = saved_thread(workspace)
  local change = { session_id = "receiver", input_id = "edit", prompt = "Fix it" }
  thread.entries[2] = change
  host:respond(rpc.review_thread_list, { thread })
  local exchange
  host:handle(rpc.thread_exchange_list, function(request)
    if request.spec.session_id == "origin" then
      request:reply({ { input_id = "opening", exchange_id = "1", prompt = "Why?", response = "First answer" } })
    else
      eq(request.spec.params.input_id, "edit")
      request:reply({ vim.deepcopy(exchange) })
    end
  end)
  local window = vim.api.nvim_get_current_win()
  questions.sync(window)
  vim.api.nvim_win_set_cursor(window, { assert(buffer.find_row(replica.buffer, "new content")) + 1, 0 })
  local comments = require("forge.views.review.draft_comments")
  comments.toggle_thread_fold(replica.buffer, window)
  eq(type(buffer.find_row(replica.buffer, "Fix it")), "number")

  exchange = { input_id = "edit", exchange_id = "42", prompt = "Fix it", active_state = "running" }
  change.exchange_id = "42"
  host:respond(rpc.review_thread_update, thread)
  host:defer(rpc.thread_status_get)
  host:publish("input_changed", {}, "receiver")
  local progress = host:take(rpc.thread_status_get)
  -- The receiver has already started an unrelated exchange when the status read arrives.
  exchange.active_state, exchange.response, exchange.response_stream_id = nil, "Saved reply", "answer"
  host:respond(rpc.thread_status_get, nil)
  progress:reply({ exchange_id = "43", block = mock_client.recording("discussion-progress.json"),
    response = { stream_id = "other", text = "Unrelated reply" } })
  isolation.drain_scheduled_work()
  eq(buffer.find_row(replica.buffer, "Unrelated reply"), nil)
  eq(type(buffer.find_row(replica.buffer, "First answer")), "number")
  local answer = assert(buffer.find_row(replica.buffer, "Saved reply"), buffer.text(replica.buffer))
  vim.api.nvim_win_set_cursor(window, { answer, 0 })
  eq(comments.message_at_cursor(window), { session_id = "receiver", exchange_id = "42", stream_id = "answer" })
end

T["restored discussions keep a later answer below an intervening change request"] = function()
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  local replica, questions, workspace = discussion_status(host)
  local thread = saved_thread(workspace)
  thread.entries[2] = { session_id = "other", input_id = "change", exchange_id = "9", prompt = "Change this" }
  thread.entries[3] = { session_id = "origin", input_id = "follow", exchange_id = "2", prompt = "What next?" }
  host:respond(rpc.review_thread_list, { thread })
  host:defer(rpc.thread_exchange_list)
  local markdown = "## Next step\n\n```lua source.lua#L1-L1\nreturn true\n```"
  host:handle(rpc.markdown_preview, function(request)
    local params = request.spec.params
    if params.source == markdown then
      request:reply({ generation = params.generation, block = { id = params.id,
        text = { "Next step", "source.lua:1", "return true" }, metadata = {} } })
    end
  end)
  local window = vim.api.nvim_get_current_win()
  questions.sync(window)
  vim.api.nvim_win_set_cursor(window, { assert(buffer.find_row(replica.buffer, "new content")) + 1, 0 })
  require("forge.views.review.draft_comments").toggle_thread_fold(replica.buffer, window)
  local reads = {}
  for _ = 1, 3 do
    local request = host:take(rpc.thread_exchange_list)
    reads[request.spec.params.input_id] = request
  end
  reads.follow:reply({ { input_id = "follow", exchange_id = "2", prompt = "What next?", response = markdown } })
  reads.change:reply({ { input_id = "change", exchange_id = "9", prompt = "Change this", response = "Changed" } })
  reads.opening:reply({ { input_id = "opening", exchange_id = "1", prompt = "Why?", response = "First answer" } })
  wait_until(function() return buffer.find_row(replica.buffer, "source.lua:1") end, "missing follow-up preview")
  local text = buffer.text(replica.buffer)
  eq(text:find("First answer.*Change this.*Changed.*What next%?.*Next step.*source%.lua:1.*return true") ~= nil, true)
end

T["discussion progress and prompt rows address distinct parts of the same exchange"] = function()
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  local replica, questions, workspace = discussion_status(host)
  local thread = saved_thread(workspace, nil, "discussion", "earlier", "41")
  thread.entries[2] = { session_id = "origin", input_id = "current", exchange_id = "42", prompt = "Current question" }
  local block = mock_client.recording("discussion-progress.json")
  host:respond(rpc.review_thread_list, { thread })
  host:handle(rpc.thread_exchange_list, function(request)
    if request.spec.params.input_id == "earlier" then
      request:reply({ { exchange_id = "41", input_id = "earlier", prompt = "Earlier question",
        prompt_stream_id = "first", response = "Earlier answer" } })
    else
      request:reply({ { exchange_id = "42", input_id = "current", prompt = "Current question",
        prompt_stream_id = "second", active_state = "running" } })
    end
  end)
  host:respond(rpc.thread_status_get, { exchange_id = "42", block = block })
  local window = vim.api.nvim_get_current_win()
  questions.sync(window)
  vim.api.nvim_win_set_cursor(window, { assert(buffer.find_row(replica.buffer, "new content")) + 1, 0 })
  local comments = require("forge.views.review.draft_comments")
  comments.toggle_thread_fold(replica.buffer, window)
  wait_until(function() return buffer.find_row(replica.buffer, block.text[1]) ~= nil end, "missing working row")
  local function address(label)
    vim.api.nvim_win_set_cursor(window, { assert(buffer.find_row(replica.buffer, label)), 0 })
    return comments.message_at_cursor(window)
  end
  eq(address("Current question"), {
    session_id = "origin", exchange_id = "42", stream_id = "second", target = "prompt",
  })
  eq(address(block.text[1]), {
    session_id = "origin", exchange_id = "42", stream_id = "second", target = "summary",
  })
  local reply = mock_client.recording("discussion-response.json")
  local fork = "origin"
  host:defer(rpc.thread_status_get)
  host:publish("document_changed", { status = { kind = "working" } }, fork)
  host:take(rpc.thread_status_get):reply({ exchange_id = "42", block = block, response = reply })
  eq(buffer.find_row(replica.buffer, block.text[1]), nil)
  eq(vim.fn.line("."), buffer.find_row(replica.buffer, reply.text))
  eq(comments.message_at_cursor(window), { session_id = fork, exchange_id = "42", stream_id = reply.stream_id })
  eq(type(buffer.find_row(replica.buffer, "Earlier answer")), "number")
end

T["archive from an answer targets its review thread and waits for confirmation"] = function()
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  local errors = notify.capture({ notifications = true })
  local replica, questions, workspace = discussion_status(host)
  local thread = saved_thread(workspace)
  host:respond(rpc.review_thread_list, { thread })
  host:respond(rpc.thread_exchange_list, { { exchange_id = "1", input_id = "opening", prompt = "Why?", response = "Answer text" } })
  host:defer(rpc.review_thread_update)
  local window = vim.api.nvim_get_current_win()
  questions.sync(window)
  local row = assert(buffer.find_row(replica.buffer, "new content")) + 1
  vim.api.nvim_win_set_cursor(window, { row, 0 })
  require("forge.views.review.draft_comments").toggle_thread_fold(replica.buffer, window)
  local answer = assert(buffer.find_row(replica.buffer, "Answer text"))
  vim.api.nvim_win_set_cursor(window, { answer, 0 })
  local function archive()
    require("forge.views.status").stash_action({ diff_questions = questions }, "stash_drop", false)
    return host:take(rpc.review_thread_update)
  end
  local request = archive()
  eq(request.spec.session_id, nil)
  eq(request.spec.params.thread_id, thread.thread_id)
  eq(request.spec.params.action, { kind = "archive" })
  request:fail("Archive failed")
  eq(errors:messages(), { "Archive failed" })
  eq(buffer.find_row(replica.buffer, "Answer text"), answer)
  archive():reply(vim.tbl_extend("force", thread, { archived = true }))
  eq(buffer.find_row(replica.buffer, "Answer text"), nil)
  eq(buffer.find_row(replica.buffer, "new content"), row - 1)
  eq(vim.api.nvim_win_get_cursor(window), { row - 1, 0 })
end

T["replying from another active session adds to the same review thread"] = function()
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  host:respond(rpc.active.input_get, { control_revision = 8, messages = {} })
  host:defer(rpc.active.input_apply)
  host:defer(rpc.review_thread_update)
  local replica, questions, workspace = discussion_status(host)
  local thread = saved_thread(workspace)
  thread.entries[1].session_id = "earlier-session"
  host:respond(rpc.review_thread_list, { thread })
  host:respond(rpc.thread_exchange_list, {
    { exchange_id = "1", input_id = "opening", prompt = "Why?", response = "First answer" },
  })
  local window = vim.api.nvim_get_current_win()
  questions.sync(window)
  local row = assert(buffer.find_row(replica.buffer, "new content")) + 1
  vim.api.nvim_win_set_cursor(window, { row, 0 })
  require("forge.views.review.draft_comments").toggle_thread_fold(replica.buffer, window)
  vim.api.nvim_win_set_cursor(window, { assert(buffer.find_row(replica.buffer, "First answer")), 0 })
  questions.open(false)
  local composer = vim.api.nvim_get_current_buf()
  vim.cmd("stopinsert")
  vim.api.nvim_buf_set_lines(composer, 0, -1, false, { "Please make the change." })
  keymap.invoke("<C-s>", { buffer = composer })
  local submit = host:take(rpc.active.input_apply)
  eq(submit.spec.session_id, "origin")
  submit:reply({})
  local append = host:take(rpc.review_thread_update).spec.params
  eq({ append.thread_id, append.action.entry.session_id, append.action.entry.prompt },
    { thread.thread_id, "origin", "Please make the change." })
end

T["reference_rows_fit_the_window_and_expand_again"] = function()
  local renderer = require("forge.views.status.render")
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local replica = renderer.open("reference-width", {})
  MiniTest.finally(function() pcall(renderer.close, replica) end)
  local commit = { summary = {
    { text = "91dfedf ", capture = "ForgeStatusObjectId" },
    { text = "main ", capture = "ForgeStatusPR" },
    { text = "界abc", capture = "ForgeStatusPR" },
  } }
  local snapshot = fixture.snapshot(replica.document, { context = {
    workspace = vim.fn.getcwd(), head = commit, upstream = commit, push = commit, issues = {}, recent = {},
  } })
  local width = 24
  stub(require("forge.width"), "capture", function() return { columns = width } end)
  renderer.resize(replica, 0)
  eq(renderer.apply_snapshot(replica, snapshot).kind, "Applied")
  local function expect_rows(suffix)
    for _, label in ipairs({ "Head:   ", "Merge:  ", "Push:   " }) do
      local row = assert(buffer.find_row(replica.buffer, label))
      eq(buffer.line(replica.buffer, row), label .. suffix)
    end
  end
  expect_rows("91dfedf main 界…")
  width = 18
  renderer.resize(replica, 0)
  expect_rows("91dfedf m…")
  width = 26
  renderer.resize(replica, 0)
  expect_rows("91dfedf main 界abc")
end

T["commit command carries the parent socket without a server field"] = function()
  local commit = require("forge.integrations.commit")
  local parent = [[\\.\pipe\studio name's "inbox"]]
  stub(vim, "v", setmetatable({ servername = parent }, { __index = vim.v }))
  local action
  stub(require("forge.git.write"), "execute", function(_, received) action = received end)
  MiniTest.finally(function()
    if commit._active then
      commit._active.aborted = true
      pcall(commit._finish, 1)
    end
  end)
  commit.commit({ win = vim.api.nvim_get_current_win(), workspace = temp.directory("commit-socket") })
  wait_until(function() return action ~= nil end, "missing Git editor action")
  local keys = vim.tbl_keys(action)
  table.sort(keys)
  eq(keys, { "amend", "command", "kind" })
  local expected = vim.fn.shellescape(("lua require('forge.integrations.commit').client(%q)"):format(parent))
  assert(action.command:find(expected, 1, true))
end

T["merge_about_and_commit_editor_use_git_message"] = function()
  local ai = require("forge.integrations.ai_commit")
  local context = require("forge.views.status.status_context")
  local renderer = require("forge.views.status.render")
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local workspace = temp.directory("merge-message")
  local subject = "Merge branch 'main' into topic"
  local info = { workspace = workspace, merge = { subject = subject }, issues = {}, recent = {} }
  local replica = renderer.open("merge-message", {})
  MiniTest.finally(function() pcall(renderer.close, replica) end)
  assert(renderer.apply_snapshot(replica, fixture.snapshot(replica.document, { context = info })).kind == "Applied")
  assert(buffer.find_row(replica.buffer, subject), "first frame omitted Git's merge subject")
  local calls = 0
  ai.ensure = function() calls = calls + 1 end
  local owner = context.attach({ document_id = replica.document, workspace = workspace, get_info = function() return info end,
    is_alive = function() return true end, capture_input = function() end, is_input_current = function() return true end,
    present = function(value) renderer.present_context(replica, value) end })
  MiniTest.finally(function() owner.close() end)
  owner.refresh()
  MiniTest.expect.equality(calls, 0)
  MiniTest.expect.equality(owner.about.message, subject)

  local commit = require("forge.integrations.commit")
  local gitdir = temp.directory("private-worktree-gitdir")
  vim.fn.writefile({ string.rep("a", 40) }, gitdir .. "/MERGE_HEAD")
  local target = gitdir .. "/COMMIT_EDITMSG"
  local prepared = { "", "Hook-authored message", "", "Body from prepare-commit-msg.", "", "# Conflicts:", "#\tfile" }
  vim.fn.writefile(prepared, target)
  local populated = {}
  ai.populate_commit_buffer_when_ready = function(_, _, explicit) populated[#populated + 1] = explicit == true end
  commit._active = { win = vim.api.nvim_get_current_win(), root = workspace, trace = { started = vim.uv.hrtime() } }
  MiniTest.finally(function() commit._active = nil end)
  commit.editor(target, "", true)
  MiniTest.expect.equality(populated, {})
  MiniTest.expect.equality(buffer.lines(vim.api.nvim_get_current_buf()), prepared)
  keymap.invoke("<C-a>")
  MiniTest.expect.equality(populated, { true })
  info.merge = nil
  owner.refresh()
  MiniTest.expect.equality(calls, 1)
end

T["failed pull request lookups are reported while absent pull requests stay quiet"] = function()
  local gh = require("github.gh")
  local info = { branch = "orchard", issues = {}, recent = {} }
  local presentation
  local owner = require("forge.views.status.status_context").attach({ document_id = "lookup", workspace = "orchard",
    get_info = function() return info end, is_alive = function() return true end,
    capture_input = function() end, is_input_current = function() return true end,
    present = function(value) presentation = value end })
  MiniTest.finally(owner.close)
  require("forge").setup({ about_auto_generate = false })
  local notices = notify.capture()
  local reply
  stub(gh, "_backend", { system_async = function(_, _, callback) callback(reply) end })
  local function lookup(output)
    notices:clear()
    reply = { code = 1, stdout = "", stderr = output, output = output }
    owner.refresh()
    return { presentation.pr.state, notices:messages() }
  end
  eq(lookup("connection refused"), { "error", { "Status pull request lookup failed: connection refused" } })
  eq(lookup("connection refused"), { "error", {} })
  eq(lookup("no git remotes found"), { "none", {} })
  notices:clear()
  reply = { code = 0, stdout = "[]", stderr = "", output = "[]" }
  owner.refresh()
  eq({ presentation.pr.state, notices:messages() }, { "none", {} })
  info.branch = nil
  eq(lookup("could not determine current branch"), { "none", {} })
end

T["commit_editor_preserves_manual_text_and_regenerates_amendments"] = function()
  dofile("nvim/plugins/forge/tests/support/provider_catalog.lua").install()
  local commit = require("forge.integrations.commit")
  local ai_commit = require("forge.integrations.ai_commit")

  local utility_settings = require("forge.integrations.utility_settings")
  utility_settings.request = function(_, _, callback)
    callback({ settings = { provider = "fixture_alpha", models = {
      fixture_alpha = { model = "fixture-model", thinking = "low" },
      fixture_beta = { model = "fixture-model", thinking = "low" },
    } } })
  end
  MiniTest.finally(function() commit._active = nil end)
  local request_list = {}
  ai_commit.reset_provider()
  ai_commit.set_provider({ request_async = function(params, callback)
    request_list[#request_list + 1] = { params = params, callback = callback }
  end })

  local workspace = temp.directory("commit-editor")
  local target = workspace .. "/COMMIT_EDITMSG"
  vim.fn.writefile({}, target)
  ai_commit.ensure(workspace, { ref = "HEAD" })
  local window = vim.api.nvim_get_current_win()
  commit._active = { win = window, root = workspace, trace = { started = vim.uv.hrtime() } }
  commit.editor(target, "", false)
  local editor = vim.api.nvim_win_get_buf(window)
  assert(#request_list == 1, "commit editor duplicated generation")
  assert(request_list[1].params.operation == "generate" and request_list[1].params.comparison == "status")
  buffer.set(editor, { "user authored commit" })
  request_list[1].callback({ state = "ready", fingerprint = "same-content", message = "generated commit" })
  eq(buffer.line(editor, 1), "user authored commit")
  keymap.invoke("<C-c><C-c>")
  eq(vim.fn.readfile(target), { "user authored commit" })

  local amend = workspace .. "/AMEND_EDITMSG"
  vim.fn.writefile({ "user authored commit" }, amend)
  commit._active = { win = window, root = workspace, amend = true, trace = { started = vim.uv.hrtime() } }
  commit.editor(amend, "", false)
  editor = vim.api.nvim_win_get_buf(window)
  assert(buffer.line(editor, 1) == "user authored commit",
    "amend did not preload the latest commit message")
  keymap.invoke("<C-a>")
  assert(request_list[2].params.comparison == "latest_commit",
    "amend regeneration did not select the latest commit")
  request_list[2].callback({ state = "ready", message = "AI amended message" })
  assert(buffer.line(editor, 1) == "AI amended message",
    "amend regeneration did not replace the message")
  vim.api.nvim_buf_set_lines(editor, 0, 1, false, { "updated commit message" })
  keymap.invoke("<C-a>")
  assert(buffer.line(editor, 1):find("Generating with ", 1, true) ~= nil,
    "pending amend omitted generation progress")
  keymap.invoke("<C-q>")
end

T["manual_commit_draft_survives_a_shared_about_response"] = function()
  local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
  local generation = require("forge.integrations.ai_commit")
  local workspace = temp.directory("commit-draft")
  stub(require("forge.integrations.utility_settings"), "request", function(_, _, callback)
    callback({ settings = { provider = "mock", models = { mock = { model = "fixture-model" } } } })
  end)
  local pending = {}
  stub(require("forge.integrations.text_generation"), "request", function(_, callback)
    pending[#pending + 1] = callback
    return function() end
  end)

  local about, submitted
  local release = generation.ensure(workspace, {}, function(result) about = result.message end)
  MiniTest.finally(function() pcall(release) end)
  local origin = vim.api.nvim_get_current_buf()
  local directory = string.rep("a", vim.api.nvim_win_get_width(0))
  vim.api.nvim_create_autocmd("FileType", {
    pattern = "gitcommit", once = true, command = "runtime syntax/gitcommit.vim",
  })
  require("forge.views.status.commit_draft").open(vim.api.nvim_get_current_win(), workspace, nil, {
    { section = "staged", path = "tracked.txt", change = "modified", untracked = false,
      header = { { text = "Modified", capture = "ForgeStatusFileModified" } } },
    { section = "staged", path = directory .. "/notes.txt", change = "added", untracked = false,
      header = { { text = "New", capture = "ForgeStatusFileNew" } } },
  }, function(message) submitted = message end)
  eq(#pending, 1)
  eq(buffer.line(0, 1):find("Generating with fixture-model", 1, true) ~= nil, true)
  keymap.feed("imanual subject<Esc>")
  pending[1]({ state = "ready", message = "generated subject" })
  eq(about, "generated subject")
  eq(buffer.lines(0), { "manual subject", "", "# Changes to be committed:",
    "# modified:   tracked.txt", "# new file:   …/notes.txt" })
  local marks = vim.api.nvim_buf_get_extmarks(0, -1, { 3, 2 }, { 3, 2 }, { details = true })
  eq(marks[1][4].hl_group, "ForgeStatusFileModified")
  eq(vim.fn.synIDattr(vim.fn.synIDtrans(vim.fn.synID(1, 1, 1)), "name"), "gitcommitFirstLine")
  eq(vim.fn.synIDattr(vim.fn.synID(3, 3, 1), "name"), "ForgeStatusHeader")
  keymap.invoke("<C-c><C-c>")
  eq(submitted, "manual subject")
  eq(vim.api.nvim_get_current_buf(), origin)
end

local function revision_source()
  local root = temp.directory("diffreview-file-revision-root")
  local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
  stub(require("forge.git.process"), "root", function(_, callback) callback(root) end)
  require("forge").setup({ about_auto_generate = false })
  ---@param relpath string
  ---@return string[]
  local function original_lines(relpath)
    return { "alpha " .. relpath, "old " .. relpath, "omega " .. relpath }
  end
  local host = mock_client.new()
  host:handle("repository.source.document", function(request)
    local params = request.spec.params
    if params.operation ~= "open" then request:reply({ closed = true }) return end
    local path = vim.base64.decode(params.path)
    if params.revision == "missingrev" then
      request:fail("revision unavailable: " .. params.revision)
      return
    end
    local object = params.revision == "feature" and "fff5678" or "abc1234"
    request:reply({ object = object, title = path .. " @ " .. object, state = { state = "ready" }, more = false,
      snapshot = { document = params.document, revision = 1, block = { { id = "historical", text = original_lines(path),
        metadata = { target = {}, decoration = {}, editable_region = {}, visible_decoration = {} } } } } })
  end)
  return root, host
end

---@param expected_name string
---@param expected_cursor_text string
---@return integer buf
local function assert_revision_buffer(expected_name, expected_cursor_text)
  local buf = vim.api.nvim_get_current_buf()
  local name = vim.api.nvim_buf_get_name(buf)
  assert(vim.startswith(name, expected_name), "wrong revision buffer name: " .. name)
  assert(vim.bo[buf].buftype == "nowrite", "revision buffer must be nowrite")
  assert(vim.bo[buf].readonly, "revision buffer must be readonly")
  assert(not vim.bo[buf].modifiable, "revision buffer must not be modifiable")
  local row = vim.api.nvim_win_get_cursor(0)[1]
  local line = buffer.line(buf, row)
  assert(line == expected_cursor_text, ("cursor on %q, expected %q"):format(line, expected_cursor_text))
  return buf
end

---@param buf integer
---@param needle string
---@return integer row
local function row_containing(buf, needle)
  return assert(buffer.find_row(buf, needle), "missing row: " .. needle .. "\n" .. buffer.text(buf))
end

local function open_revision_status()
  local root, host = revision_source()
  vim.fn.writefile({ "first", "NEW a.txt" }, root .. "/a.txt")
  vim.fn.writefile({ "first", "NEW b.txt" }, root .. "/b.txt")
  local fixture = dofile(vim.fn.getcwd() .. "/nvim/plugins/forge/tests/support/status_fixture.lua")
  local status = require("forge.views.status")
  ---@param target_list {id: string, start_row: integer, end_row: integer}[]
  ---@return table
  local function metadata(target_list)
    local target = {}
    for _, entry in ipairs(target_list) do
      target[#target + 1] = {
        id = entry.id,
        range = { start = { row = entry.start_row, column = 0 }, ["end"] = { row = entry.end_row, column = 0 } },
      }
    end
    return { target = target, decoration = {}, editable_region = {}, visible_decoration = {}, fold = {}, gutter = {} }
  end

  ---@param document string
  ---@return table
  local function native_status_snapshot(document)
    local snapshot = fixture.snapshot(document)
    snapshot.file = { fixture.file("a.txt", 1), fixture.file("b.txt", 2), fixture.file("c.txt", 3) }
    snapshot.file[3].section = "staged"
    for _, file in ipairs(snapshot.file) do
      file.stats = { state = "exact", added = 1, deleted = 1 }
      file.header = fixture.header(file.path, 1, 1)
    end
    snapshot.section = { { kind = "unstaged", file = { 1, 2 } }, { kind = "staged", file = { 3 } } }
    return snapshot
  end
  host:handle("repository.status.document", function(request)
    local params = request.spec.params
    if params.operation == "stash_list" then request:reply({}) return end
    if params.operation == "open" then
      request:reply(native_status_snapshot(params.document))
    elseif params.operation == "demand" then
      local id = params.input.location.id
      local name = ({ "a", "b", "c" })[id]
      local body_page = fixture.body(params.input.document, { "old " .. name .. ".txt", "NEW " .. name .. ".txt" })
      body_page.file, body_page.snapshot.document = id, "body:" .. id .. ":1"
      body_page.snapshot.block[1].id = name .. "-hunk"
      body_page.snapshot.block[1].metadata = metadata({ { id = name .. "-deleted", start_row = 0, end_row = 1 },
        { id = name .. "-added", start_row = 1, end_row = 2 } })
      request:reply(body_page)
    elseif params.operation == "close_view" or params.operation == "refresh" then
      request:reply(nil)
    elseif params.operation == "open_target" then
      local target = params.input.location.target
      local name = target:match("^([abc])%-")
      if name then
        local path = name .. ".txt"
        request:reply({
          id = "open-file-" .. target, kind = "open_file", document = params.input.document,
          revision = params.input.revision, view = params.input.view, sequence = params.input.sequence,
          path = root .. "/" .. path, row = 1, column = 0,
        })
      else
        request:fail("unexpected status target: " .. tostring(target))
      end
    elseif params.operation == "close" then
      request:reply({ closed = true })
    else
      error("unexpected native status operation: " .. params.operation)
    end
  end)
  vim.wo.number, vim.wo.relativenumber = true, true
  local status_state = status.open()
  wait_until(function()
    return status_state.replica and buffer.find_row(status_state.replica.buffer, "Unstaged changes (2)") ~= nil
  end, "status did not render")
  return status_state.replica.buffer, root
end

local function open_changed_line(status_buf, path, prefix)
  vim.api.nvim_win_set_buf(0, status_buf)
  vim.api.nvim_win_set_cursor(0, { row_containing(status_buf, path .. " +1 -1"), 0 })
  keymap.invoke("<Tab>", { buffer = status_buf })
  local text = prefix .. " " .. path
  wait_until(function() return buffer.find_row(status_buf, text) end, path .. " hunk did not expand")
  vim.api.nvim_win_set_cursor(0, { row_containing(status_buf, text), 0 })
  keymap.invoke("<CR>", { buffer = status_buf })
end

T["standalone Status has a resolvable buffer URI"] = function()
  local status = open_revision_status()
  eq(vim.uri_to_bufnr(vim.uri_from_bufnr(status)), status)
end

T["revision names preserve paths with spaces and URI delimiters"] = function()
  local root = revision_source()
  require("forge").open_file_revision(root .. "/a b@c#d.txt", "feature")
  wait_until(function() return vim.startswith(vim.api.nvim_buf_get_name(0), "FileRevision://") end,
    "revision did not open")
  eq(vim.uri_to_bufnr(vim.uri_from_bufnr(0)), vim.api.nvim_get_current_buf())
end

T["explicit revision reuses its read-only buffer and clears the winbar on return"] = function()
  local root = revision_source()
  local origin = vim.api.nvim_get_current_buf()
  local function open()
    require("forge.source_document").open({ workspace = root, path = "a.txt", revision = "HEAD", line = 2, column = 4 })
  end
  open()
  wait_until(function() return vim.startswith(vim.api.nvim_buf_get_name(0), "FileRevision://") end, "revision did not open")
  local index_buf = assert_revision_buffer("FileRevision://a.txt@abc1234", "old a.txt")
  eq(vim.api.nvim_win_get_cursor(0), { 2, 4 })
  assert(
    vim.wo.winbar:find("a.txt @ abc1234", 1, true) ~= nil,
    "revision winbar header missing: " .. vim.wo.winbar
  )
  vim.api.nvim_win_set_buf(0, origin)
  assert(
    vim.wo.winbar:find("read-only revision", 1, true) == nil,
    "winbar header must clear when leaving the revision buffer, got: " .. vim.wo.winbar
  )
  assert(vim.api.nvim_buf_is_valid(index_buf), "revision buffer must stay alive when hidden")
  assert(vim.api.nvim_buf_is_loaded(index_buf), "revision buffer must stay loaded when hidden")
  assert(vim.bo[index_buf].buflisted, "revision buffer must stay listed when hidden")
  open()
  wait_until(function() return vim.api.nvim_get_current_buf() == index_buf end, "revision buffer was not reused")
end

T["missing staged deletion warns and stays in Status"] = function()
  local status_buf = open_revision_status()
  local notices = notify.capture({ notifications = true })
  vim.api.nvim_win_set_buf(0, status_buf)
  if not buffer.find_row(status_buf, "c.txt +1 -1") then
    vim.api.nvim_win_set_cursor(0, { row_containing(status_buf, "Staged changes (1)"), 0 })
    keymap.invoke("<Tab>", { buffer = status_buf })
  end
  wait_until(function() return buffer.find_row(status_buf, "c.txt +1 -1") ~= nil end, "staged section did not expand")
  open_changed_line(status_buf, "c.txt", "old")
  wait_until(function() return #notices > 0 end, "missing file was not reported")
  assert(notices[1].message:find("c.txt", 1, true))
  eq(vim.api.nvim_get_current_buf(), status_buf)
end

T["added_line_opens_worktree_and_respects_window_overrides"] = function()
  local status_buf = open_revision_status()
  vim.api.nvim_win_set_buf(0, status_buf)
  MiniTest.expect.equality({ vim.wo.number, vim.wo.relativenumber }, { false, false })
  vim.api.nvim_create_autocmd("BufWinEnter", { pattern = "a.txt", once = true, callback = function()
    vim.opt_local.number = false
  end })
  open_changed_line(status_buf, "a.txt", "NEW")
  wait_until(function()
    return vim.api.nvim_buf_get_name(vim.api.nvim_get_current_buf()):find("a.txt", 1, true) ~= nil
      and not vim.startswith(vim.api.nvim_buf_get_name(0), "FileRevision://")
  end, "open on added line did not edit the working-tree file")
  MiniTest.expect.equality({ vim.wo.number, vim.wo.relativenumber }, { false, true })
end

T["Enter and dot open the closest worktree line and comma returns to the diff"] = function()
  local status_buf, root = open_revision_status()
  local path = vim.fs.joinpath(root, "a.txt")
  vim.fn.writefile({ "Revised schedule" }, path)
  local window = vim.api.nvim_get_current_win()
  open_changed_line(status_buf, "a.txt", "NEW")
  local function at_source()
    return vim.fs.normalize(vim.api.nvim_buf_get_name(0)) == vim.fs.normalize(path)
  end
  local row = row_containing(status_buf, "NEW a.txt")
  for _, key in ipairs({ "<CR>", "." }) do
    if key == "." then keymap.invoke(key, { buffer = status_buf }) end
    wait_until(at_source, "diff row did not open the working file")
    eq(vim.api.nvim_win_get_cursor(0), { 1, 0 })
    vim.cmd("normal! m'$")
    keymap.invoke(",")
    eq(vim.api.nvim_get_current_win(), window)
    eq(vim.api.nvim_get_current_buf(), status_buf)
    eq(vim.api.nvim_win_get_cursor(0), { row, 0 })
  end
end

T["file_revision_command_resolves_short_sha_and_quits"] = function()
  local root = revision_source()
  require("forge").open_file_revision(root .. "/a.txt", "feature")
  wait_until(function()
    return vim.api.nvim_buf_get_name(vim.api.nvim_get_current_buf()):find("@fff5678", 1, true) ~= nil
  end, "open_file_revision did not open the requested revision")
  assert_revision_buffer("FileRevision://a.txt@fff5678", "alpha a.txt")
  local q_buf = vim.api.nvim_get_current_buf()
  keymap.invoke("q", { buffer = q_buf })
  assert(not vim.api.nvim_buf_is_valid(q_buf), "q did not close the revision buffer")
end

T["file_revision_reports_missing_revision_and_arguments"] = function()
  local root = revision_source()
  local forge = require("forge")
  local captured_notifications = notify.capture()
  local function saw_notification_containing(needle)
    for _, notification in ipairs(captured_notifications) do
      if notification.message:find(needle, 1, true) then return true end
    end
    return false
  end
  forge.open_file_revision(root .. "/a.txt", "missingrev")
  wait_until(function() return saw_notification_containing("missingrev") end, "missing revision error not notified")

  captured_notifications:clear()
  forge.open_file_revision("", "")
  wait_until(function() return saw_notification_containing("requires a file and a revision") end, "empty args not rejected")
end

T["revision_commands"] = function()
  local client = require("forge.client")
  local builder = require("forge.builder")
  local host_count, harness_count, page_count = 0, 0, 0
  local expected = {}
  for index = 1, 20000 do expected[index] = string.format("branch-%05d-with-a-long-name-for-paging", index) end
  local packed = table.concat(expected, "\0") .. "\0"
  local initialized = false

  MiniTest.finally(function() pcall(client._host_reset_for_test) end)
  local plugin = dofile("nvim/lua/plugins/forge.lua")[1]
  plugin.config(nil, { harness = { provider = "mock" }, log_level = "none", diff_logging = false })
  stub(builder, "acquire_executable", function(done)
    done({ path = "injected-forge", release = function() end })
  end)
  client._host_set_launcher_for_test(function(_, options, on_exit)
    host_count = host_count + 1
    local function emit(id, result)
      options.stdout(nil, vim.json.encode({ id = id, result = result }) .. "\n")
    end
    return {
      write = function(_, bytes)
        if bytes == nil then
          vim.schedule(function() on_exit({ code = 0 }) end)
          return
        end
        local request = vim.json.decode(bytes)
        if request.method == "host.transport.consumed" then return end
        if request.method == "host.initialize" then
          assert(request.params.protocol_version == require("forge.protocol").VERSION)
          assert(request.params.provider == nil and request.params.data_root == nil)
          emit(request.id, { protocol_version = require("forge.protocol").VERSION,
            provider_registry = dofile("nvim/plugins/forge/tests/support/provider_catalog.lua").registry() })
        elseif request.method == "git.initialize" then
          emit(request.id, { state = "bypassed" })
        elseif request.method == "repository.revision.list" then
          page_count = page_count + 1
          local offset = request.params.offset or 0
          local next_offset = math.min(offset + 128 * 1024, #packed)
          emit(request.id, {
            repository = "repository-fixture", reference_digest = string.rep("1", 64),
            revision = 1, offset = offset, next_offset = next_offset, total_bytes = #packed,
            count = #expected, truncated = false, data = vim.base64.encode(packed:sub(offset + 1, next_offset)),
          })
        elseif request.method == "session.initialize" then
          harness_count = harness_count + 1
          emit(request.id, { session = { id = "shared-host" } })
        else error("unexpected shared-host method " .. request.method) end
      end,
      kill = function() end,
    }
  end)
  vim.fn.systemlist = function() error("suggestion executed synchronous Git") end
  local first = vim.fn.getcompletion("ForgeBranchDiff branch-", "cmdline")
  assert(#first == 0 and host_count == 0, "cold command callback performed I/O")
  wait_until(function()
    local values = vim.fn.getcompletion("ForgeBranchDiff branch-", "cmdline")
    return #values == #expected
  end, "branch suggestion did not publish every paged candidate", { timeout_ms = 2000 })
  assert(host_count == 1 and harness_count == 0 and page_count > 1)
  local requests = page_count
  local values = vim.fn.getcompletion("ForgeFileRevision file branch-04999", "cmdline")
  assert(#values == 1 and values[1] == expected[4999])
  local file_values = vim.fn.getcompletion("ForgeBranchDiffFile file branch-05000", "cmdline")
  assert(#file_values == 1 and file_values[1] == expected[5000])
  assert(page_count == requests)
  local sample = {}
  for index = 1, 40 do
    local started = vim.uv.hrtime()
    assert(#vim.fn.getcompletion("ForgeBranchDiff branch-", "cmdline") == #expected)
    sample[index] = (vim.uv.hrtime() - started) / 1000000
  end
  table.sort(sample)
  MiniTest.add_note(vim.json.encode({ candidate_count = #expected, samples = #sample, p95_ms = sample[38], maximum_ms = sample[40] }))
  client.session_initialize(function(_, start_error)
    assert(not start_error, start_error)
    initialized = true
  end)
  wait_until(function() return initialized end, "Harness session did not initialize on the shared host")
  assert(host_count == 1 and harness_count == 1, "Harness launched a second host")
end

T["diff_controls"] = function()
  vim.o.columns = 160
  require("forge.infra.config").setup({ about_auto_generate = false })
  local root = vim.fn.getcwd()
  local status = require("forge.views.status")
  local render = require("forge.views.status.render")
  local nodes = require("forge.nodes")
  local artifact = root .. "/nvim/plugins/forge/tests/fixtures/protocol/status-semantic.json"
  local fixture = assert(require("forge.json").decode_table(table.concat(vim.fn.readfile(artifact), "\n"), true))
  local original_document = fixture.initial.document
  local controls, sections = {}, {}
  local full_delivered = {}
  local delayed
  local notices = notify.capture()
  local function notice_text() return table.concat(notices:messages(), "\n") end
  local function replace_document(value, document)
    if type(value) == "string" then return value:gsub(vim.pesc(original_document), document) end
    if type(value) ~= "table" then return value end
    local result = {}
    for key, entry in pairs(value) do result[key] = replace_document(entry, document) end
    return result
  end
  local host = mock_client.new()
  host:respond(require("forge.rpc").review_thread_list, {})
  host:handle("repository.status.document", function(request)
    local params = request.spec.params
    if params.operation == "stash_list" then request:reply({}) return end
    if params.operation == "open" then
      fixture = replace_document(fixture, params.document)
      request:reply(fixture.initial)
    elseif params.operation == "line_counts" then request:reply({})
    elseif params.operation == "demand" then
      for _, body_page in ipairs(fixture.full) do
        if body_page.document == params.input.document and body_page.file == params.input.location.id then
          if not full_delivered[body_page.document] then
            full_delivered[body_page.document] = true
            request:reply(body_page)
          else request:reply({ document = body_page.document, file = body_page.file, generation = body_page.generation, more = false, state = "ready" }) end
          return
        end
      end
      error("unexpected source demand: " .. vim.inspect(params.input))
    elseif params.operation == "diff_view" then
      controls[#controls + 1] = params
      assert(#params.related == 1 and params.related[1] == fixture.child_initial.document)
      local group = ({ fixture.semantic, fixture.public, fixture.public_full, fixture.all_full })[#controls]
      assert(group, "unexpected diff control request")
      if #controls == 1 then delayed = function() request:reply(group) end else request:reply(group) end
    elseif params.operation == "source_section" then
      sections[#sections + 1] = params.input
      assert(params.input.action == "source_expand")
      delayed = function() request:reply(fixture.expanded) end
    elseif params.operation == "refresh" or params.operation == "close_view" then request:reply(nil)
    elseif params.operation == "close" then request:reply({ closed = true })
    else error("unexpected status request: " .. params.operation) end
  end)
  local state = status.open({ workspace = root })
  wait_until(function() return state.ready and not state.request_active end, "Status did not open",
    { context = notice_text })
  local commit = fixture.child_initial.document:match(":commit:(.+)$")
  local owner = require("forge.status_history").new(state.document, commit)
  owner.snapshot = fixture.child_initial
  state.replica.commit[commit] = owner
  assert(render.apply_snapshot(state.replica, state.replica.inventory).kind == "Applied")
  local parent_file = fixture.full[1].file
  for _, body_page in ipairs(fixture.full) do
    assert(render.apply_body(state.replica, body_page).kind == "Applied", notice_text())
    full_delivered[body_page.document] = true
  end
  local child_file = require("forge.status_history").file_key(owner, fixture.full[2].file)
  assert(nodes.set_open(state.replica, 0, "status:context:recent:" .. commit, true))
  assert(nodes.set_open(state.replica, 0, "file:" .. parent_file, true))
  assert(nodes.set_open(state.replica, 0, "file:" .. child_file, true))
  vim.cmd("vsplit")
  local second_window = vim.api.nvim_get_current_win()
  local first_window = vim.fn.win_findbuf(state.replica.buffer)[1]
  status.demand(state)
  wait_until(function() return state.view[first_window] and state.view[second_window] end,
    "Status did not create a view for both windows", { context = function()
      return vim.inspect({ view = state.view, windows = vim.fn.win_findbuf(state.replica.buffer), first = first_window,
        second = second_window, ready = state.ready, active = state.active, pending = state.demand_inflight,
        request = state.request_active, status = state.replica.status, notices = notices:messages() })
    end })
  assert(keymap.get("<leader>v").callback)
  assert(keymap.get("<leader>x").callback)
  keymap.invoke("<leader>x")
  wait_until(function() return delayed ~= nil end, "presentation control did not request a diff view",
    { context = notice_text })
  status.toggle_diff(state, "toggle_visibility")
  status.toggle_diff(state, "toggle_visibility")
  assert(state.replica.inventory.diff_view.presentation == "full", "uncommitted control changed the visible settings")
  delayed()
  wait_until(function() return not state.request_active and not state.diff_active end,
    "delayed presentation control did not settle", { context = notice_text })
  assert(#controls == 1, "cancelled rapid visibility toggles issued work")
  assert(state.replica.inventory.diff_view.presentation == "semantic")
  assert(owner.snapshot.diff_view.presentation == "semantic")
  local parent_heading
  for id, entry in pairs(state.replica.source_entry) do
    if state.replica.body_owner[id] == parent_file and entry.metadata.section and #entry.metadata.section > 0
      and entry.text[1]:find("pub fn visible()", 1, true) then parent_heading = id break end
  end
  assert(parent_heading, "semantic parent heading missing")
  assert(nodes.closed(state.replica, parent_heading), "semantic body started open")
  local _, row = state.replica.sequence:position(parent_heading)
  vim.api.nvim_win_set_cursor(second_window, { row + 1, 0 })
  keymap.invoke("<Tab>")
  wait_until(function() return #sections == 1 end,
    "semantic heading did not expand its source section", { context = notice_text })
  assert(nodes.closed(state.replica, parent_heading), "heading opened before its body arrived")
  delayed()
  wait_until(function() return not nodes.closed(state.replica, parent_heading) end,
    "prepared declaration body did not open")
  local text = table.concat(vim.api.nvim_buf_get_lines(state.replica.buffer, 0, -1, true), "\n")
  assert(text:find("pub fn visible() { beforeafter(); }", 1, true), text)
  local source_block
  for id, entry in pairs(state.replica.source_entry) do
    if state.replica.body_owner[id] == parent_file and entry.text and entry.text[1] and entry.text[1]:find("after()", 1, true) then source_block = id break end
  end
  assert(source_block)
  local _, source_row = state.replica.sequence:position(source_block)
  vim.api.nvim_win_set_cursor(second_window, { source_row + 1, 0 })
  keymap.invoke("<leader>v")
  wait_until(function() return #controls == 2 and not state.request_active end,
    "visibility control did not apply the public view", { context = notice_text })
  assert(state.replica.inventory.diff_view.visibility == "public")
  assert(owner.snapshot.diff_view.visibility == "public")
  text = table.concat(vim.api.nvim_buf_get_lines(state.replica.buffer, 0, -1, true), "\n")
  assert(not text:find("hidden", 1, true) and not text:find("private_", 1, true), text)
  local cursor = vim.api.nvim_win_get_cursor(second_window)
  assert(render.locate(state.replica, cursor[1] - 1, cursor[2]).block == source_block, "visibility toggle moved the surviving source cursor")
  keymap.invoke("<leader>x")
  wait_until(function() return #controls == 3 and not state.request_active end,
    "presentation control did not apply the full public view", { context = notice_text })
  assert(state.replica.inventory.diff_view.presentation == "full" and state.replica.inventory.diff_view.visibility == "public")
  assert(owner.snapshot.diff_view.presentation == "full")
  keymap.invoke("<leader>v")
  wait_until(function() return #controls == 4 and not state.request_active end,
    "visibility control did not apply the full view of every item", { context = notice_text })
  text = table.concat(vim.api.nvim_buf_get_lines(state.replica.buffer, 0, -1, true), "\n")
  assert(text:find("private_beforeprivate_after", 1, true), text)
  local marks = vim.api.nvim_buf_get_extmarks(state.replica.buffer, -1, 0, -1, { details = true })
  assert(vim.iter(marks):any(function(mark)
    return mark[4].hl_group == "ForgeInlineRemovedText" and mark[4].end_col == mark[3] + #"private_before"
  end), "missing inline deletion after restoring Full/All")
  notices:assert_none()
  status.close(state)
  wait_until(function() return not state.request_active end, "Status close did not settle", { context = notice_text })
  local replica = render.open(fixture.initial.document, { notice = function(message) vim.notify(message) end })
  vim.api.nvim_win_set_buf(0, replica.buffer)
  local child = require("forge.status_history").new(replica.document, commit)
  child.snapshot = fixture.child_initial
  replica.commit[commit] = child
  assert(render.apply_snapshot(replica, fixture.initial).kind == "Applied")
  for _, body_page in ipairs(fixture.full) do assert(render.apply_body(replica, body_page).kind == "Applied") end
  local retained_parent = replica.file[parent_file].body
  local retained_child = replica.file[child_file].body
  local parent_revision, child_revision = retained_parent.revision, retained_child.revision
  local before = vim.api.nvim_buf_get_lines(replica.buffer, 0, -1, true)
  local invalid = vim.deepcopy(fixture.semantic)
  invalid[2].body[1].generation = invalid[2].body[1].generation + 1
  assert(render.apply_updates(replica, invalid).kind == "Desynchronized")
  assert(replica.file[parent_file].body == retained_parent and retained_parent.revision == parent_revision)
  assert(replica.file[child_file].body == retained_child and retained_child.revision == child_revision)
  assert(child.snapshot == fixture.child_initial, "failed transaction published a child snapshot")
  assert(vim.deep_equal(vim.api.nvim_buf_get_lines(replica.buffer, 0, -1, true), before), "failed transaction changed the usable buffer")
  assert(#notices == 1)
  render.close(replica)
end

T["tab_retries_deferred_body"] = function()
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local status = require("forge.views.status")
  local notices = notify.capture()
  local state, complete
  local demand_count = 0
  MiniTest.finally(function() if state then pcall(status.close, state) end end)
  local host = mock_client.new()
  host:handle("repository.status.document", function(request)
    local params = request.spec.params
    if params.operation == "stash_list" then request:reply({}) return end
    if params.operation == "open" then request:reply(fixture.snapshot(params.document))
    elseif params.operation == "demand" then
      demand_count = demand_count + 1
      if demand_count == 1 then
        request:reply({ document = params.input.document, file = 1, generation = 1,
          state = { state = "deferred" }, more = true })
      else
        assert(demand_count == 2, "completed body was fetched again")
        complete = function()
          request:reply(fixture.body(params.input.document, { "@@ -1 +1 @@", "old", "new" }))
        end
      end
    elseif params.operation == "refresh" or params.operation == "close_view" then request:reply(nil)
    elseif params.operation == "close" then request:reply({ closed = true })
    else error("unexpected Status request: " .. vim.inspect(params)) end
  end)
  state = status.open({ workspace = vim.fn.getcwd() })
  wait_until(function() return state.ready and not state.request_active end, "Status did not open")
  local _, row = state.replica.sequence:position("file:1")
  vim.api.nvim_win_set_cursor(0, { row + 1, 0 })
  local cursor = vim.api.nvim_win_get_cursor(0)
  keymap.invoke("<Tab>")
  wait_until(function() return complete ~= nil end, "Tab did not retry the deferred body")
  assert(state.replica.file[1].body == nil, "deferred read published an incomplete body")
  MiniTest.expect.equality(vim.api.nvim_win_get_cursor(0), cursor)
  complete()
  wait_until(function()
    return state.done[1] and not next(state.demand_inflight) and not state.request_active
  end, "retried body did not settle")
  MiniTest.expect.equality(demand_count, 2)
  assert(state.replica.file[1].body, "retry did not publish the body")
  assert(not require("forge.nodes").closed(state.replica, "file:1"), "retry lost the Tab expansion")
  MiniTest.expect.equality(vim.api.nvim_win_get_cursor(0), cursor)
  notices:assert_none()
end

T["opening_a_diff_recovers_a_missed_body_revision"] = function()
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  host:handle(rpc.repository_status_document, function(request)
    local params = request.spec.params
    if params.operation == "open" then
      request:reply(fixture.snapshot(params.document))
    elseif params.operation == "demand" then
      request:reply({ document = params.input.document, file = 1, generation = 1, more = false,
        state = { state = "ready" }, patch = { document = "body:1:1", base = 1, next = 2 } })
    elseif params.operation == "body_snapshot" then
      local response = fixture.body(params.document, { "recovered diff line" })
      response.snapshot.revision = 2
      request:reply(response)
    elseif params.operation == "stash_list" or params.operation == "refresh" or params.operation == "line_counts"
      or params.operation == "close" or params.operation == "close_view" then
      request:reply(nil)
    else
      error("Unexpected Status operation: " .. params.operation)
    end
  end)

  local status = require("forge.views.status")
  local state = status.open({ workspace = vim.fn.getcwd() })
  MiniTest.finally(function() pcall(status.close, state) end)
  local buf = state.replica.buffer
  wait_until(function() return state.ready and not state.request_active end, "Status did not open")
  local heading = assert(buffer.find_row(buf, "source.txt"))
  vim.api.nvim_win_set_cursor(0, { heading, 0 })
  keymap.invoke("<Tab>")
  wait_until(function() return buffer.find_row(buf, "recovered diff line") end, "Status did not show the recovery snapshot")
  eq(vim.fn.foldclosed(assert(buffer.find_row(buf, "recovered diff line"))), -1)
  eq(vim.api.nvim_win_get_cursor(0), { assert(buffer.find_row(buf, "source.txt")), 0 })
  local recovery = vim.tbl_filter(function(request) return request.spec.params.operation == "body_snapshot" end, host.requests)
  eq(#recovery, 1)
  eq(recovery[1].spec.params, { operation = "body_snapshot", document = state.document, file = 1, generation = 1 })
end

T["recent_commits"] = function()
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local status = require("forge.views.status")
  local render = require("forge.views.status.render")
  local history = require("forge.status_history")
  local nodes = require("forge.nodes")
  package.loaded["forge.views.status.status_context"] = { attach = function()
    return { refresh = function() end, close = function() end, producer_handlers = function() return {} end }
  end, producer_handlers = function() return {} end }
  local requests, closed, demand = {}, {}, {}
  local notices = notify.capture()
  local function notice_text() return table.concat(notices:messages(), "\n") end
  local first, second, empty, failing = string.rep("a", 40), string.rep("b", 40), string.rep("c", 40), string.rep("d", 40)
  local context = { workspace = vim.fn.getcwd(), branch = "main", issues = {}, recent = {
    { oid = first, reference = "main", subject = "Latest commit" },
    { oid = second, reference = "", subject = "Earlier commit" },
    { oid = empty, reference = "", subject = "Empty commit" },
    { oid = failing, reference = "", subject = "Failed comparison" },
  } }
  local pending
  local state
  local host = mock_client.new()
  host:respond(require("forge.rpc").review_thread_list, {})
  host:handle("repository.status.document", function(request)
    local params = request.spec.params
    if params.operation == "stash_list" then request:reply({}) return end
    requests[#requests + 1] = params.operation or request.spec.method
    if params.operation == "open" then request:reply(fixture.snapshot(params.document, { context = context }))
    elseif params.operation == "comparison" then
      assert(params.worktree == false and params.reference:match("^%x+$"))
      local snapshot = fixture.snapshot(params.document, { view = { kind = "comparison", title = params.reference, worktree = false } })
      if params.reference == empty then snapshot.file, snapshot.section = {}, {} end
      if params.reference == failing then request:fail("comparison fixture failure")
      else pending = function() request:reply(snapshot) end end
    elseif params.operation == "demand" then
      demand[#demand + 1] = params.input
      assert(params.input.location.id == 1, "UI identity leaked to native comparison")
      request:reply(fixture.body(params.input.document, { "@@ -1 +1 @@", "old", "new" }, { block = "body:2", target = "hunk:3" }))
    elseif params.operation == "open_target" then
      assert(params.input.document == state.replica.commit[first].document)
      assert(params.input.location.block == "body:2" and params.input.location.target == "hunk:3")
      request:reply({ id = "effect", document = params.input.document, revision = params.input.revision,
        view = params.input.view, sequence = params.input.sequence, kind = "browser", url = "https://example.com/source" })
    elseif params.operation == "refresh" or params.operation == "close_view" then request:reply(nil)
    elseif params.operation == "close" then closed[params.document] = true request:reply({ closed = true })
    else error("unexpected request " .. vim.inspect(params)) end
  end)
  local function settled() return state.ready and not state.request_active and not state.scheduled end
  local function row(id) return select(2, state.replica.sequence:position(id)) + 1 end
  local function toggle(id)
    vim.api.nvim_win_set_cursor(0, { row(id) + (id == "status:context:recent-title" and 1 or 0), 0 })
    keymap.invoke("<Tab>")
  end
  local function open_commit(oid)
    toggle("status:context:recent:" .. oid)
    wait_until(function() return pending ~= nil end, "commit expansion did not request its comparison",
      { context = notice_text })
    local complete = pending
    pending = nil
    if oid == first then toggle("status:context:recent:" .. oid) end
    complete()
    wait_until(settled, "commit comparison did not settle", { context = notice_text })
    if oid == first then
      assert(nodes.closed(state.replica, "status:context:recent:" .. oid), "late files reopened a collapsed commit")
      toggle("status:context:recent:" .. oid)
      wait_until(settled, "reopened commit did not settle", { context = notice_text })
    end
  end
  state = status.open({ workspace = vim.fn.getcwd() })
  wait_until(settled, "Status did not open", { context = notice_text })
  assert(#requests == 1 and #demand == 0, "collapsed history loaded eagerly")
  toggle("status:context:recent-title")
  wait_until(settled, "recent history did not open", { context = notice_text })
  assert(#requests == 1, "opening history loaded all commits")
  open_commit(first)
  local first_key = history.file_key(state.replica.commit[first], 1)
  assert(nodes.closed(state.replica, "file:" .. first_key), "commit file did not start closed")
  assert(#demand == 0, "commit expansion eagerly loaded file source")
  toggle("file:" .. first_key)
  wait_until(settled, "commit file expansion did not settle", { context = notice_text })
  assert(#demand == 1 and state.replica.file[first_key].body)
  local first_body = state.replica.file[first_key].body
  local first_owner = state.replica.commit[first]
  local patch = { document = "body:1:1", base = 1, next = 2, base_rows = 3, next_rows = 4, base_blocks = 1, next_blocks = 2,
    text_edit = { { start_row = 3, removed_rows = 0, text = { "additional context" } } },
    block_edit = { { start_block = 1, removed_blocks = 0, inserted = { "body:4" } } },
    metadata_edit = { { block = "body:4", row_count = 1, metadata = fixture.metadata("hunk:3", 1) } }, removed_block = {} }
  assert(render.apply_body(state.replica, { document = first_owner.document, file = 1, generation = 1,
    patch = patch, more = false }).kind == "Applied", notice_text())
  assert(state.replica.source_entry[first_owner.prefix .. "body:4"].text[1] == "additional context")
  assert(first_body.revision == 2, "incremental commit body did not advance")
  open_commit(second)
  local second_key = history.file_key(state.replica.commit[second], 1)
  toggle("file:" .. second_key)
  wait_until(settled, "second commit file expansion did not settle", { context = notice_text })
  assert(#demand == 2 and state.replica.file[first_key].body == first_body, "another commit replaced the first diff")
  assert(state.replica.file[1].body == nil, "historical body replaced working-tree body")
  local first_block = state.replica.commit[first].prefix .. "body:2"
  vim.api.nvim_win_set_cursor(0, { row(first_block), 0 })
  status.action(state, "stage")
  assert(notices[#notices].message == "Historical commit diffs are read-only")
  notices:clear()
  local opened
  stub(vim.ui, "open", function(url) opened = url end)
  status.action(state, "open")
  wait_until(settled, "historical open did not settle", { context = notice_text })
  assert(opened == "https://example.com/source", "historical effect was discarded")
  local selection_ok = pcall(render.selection, state.replica, row("file:1") - 1, row(first_block))
  assert(not selection_ok, "mixed selection admitted historic mutation")
  assert(render.apply_snapshot(state.replica, state.replica.inventory).kind == "Applied")
  assert(state.replica.file[first_key].body == first_body)
  assert(not nodes.closed(state.replica, "file:" .. first_key), "refresh closed expanded diff")
  local updated_record = vim.deepcopy(first_owner.snapshot.file[1])
  updated_record.generation = 2
  local updated_body = fixture.body(first_owner.document, { "syntax-enriched historical diff" })
  updated_body.generation, updated_body.snapshot.document = 2, "body:1:2"
  local revision = state.replica.revision
  status.apply_update(state, { document = first_owner.document, operation_id = 0, phase = "context",
    delta = { document = first_owner.document, base = 0, next = 1, removed = {}, file = { updated_record }, pending = {} },
    body = { updated_body } })
  wait_until(settled, "child context update did not settle", { context = notice_text })
  assert(first_owner.snapshot.revision == 1 and state.replica.revision == revision, "child context update changed root revision")
  assert(state.replica.file[first_key].record.generation == 2 and state.replica.file[first_key].body)
  assert(not nodes.closed(state.replica, "file:" .. first_key), "context update collapsed historical file")
  vim.api.nvim_win_set_cursor(0, { row("file:" .. first_key), 0 })
  local captured = assert(render.capture(state.replica, state.view[vim.api.nvim_get_current_win()], "open"))
  assert(captured.document == first_owner.document and captured.revision == 1 and captured.location.id == 1)
  open_commit(empty)
  assert(state.replica.source_entry["status:context:recent:" .. empty .. ":placeholder"].text[1] == "No changed files")
  toggle("status:context:recent:" .. failing)
  wait_until(settled, "failed comparison did not settle", { context = notice_text })
  assert(#notices == 1 and notices[1].message == "comparison fixture failure")
  assert(state.replica.source_entry["status:context:recent:" .. failing .. ":placeholder"].text[1]:find("Unable to load commit", 1, true))
  local request_count = #requests
  status.demand(state)
  wait_until(settled, "demand after a failed comparison did not settle", { context = notice_text })
  assert(#requests == request_count, "failed comparison retried without user action")
  toggle("status:context:recent:" .. failing)
  toggle("status:context:recent:" .. failing)
  wait_until(settled, "reopened failed comparison did not settle", { context = notice_text })
  assert(#notices == 2, "reopening failed comparison did not retry")
  notices:clear()
  local old_document = state.replica.commit[second].document
  local snapshot = vim.deepcopy(state.replica.inventory)
  table.remove(snapshot.context.recent, 2)
  assert(render.apply_snapshot(state.replica, snapshot).kind == "Applied")
  status.demand(state)
  wait_until(settled, "removing a recent commit did not settle", { context = notice_text })
  assert(closed[old_document] and not state.replica.commit[second], "removed recent commit retained native document")
  assert(render.apply_body(state.replica, fixture.body(old_document, { "stale" })).kind == "Discarded")
  local remaining = state.replica.commit[first].document
  status.close(state)
  wait_until(function() return not state.request_active end, "Status close did not settle")
  assert(closed[remaining] and closed[state.document], "status close leaked comparison")
  assert(#notices == 0, notice_text())
  state = status.open({ workspace = vim.fn.getcwd() })
  wait_until(settled, "reopened Status did not settle", { context = notice_text })
  toggle("status:context:recent-title")
  toggle("status:context:recent:" .. first)
  wait_until(function() return pending ~= nil end, "reopened commit did not request its comparison")
  local pending_document = state.replica.commit[first].document
  status.close(state)
  pending()
  wait_until(function() return not state.request_active end, "Status close during comparison open did not settle")
  assert(closed[pending_document], "closing during comparison open leaked native document")
  assert(#notices == 0, notice_text())
end

local function review_body(document, generation, lines)
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local body = fixture.body(document, {})
  body.generation, body.snapshot.document = generation, "body:1:" .. generation
  body.snapshot.block = {}
  for i, text in ipairs(lines) do
    local metadata = fixture.metadata("target:" .. i, 1)
    metadata.source_anchor = { owner = "content:" .. generation, after = { start = i, ["end"] = i + 1 } }
    if text == "    ..." then
      metadata.target, metadata.source_anchor = {}, nil
      metadata.visible_decoration = { { capture = "ForgeHunkBoundary", priority = 100,
        range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = #text } } } }
    elseif text:sub(1, 2) == "@@" then
      metadata.decoration = { { capture = "ForgeHunkHeader", priority = 120,
        range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = 2 } } } }
    end
    body.snapshot.block[i] = { id = "row:" .. generation .. ":" .. i, text = { text }, metadata = metadata }
  end
  return body
end

local function review_status(section, lines, comparison)
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local host, rpc = mock_client.new(), require("forge.rpc")
  local pending = {}
  host:handle(rpc.repository_status_document, function(item)
    local params = item.spec.params
    if params.operation == "open" or params.operation == "comparison" then
      local snapshot = fixture.snapshot(params.document)
      if params.operation == "comparison" then
        snapshot.view = { kind = "comparison", worktree = params.worktree, title = "topic" }
      end
      snapshot.section = { { kind = section, file = { 1, 2, 3, 4 } } }
      for i, path in ipairs({ "A.txt", "B.txt", "C.txt", "D.txt" }) do
        snapshot.file[i] = fixture.file(path, i)
        snapshot.file[i].section = section
      end
      item:reply(snapshot)
    elseif params.operation == "input" or params.operation == "review" or params.operation == "refresh" or params.operation == "demand"
      or params.operation == "source_section" or params.operation == "expand_gap" or params.operation == "restore_branch_index" or params.operation == "filter_files"
      or params.operation == "diff_view" or params.operation == "open_target" then
      pending[params.operation] = item
    elseif params.operation == "stash_list" then item:reply({})
    else item:reply(nil) end
  end)
  local status = require("forge.views.status")
  if comparison then
    host:respond(rpc.review_thread_list, {})
  end
  local state = comparison and status.open_comparison({ workspace = vim.fn.getcwd(), reference = "topic", worktree = comparison == true })
    or status.open()
  MiniTest.finally(function() pcall(status.close, state) end)
  wait_until(function() return state.ready and not state.request_active end, "status did not open")
  if lines then
    local result = require("forge.views.status.render").apply_body(state.replica, review_body(state.document, 1, lines), true)
    eq(result.kind, "Applied", { fail_reason = result.diagnostic })
    state.done[1] = true
  end
  local function take(operation)
    wait_until(function() return pending[operation] end, "missing " .. operation)
    local item = pending[operation]
    pending[operation] = nil
    return item
  end
  local function go(text, column)
    vim.api.nvim_win_set_cursor(0, { assert(buffer.find_row(state.replica.buffer, text)), column or 0 })
  end
  return state, take, go, host
end

T["Tab displays a file body before an outstanding refresh returns"] = function()
  local state, take, go = review_status("unstaged")
  require("forge.views.status").refresh(state)
  local refresh = take("refresh")
  go("A.txt")
  keymap.invoke("<Tab>")
  take("demand"):reply(review_body(state.document, 1, { "@@ group", "orchard detail" }))
  wait_until(function() return buffer.find_row(state.replica.buffer, "orchard detail") end, "file waited for refresh")
  refresh:reply(vim.NIL)
end

T["ok opens Status from BranchDiff and returns to the same Status tab"] = function()
  stub(package.loaded, "lazy", { load = function() end })
  local plugin = require("plugins.forge")[1]
  plugin.init()
  local mapping = assert(vim.iter(plugin.keys):find(function(key) return key[1] == "ok" end))
  vim.keymap.set("n", mapping[1], mapping[2])
  local _, _, go = review_status("unstaged", nil, true)
  local branch_tab = vim.api.nvim_get_current_tabpage()
  local branch_buffer = vim.api.nvim_get_current_buf()
  go("A.txt")
  eq(keymap.find("o", { buffer = branch_buffer }), nil)
  eq(keymap.get("<CR>").nowait, 1)
  eq(keymap.get(".").nowait, 1)
  keymap.feed("ok")
  local status_tab = vim.api.nvim_get_current_tabpage()
  MiniTest.expect.no_equality(status_tab, branch_tab)
  wait_until(function() return vim.bo.filetype == "ForgeStatus" end, "Status did not open")
  local tab_count = #vim.api.nvim_list_tabpages()
  vim.api.nvim_set_current_tabpage(branch_tab)
  eq(vim.api.nvim_get_current_buf(), branch_buffer)
  keymap.feed("ok")
  eq(vim.api.nvim_get_current_tabpage(), status_tab)
  eq(#vim.api.nvim_list_tabpages(), tab_count)
end

T["a global shortcut installed after BranchDiff opens can share its local prefix"] = function()
  local state, _, go = review_status("unstaged", nil, true)
  for _, key in ipairs({ "S", "U", "J" }) do
    for _, mode in ipairs({ "n", "x" }) do
      eq(vim.fn.maparg(key, mode, false, true).nowait, 1)
    end
  end
  require("github_commands").setup()
  local opened_from
  stub(package.loaded, "github.pickers", { reviews = function() opened_from = vim.api.nvim_get_current_buf() end })
  go("A.txt")
  eq(keymap.find("o", { buffer = state.replica.buffer }), nil)
  keymap.feed("onr")
  eq(opened_from, state.replica.buffer)
end

local function deferred_helper()
  local state, take, go = review_status("unstaged", nil, true)
  local first = review_body(state.document, 1, { "let value = prepare()", "consume(value)" })
  first.snapshot.block[1].metadata.extraction_target = { block = "row:1:3", position = { row = 0, column = 0 } }
  first.more, first.state = true, { state = "partial" }
  eq(require("forge.views.status.render").apply_body(state.replica, first, true).kind, "Applied")
  state.done[1] = false
  go("let value")
  keymap.invoke("gd")
  local request = take("demand")
  eq(request.spec.params.input.location.id, 1)
  local full = review_body(state.document, 1, { "let value = prepare()", "consume(value)", "fn prepare() {" })
  full.snapshot.block[1].metadata.extraction_target = { block = "row:1:3", position = { row = 0, column = 0 } }
  full.snapshot.revision = 2
  return go, function()
    request:reply(full)
    wait_until(function() return state.done[1] and not next(state.demand_inflight) and not state.scheduled end, "helper load")
  end
end

T["gd loads the helper when its page is missing"] = function()
  local _, deliver = deferred_helper()
  deliver()
  eq(vim.api.nvim_get_current_line(), "fn prepare() {")
end

T["an extraction jump cannot override subsequent cursor movement"] = function()
  local go, deliver = deferred_helper()
  go("consume(value)")
  deliver()
  eq(vim.api.nvim_get_current_line(), "consume(value)")
end

T["Enter opens the current call and gd visits the helper"] = function()
  local state, take, go = review_status("unstaged", nil, true)
  local body_page = review_body(state.document, 1, { "const handoffs = this.prepare()", "private prepare() {" })
  body_page.snapshot.block[1].metadata.extraction_target = { block = body_page.snapshot.block[2].id, position = { row = 0, column = 0 } }
  eq(require("forge.views.status.render").apply_body(state.replica, body_page, true).kind, "Applied")
  go("const handoffs")
  keymap.invoke("gd")
  wait_until(function() return vim.api.nvim_get_current_line() == "private prepare() {" end, "helper jump")
  go("const handoffs")
  keymap.invoke("<CR>")
  local input = take("open_target").spec.params.input
  eq(input.action, "open")
  eq(input.location.block, body_page.snapshot.block[1].id)
end

T["Tab toggles an extraction from the call and each expanded deletion"] = function()
  local state, take, go = review_status("unstaged", nil, true)
  local call = "const handoffs = this.prepare()"
  local function body(revision, expanded)
    local body_page = review_body(state.document, 1, expanded
      and { "// Validate", "const handoffs = map()", "})", call, "next()" } or { call, "next()" })
    body_page.snapshot.revision = revision
    local rows = body_page.snapshot.block
    local index = expanded and 4 or 1
    rows[index].id = "call"
    rows[index].metadata.extraction_target = { block = "helper", position = { row = 0, column = 0 } }
    for i = 1, index - 1 do
      rows[i].metadata.source_anchor = { owner = "old", before = { start = i, ["end"] = i + 1 } }
      rows[i].metadata.extraction_target = { block = "call", position = { row = 0, column = #"const handoffs = " } }
    end
    return body_page
  end
  eq(require("forge.views.status.render").apply_body(state.replica, body(1, false), true).kind, "Applied")
  local revision = 1
  local function toggle(text, column, expand)
    go(text, column)
    keymap.invoke("<Tab>")
    local item = take("source_section")
    eq(item.spec.params.input.action, "toggle_extraction")
    eq(item.spec.params.input.location.block, "call")
    revision = revision + 1
    item:reply(body(revision, expand))
    wait_until(function() return state.replica.file[1].body.revision == revision end, "extraction update")
    eq(vim.api.nvim_get_current_line(), call)
  end
  for i, text in ipairs({ call, "// Validate", "map()", "})" }) do
    toggle(call, i == 1 and 0 or #call - 1, true)
    toggle(text, 1, false)
  end
end

T["Tab splits a replacement and refolds from either side"] = function()
  local state, take, go = review_status("unstaged", nil, true)
  local function body(revision, split)
    local body_page = review_body(state.document, 1, split and { "old()", "new()" } or { "new()" })
    body_page.snapshot.revision = revision
    for i, block in ipairs(body_page.snapshot.block) do
      block.id = split and i == 1 and "removed" or "combined"
      block.metadata.replacement_target = "combined"
    end
    return body_page
  end
  eq(require("forge.views.status.render").apply_body(state.replica, body(1, false), true).kind, "Applied")
  for i, text in ipairs({ "new()", "old()", "new()", "new()" }) do
    go(text)
    keymap.invoke("<Tab>")
    local request = take("source_section")
    eq(request.spec.params.input.action, "toggle_replacement")
    eq(request.spec.params.input.location.block, "combined")
    request:reply(body(i + 1, i % 2 == 1))
    wait_until(function() return state.replica.file[1].body.revision == i + 1 end, "replacement toggle")
    eq(vim.api.nvim_get_current_line(), "new()")
  end
end

T["hiding documentation keeps signature token colors and the original action row"] = function()
  local state, _, go = review_status("unstaged", nil, true)
  local body_page = review_body(state.document, 1, { "unused" })
  local block = body_page.snapshot.block[1]
  block.text = { "/** units */", "function load()" }
  local function token(row, last, capture)
    return { capture = capture, priority = 110,
      range = { start = { row = row, column = 0 }, ["end"] = { row = row, column = last } } }
  end
  block.metadata.visible_decoration = { token(0, 12, "@comment.typescript"), token(1, 8, "@keyword.typescript") }
  vim.api.nvim_set_hl(0, "@keyword.typescript", { fg = "#123456" })
  local render = require("forge.views.status.render")
  eq(render.apply_body(state.replica, body_page, true).kind, "Applied")
  vim.api.nvim__inspect_cell(1, 0, 0)
  for _, hidden in ipairs({ false, true, false }) do
    go("function load")
    vim.cmd.redraw()
    local row = vim.fn.line(".")
    local pos = vim.fn.screenpos(0, row, 1)
    eq(vim.api.nvim__inspect_cell(1, pos.row - 1, pos.col - 1)[2].foreground, 0x123456)
    eq(render.locate(state.replica, row - 1, 0).position.row, 1)
    eq(buffer.find_row(state.replica.buffer, "/** units */") == nil, hidden)
    keymap.invoke("<leader>c")
  end
end

T["Tab reveals the only changed import in a file"] = function()
  local state, take, go = review_status("unstaged")
  go("A.txt")
  keymap.invoke("<Tab>")
  local body_page = review_body(state.document, 1, { "@@ +1 -0", "use orchard::Basket" })
  local heading, import = body_page.snapshot.block[1], body_page.snapshot.block[2]
  heading.metadata.fold = { { id = heading.id, start = { row = 0, column = 0 },
    ["end"] = { block = import.id, position = { row = 1, column = 0 } }, closed = false } }
  import.metadata.import_row = true
  take("demand"):reply(body_page)
  wait_until(function() return state.replica.file[1].body end, "body did not arrive")
  eq(buffer.find_row(state.replica.buffer, "use orchard::Basket") ~= nil, true)
end

T["Full diff keeps imports hidden until toggled and remembers the choice on updates"] = function()
  local state = review_status("unstaged", nil, true)
  local function publish(revision)
    local body_page = review_body(state.document, 1, { "@@ +1 -0", "import { foo } from 'foo'", "foo()" })
    body_page.snapshot.revision = revision
    local heading, import = body_page.snapshot.block[1], body_page.snapshot.block[2]
    heading.metadata.fold = { { id = heading.id, start = { row = 0, column = 0 },
      ["end"] = { block = import.id, position = { row = 1, column = 0 } }, closed = false } }
    import.metadata.import_row = true
    eq(require("forge.views.status.render").apply_body(state.replica, body_page, true).kind, "Applied")
  end
  local function visible()
    local shown = buffer.find_row(state.replica.buffer, "import { foo }") ~= nil
    eq(buffer.find_row(state.replica.buffer, "@@ +1 -0") ~= nil, shown)
    assert(buffer.find_row(state.replica.buffer, "foo()"))
    return shown
  end
  publish(1)
  eq(visible(), false)
  keymap.invoke("<leader>i")
  eq(visible(), true)
  publish(2)
  eq(visible(), true)
  keymap.invoke("<leader>i")
  eq(visible(), false)
end

T["modified row keeps the added type wrapper green"] = function()
  vim.api.nvim__inspect_cell(1, 0, 0)
  local state, _, go = review_status("unstaged")
  require("forge.infra.highlights").setup()
  local line = "    score: &Box<Melody>,"
  local body_page = review_body(state.document, 1, { line })
  local metadata = body_page.snapshot.block[1].metadata
  local function span(capture, priority, first, last)
    return { capture = capture, priority = priority,
      range = { start = { row = 0, column = first }, ["end"] = { row = 0, column = last } } }
  end
  metadata.decoration = { { capture = "ForgeModifyBg", priority = 90,
    range = { start = { row = 0, column = 0 }, ["end"] = { row = 1, column = 0 } } } }
  metadata.gutter = { { position = { row = 0, column = 0 }, priority = 100,
    chunk = { { text = " 17   19  ~ ", capture = "ForgeModifyLineNr" } } } }
  metadata.visible_decoration = { span("@type.rust", 100, 12, 15), span("@type.rust", 100, 16, 22),
    span("ForgeInlineAddBg", 200, 12, 16), span("ForgeInlineAddBg", 200, 22, 23) }
  eq(require("forge.views.status.render").apply_body(state.replica, body_page, true).kind, "Applied")
  go("score:")
  vim.cmd("redraw!")
  local pos = vim.fn.screenpos(0, vim.fn.line("."), 13)
  local function cell(offset) return vim.api.nvim__inspect_cell(1, pos.row - 1, pos.col - 1 + offset) end
  eq(cell(0)[1], "B")
  eq({ cell(0)[2].background, cell(4)[2].background, cell(10)[2].background }, { 0x0b6b2a, 0x2a1f00, 0x0b6b2a })
end

T["extraction caption follows gap colors and cursor focus without covering its text"] = function()
  vim.o.columns, vim.o.lines = 96, 22
  vim.api.nvim__inspect_cell(1, 0, 0)
  local state, _, go = review_status("unstaged", nil, true)
  require("forge.infra.highlights").setup()
  local caption = "↳ extracted L143–153"
  local body_page = review_body(state.document, 1, { "const rows = prepare()", caption, "function prepare() {" })
  local label = body_page.snapshot.block[2].metadata
  label.target, label.source_anchor = {}, nil
  label.extraction_target = { block = body_page.snapshot.block[1].id, position = { row = 0, column = 0 } }
  label.gutter = { { position = { row = 0, column = 0 }, priority = 100,
    chunk = { { text = "  ", capture = "ForgeDiffGapCount" } } } }
  label.decoration = {
    { capture = "ForgeDiffGap", priority = 90, range = { start = { row = 0, column = 0 }, ["end"] = { row = 1, column = 0 } } },
    { capture = "ForgeDiffGapArrow", priority = 100, range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = #"↳ " } } },
    { capture = "ForgeDiffGapCount", priority = 100, range = { start = { row = 0, column = #"↳ " }, ["end"] = { row = 0, column = #caption } } },
  }
  eq(require("forge.views.status.render").apply_body(state.replica, body_page, true).kind, "Applied")
  go("extracted L", #"↳ extracted ")
  vim.cmd("redraw!")
  local row = vim.fn.screenpos(0, vim.fn.line("."), 1).row - 1
  local function background(column) return vim.api.nvim__inspect_cell(1, row, column)[2].background end
  eq(vim.api.nvim_get_current_line(), caption)
  eq(vim.fn.screenstring(row + 1, 3), "↳")
  eq({ background(1), background(10), background(55) }, { 0x1C1C1C, 0x1C1C1C, 0x1C1C1C })
  keymap.feed("j")
  vim.cmd("redraw!")
  eq({ background(1), background(10), background(55) }, { 0x101010, 0x101010, 0x101010 })
end

T["Enter and dot follow selectable extraction labels without staging them"] = function()
  local state, _, go = review_status("unstaged", nil, true)
  local render = require("forge.views.status.render")
  local caption = "↳ extracted L144–153"
  local call = "const handoffs = this.prepare()"
  local original = "const handoffs = waiting.map(item => {"
  for revision, key in ipairs({ "<CR>", "." }) do
    local target = revision == 1 and call or original
    local column = revision == 1 and #"const handoffs = " or 0
    local body_page = review_body(state.document, 1, { target, caption, "/** Doc */", "private prepare() {" })
    body_page.snapshot.revision = revision
    local label = body_page.snapshot.block[2].metadata
    label.target, label.source_anchor = {}, nil
    label.extraction_target = { block = body_page.snapshot.block[1].id, position = { row = 0, column = column } }
    eq(render.apply_body(state.replica, body_page, true).kind, "Applied")
    go("extracted L", #"↳ extracted ")
    eq(vim.api.nvim_get_current_line(), caption)
    local row = vim.fn.line(".") - 1
    local selected = render.selection(state.replica, row, row + 1, "stage")
    eq(#selected.target, 1)
    eq(selected.target[1].block, body_page.snapshot.block[3].id)
    keymap.invoke(key)
    eq(vim.api.nvim_get_current_line(), target)
    eq(vim.api.nvim_win_get_cursor(0)[2], column)
  end
end

T["Status requests neutral delimiters independently of Tree-sitter"] = function()
  local preferences = require("forge.shared.diff_preferences")
  stub(preferences, "load", function(_, done)
    done({ tree_sitter_diff = false, diff_delimiters = false, diff_extractions = false })
  end)
  local _, _, _, host = review_status("unstaged", nil, true)
  local opening = vim.tbl_filter(function(item) return item.spec.params.operation == "comparison" end, host.requests)[1]
  eq((opening.spec.params.diff_view or {}).hide_delimiter_changes, true)
  eq(opening.spec.params.diff_view.disable_extractions, true)
  eq(opening.spec.params.diff_view.hide_rename_references, nil)
end

T["Status queues the rename toggle and preserves subsequent cursor movement"] = function()
  local preferences = require("forge.shared.diff_preferences")
  stub(preferences, "load", function(_, done) done({ hide_rename_references = true }) end)
  local lines = { "const finalPickup = 1", "return finalPickup" }
  local state, take, go, host = review_status("unstaged", lines, true)
  local opening = vim.tbl_filter(function(item) return item.spec.params.operation == "comparison" end, host.requests)[1]
  eq(opening.spec.params.diff_view.hide_rename_references, true)
  keymap.invoke("<leader>w")
  local context = take("diff_view")
  keymap.invoke("<leader>N")
  context:reply({})
  local rename = take("diff_view")
  eq(rename.spec.params.input.action, "toggle_rename_references")
  eq(rename.spec.params.input.document, state.document)
  go("return finalPickup", 7)
  local body_page = review_body(state.document, 1, lines)
  body_page.snapshot.revision = 2
  local options = vim.tbl_extend("force", opening.spec.params.diff_view, { hide_rename_references = false })
  rename:reply({ { document = state.document, body = { body_page }, delta = {
    document = state.document, base = 0, next = 1, file = {}, removed = {}, diff_view = options,
  } } })
  wait_until(function() return state.replica.revision == 1 end, "rename toggle did not settle")
  eq(vim.api.nvim_get_current_line(), "return finalPickup")
  eq(vim.api.nvim_win_get_cursor(0)[2], 7)
end

T["Tree-sitter binding changes only the active Status view"] = function()
  local preferences = require("forge.shared.diff_preferences")
  stub(preferences, "load", function(_, done) done({ tree_sitter_diff = true }) end)
  local state, take = review_status("unstaged", nil, true)
  keymap.invoke("<leader>u")
  local request = take("diff_view")
  eq(request.spec.params.input.action, "toggle_tree_sitter_diff")
  eq(request.spec.params.input.document, state.document)
  request:reply({})
end

T["neutral delimiter and whitespace rows retain their change filters"] = function()
  local state = review_status("unstaged", nil, true)
  local body_page = review_body(state.document, 1, { "  }", "   ", "  )", "  ]" })
  for i, capture in ipairs({ "ForgeInlineAddLineNr", "ForgeInlineAddLineNr", "ForgeInlineDeleteLineNr", "ForgeInlineModifyLineNr" }) do
    body_page.snapshot.block[i].metadata.gutter = { { position = { row = 0, column = 0 }, priority = 100,
      chunk = { { text = tostring(i), capture = capture }, { text = " ", capture = "ForgeContextLineNr" } } } }
  end
  local replica = state.replica
  eq(require("forge.views.status.render").apply_body(replica, body_page, true).kind, "Applied")
  local function rows()
    return vim.tbl_filter(function(line) return line:match("^  [})%] ]$") end,
      vim.api.nvim_buf_get_lines(replica.buffer, 0, -1, true))
  end
  eq(rows(), { "  }", "   ", "  )", "  ]" })
  keymap.invoke("<leader>a")
  eq(rows(), { "  )", "  ]" })
  keymap.invoke("<leader>r")
  eq(rows(), { "  ]" })
  keymap.invoke("<leader>m")
  eq(rows(), {})
end

T["structural filters separate inline punctuation, deletions and substitutions"] = function()
  local state = review_status("unstaged", nil, true)
  local lines = { "warehouse,", "send()", "quota = 8", "trackingNumber,", "unchanged" }
  local body_page = review_body(state.document, 1, lines)
  for i, text in ipairs(lines) do
    local meta = body_page.snapshot.block[i].metadata
    local capture = ({ [3] = "ForgeModifyLineNr", [4] = "ForgeAddLineNr" })[i] or "ForgeContextLineNr"
    meta.gutter = { { position = { row = 0, column = 0 }, priority = 100, chunk = { { text = "1", capture = capture } } } }
    if i == 1 or i == 3 then
      meta.visible_decoration = { { capture = "ForgeInlineAddBg", priority = 120,
        range = { start = { row = 0, column = #text - 1 }, ["end"] = { row = 0, column = #text } } } }
    end
    if i == 2 or i == 3 then
      meta.gutter[2] = { position = { row = 0, column = 5 }, priority = 101,
        chunk = { { text = "4", capture = "ForgeInlineRemovedText" } } }
    end
  end
  local replica = state.replica
  eq(require("forge.views.status.render").apply_body(replica, body_page, true).kind, "Applied")
  local function visible()
    local displayed = { "warehouse,", "send(4)", "quota4 = 8", "trackingNumber,", "unchanged" }
    return vim.tbl_filter(function(text) return buffer.find_row(replica.buffer, text) ~= nil end, displayed)
  end
  keymap.invoke("<leader>a")
  eq(visible(), { "send(4)", "quota4 = 8", "unchanged" })
  keymap.invoke("<leader>m")
  eq(visible(), { "send(4)", "unchanged" })
  keymap.invoke("<leader>r")
  eq(visible(), {})
  keymap.invoke("<leader>a")
  eq(visible(), { "warehouse,", "trackingNumber,", "unchanged" })
end

T["inline modifications are selectable and filter as one row"] = function()
  local state = review_status("unstaged", nil, true)
  local body_page = review_body(state.document, 1, { "quota = 8" })
  body_page.snapshot.block[1].metadata.gutter = {
    { position = { row = 0, column = 0 }, priority = 100, chunk = { { text = "~", capture = "ForgeModifyLineNr" } } },
    { position = { row = 0, column = 8 }, priority = 101, chunk = { { text = "4", capture = "ForgeInlineRemovedText" } } },
  }
  local replica = state.replica
  eq(require("forge.views.status.render").apply_body(replica, body_page, true).kind, "Applied")
  keymap.invoke("<leader>a")
  keymap.invoke("<leader>r")
  local row = assert(buffer.find_row(replica.buffer, "quota = 48"))
  local marks = vim.api.nvim_buf_get_extmarks(replica.buffer, -1, { row - 1, 0 }, { row - 1, -1 }, { details = true })
  eq(vim.iter(marks):any(function(mark)
    return mark[3] == 8 and mark[4].end_col == 9 and mark[4].hl_group == "ForgeInlineRemovedText"
  end), true)
  vim.api.nvim_win_set_cursor(0, { row, 0 })
  keymap.feed("Vy")
  eq(vim.fn.getreg('"', 1, true), { "quota = ~4~8" })
  keymap.invoke("<leader>m")
  eq(buffer.find_row(replica.buffer, "quota = 48"), nil)
end

T["visual selections quote only selected deletion bytes and W keeps the gutter"] = function()
  local state, _, go = review_status("unstaged", nil, true)
  local body_page = review_body(state.document, 1, { "a = run(β)" })
  body_page.snapshot.block[1].metadata.gutter = {
    { position = { row = 0, column = 0 }, priority = 100, chunk = { { text = "~ ", capture = "ForgeModifyLineNr" } } },
    { position = { row = 0, column = 4 }, priority = 101, chunk = { { text = "<inline>", capture = "ForgeInlineRemovedText" } } },
    { position = { row = 0, column = 8 }, priority = 101, chunk = { { text = "α", capture = "ForgeInlineRemovedText" } } },
  }
  eq(require("forge.views.status.render").apply_body(state.replica, body_page, true).kind, "Applied")
  go("a = ", 5)
  eq(vim.api.nvim_get_current_line(), "a = <inline>run(αβ)")
  keymap.feed("v5ly")
  eq(vim.fn.getreg('"'), "~inline~")
  keymap.feed("Vy")
  eq(vim.fn.getreg('"'), "a = ~<inline>~run(~α~β)\n")
  keymap.invoke("W")
  keymap.feed("y")
  eq(vim.fn.getreg('"'), "~ a = ~<inline>~run(~α~β)\n")
  keymap.feed("yy")
  eq(vim.fn.getreg('"'), "a = run(β)\n")
  local row = vim.fn.line(".") - 1
  local render = require("forge.views.status.render")
  eq(render.locate(state.replica, row, #"a = <inline>run(α").position.column, #"a = run(")
end

T["Enter and dot on the inline marker jump to the extracted helper"] = function()
  local state, take, go = review_status("unstaged", nil, true)
  local helper = "private run() {"
  local body_page = review_body(state.document, 1, { "a = run()", helper })
  local meta = body_page.snapshot.block[1].metadata
  meta.extraction_target = { block = body_page.snapshot.block[2].id, position = { row = 0, column = 0 } }
  meta.gutter = { { position = { row = 0, column = 4 }, priority = 101,
    chunk = { { text = "<inline>", capture = "ForgeInlineRemovedText" } } } }
  eq(require("forge.views.status.render").apply_body(state.replica, body_page, true).kind, "Applied")
  for _, key in ipairs({ "<CR>", "." }) do
    go("a = ", 6)
    keymap.invoke(key)
    eq(vim.api.nvim_get_current_line(), helper)
    keymap.feed("<C-o>")
    eq(vim.api.nvim_win_get_cursor(0)[2], 6)
    eq(vim.api.nvim_get_current_line(), "a = <inline>run()")
  end
  go("a = ", 12)
  keymap.invoke("<CR>")
  local input = take("open_target").spec.params.input
  eq(input.action, "open")
  eq(input.location.position.column, 4)
end

T["filters hide the file heading when its last changed row disappears"] = function()
  local state = review_status("unstaged", nil, true)
  local body_page = review_body(state.document, 1, { "removed", "context", "added" })
  for i, capture in ipairs({ "ForgeDeleteLineNr", "ForgeContextLineNr", "ForgeAddLineNr" }) do
    body_page.snapshot.block[i].metadata.gutter = { { position = { row = 0, column = 0 }, priority = 100,
      chunk = { { text = "1", capture = capture } } } }
  end
  local replica = state.replica
  eq(require("forge.views.status.render").apply_body(replica, body_page, true).kind, "Applied")
  keymap.invoke("<leader>a")
  eq(buffer.find_row(replica.buffer, "A.txt") ~= nil, true)
  keymap.invoke("<leader>r")
  eq(buffer.find_row(replica.buffer, "A.txt"), nil)
  eq(buffer.find_row(replica.buffer, "context"), nil)
  eq(buffer.find_row(replica.buffer, "B.txt") ~= nil, true)
  keymap.invoke("<leader>a")
  eq(buffer.find_row(replica.buffer, "A.txt") ~= nil, true)
  eq(buffer.find_row(replica.buffer, "added") ~= nil, true)
end

T["Tab waits for filtered membership and never requests a nonmatching file body"] = function()
  local state, take, go, host = review_status("unstaged", nil, true)
  local function count(operation)
    return #vim.tbl_filter(function(item) return item.spec.params.operation == operation end, host.requests)
  end
  eq(count("filter_files"), 0)
  keymap.invoke("<leader>a")
  local page = take("filter_files")
  go("A.txt")
  keymap.invoke("<Tab>")
  eq(count("demand"), 0)
  local function reply(item, excluded)
    item:reply(vim.tbl_map(function(file)
      return { id = file.id, generation = file.generation, matches = file.id ~= excluded }
    end, item.spec.params.files))
  end
  reply(page, 1)
  wait_until(function() return not buffer.find_row(state.replica.buffer, "A.txt") end, "nonmatching heading stayed visible")
  eq(count("demand"), 0)
  keymap.invoke("<leader>a")
  eq(buffer.find_row(state.replica.buffer, "A.txt") ~= nil, true)
  eq(count("filter_files"), 1)
end

T["native addition filters hide new files and restore them when cleared"] = function()
  local state, take = review_status("unstaged", nil, true)
  local function toggle(key, revision, hidden)
    keymap.invoke(key)
    take("diff_view"):reply({ { document = state.document, body = {}, delta = {
      document = state.document, base = revision - 1, next = revision, file = {}, removed = {},
      diff_view = { presentation = "full", visibility = "all", filters = { adds = hidden, imports = true } },
    } } })
    wait_until(function() return state.replica.revision == revision end, "view did not settle")
  end
  toggle("<leader>w", 1, false)
  toggle("<leader>a", 2, true)
  local page = take("filter_files")
  eq(page.spec.params.filters.adds, true)
  page:reply({ { id = 1, generation = 1, matches = false } })
  local function visible() return buffer.find_row(state.replica.buffer, "A.txt") ~= nil end
  wait_until(function() return not visible() end, "nonmatching heading stayed visible")
  toggle("<leader>a", 3, false)
  wait_until(visible, "clearing native filters left the heading hidden")
end

T["clearing filters ignores an outstanding membership reply"] = function()
  local state, take = review_status("unstaged", nil, true)
  keymap.invoke("<leader>r")
  local page = take("filter_files")
  keymap.invoke("<leader>r")
  page:reply({ { id = 1, generation = 1, matches = false } })
  wait_until(function() return not state.request_active and not state.scheduled end, "filter change did not settle")
  eq(buffer.find_row(state.replica.buffer, "A.txt") ~= nil, true)
end

local function linked_status_worktree()
  local seed = git_repository.create({ files = { ["README.md"] = { "committed" } } })
  local root = temp.directory("worktrees")
  seed.run({ "clone", "--bare", "--quiet", ".", root .. "/.bare" })
  vim.fn.writefile({ "gitdir: ./.bare" }, root .. "/.git")
  git_repository.run(root, { "worktree", "add", "--quiet", "main", "main" })
  return root
end

local function worktree_picker(use_terminal)
  -- Headless Neovim can retain its initial window dimensions after a resize.
  local layout = require("forge.views.picker.layout")
  local host_bounds = layout.host_bounds
  stub(layout, "host_bounds", function(windows)
    local bounds = host_bounds(windows)
    bounds.width, bounds.right = 150, bounds.left + 150
    return bounds
  end)
  vim.o.columns, vim.o.lines = 150, 46
  local timers = dofile("nvim/plugins/forge/tests/support/deferred.lua").install({ 100 })
  local directory = temp.directory("picker-state")
  local stdpath = vim.fn.stdpath
  stub(vim.fn, "stdpath", function(kind) return kind == "state" and directory or stdpath(kind) end)
  local picker = require("forge.views.picker")
  local host = mock_client.new()
  local flow = { repository = mock_client.recording("status-worktrees.json"), host = host }
  stub(require("forge.views.status.worktree_sync"), "refresh", function(_, done) flow.sync = done end)
  local terminal = require("forge.views.status.worktree_terminal")
  stub(terminal, "check", function() end)
  stub(terminal, "workspaces", function(done) flow.workspaces = done end)
  if not use_terminal then
    stub(terminal, "close_workspace", function(_, _, _, done)
      flow.closing = done
      if not flow.hold_close then done() end
    end)
  end
  local github = require("github.gh")
  stub(github, "past_pulls_async", function(_, tips, done)
    flow.history_count = (flow.history_count or 0) + 1
    flow.tips, flow.history = tips, done
  end)
  stub(github, "open_pulls_async", function(_, done)
    flow.lookups = (flow.lookups or 0) + 1
    flow.lookup = done
  end)
  stub(require("forge.integrations.datetime"), "now", function() return 1700000120 end)
  local method = require("forge.rpc").repository_status_context
  local status_document = require("forge.rpc").repository_status_document
  flow.preview_count = 0
  host:handle(status_document, function(request)
    eq(request.spec.params.operation, "worktree_preview")
    flow.preview_count = flow.preview_count + 1
  end)
  function flow.preview() return host:take(status_document) end
  host:defer(method)
  function flow.request() return host:take(method) end
  function flow.start()
    require("forge.views.status.worktree").open_current()
    flow.request():reply(flow.repository)
  end
  function flow.open()
    flow.start()
    timers.fire(100)
    flow.active = assert(picker._state_for_test())
    return flow.active.buf
  end
  flow.timers = timers
  function flow.close() picker.close(false) end
  MiniTest.finally(function() pcall(flow.close) end)
  return flow
end

T["branch pins carry from wb to wn and only local branches offer deletion"] = function()
  local flow = worktree_picker()
  local function show(action)
    require("forge.views.status.worktree").pick(action, { workspace = flow.repository.source }, vim.api.nvim_get_current_win())
    flow.request():reply(flow.repository)
    return assert(require("forge.views.picker")._state_for_test())
  end
  show("branch")
  vim.api.nvim_feedkeys("p", "mx", false)
  flow.close()
  local active = show("new")
  eq(active.spec.page_list[1].option_list[1].pinned, true)
  eq(vim.fn.maparg("J", "n") ~= "", true)
  vim.api.nvim_feedkeys(vim.keycode("<Tab>"), "mx", false)
  eq(vim.fn.maparg("J", "n"), "")
end

T["saved prefixes keep pins visible and ignore remote names"] = function()
  local flow = worktree_picker()
  table.insert(flow.repository.bases, { reference = "refs/remotes/origin/garden/fern", commit = "abc" })
  flow.repository.tips["refs/remotes/origin/garden/fern"] = { committed_at = 1700000020, subject = "Plant fern" }
  local function show()
    require("forge.views.status.worktree").pick("branch", { workspace = flow.repository.source }, vim.api.nvim_get_current_win())
    flow.request():reply(flow.repository)
    local buffer = assert(require("forge.views.picker")._state_for_test()).buf
    return function(name)
      return table.concat(vim.api.nvim_buf_get_lines(buffer, 0, -1, false), "\n"):find(name, 1, true) ~= nil
    end
  end
  show()
  keymap.invoke("p")
  local picker_layer = vim.api.nvim_win_get_config(0).zindex
  keymap.invoke("<C-f>")
  eq(vim.api.nvim_win_get_config(0).zindex > picker_layer, true)
  vim.api.nvim_buf_set_lines(0, 0, -1, false, { "garden/", "orchard/" })
  keymap.invoke("<C-s>")
  flow.close()
  local visible = show()
  eq(visible("main"), true)
  vim.api.nvim_feedkeys(vim.keycode("<Tab>"), "mx", false)
  eq(visible("origin/main"), false)
  eq(visible("origin/garden/fern"), true)
  keymap.invoke("F")
  eq(visible("origin/main"), true)
  keymap.invoke("F")
  flow.close()
  local checkout = flow.open()
  local function rows()
    return table.concat(vim.api.nvim_buf_get_lines(checkout, 0, -1, false), "\n")
  end
  eq(rows():find("main", 1, true), nil)
  keymap.invoke("F")
  eq(rows():find("main", 1, true) ~= nil, true)
  keymap.invoke("<C-f>")
  eq(rows():find("main", 1, true), nil)
  keymap.invoke("<C-c>")
  assert(vim.wait(1000, function() return rows():find("main", 1, true) ~= nil end))
end

T["prefix edits preview without taking focus and cancel restores the checkout"] = function()
  local flow = worktree_picker()
  local list = flow.open()
  local function visible()
    return table.concat(vim.api.nvim_buf_get_lines(list, 0, -1, false), "\n"):find("main", 1, true) ~= nil
  end
  eq(visible(), true)
  keymap.invoke("<C-f>")
  local editor = vim.api.nvim_get_current_win()
  vim.api.nvim_buf_set_lines(0, 0, -1, false, { "orchard/" })
  vim.api.nvim_exec_autocmds("TextChangedI", { buffer = vim.api.nvim_get_current_buf() })
  eq(visible(), false)
  eq(vim.api.nvim_get_current_win(), editor)
  keymap.invoke("<C-c>")
  assert(vim.wait(1000, visible))
end

T["new checkout links shared directories before running repository setup"] = function()
  local flow = worktree_picker()
  local root = temp.directory("garden")
  local destination = root .. "/topic"
  vim.fn.mkdir(destination)
  vim.fn.mkdir(root .. "/plants")
  flow.repository.root = root
  stub(require("forge.views.status.worktree_terminal"), "preflight", function(done) done() end)
  require("forge.views.status.worktree").pick("new", { workspace = root }, vim.api.nvim_get_current_win())
  flow.request():reply(flow.repository)
  keymap.invoke("<CR>")
  eq(vim.api.nvim_get_current_line(), "garden/")
  buffer.set(0, "garden/topic")
  keymap.invoke("<CR>")
  local request = flow.request()
  local setup_call
  stub(vim.fn, "executable", function(program) return program == "seed" and 1 or 0 end)
  stub(vim, "system", function(command, options)
    setup_call = { command, options.cwd, vim.uv.fs_realpath(destination .. "/.plants") }
  end)
  request:reply({ path = destination, branch = "garden/topic", commit = flow.repository.bases[1].commit })
  eq(setup_call, { { "seed" }, destination, vim.uv.fs_realpath(root .. "/plants") })
end

T["checked out branch deletion waits for worktree removal"] = function()
  local flow = worktree_picker()
  flow.hold_close = true
  require("forge.views.status.worktree").pick("branch", { workspace = flow.repository.source }, vim.api.nvim_get_current_win())
  flow.request():reply(flow.repository)
  local list = require("forge.views.picker")._state_for_test().buf
  eq(buffer.find_row(list, "main") ~= nil, true)
  keymap.invoke("J")
  local base = flow.repository.bases[1]
  flow.request():reply({ state = "confirm", changes = { "Pushed tip: " .. base.commit }, confirmation = base.commit })
  local preview = mock_client.recording("worktree-confirm.json")
  flow.request():reply(preview)
  local text = table.concat(vim.api.nvim_buf_get_lines(0, 0, -1, false), "\n")
  eq(text:find("Untracked  local", 1, true) ~= nil, true)
  eq(text:find("Branch     main", 1, true) ~= nil, true)
  eq(vim.trim(vim.api.nvim_win_get_config(0).footer[1][1]), "y worktree and branch  n cancel")
  local warning = assert(buffer.find_row(0, "This will also delete the checked-out worktree."))
  local marks = vim.api.nvim_buf_get_extmarks(0, -1, { warning - 1, 0 }, { warning - 1, -1 }, { details = true })
  eq(marks[1][4].hl_group, "DiagnosticError")
  eq(text:find("Pushed tip", 1, true) ~= nil, true)
  eq(text:find(flow.repository.checkouts[1].path, 1, true) ~= nil, true)
  keymap.invoke("y")
  assert(flow.closing, "branch deletion skipped workspace closure")
  eq(flow.host.requests[#flow.host.requests].spec.params.confirmation, nil)
  flow.closing()
  local removal = flow.request()
  eq(removal.spec.params.operation, "worktree_remove")
  eq(removal.spec.params.confirmation, preview.confirmation)
  eq(buffer.find_row(list, "main"), nil)
  removal:reply(mock_client.recording("worktree-removed.json"))
  local deletion = flow.request()
  eq(deletion.spec.params.operation, "branch_delete")
  eq(deletion.spec.params.confirmation, base.commit)
  eq(buffer.find_row(list, "main"), nil)
  deletion:fail("Branch moved")
  eq(buffer.find_row(list, "main") ~= nil, true)
end

T["branch without a checkout confirms only the local branch"] = function()
  local flow = worktree_picker()
  table.remove(flow.repository.checkouts, 1)
  require("forge.views.status.worktree").pick("new", { workspace = flow.repository.source }, vim.api.nvim_get_current_win())
  flow.request():reply(flow.repository)
  keymap.invoke("J")
  local base = flow.repository.bases[1]
  flow.request():reply({ state = "confirm", changes = { "Unpushed commits: 2" }, confirmation = base.commit })
  eq(vim.trim(vim.api.nvim_win_get_config(0).footer[1][1]), "y delete branch  n cancel")
  assert(buffer.find_row(0, "Unpushed commits: 2"))
  eq(buffer.find_row(0, "worktree"), nil)
  keymap.invoke("y")
  local deletion = flow.request()
  eq(deletion.spec.params.operation, "branch_delete")
  eq(deletion.spec.params.confirmation, base.commit)
  deletion:reply(mock_client.recording("worktree-removed.json"))
end

T["worktree picker b deletes the selected branch only after checkout removal"] = function()
  local flow = worktree_picker()
  local list = flow.open()
  keymap.invoke("J")
  flow.request():reply(mock_client.recording("worktree-confirm.json"))
  eq(vim.trim(vim.api.nvim_win_get_config(0).footer[1][1]), "y worktree only  b and branch  n cancel")
  keymap.invoke("b")
  local base = flow.repository.bases[1]
  local preview = flow.request()
  eq(preview.spec.params.operation, "branch_delete")
  eq(preview.spec.params.base, base)
  preview:reply({ state = "confirm", changes = { "Pushed tip" }, confirmation = base.commit })
  local removal = flow.request()
  eq(removal.spec.params.operation, "worktree_remove")
  eq(buffer.find_row(list, "main"), nil)
  removal:reply(mock_client.recording("worktree-removed.json"))
  local deletion = flow.request()
  eq(deletion.spec.params.operation, "branch_delete")
  eq(deletion.spec.params.confirmation, base.commit)
  eq(deletion.spec.params.base, base)
  deletion:reply(mock_client.recording("worktree-removed.json"))
  eq(buffer.find_row(list, "main"), nil)
end

T["failed checkout removal does not delete the branch"] = function()
  local flow = worktree_picker()
  local list = flow.open()
  keymap.invoke("J")
  flow.request():reply(mock_client.recording("worktree-confirm.json"))
  keymap.invoke("b")
  flow.request():reply({ state = "confirm", changes = {}, confirmation = flow.repository.bases[1].commit })
  local removal = flow.request()
  eq(removal.spec.params.operation, "worktree_remove")
  local count = #flow.host.requests
  removal:fail("Checkout changed")
  eq(#flow.host.requests, count)
  assert(buffer.find_row(list, "main"))
end

T["detached checkout deletion offers no branch action"] = function()
  local flow = worktree_picker()
  flow.repository.checkouts[1].branch = nil
  flow.open()
  keymap.invoke("J")
  flow.request():reply(mock_client.recording("worktree-confirm.json"))
  eq(vim.trim(vim.api.nvim_win_get_config(0).footer[1][1]), "y delete worktree  n cancel")
  eq(vim.fn.maparg("b", "n"), "")
  keymap.invoke("n")
end

T["branch rows show newest HEAD first before pinning"] = function()
  local flow = worktree_picker()
  table.insert(flow.repository.bases, { reference = "refs/heads/zenith", commit = "123456789" })
  flow.repository.tips["refs/heads/zenith"] = { committed_at = 1700000050, subject = "Survey stars" }
  require("forge.views.status.worktree").pick("branch", { workspace = flow.repository.source }, vim.api.nvim_get_current_win())
  local request = flow.request()
  eq(request.spec.params.operation, "worktree_branches")
  request:reply(flow.repository)
  local function rows()
    return table.concat(vim.api.nvim_buf_get_lines(0, 0, -1, false), "\n")
  end
  eq(rows():find("1234567 Survey stars", 1, true) < rows():find("aaaaaaa main", 1, true), true)
  require("forge.views.picker").move_selection(1)
  keymap.invoke("p")
  eq(rows():find("aaaaaaa main", 1, true) < rows():find("1234567 Survey stars", 1, true), true)
end

T["branch pickers share an outstanding checkout lookup and reuse its result"] = function()
  local flow = worktree_picker()
  flow.open()
  flow.close()
  local function show(action)
    require("forge.views.status.worktree").pick(action, { workspace = flow.repository.source }, vim.api.nvim_get_current_win())
    flow.request():reply(flow.repository)
    isolation.drain_scheduled_work()
    return assert(require("forge.views.picker")._state_for_test()).buf
  end
  local list = show("branch")
  flow.lookup({ { number = 12, title = "Plant bulbs", isDraft = true, headRefName = "main", headRefOid = "abc" } })
  eq(buffer.find_row(list, " Plant bulbs") ~= nil, true)
  eq(buffer.find_row(list, "#12"), nil)
  flow.close()
  eq(buffer.find_row(show("new"), "Plant bulbs") ~= nil, true)
  eq(flow.lookups, 1)
end

T["checkout activity uses completed years and marks the current branch"] = function()
  local flow = worktree_picker()
  local repo = flow.repository
  repo.source = repo.checkouts[1].path
  local function date(year, day)
    return os.time({ year = year, month = 11, day = day, hour = 12 })
  end
  repo.revisions[repo.source].committed_at = date(2022, 15)
  repo.revisions[repo.checkouts[2].path].committed_at = date(2022, 14)
  local list = flow.open()
  local row = assert(buffer.find_row(list, "*main"))
  eq(buffer.find_row(list, "November 15"), row)
  eq(buffer.find_row(list, "Last Year") ~= nil, true)
  flow.close()
  repo.revisions[repo.source].committed_at = date(2021, 14)
  eq(buffer.find_row(flow.open(), "2 Years") ~= nil, true)
end

T["merged checkout lookup follows GitHub pages until the original PR head matches"] = function()
  local github = require("github.gh")
  local lookup = github.past_pulls_async
  local flow = worktree_picker()
  local list = flow.open()
  isolation.drain_scheduled_work()
  local requests = {}
  stub(github, "_backend", { system_async = function(command, _, reply)
    requests[#requests + 1] = command
    local first = #requests == 1
    local page = { nodes = { { headRefOid = first and string.rep("b", 40) or flow.tips.main,
      state = first and "CLOSED" or "MERGED", title = first and "New beds" or "Grow herbs", number = 7 } },
      pageInfo = { hasNextPage = true, endCursor = first and "next" or "unused" } }
    reply({ code = 0, stdout = vim.json.encode({ data = { repository = { nameWithOwner = "sample/garden", branch1 = page } } }) })
  end })
  lookup(flow.repository.source, flow.tips, flow.history)
  eq(#requests, 2)
  assert(vim.tbl_contains(requests[1], "branch1=main"))
  assert(vim.tbl_contains(requests[2], "cursor1=next"))
  assert(buffer.find_row(list, " Grow herbs"))
  eq(buffer.find_row(list, "New beds"), nil)
end

T["merged PR titles follow the exact head across pickers independently of upstream status"] = function()
  local flow = worktree_picker()
  local list = flow.open()
  isolation.drain_scheduled_work()
  local commit = flow.repository.checkouts[1].commit
  eq(flow.tips, { main = commit })
  flow.history({ main = { state = "merged", text = "Grow herbs" } })
  eq(buffer.find_row(list, " Grow herbs"), buffer.find_row(list, "aaaaaaa"))
  flow.close()
  require("forge.views.status.worktree").pick("branch", { workspace = flow.repository.source }, vim.api.nvim_get_current_win())
  flow.request():reply(flow.repository)
  isolation.drain_scheduled_work()
  list = require("forge.views.picker")._state_for_test().buf
  eq(flow.history_count, 1)
  assert(buffer.find_row(list, ""))
  flow.sync({ main = commit })
  eq(buffer.find_row(list, "↓"), assert(buffer.find_row(list, " Grow herbs")))
end

T["an open PR takes precedence over closed history on the same branch"] = function()
  local flow = worktree_picker()
  local list = flow.open()
  isolation.drain_scheduled_work()
  flow.history({ main = { state = "closed", text = "Water beds" } })
  assert(buffer.find_row(list, " Water beds"))
  flow.lookup({ { number = 15, title = "Plant seeds", headRefName = "main", headRefOid = flow.tips.main } })
  assert(buffer.find_row(list, " Plant seeds"))
  eq(buffer.find_row(list, "Water beds"), nil)
end

T["remote rows stay blank even at a merged local tip"] = function()
  local flow = worktree_picker()
  local commit = flow.repository.checkouts[1].commit
  flow.repository.bases[2].commit = commit
  require("forge.views.status.worktree").pick("branch", { workspace = flow.repository.source }, vim.api.nvim_get_current_win())
  flow.request():reply(flow.repository)
  isolation.drain_scheduled_work()
  flow.history({ main = { state = "merged", text = "Grow herbs" } })
  local list = require("forge.views.picker")._state_for_test().buf
  assert(buffer.find_row(list, ""))
  vim.api.nvim_feedkeys(vim.keycode("<Tab>"), "mx", false)
  assert(buffer.find_row(list, "origin/main"))
  eq(buffer.find_row(list, ""), nil)
  flow.lookup({ { number = 15, title = "Plant seeds", headRefName = "main", headRefOid = commit } })
  assert(buffer.find_row(list, " Plant seeds"))
  flow.sync({ main = commit })
  eq(buffer.find_row(list, "↓"), nil)
end

T["a reused branch name never inherits a merged checkout icon"] = function()
  local flow = worktree_picker()
  flow.open()
  isolation.drain_scheduled_work()
  flow.history({ main = { state = "merged", text = "Grow herbs" } })
  flow.close()
  local head = string.rep("f", 40)
  flow.repository.checkouts[1].commit, flow.repository.bases[1].commit = head, head
  local list = flow.open()
  isolation.drain_scheduled_work()
  eq(flow.tips.main, head)
  eq(buffer.find_row(list, ""), nil)
end

T["upstream refresh marks a behind branch without moving HEAD"] = function()
  local flow = worktree_picker()
  local list = flow.open()
  isolation.drain_scheduled_work()
  local function position()
    local line = buffer.line(list, buffer.find_row(list, "aaaaaaa"))
    return vim.fn.strdisplaywidth(line:match("^(.-)aaaaaaa"))
  end
  local before = position()
  eq(buffer.find_row(list, "↓"), nil)
  flow.sync({ main = flow.repository.checkouts[1].commit })
  eq(buffer.find_row(list, "↓"), buffer.find_row(list, "aaaaaaa"))
  eq(position(), before)
end

T["pull pulses immediately and stops before showing a dismissible failure"] = function()
  local flow = worktree_picker()
  local list = flow.open()
  local complete
  stub(vim, "system", function(_, _, callback) complete = callback end)
  keymap.invoke("P")
  eq(buffer.find_row(list, "◉") ~= nil, true)
  complete({ code = 1, signal = 0, stderr = "Tracking branch unavailable" })
  isolation.drain_scheduled_work()
  eq(buffer.find_row(list, "◉"), nil)
  local dialog = vim.api.nvim_get_current_buf()
  eq(buffer.find_row(dialog, "Tracking branch unavailable") ~= nil, true)
  eq(buffer.find_row(dialog, "[n]"), nil)
  keymap.invoke("y")
  eq(vim.api.nvim_get_current_buf(), list)
end

local function removal_workspace()
  local flow = worktree_picker(true)
  flow.panes = {
    { pane_id = 10, window_id = 1, workspace = "ferrous:main", cwd = "file:///ferrous/main" },
    { pane_id = 11, window_id = 1, workspace = "ferrous:main", cwd = "file:///ferrous/main/src" },
    { pane_id = 20, window_id = 2, workspace = "ferrous:detached:team/previous", cwd = "file:///ferrous/team/previous" },
  }
  flow.commands = {}
  stub(vim, "env", { WEZTERM_PANE = "20" })
  stub(vim.fn, "executable", function() return 1 end)
  stub(vim.api, "nvim_ui_send", nil)
  stub(vim, "system", function(args, _, done)
    local action = args[4]
    if action == "list" then
      done({ code = 0, signal = 0, stdout = vim.json.encode(flow.panes) })
      return
    end
    flow.commands[#flow.commands + 1] = action .. ":" .. args[6]
    if action == "move-pane-to-new-tab" then
      flow.panes[1].window_id, flow.panes[1].workspace = tonumber(args[8]), flow.panes[3].workspace
    elseif action == "kill-pane" then
      flow.panes = vim.tbl_filter(function(pane) return pane.pane_id ~= tonumber(args[6]) end, flow.panes)
    end
    done({ code = 0, signal = 0, stdout = "" })
  end)
  return flow
end

T["current checkout moves the editor out and closes the old workspace before Git"] = function()
  local flow = removal_workspace()
  vim.env.WEZTERM_PANE = "10"
  flow.repository.source = flow.repository.checkouts[1].path
  flow.open()
  keymap.invoke("J")
  flow.request():reply(mock_client.recording("worktree-confirm.json"))
  eq(flow.commands, {})
  keymap.invoke("y")
  local removal = flow.request()
  eq(flow.commands, { "activate-pane:20", "move-pane-to-new-tab:10", "activate-pane:20", "kill-pane:11" })
  eq(flow.panes[1].workspace, flow.panes[2].workspace)
  eq(removal.spec.params.source, flow.repository.checkouts[2].path)
end

T["a conflicting pane in the same workspace stops both closure and deletion"] = function()
  local flow = removal_workspace()
  flow.panes[2].cwd = "file:///another/ferrous/main"
  local errors = notify.capture({ notifications = true })
  local list = flow.open()
  keymap.invoke("J")
  flow.request():reply(mock_client.recording("worktree-confirm.json"))
  local before = #flow.host.requests
  keymap.invoke("y")
  wait_until(function() return table.concat(errors:messages()):find("Cannot verify WezTerm workspace", 1, true) end,
    "missing workspace warning")
  eq(flow.commands, {})
  for i = before + 1, #flow.host.requests do
    assert(flow.host.requests[i].spec.params.operation ~= "worktree_remove")
  end
  assert(buffer.find_row(list, "aaaaaaa"))
end

T["current checkout waits for workspace closure before removal"] = function()
  local flow = worktree_picker()
  flow.hold_close = true
  local other = flow.repository.checkouts[2]
  flow.repository.source = flow.repository.checkouts[1].path
  stub(require("forge.views.status.worktree_terminal"), "alternative", function(_, _, done)
    done(other, { pane_id = 12, window_id = 3, workspace = "ferrous:detached:team/previous" })
  end)
  flow.open()
  keymap.invoke("J")
  flow.request():reply(mock_client.recording("worktree-confirm.json"))
  assert(buffer.find_row(0, "This will delete your current worktree."))
  eq(buffer.find_row(0, "Untracked  local") ~= nil, true)
  keymap.invoke("n")
  eq(flow.closing, nil)
  keymap.invoke("J")
  flow.request():reply(mock_client.recording("worktree-confirm.json"))
  keymap.invoke("y")
  assert(flow.closing, "current checkout skipped workspace closure")
  eq(flow.host.requests[#flow.host.requests].spec.params.confirmation, nil)
  flow.closing()
  local removal = flow.request()
  eq(removal.spec.params.source, other.path)
  removal:reply(mock_client.recording("worktree-removed.json"))
  eq(require("forge.views.picker").is_open(), false)
end

local function worktree_preview_window()
  for _, window in ipairs(vim.api.nvim_tabpage_list_wins(0)) do
    if vim.bo[vim.api.nvim_win_get_buf(window)].filetype == "ForgeWorktreePreview" then return window end
  end
end

T["worktree preview follows selection with one snapshot request per checkout"] = function()
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local flow = worktree_picker()
  flow.repository.source = flow.repository.root
  vim.bo.filetype = "ForgeHarness"
  flow.open()
  local window = assert(worktree_preview_window())
  local loading = vim.api.nvim_win_get_buf(window)
  eq(vim.wo[window].winbar, "")
  eq(buffer.line(loading, 1), "")
  eq(flow.timers.fire(100), 1)
  eq(buffer.find_row(loading, "Loading worktree status") ~= nil, true)
  local first = flow.preview()
  eq(first.spec.params.workspace, flow.repository.checkouts[1].path)
  keymap.invoke("<Down>")
  first:reply(fixture.snapshot(first.spec.params.document, { path = "stale.txt" }))
  local second = flow.preview()
  eq(worktree_preview_window(), window)
  eq(vim.api.nvim_win_get_buf(window), loading)
  eq(second.spec.params.workspace, flow.repository.checkouts[2].path)
  second:reply(fixture.snapshot(second.spec.params.document, { path = "selected.txt" }))
  wait_until(function() return vim.api.nvim_win_get_buf(window) ~= loading end, "selected worktree status did not appear")
  eq(vim.api.nvim_buf_is_valid(loading), false)
  local preview = vim.api.nvim_win_get_buf(window)
  eq(buffer.find_row(preview, "Unstaged changes (1)") ~= nil, true)
  eq(buffer.find_row(preview, "selected.txt") ~= nil, true)
  local winbar = vim.api.nvim_eval_statusline(vim.wo[window].winbar, { winid = window, use_winbar = true }).str
  eq(vim.trim(winbar), "Status")
  eq(vim.bo[preview].modifiable, false)
  eq(vim.api.nvim_get_current_win(), flow.active.win)
  eq(vim.api.nvim_win_get_config(window).focusable, false)
  eq(vim.api.nvim_win_get_height(window), vim.api.nvim_win_get_config(flow.active.win).row)
  keymap.invoke("<Up>")
  local last = flow.preview()
  eq(vim.api.nvim_win_get_buf(window), preview)
  flow.close()
  eq(vim.api.nvim_buf_is_valid(preview), false)
  last:reply(fixture.snapshot(last.spec.params.document))
  isolation.drain_scheduled_work()
  eq(flow.preview_count, 3)
  eq(worktree_preview_window(), nil)
end

T["an empty worktree search clears the preview and leaves the search focused"] = function()
  local flow = worktree_picker()
  flow.open()
  local request = flow.preview()
  request:reply(dofile("nvim/plugins/forge/tests/support/status_fixture.lua").snapshot(request.spec.params.document))
  wait_until(function()
    return buffer.find_row(vim.api.nvim_win_get_buf(worktree_preview_window()), "source.txt")
  end, "worktree status did not appear")
  keymap.invoke("/")
  buffer.set(flow.active.search_buf, "no such checkout")
  vim.api.nvim_exec_autocmds("TextChangedI", { buffer = flow.active.search_buf })
  eq(worktree_preview_window(), nil)
  eq(vim.api.nvim_get_current_win(), flow.active.search_win)
end

T["returning to the current worktree uncovers the editor even with a pending preview"] = function()
  local flow = worktree_picker()
  local origin = vim.api.nvim_get_current_win()
  buffer.set(0, "unsaved changes")
  flow.open()
  local request = flow.preview()
  keymap.invoke("<Down>")
  eq(worktree_preview_window(), nil)
  request:reply(dofile("nvim/plugins/forge/tests/support/status_fixture.lua").snapshot(request.spec.params.document))
  isolation.drain_scheduled_work()
  eq(worktree_preview_window(), nil)
  eq(buffer.text(vim.api.nvim_win_get_buf(origin)), "unsaved changes")
  eq(vim.api.nvim_get_current_win(), flow.active.win)
  keymap.invoke("<Up>")
  eq(flow.preview().spec.params.workspace, flow.repository.checkouts[1].path)
end

T["workspace discovery before Git shows the current checkout first without a preview read"] = function()
  local flow = worktree_picker()
  require("forge.views.status.worktree").open_current()
  local request = flow.request()
  flow.workspaces(function(_, checkout) return checkout.branch == nil end)
  eq(require("forge.views.picker").is_open("worktrees"), false)
  request:reply(flow.repository)
  local list = require("forge.views.picker")._state_for_test().buf
  eq(buffer.find_row(list, "team/previous"), buffer.find_row(list, "Activity") + 1)
  isolation.drain_scheduled_work()
  eq(worktree_preview_window(), nil)
  flow.host:expect_no_request(require("forge.rpc").repository_status_document)
end

T["G previews a worktree PR without changing the Enter destination"] = function()
  local flow = worktree_picker()
  local github = require("forge.rpc").github
  flow.host:defer(github.review_document_open)
  flow.host:respond(github.review_document_close, {})
  local list = flow.open()
  isolation.drain_scheduled_work()
  flow.lookup({ { number = 7, title = "Grow herbs", repo = "sample/garden", headRefName = "main",
    headRefOid = flow.repository.checkouts[1].commit } })
  keymap.invoke("G")
  local preview = flow.host:take(github.review_document_open)
  eq(preview.spec.params.repository.name, "garden")
  eq(preview.spec.params.number, 7)
  eq(vim.api.nvim_get_current_buf(), list)
  keymap.invoke("<CR>")
  local request = flow.request()
  eq(request.spec.params.operation, "worktree_verify")
  eq(request.spec.params.checkout, flow.repository.checkouts[1])
  preview:reply({ document = "late-garden" })
  isolation.drain_scheduled_work()
  flow.host:expect_no_request(github.review_document_header_load)
end

T["an issue action verifies a matching checkout before starting a fresh conversation"] = function()
  local flow = worktree_picker()
  local checkout = { path = flow.repository.root .. "/72-birds", branch = "finch", commit = "abc" }
  flow.repository.checkouts = { checkout }
  local opened
  stub(require("forge.views.status.worktree_terminal"), "open", function(_, _, _, _, _, request)
    opened = request
  end)
  require("forge.views.status.worktree").for_issue(flow.repository.source, 72, "Nest", "Count birds")
  flow.request():reply(flow.repository)
  local verify = flow.request()
  eq(verify.spec.params.operation, "worktree_verify")
  eq(opened, nil)
  verify:reply(checkout)
  eq(opened, { workspace = checkout.path, initial_prompt = "Count birds" })
end

T["new issue worktrees use the configured base and prefix with a generated description"] = function()
  local flow = worktree_picker()
  flow.repository.worktree = { default_branch = "canopy", branch_prefix = "birds/" }
  local base = { reference = "refs/heads/canopy", commit = "abc" }
  flow.repository.bases = { base }
  stub(require("forge.views.status.worktree_terminal"), "preflight", function(done) done() end)
  stub(require("forge.integrations.utility_settings"), "load_config", function(_, done) done({ model = "small" }) end)
  flow.host:respond(require("forge.rpc").repository_generation, { message = "nest-count" })
  require("forge.views.status.worktree").for_issue(flow.repository.source, 72, "Nest", "Count birds")
  flow.request():reply(flow.repository)
  local create = flow.request().spec.params
  eq({ create.operation, create.base, create.branch }, { "worktree_create", base, "birds/72_nest-count" })
end

T["opening awaits checkout verification even when a fresh pane lookup finishes first"] = function()
  local flow = worktree_picker()
  local terminal = require("forge.views.status.worktree_terminal")
  local opened
  stub(terminal, "open", function(_, checkout, done, _, panes)
    opened = { checkout.path, panes }
    done()
  end)
  flow.open()
  local initial = flow.workspaces
  keymap.invoke("<CR>")
  local request = flow.request()
  eq(request.spec.params.operation, "worktree_verify")
  assert(flow.workspaces ~= initial)
  local panes = { { pane_id = 42 } }
  flow.workspaces(function() return true end, nil, panes)
  eq(opened, nil)
  request:reply(request.spec.params.checkout)
  eq(opened, { request.spec.params.checkout.path, panes })
end

T["a quick workspace reply groups the first frame before starting the preview"] = function()
  local picker = require("forge.views.picker")
  local flow = worktree_picker()
  flow.repository.source = flow.repository.checkouts[1].path
  flow.start()
  eq(picker.is_open("worktrees"), false)
  eq(worktree_preview_window(), nil)
  flow.workspaces(function(_, checkout) return checkout.branch == nil end)
  local list = picker._state_for_test().buf
  eq(buffer.find_row(list, "[detached]"), nil)
  eq(buffer.find_row(list, "team/previous"), buffer.find_row(list, "Activity") + 1)
  local request = flow.preview()
  eq(request.spec.params.workspace, flow.repository.checkouts[2].path)
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  request:reply(fixture.snapshot(request.spec.params.document))
  local window = worktree_preview_window()
  wait_until(function() return buffer.find_row(vim.api.nvim_win_get_buf(window), "source.txt") end, "missing preview")
  flow.timers.fire(100)
  eq(picker._state_for_test().buf, list)
  eq(buffer.find_row(vim.api.nvim_win_get_buf(window), "source.txt") ~= nil, true)
end

T["a delayed worktree picker leaves a new window focused"] = function()
  local flow = worktree_picker()
  flow.start()
  vim.cmd("split")
  local window = vim.api.nvim_get_current_win()
  flow.timers.fire(100)
  flow.workspaces(function() return true end)
  eq(vim.api.nvim_get_current_win(), window)
  eq(require("forge.views.picker").is_open("worktrees"), false)
end

T["three worktrees fit in twelve rows at the tab bottom from a short split"] = function()
  local flow = worktree_picker()
  vim.o.laststatus = 3
  vim.cmd("botright 5split")
  local origin = vim.api.nvim_get_current_win()
  local third = vim.tbl_extend("force", flow.repository.checkouts[1], {
    path = flow.repository.root .. "/topic", branch = "topic",
  })
  flow.repository.checkouts[3] = third
  flow.repository.revisions[third.path] = flow.repository.revisions[flow.repository.checkouts[1].path]
  local list = flow.open()
  eq(buffer.find_row(list, "Checking workspaces"), nil)
  eq(flow.active.frame.option_range[1].first, buffer.find_row(list, "Activity") + 1)
  eq(vim.api.nvim_win_get_height(origin), 5)
  eq(vim.api.nvim_win_get_config(flow.active.win).relative, "editor")
  eq(vim.api.nvim_win_get_height(flow.active.win), 12)
  local bottom = vim.api.nvim_win_get_position(origin)[1] + vim.api.nvim_win_get_height(origin)
  local popup = vim.api.nvim_win_get_config(flow.active.win)
  eq(popup.row + popup.height + 1, bottom)
  flow.workspaces(function(_, checkout) return checkout.path == third.path end)
  eq(flow.active.frame.option_range[1].first, buffer.find_row(list, "Activity") + 1)
  eq(vim.api.nvim_win_get_config(flow.active.win).row, popup.row)
  eq(vim.api.nvim_win_get_height(flow.active.win), popup.height)
  eq(vim.tbl_count(flow.active.frame.option_range), 3)
  flow.close()
  eq(vim.api.nvim_get_current_win(), origin)
end

T["worktree search and selection survive workspace grouping and the Status PR lookup"] = function()
  local flow = worktree_picker()
  local list = flow.open()
  local request = flow.preview()
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  request:reply(fixture.snapshot(request.spec.params.document, {
    context = { branch = "main", issues = {}, recent = {} },
  }))
  wait_until(function()
    return buffer.find_row(vim.api.nvim_win_get_buf(worktree_preview_window()), "source.txt")
  end, "worktree status did not appear")
  local preview = vim.api.nvim_win_get_buf(worktree_preview_window())
  eq(buffer.find_row(list, "2 minutes ago") ~= nil, true)
  eq(buffer.find_row(list, "Upstream"), nil)
  eq(buffer.find_row(list, "origin/main"), nil)
  keymap.invoke("/")
  eq(vim.api.nvim_get_current_win(), flow.active.search_win)
  buffer.set(flow.active.search_buf, "origin/main")
  vim.api.nvim_exec_autocmds("TextChangedI", { buffer = flow.active.search_buf })
  flow.workspaces(function(_, checkout) return checkout.branch == nil end)
  isolation.drain_scheduled_work()
  flow.lookup({ { number = 4, title = "Open review", headRefName = "main", headRefOid = "abc" } })
  eq(buffer.find_row(list, "Open review") ~= nil, true)
  eq(buffer.find_row(list, "#4"), nil)
  eq(buffer.find_row(preview, "Open review") ~= nil, true)
  eq(vim.api.nvim_get_current_win(), flow.active.search_win)
  eq(buffer.find_row(list, "team/previous"), nil)
  eq(buffer.find_row(list, "Inactive"), nil)
  eq(buffer.find_row(list, "aaaaaaa"), buffer.find_row(list, "Activity") + 1)
  eq(buffer.text(flow.active.search_buf), "origin/main")
  keymap.invoke("<CR>", { window = flow.active.win })
  eq(flow.request().spec.params.checkout, flow.repository.checkouts[1])
end

T["worktree picker recognizes a WezTerm workspace when Neovim reports no directory"] = function()
  local workspaces = require("forge.views.status.worktree_terminal").workspaces
  local flow = worktree_picker()
  stub(vim, "env", { WEZTERM_PANE = "0" })
  stub(vim, "system", function(arguments, _, done)
    eq(arguments, { "wezterm", "cli", "--no-auto-start", "list", "--format", "json" })
    done({ code = 0, signal = 0, stdout = vim.json.encode({
      { pane_id = 0, window_id = 0, workspace = "default" },
      { pane_id = 11, window_id = 3, workspace = "ferrous:main", title = "nvim.exe", cwd = "" },
    }) })
  end)
  local list = flow.open()
  workspaces(flow.workspaces)
  isolation.drain_scheduled_work()
  local header = buffer.find_row(list, "Activity")
  eq(buffer.find_row(list, "aaaaaaa"), header + 1)
  eq(buffer.line(list, header + 2), "")
  eq(buffer.line(list, header + 3), "  Inactive")
  eq(buffer.find_row(list, "team/previous"), header + 4)
end

T["worktree pins and archives survive reopening and keep the active section first"] = function()
  local flow = worktree_picker()
  local list = flow.open()
  keymap.invoke("<Down>")
  keymap.invoke("p")
  eq(buffer.find_row(list, "team/previous") < buffer.find_row(list, "aaaaaaa"), true)
  keymap.invoke("A")
  eq(buffer.find_row(list, "aaaaaaa"), nil)
  flow.close()
  list = flow.open()
  eq(buffer.find_row(list, "aaaaaaa"), nil)
  eq(buffer.find_row(list, "^ 2 minutes ago", { pattern = true }) ~= nil, true)
  keymap.invoke("<C-a>")
  eq(buffer.find_row(list, "aaaaaaa") ~= nil, true)
  keymap.invoke("A")
  keymap.invoke("<C-a>")
  flow.workspaces(function(_, checkout) return checkout.branch == "main" end)
  eq(buffer.find_row(list, "^  Activity", { pattern = true }) ~= nil, true)
  eq(buffer.find_row(list, "^  Active$", { pattern = true }), nil)
  eq(buffer.find_row(list, "^  2 minutes ago", { pattern = true }) ~= nil, true)
  eq(buffer.find_row(list, "aaaaaaa"), buffer.find_row(list, "Activity") + 1)
  eq(buffer.find_row(list, "aaaaaaa") < buffer.find_row(list, "Inactive"), true)
  eq(buffer.find_row(list, "Inactive") < buffer.find_row(list, "team/previous"), true)
end

T["worktree deletion shows all changes and sends consent only on yes"] = function()
  local flow = worktree_picker()
  flow.hold_close = true
  local list = flow.open()
  local preview = mock_client.recording("worktree-confirm.json")
  keymap.invoke("/")
  keymap.invoke("J", { window = flow.active.search_win })
  local request = flow.request()
  eq(request.spec.params.operation, "worktree_remove")
  eq(request.spec.params.confirmation, nil)
  request:reply(preview)
  flow.workspaces(function(_, checkout) return checkout.branch == "main" end)
  for _, change in ipairs(preview.changes) do eq(buffer.find_row(0, change) ~= nil, true) end
  keymap.invoke("n")
  eq(flow.closing, nil)
  eq(vim.iter(flow.host.requests):filter(function(item)
    return item.spec.params.operation == "worktree_remove"
  end):totable(), { request })
  keymap.invoke("J", { window = flow.active.win })
  flow.request():reply(preview)
  keymap.invoke("y")
  assert(flow.closing, "worktree deletion skipped workspace closure")
  eq(flow.host.requests[#flow.host.requests].spec.params.confirmation, nil)
  flow.closing()
  local confirmed = flow.request()
  eq(confirmed.spec.params.confirmation, preview.confirmation)
  eq(confirmed.spec.params.checkout, flow.repository.checkouts[1])
  eq(buffer.find_row(list, "aaaaaaa"), nil)
  confirmed:reply(mock_client.recording("worktree-removed.json"))
  eq(buffer.find_row(list, "aaaaaaa"), nil)
  eq(buffer.find_row(list, "team/previous") ~= nil, true)
end

local function native_workspace()
  local home = temp.directory("mux")
  local state = { actions = {}, checkout = { path = home .. "/garden", branch = "garden" }, root = home }
  local workspace = vim.fs.basename(home) .. ":garden"
  local function record(action) return function() table.insert(state.actions, action) end end
  local window = {
    active_workspace = function() return "main" end,
    perform_action = function(_, action) table.insert(state.actions, action) end,
    toast_notification = function(_, _, message) error(message) end,
  }
  local destination = {
    window_id = function() return 3 end, get_workspace = function() return workspace end,
    gui_window = function() return { focus = record("focus") } end,
  }
  local tab = { activate = record("tab") }
  local source = {
    pane_id = function() return 12 end, get_title = function() return "shell" end,
    get_current_working_dir = function() return vim.uri_from_fname(home) end,
  }
  local editor = {
    pane_id = function() return 42 end, get_title = function() return "nvim" end,
    get_current_working_dir = function() return vim.uri_from_fname(state.checkout.path) end,
    window = function() return destination end, tab = function() return tab end, activate = record("pane"),
  }
  tab.panes = function() return state.cold and { source } or { source, editor } end
  destination.tabs = function() return { tab } end
  local origin = vim.tbl_extend("force", destination, {
    get_workspace = function() return "main" end,
    tabs = function() return { { panes = function() return { source } end } } end,
  })
  local handler
  stub(package.loaded, "wezterm", {
    home_dir = home, json_parse = vim.json.decode, json_encode = vim.json.encode,
    on = function(_, callback) handler = callback end,
    action = { SwitchToWorkspace = function(options) return options.name end },
    mux = {
      all_windows = function() return state.cold and { origin } or { destination } end,
      get_pane = function(id) if id == 42 then return editor end end,
      spawn_window = function(options)
        state.spawn = options
        return tab, editor, destination
      end,
    },
  })
  local config = { set_environment_variables = { EDITOR = "nvim" } }
  dofile("wezterm/forge_worktree.lua").setup(config)
  eq(config.set_environment_variables.EDITOR, "nvim")
  stub(vim, "env", vim.tbl_extend("force", config.set_environment_variables, { WEZTERM_PANE = "12" }))
  stub(vim.uv, "os_homedir", function() return home end)
  stub(vim.fn, "executable", function() return 1 end)
  stub(vim.fn, "exepath", function() return "" end)
  stub(vim, "system", function() error("Unexpected CLI call") end)
  stub(vim.api, "nvim_ui_send", function(bytes)
    local nonce = vim.base64.decode(assert(bytes:match("SetUserVar=FORGE_MUX=(.+)\007$")))
    for _, sender in ipairs({ editor, source, source }) do handler(window, sender, "FORGE_MUX", nonce) end
  end)
  function state.open(handoff)
    require("forge.views.status.worktree_terminal").open(home, state.checkout, function(message)
      state.result = message or true
    end, nil, nil, handoff)
  end
  state.expected = { workspace, "tab", "pane", "focus" }
  return state
end

T["native mux focuses the existing editor once without launching the CLI"] = function()
  local state = native_workspace()
  state.open()
  eq(state.result, true)
  eq(state.actions, state.expected)
  eq(state.spawn, nil)
end

T["an issue prompt goes to the focused editor without spawning a second one"] = function()
  local state = native_workspace()
  local received
  stub(require("forge.infra.pane_editor"), "deliver", function(pane, receipt)
    eq(state.actions, state.expected)
    received = vim.json.decode(vim.fn.readfile(receipt .. ".prompt")[1])
    vim.fn.writefile({ pane .. " " .. vim.fn.getpid() }, receipt)
  end)
  state.open({ workspace = state.checkout.path, initial_prompt = "Count oranges" })
  eq(state.result, true)
  eq(state.spawn, nil)
  eq(received.initial_prompt, "Count oranges")
end

T["native mux focuses the new pane before startup but holds the launch until acknowledgement"] = function()
  local state = native_workspace()
  state.cold = true
  local timers = dofile("nvim/plugins/forge/tests/support/deferred.lua").install({ 25 })
  state.open()
  eq(state.actions, state.expected)
  eq(state.result, nil)
  eq(state.spawn.cwd, state.checkout.path)
  eq(state.spawn.args[1], vim.v.progpath)
  state.open()
  eq(state.result, "Already opening " .. state.checkout.path)
  vim.env.WEZTERM_PANE = "42"
  assert(loadstring(state.spawn.args[#state.spawn.args]:sub(5)))()
  timers.fire(25)
  eq(state.result, true)
  eq(state.actions, state.expected)
end

T["the WezTerm handler switches to the selected editor once from the originating pane"] = function()
  local home = temp.directory("wezterm")
  local checkout = { path = home .. "/topic", branch = "topic" }
  local workspace = vim.fs.basename(home) .. ":previous"
  local panes = {
    { pane_id = 12, window_id = 3, workspace = "main" },
    { pane_id = 23, window_id = 4, workspace = workspace, title = "nvim", cwd = vim.uri_from_fname(checkout.path) },
  }
  stub(vim, "env", { WEZTERM_PANE = "12" })
  stub(vim.uv, "os_homedir", function() return home end)
  stub(vim.fn, "executable", function() return 1 end)
  stub(vim, "system", function(arguments, _, done)
    done({ code = 0, signal = 0, stdout = arguments[4] == "list" and vim.json.encode(panes) or "" })
  end)
  local sequence, handler
  stub(vim.api, "nvim_ui_send", function(bytes) sequence = bytes end)
  stub(vim, "defer_fn", function() end)
  local actions = {}
  local destination = {
    get_workspace = function() return workspace end,
    gui_window = function() return { focus = function() table.insert(actions, "focus") end } end,
  }
  stub(package.loaded, "wezterm", {
    home_dir = home,
    on = function(event, callback) if event == "user-var-changed" then handler = callback end end,
    mux = { get_pane = function(id)
      eq(id, 23)
      return { window = function() return destination end }
    end },
    action = { SwitchToWorkspace = function(options) return options.name end },
  })
  dofile("wezterm/forge_worktree.lua")
  local result
  require("forge.views.status.worktree_terminal").open(home, checkout, function(failure) result = failure or true end)
  isolation.drain_scheduled_work()
  eq(result, true)
  local name, encoded = sequence:match("^\027%]1337;SetUserVar=(%w+_%w+)=(.+)\007$")
  local window = { perform_action = function(_, action) table.insert(actions, action) end }
  for _, source in ipairs({ 7, 12, 12 }) do
    handler(window, { pane_id = function() return source end }, name, vim.base64.decode(encoded))
    eq(actions, source == 7 and {} or { workspace, "focus" })
  end
end

-- requires-forge-host
T["worktree commands copy selected paths and preserve the editor without Nushell or setup scripts"] = function()
  local root = linked_status_worktree()
  vim.fn.writefile({ "locked" }, root .. "/main/Cargo.lock")
  vim.fn.writefile({ "local" }, root .. "/main/other")
  local started = dofile("nvim/plugins/forge/tests/support/host.lua").start({ config = true })
  local previous_path = vim.env.PATH
  MiniTest.finally(function() vim.env.PATH = previous_path end)
  vim.env.PATH = vim.fs.dirname(vim.fn.exepath("git"))
  eq(vim.fn.executable("nu"), 0)
  stub(require("github.gh"), "open_pulls_async", function(_, done) done({}) end)
  stub(require("github.gh"), "past_pulls_async", function(_, _, done) done({}) end)
  stub(require("forge.views.status.worktree_sync"), "refresh", function(_, done) done({}) end)
  require("forge").setup({ harness = { config_dir = started.config, provider = "mock" }, about_auto_generate = false,
    worktree = { repositories = { [root] = { copy_paths = { "Cargo.lock" } } } } })
  started.hold_pull_lookups()
  local opened = {}
  stub(package.loaded, "forge.views.status.worktree_terminal", {
    check = function() end,
    preflight = function(done) done() end,
    workspaces = function(done) done(function(_, checkout) return checkout.branch == "main" end) end,
    open = function(_, checkout, done)
      opened[#opened + 1] = vim.fs.normalize(checkout.path)
      done()
    end,
  })
  local original, directory = vim.api.nvim_get_current_buf(), vim.fn.getcwd()
  buffer.set(original, "unsaved edit")
  vim.cmd("tabnew")
  local status = require("forge.views.status")
  local errors = notify.capture({ min_level = vim.log.levels.ERROR })
  local guard = { errors = errors, timeout_ms = 2500 }
  local state = status.open({ workspace = root .. "/main" })
  MiniTest.finally(function() pcall(status.close, state) end)
  wait_until(function() return state.ready end, "Status did not open", guard)
  for _, mapping in ipairs(vim.api.nvim_buf_get_keymap(state.replica.buffer, "n")) do
    assert(not vim.startswith(mapping.lhs, "og"), "Status shadows og with " .. mapping.lhs)
  end
  eq(vim.fn.maparg("opr", "n", false, true).desc, "Open pull request")
  local picker = require("forge.views.picker")
  keymap.invoke("wn")
  wait_until(picker.is_open, "no base picker", guard)
  keymap.invoke("<CR>")
  eq(vim.bo.filetype, "ForgeBranchPrompt")
  buffer.set(0, "team/topic")
  vim.api.nvim_exec_autocmds("TextChangedI", { buffer = 0 })
  local footer = vim.api.nvim_win_get_config(0).footer
  eq(footer[1][1]:find("team/topic", 1, true) ~= nil, true)
  keymap.invoke("<CR>")
  wait_until(function() return #opened == 1 end, "new checkout did not open", guard)
  eq(vim.fn.readfile(root .. "/team/topic/Cargo.lock"), { "locked" })
  eq(vim.fn.filereadable(root .. "/team/topic/other"), 0)
  vim.fn.delete(root .. "/team/topic/Cargo.lock")
  keymap.invoke("wo")
  wait_until(picker.is_open, "no checkout picker", guard)
  eq(worktree_preview_window(), nil)
  eq(buffer.find_row(state.replica.buffer, "Cargo.lock") ~= nil, true)
  keymap.invoke("<Down>")
  wait_until(worktree_preview_window, "no worktree preview", guard)
  local preview_window = worktree_preview_window()
  wait_until(function()
    return buffer.find_row(vim.api.nvim_win_get_buf(preview_window), "team/topic")
  end, "no preview for team/topic", guard)
  keymap.invoke("<CR>")
  eq(worktree_preview_window(), nil)
  wait_until(function() return #opened == 2 end, "checkout did not reopen", guard)
  eq(opened, { root .. "/team/topic", root .. "/team/topic" })
  eq(vim.fn.filereadable(root .. "/team/topic/Cargo.lock"), 0)
  eq(buffer.text(original), "unsaved edit")
  eq(vim.bo[original].modified, true)
  eq(vim.fn.getcwd(), directory)
  eq(vim.api.nvim_get_current_buf(), state.replica.buffer)
end

-- requires-forge-host
T["external worktree and index writes reach the focused Status buffer"] = function()
  local host = dofile("nvim/plugins/forge/tests/support/host.lua")
  local repository = dofile("nvim/plugins/forge/tests/support/git_repository.lua").create()
  local started = host.start({ config = true })
  local original = vim.fn.getcwd()
  MiniTest.finally(function() pcall(vim.fn.chdir, original) end)
  vim.fn.chdir(repository.path)
  require("forge").setup({ harness = { config_dir = started.config } })
  local status = require("forge.views.status")
  local state = status.open({ workspace = repository.path })
  MiniTest.finally(function() pcall(status.close, state) end)
  wait_until(function() return state.ready and state.refresh_epoch and not state.refresh_active end,
    "watcher did not attach", 2500)
  local function section()
    for _, file in pairs(state.replica.file) do
      if file.record.path == "outside.txt" then return file.record.section end
    end
  end
  vim.fn.writefile({ "external edit" }, vim.fs.joinpath(repository.path, "outside.txt"))
  wait_until(function() return section() == "untracked" end, "external edit did not appear")
  repository.run({ "add", "outside.txt" })
  wait_until(function() return section() == "staged" end, "external stage did not appear")
  eq(vim.api.nvim_get_current_buf(), state.replica.buffer)
end

T["worktree events refresh the open status and coalesce during a refresh"] = function()
  local state, take, _, host = review_status("unstaged")
  local function changed()
    host:publish_document(state.document, "status.changed", {})
  end
  changed()
  local event_handled = false
  vim.schedule(function() event_handled = true end)
  wait_until(function() return event_handled end, "worktree event handler did not run")
  eq(state.refresh_active, true)
  local first = take("refresh")
  changed()
  changed()
  first:reply(nil)
  local second = take("refresh")
  second:reply(nil)
  wait_until(function() return not state.refresh_active and not state.request_active end, "refresh did not finish")
  eq(state.refresh_epoch, 2)
  eq(vim.api.nvim_get_current_buf(), state.replica.buffer)
end

local function accepted_edit(state, item, lines)
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local file = fixture.file("A.txt", 1)
  file.generation, file.section = 2, state.replica.file[1].record.section
  local origin = mock_client.recording("status-origin.json")
  origin.view, origin.sequence = item.spec.params.input.view, item.spec.params.input.sequence
  return { document = state.document, phase = "accepted", operation_id = 17, origin = origin,
    delta = { document = state.document, base = 0, next = 1, file = { file }, removed = {}, pending = { 17 } },
    body = { review_body(state.document, 2, lines) } }
end

T["Normal stage advances by displayed hunk once when the event precedes its reply"] = function()
  local state, take, go = review_status("unstaged", { "@@ one", "first", "bridge", "second", "@@ two", "third" })
  go("second", 2)
  keymap.invoke("S")
  local item = take("input")
  local update = accepted_edit(state, item, { "@@ two", "third" })
  require("forge.views.status").apply_update(state, update)
  eq(vim.api.nvim_get_current_line(), "@@ two")
  go("third", 2)
  item:reply({ operation_id = 17, accepted_revision = 1, native_us = 1 })
  wait_until(function() return not state.request_active end, "reply did not settle")
  eq(vim.api.nvim_get_current_line(), "third")
  eq(vim.fn.col("."), 3)
end

T["Visual stage skips surviving context in the source section"] = function()
  local state, take, go = review_status("unstaged", { "@@ one", "two-a", "two-b", "two-c" })
  go("two-b", 4)
  vim.cmd("normal! V")
  keymap.invoke("S", { mode = "x" })
  local item = take("input")
  local update = accepted_edit(state, item, { "@@ one", "two-a", "two-b", "two-c" })
  update.body[1].snapshot.block[3].metadata.source_anchor.before = { start = 3, ["end"] = 4 }
  item:reply({ operation_id = 17, update = update })
  wait_until(function() return state.replica.revision == 1 end, "stage was not visible")
  eq({ vim.api.nvim_get_current_line(), vim.fn.col("."), vim.fn.mode() }, { "two-c", 5, "n" })
end

T["backward Visual unstage crosses two hunks and keeps the lower successor"] = function()
  local state, take, go = review_status("staged", { "@@ two", "two-a", "two-b", "two-c", "@@ three", "three-a", "three-b" })
  go("three-a", 2)
  vim.cmd("normal! V")
  go("two-b", 2)
  keymap.invoke("U", { mode = "x" })
  local item = take("input")
  local update = accepted_edit(state, item, { "@@ two", "two-a", "@@ three", "three-b" })
  item:reply({ operation_id = 17, update = update })
  wait_until(function() return state.replica.revision == 1 end, "unstage was not visible")
  eq({ vim.api.nvim_get_current_line(), vim.fn.col(".") }, { "three-b", 3 })
end

T["refresh retains readable rows and respects movement before the new body arrives"] = function()
  local state, take, go = review_status("unstaged", { "@@ one", "alpha", "beta", "gamma" })
  go("beta", 2)
  require("forge.views.status").refresh(state)
  local file = vim.deepcopy(state.replica.file[1].record)
  file.generation = 2
  take("refresh"):reply({ document = state.document, base = 0, next = 1, file = { file }, removed = {} })
  local demand = take("demand")
  eq(vim.api.nvim_get_current_line(), "beta")
  go("gamma", 3)
  demand:reply(review_body(state.document, 2, { "@@ one", "new", "gamma" }))
  wait_until(function() return not state.refresh_active end, "replacement not published")
  eq({ vim.api.nvim_get_current_line(), vim.fn.col(".") }, { "gamma", 4 })
end

local function move_file(state, item, section, file, base)
  local destination = section == "unstaged" and "staged" or "unstaged"
  local record = dofile("nvim/plugins/forge/tests/support/status_fixture.lua").file(state.replica.file[file].record.path, 10 + file)
  record.section = destination
  local start, count = 0, 0
  for _, group in ipairs(state.replica.inventory.section) do
    if group.kind == destination then count = #group.file end
    for index, id in ipairs(group.file) do if id == file then start = index - 1 end end
  end
  return { document = state.document, phase = "accepted", operation_id = base + 21,
    origin = { view = item.spec.params.input.view, sequence = item.spec.params.input.sequence },
    delta = { document = state.document, base = base, next = base + 1, removed = { file }, file = { record },
      section_edit = { { kind = section, start = start, removed = 1, file = {} },
        { kind = destination, start = count, removed = 0, file = { record.id } } } }, body = {} }
end

T["successive collapsed stage commands advance once and stop on the remaining section"] = function()
  local state, take, go = review_status("unstaged")
  go("A.txt", 9)
  for i, expected in ipairs({ "Modified B.txt", "Modified C.txt", "Modified D.txt", "Staged changes (4):" }) do
    keymap.invoke("S")
    local item = take("input")
    local update = move_file(state, item, "unstaged", i, i - 1)
    item:reply({ operation_id = update.operation_id, update = update })
    wait_until(function() return state.replica.revision == i end, "stage did not advance")
    eq({ vim.api.nvim_get_current_line(), vim.fn.col(".") }, { expected, i == 4 and 1 or 10 })
  end
end

T["unstage keeps the source section still when a new section appears above"] = function()
  local state, take, go = review_status("staged")
  go("B.txt", 9)
  local top = vim.fn.line(".") - 2
  vim.fn.winrestview({ topline = top })
  local before = vim.fn.winline()
  keymap.invoke("U")
  local item = take("input")
  item:reply({ operation_id = 21, update = move_file(state, item, "staged", 2, 0) })
  wait_until(function() return state.replica.revision == 1 end, "unstage did not advance")
  eq({ vim.api.nvim_get_current_line(), vim.fn.col("."), vim.fn.winline() }, { "Modified C.txt", 10, before })
end

T["successive whole-file unstages keep the top of Status visible"] = function()
  local state, take, go = review_status("staged")
  go("A.txt", 9)
  vim.fn.winrestview({ topline = 1 })
  vim.cmd.redraw()
  for id, path in ipairs({ "B.txt", "C.txt" }) do
    keymap.feed("U")
    local item = take("input")
    local update = move_file(state, item, "staged", id, id - 1)
    item:reply({ operation_id = update.operation_id, update = update })
    wait_until(function() return state.replica.revision == id end, "unstage did not advance")
    vim.cmd.redraw()
    eq(vim.api.nvim_get_current_line(), "Modified " .. path)
    eq(vim.fn.line("w0"), 1)
  end
end

T["staging the sole hunk moves to the next path independently of another split"] = function()
  local state, take, go = review_status("unstaged", { "@@ only", "alpha", "beta", "gamma" })
  local other = vim.api.nvim_get_current_win()
  go("D.txt", 4)
  vim.cmd("vsplit")
  local active = vim.api.nvim_get_current_win()
  go("beta", 2)
  keymap.invoke("S")
  local item = take("input")
  item:reply({ operation_id = 21, update = move_file(state, item, "unstaged", 1, 0) })
  wait_until(function() return state.replica.revision == 1 end, "file did not move")
  eq(vim.api.nvim_get_current_win(), active)
  eq({ vim.api.nvim_get_current_line(), vim.fn.col(".") }, { "Modified B.txt", 10 })
  eq(vim.api.nvim_win_get_cursor(other), { buffer.find_row(state.replica.buffer, "D.txt"), 4 })
end

T["unstaging the final hunk stays in its file at the previous heading"] = function()
  local state, take, go = review_status("staged", { "@@ one", "first", "@@ two", "second" })
  go("second", 1)
  keymap.invoke("U")
  local item = take("input")
  item:reply({ operation_id = 17, update = accepted_edit(state, item, { "@@ one", "first" }) })
  wait_until(function() return state.replica.revision == 1 end, "unstage did not advance")
  eq(vim.api.nvim_get_current_line(), "@@ one")
end

T["passive insertion keeps the right repeated line under the cursor"] = function()
  local replica = discussion_status(mock_client.new())
  replace_rows(replica, { "prior", "return", "parse", "return", "finish" }, 2)
  local row = assert(buffer.find_row(replica.buffer, "parse")) + 1
  vim.api.nvim_win_set_cursor(0, { row, 3 })
  replace_rows(replica, { "return", "prior", "return", "parse", "return", "finish" }, 3)
  eq(vim.api.nvim_win_get_cursor(0), { row + 1, 3 })
end

T["Visual refresh clamps a deleted upper endpoint without including appended lines"] = function()
  local replica = discussion_status(mock_client.new())
  replace_rows(replica, { "one", "two", "three", "four", "end" }, 2)
  local row = assert(buffer.find_row(replica.buffer, "two"))
  vim.api.nvim_win_set_cursor(0, { row + 2, 1 })
  vim.cmd("normal! V2k")
  replace_rows(replica, { "one", "three", "four", "five", "end" }, 3)
  eq({ vim.fn.mode(), vim.fn.line("."), vim.fn.line("v") }, { "V", row, row + 1 })
  vim.cmd.normal({ args = { "\27" }, bang = true })
end

T["a replacement clamps its column and a blank successor stays outside its gutter"] = function()
  local replica = discussion_status(mock_client.new())
  replace_rows(replica, { "above", "very long line", "tail" }, 2)
  local row = assert(buffer.find_row(replica.buffer, "very long line"))
  vim.api.nvim_win_set_cursor(0, { row, 8 })
  replace_rows(replica, { "above", "éa", "tail" }, 3)
  eq(vim.api.nvim_win_get_cursor(0), { row, 2 })
  replace_rows(replica, { "above", "target", "", "tail" }, 4)
  vim.api.nvim_win_set_cursor(0, { row, 2 })
  local body_page = review_body(replica.document, 1, { "above", "", "tail" })
  body_page.snapshot.revision = 5
  body_page.snapshot.block[2].metadata.gutter = { { placement = "inline", priority = 100,
    position = { row = 0, column = 0 }, chunk = { { text = "  2  + ", capture = "ForgeAddLineNr" } } } }
  eq(require("forge.views.status.render").apply_body(replica, body_page).kind, "Applied")
  eq(vim.api.nvim_win_get_cursor(0), { row, 0 })
  eq(vim.fn.getcurpos()[4], 7)
  require("forge.gutter").release_blank(replica)
end

T["return to a hidden Status view resolves the source after its neighbors disappear"] = function()
  local state, _, go = review_status("unstaged", { "@@ one", "above", "before", "target", "after", "below", "tail" })
  go("target", 2)
  vim.cmd("enew")
  local body_page = review_body(state.document, 1, { "@@ one", "above", "below", "tail" })
  body_page.snapshot.revision = 2
  eq(require("forge.views.status.render").apply_body(state.replica, body_page).kind, "Applied")
  vim.api.nvim_win_set_buf(0, state.replica.buffer)
  eq({ vim.api.nvim_get_current_line(), vim.fn.col(".") }, { "below", 3 })
end

T["a delayed unstage cannot steal a new reading position"] = function()
  local state, take, go = review_status("staged", { "@@ one", "first", "@@ two", "second" })
  go("second", 2)
  keymap.invoke("U")
  local item = take("input")
  go("C.txt", 3)
  item:reply({ operation_id = 17, update = accepted_edit(state, item, { "@@ one", "first" }) })
  wait_until(function() return state.replica.revision == 1 end, "update did not arrive")
  eq({ vim.api.nvim_get_current_line(), vim.fn.col(".") }, { "Modified C.txt", 4 })
end

T["refresh after removing the last file uses the previous path without scrolling it down"] = function()
  local state, take, go = review_status("unstaged")
  go("D.txt", 9)
  local row = vim.fn.winline()
  keymap.invoke("S")
  local item = take("input")
  item:reply({ operation_id = 21, update = move_file(state, item, "unstaged", 4, 0) })
  wait_until(function() return state.replica.revision == 1 end, "file was not moved")
  eq({ vim.api.nvim_get_current_line(), vim.fn.winline() }, { "Modified C.txt", row - 1 })
end

T["archiving one of two folded discussions returns to their shared source"] = function()
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  local replica, questions, workspace = discussion_status(host)
  local first, second = saved_thread(workspace), saved_thread(workspace, nil, "other", "other-input")
  host:respond(rpc.review_thread_list, { first, second })
  host:defer(rpc.review_thread_update)
  local window = vim.api.nvim_get_current_win()
  questions.sync(window)
  local row = assert(buffer.find_row(replica.buffer, "new content"))
  vim.api.nvim_win_set_cursor(window, { row + 1, 0 })
  local comments = require("forge.views.review.draft_comments")
  local removed = comments.annotation_at_cursor(window).id
  eq(questions.archive_at_cursor(window), true)
  local record = removed == "other" and second or first
  host:take(rpc.review_thread_update):reply(vim.tbl_extend("force", record, { archived = true }))
  eq(vim.api.nvim_win_get_cursor(window), { row, 0 })
  vim.api.nvim_win_set_cursor(window, { row + 1, 0 })
  MiniTest.expect.no_equality(comments.annotation_at_cursor(window).id, removed)
end

T["a working row resolves to its answer even when an earlier reply grows"] = function()
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  local replica, questions, workspace = discussion_status(host)
  local thread = saved_thread(workspace, nil, "discussion", "earlier", "41")
  local id = thread.entries[1].session_id
  thread.entries[2] = { session_id = id, input_id = "current", exchange_id = "42", prompt = "Current" }
  local progress = mock_client.recording("discussion-progress.json")
  host:respond(rpc.review_thread_list, { thread })
  host:handle(rpc.thread_exchange_list, function(request)
    if request.spec.params.input_id == "earlier" then
      request:reply({ { exchange_id = "41", input_id = "earlier", prompt = "Earlier", prompt_stream_id = "first" } })
    else
      request:reply({ { exchange_id = "42", input_id = "current", prompt = "Current", prompt_stream_id = "second",
        active_state = "running" } })
    end
  end)
  host:respond(rpc.thread_status_get, { exchange_id = "42", block = progress })
  local window = vim.api.nvim_get_current_win()
  questions.sync(window)
  local comments = require("forge.views.review.draft_comments")
  vim.api.nvim_win_set_cursor(window, { assert(buffer.find_row(replica.buffer, "new content")) + 1, 0 })
  comments.toggle_thread_fold(replica.buffer, window)
  wait_until(function() return buffer.find_row(replica.buffer, progress.text[1]) end, "progress did not appear")
  vim.api.nvim_win_set_cursor(window, { buffer.find_row(replica.buffer, progress.text[1]), 0 })
  local function reply(exchange, stream, lines)
    return { heading = "Answer", body_lines = lines, message = { session_id = id, exchange_id = exchange, stream_id = stream } }
  end
  comments.update(replica.buffer, { { id = thread.thread_id, replies = {
    reply("41", "first-answer", { "Longer", "earlier", "answer" }),
    reply("42", "second-answer", { "The answer" }),
  } } })
  eq(comments.message_at_cursor(window).stream_id, "second-answer")
  eq(vim.fn.line("."), buffer.find_row(replica.buffer, "The answer"))
end

T["a passive window follows a uniquely attached answer into the other section"] = function()
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  local replica, questions, workspace = discussion_status(host)
  host:respond(rpc.review_thread_list, { saved_thread(workspace) })
  host:respond(rpc.thread_exchange_list, { { exchange_id = "1", input_id = "opening", prompt = "Why?", prompt_stream_id = "prompt",
    response = "Moving answer", response_stream_id = "response" } })
  local window = vim.api.nvim_get_current_win()
  questions.sync(window)
  vim.api.nvim_win_set_cursor(window, { assert(buffer.find_row(replica.buffer, "new content")) + 1, 0 })
  local comments = require("forge.views.review.draft_comments")
  comments.toggle_thread_fold(replica.buffer, window)
  vim.api.nvim_win_set_cursor(window, { assert(buffer.find_row(replica.buffer, "Moving answer")), 2 })
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local file = fixture.file("source.txt", 2)
  file.section = "staged"
  local body = fixture.body(replica.document, { "new content" }, { block = "moved" })
  body.file, body.snapshot.document = 2, "body:2:1"
  body.snapshot.block[1].metadata.diff_question_anchor = "raw:new:0"
  body.snapshot.block[1].metadata.source_anchor = { owner = "moved", after = { start = 0, ["end"] = 1 } }
  replica.block_view.choice["file:2"] = false
  local applied = require("forge.views.status.render").apply_update(replica, {
    document = replica.document, phase = "accepted", operation_id = 12, body = { body },
    delta = { document = replica.document, base = 0, next = 1, removed = { 1 },
      file = { file }, section_edit = { { kind = "unstaged", start = 0, removed = 1, file = {} },
        { kind = "staged", start = 0, removed = 0, file = { 2 } } } },
  })
  eq(applied.kind, "Applied", { fail_reason = applied.diagnostic })
  eq(comments.message_at_cursor(window).stream_id, "response")
  eq(vim.fn.col("."), 3)
end

T["rapid ignores address successive files before the host replies"] = function()
  local state, take, go = review_status("unstaged")
  go("B.txt", 0)
  keymap.invoke("I")
  local first = take("input")
  eq(vim.api.nvim_get_current_line(), "Modified B.txt")
  keymap.invoke("I")
  eq(vim.api.nvim_get_current_line(), "Modified B.txt")
  local patch = move_file(state, first, "unstaged", 2, 0).delta
  patch.file[1].section, patch.section_edit[2].kind = "ignored", "ignored"
  first:reply({ success = true, patch = patch })
  eq(take("input").spec.params.input.location.id, 3)
end

local function rapid_index_moves(section, key)
  local state, take, go = review_status(section)
  go("B.txt", 9)
  require("forge.views.status").refresh(state)
  local refresh = take("refresh")
  keymap.invoke(key)
  eq(vim.api.nvim_get_current_line(), "Modified B.txt")
  keymap.invoke(key)
  refresh:reply(vim.NIL)
  local first = take("input")
  eq(first.spec.params.input.location.id, 2)
  eq(require("forge.views.status.render").locate(state.replica, vim.fn.line(".") - 1, 9).location.id, 2)
  local update = move_file(state, first, section, 2, 0)
  first:reply({ operation_id = update.operation_id, update = update })
  local second = take("input")
  eq(second.spec.params.input.location.id, 3)
  eq(vim.api.nvim_get_current_line(), "Modified C.txt")
  update = move_file(state, second, section, 3, 1)
  second:reply({ operation_id = update.operation_id, update = update })
  wait_until(function() return state.replica.revision == 2 end, "second move did not publish")
  eq(vim.api.nvim_get_current_line(), "Modified D.txt")
end

T["rapid stage captures distinct files before acceptance"] = function()
  rapid_index_moves("unstaged", "S")
end

T["rapid unstage captures distinct files before acceptance"] = function()
  rapid_index_moves("staged", "U")
end

local function mark_selected_lines(section, key, heading, action)
  local state, take, go = review_status(section, { "@@ group", "first", "second", "third", "fourth" }, true)
  eq(buffer.find_row(state.replica.buffer, heading .. " (4):") ~= nil, true)
  go("third")
  vim.cmd("normal! V")
  go("second")
  keymap.invoke(key, { mode = "x" })
  local request = take("review").spec.params
  eq(request.input.action, action)
  eq(vim.tbl_map(function(location) return location.block end, request.selection.target), { "row:1:3", "row:1:4" })
end

T["branch review marks just the Visual selection viewed"] = function()
  mark_selected_lines("unstaged", "S", "Unviewed Changes", "viewed")
end

local function move_expanded_branch_file(source, destination, key, heading)
  local state, take, go = review_status(source, { "@@ group", "retained line" }, true)
  local replica = state.replica
  local body = replica.file[1].body
  go("A.txt")
  local before = vim.api.nvim_get_current_line()
  keymap.invoke(key)
  local item = take("review")
  eq(vim.api.nvim_get_current_line(), before)
  eq(buffer.find_row(replica.buffer, "retained line") ~= nil, true)
  local moved = vim.tbl_extend("force", replica.file[1].record, { section = destination })
  item:reply({ document = state.document, base = replica.revision, next = replica.revision + 1,
    file = { moved }, removed = {}, pending = {}, section_edit = {
      { kind = source, start = 0, removed = 1, file = {} },
      { kind = destination, start = 0, removed = 0, file = { 1 } },
    } })
  wait_until(function() return replica.file[1].record.section == destination end, "review move did not publish")
  eq(replica.file[1].body == body, true)
  eq(buffer.find_row(replica.buffer, "retained line"), nil)
  eq(buffer.find_row(replica.buffer, heading .. " (3):") ~= nil, true)
  eq({ vim.api.nvim_get_current_line(), vim.fn.col(".") }, { "Modified B.txt", 1 })
end

T["marking a whole file viewed collapses it as the cursor advances"] = function()
  move_expanded_branch_file("unstaged", "staged", "S", "Unviewed Changes")
end

T["marking a whole file unviewed collapses it as the cursor advances"] = function()
  move_expanded_branch_file("staged", "unstaged", "U", "Viewed Changes")
end

T["ignoring an expanded file closes the retained heading in Ignored"] = function()
  local state, take, go = review_status("unstaged", { "@@ group", "orchard detail" })
  go("A.txt")
  keymap.invoke("I")
  local item = take("input")
  local file = vim.tbl_extend("force", state.replica.file[1].record, { section = "ignored" })
  item:reply({ success = true, patch = { document = state.document, base = 0, next = 1,
    file = { file }, removed = {}, section_edit = {
      { kind = "unstaged", start = 0, removed = 1, file = {} },
      { kind = "ignored", start = 0, removed = 0, file = { 1 } },
    } } })
  wait_until(function() return state.replica.revision == 1 end, "ignore did not publish")
  eq(buffer.find_row(state.replica.buffer, "orchard detail"), nil)
end

T["branch review marks just the Visual selection unviewed"] = function()
  mark_selected_lines("staged", "U", "Viewed Changes", "unviewed")
end

T["branch restore confirms before sending captured Visual rows to the index writer"] = function()
  local state, take, go = review_status("unstaged", { "@@ group", "first", "second", "third" }, true)
  local function select_lines()
    go("second")
    vim.cmd("normal! V")
    go("third")
    keymap.invoke("J", { mode = "x" })
    eq(vim.bo.filetype, "ForgeConfirm")
    eq(buffer.lines(0), { "Discard 2 lines from the working file only?", "  A.txt" })
    eq(vim.trim(vim.api.nvim_win_get_config(0).footer[1][1]), "y yes  n cancel")
  end
  select_lines()
  keymap.invoke("n")
  eq(state.request_active, false)
  select_lines()
  keymap.invoke("y")
  local request = take("restore_branch_index").spec.params
  eq(vim.tbl_map(function(location) return location.block end, request.selection.target), { "row:1:3", "row:1:4" })
end

T["discard names and sends the selected changed lines"] = function()
  local _, take, go = review_status("unstaged", { "@@ group", "first", "second", "third" })
  go("second")
  vim.cmd("normal! V")
  go("third")
  keymap.invoke("j", { mode = "x" })
  eq(buffer.lines(0), { "Discard 2 selected lines in A.txt?" })
  keymap.invoke("y")
  local params = take("input").spec.params
  eq(params.input.action, "discard")
  eq(vim.tbl_map(function(location) return location.block end, params.selection.target), { "row:1:3", "row:1:4" })
end

T["discard without a selection still names the whole hunk"] = function()
  local _, take, go = review_status("unstaged", { "@@ group", "first", "second" })
  go("second")
  keymap.invoke("j")
  eq(buffer.lines(0), { "Discard this hunk?", "  A.txt" })
  keymap.invoke("y")
  eq(take("input").spec.params.selection, nil)
end

T["branch discard refuses a hidden modified buffer before and during confirmation"] = function()
  local state, _, go = review_status("unstaged", nil, true)
  local errors = notify.capture()
  local target = vim.api.nvim_create_buf(true, false)
  vim.api.nvim_buf_set_name(target, vim.fs.joinpath(vim.fn.getcwd(), "A.txt"))
  MiniTest.finally(function() pcall(vim.api.nvim_buf_delete, target, { force = true }) end)
  go("A.txt")
  keymap.invoke("J")
  eq(vim.bo.filetype, "ForgeConfirm")
  vim.api.nvim_buf_set_lines(target, 0, -1, false, { "unsaved" })
  keymap.invoke("y")
  keymap.invoke("J")
  eq(errors:messages(), { "Can't discard changes: A.txt has unsaved edits.", "Can't discard changes: A.txt has unsaved edits." })
  eq(vim.api.nvim_get_current_buf(), state.replica.buffer)
  eq(state.request_active, false)
end

T["historical comparisons reject discard without prompting"] = function()
  local state, _, go = review_status("staged", nil, "historical")
  local errors = notify.capture()
  go("A.txt")
  keymap.invoke("J")
  eq(errors:messages(), { "Can't discard changes between two commits. Compare against your current checkout instead." })
  eq(vim.api.nvim_get_current_buf(), state.replica.buffer)
  eq(state.request_active, false)
end

T["a rejected prediction restores the file without dragging the reader back"] = function()
  local state, take, go = review_status("unstaged")
  go("B.txt", 9)
  local file = vim.deepcopy(state.replica.file[2].record)
  keymap.invoke("S")
  local item = take("input")
  item:reply({ operation_id = 21, update = move_file(state, item, "unstaged", 2, 0) })
  wait_until(function() return state.replica.revision == 1 end, "missing prediction")
  eq(vim.api.nvim_get_current_line(), "Modified C.txt")
  local row = vim.fn.winline()
  require("forge.views.status").apply_update(state, { document = state.document, phase = "failed", operation_id = 21,
    delta = { document = state.document, base = 1, next = 2, removed = { 12 }, file = { file },
      section_edit = { { kind = "unstaged", start = 1, removed = 0, file = { 2 } },
        { kind = "staged", start = 0, removed = 1, file = {} } } }, body = {} })
  eq(state.replica.revision, 2)
  eq({ vim.api.nvim_get_current_line(), vim.fn.winline() }, { "Modified C.txt", row })
  eq(buffer.find_row(state.replica.buffer, "B.txt"), vim.fn.line(".") - 1)
end

T["a no-op leaves the cursor and viewport in place and consumes the command"] = function()
  local state, take, go = review_status("unstaged")
  go("B.txt", 11)
  local before = vim.fn.winsaveview()
  keymap.invoke("U")
  take("input"):reply({ operation_id = 0, update = { document = state.document, operation_id = 0,
    phase = "noop", body = {}, delta = { document = state.document, base = 0, next = 0,
      removed = {}, file = {} } } })
  wait_until(function() return not state.request_active end, "no-op did not settle")
  eq(vim.fn.winsaveview(), before)
  eq(state.replica.advance, {})
end

T["comparison section edits share base positions when rebuilding the file list"] = function()
  local state = review_status("unstaged", nil, true)
  local replica = state.replica
  local update = { document = state.document, body = {}, delta = {
    document = state.document, base = 0, next = 1, removed = { 1, 3 }, file = {}, pending = {},
    section_edit = {
      { kind = "unstaged", start = 0, removed = 1, file = {} },
      { kind = "unstaged", start = 2, removed = 1, file = {} },
    },
  } }
  local result = require("forge.views.status.render").apply_update(replica, update)
  eq(result.kind, "Applied", { fail_reason = result.diagnostic })
  eq(replica.inventory.section, { { kind = "unstaged", file = { 2, 4 } } })
  eq(buffer.find_row(replica.buffer, "A.txt"), nil)
  eq(buffer.find_row(replica.buffer, "C.txt"), nil)
  eq(buffer.find_row(replica.buffer, "B.txt") < buffer.find_row(replica.buffer, "D.txt"), true)
end

T["queued updates retire a handle introduced by an earlier update in the same batch"] = function()
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local render = require("forge.views.status.render")
  local state, _, go = review_status("unstaged")
  local replica = state.replica
  local function move(base, old, id, path, section, edits)
    local file = fixture.file(path, id)
    file.section = section
    return { document = state.document, phase = "accepted", operation_id = base + 1, body = {}, delta = {
      document = state.document, base = base, next = base + 1, removed = { old }, file = { file },
      section_edit = edits, pending = { base + 1 } } }
  end
  local first = move(0, 1, 11, "A.txt", "staged", {
    { kind = "unstaged", start = 0, removed = 1, file = {} }, { kind = "staged", start = 0, removed = 0, file = { 11 } } })
  local second = move(1, 11, 21, "A.txt", "unstaged", {
    { kind = "staged", start = 0, removed = 1, file = {} }, { kind = "unstaged", start = 0, removed = 0, file = { 21 } } })
  local third = move(2, 2, 12, "B.txt", "staged", {
    { kind = "unstaged", start = 1, removed = 1, file = {} }, { kind = "staged", start = 0, removed = 0, file = { 12 } } })
  go("C.txt", 9)
  local publication = replica.publication_revision
  local result = render.apply_updates(replica, { first, second, third, first })
  eq(result.kind, "Applied", { fail_reason = result.diagnostic })
  eq(replica.publication_revision, publication + 1)
  eq({ replica.revision, replica.inventory.pending }, { 3, { 3 } })
  eq(replica.inventory.section, { { kind = "unstaged", file = { 21, 3, 4 } }, { kind = "staged", file = { 12 } } })
  assert(not replica.file[1] and not replica.file[2] and not replica.file[11], "a retired handle survived the batch")
  eq(buffer.find_row(replica.buffer, "Unstaged changes (3):") ~= nil, true)
  eq(buffer.find_row(replica.buffer, "Staged changes (1):") ~= nil, true)
  eq({ vim.api.nvim_get_current_line(), vim.fn.col(".") }, { "Modified C.txt", 10 })
  eq(render.apply_updates(replica, { first, third }).kind, "Discarded")
end

T["a commit or stash update redraws its files without touching live headings"] = function()
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local history = require("forge.status_history")
  local render, nodes = require("forge.views.status.render"), require("forge.nodes")
  local state, _, go = review_status("unstaged")
  local replica = state.replica
  local commit = string.rep("a", 40)
  local stash = { key = "stash:1", message = "saved", target = { object = string.rep("b", 40), position = 0 } }
  replica.stash = { stash }
  local saved = history.stash_comparison_key(stash, "unstaged")
  replica.commit[commit] = history.new(state.document, commit)
  for _, side in ipairs(history.stash_sides()) do
    local key = history.stash_comparison_key(stash, side)
    replica.commit[key] = history.new(state.document, key, stash.target, side)
    replica.commit[key].snapshot = { file = {} }
  end
  for _, key in ipairs({ commit, saved }) do
    replica.commit[key].snapshot = fixture.snapshot(replica.commit[key].document, { path = "before-" .. key:sub(1, 5) })
  end
  local snapshot = vim.tbl_extend("force", replica.inventory, { file = replica.inventory.file, section = replica.inventory.section,
    context = { workspace = vim.fn.getcwd(), issues = {}, branch = "main",
      recent = { { oid = commit, reference = "main", subject = "Earlier work" } } } })
  eq(render.apply_snapshot(replica, snapshot).kind, "Applied")
  for _, id in ipairs({ "status:context:recent", "status:context:recent:" .. commit, "status:stashes", stash.key }) do
    assert(nodes.set_open(replica, 0, id, true))
  end
  go("C.txt", 9)
  local held = replica.file[3]
  for _, key in ipairs({ commit, saved }) do
    local owner = replica.commit[key]
    local record = fixture.file("after-" .. key:sub(1, 5), 1)
    record.generation = 2
    local body = fixture.body(owner.document, { "changed in " .. key:sub(1, 5) })
    body.generation, body.snapshot.document = 2, "body:1:2"
    local result = render.apply_updates(replica, { { document = owner.document, phase = "context", operation_id = 0, body = { body },
      delta = { document = owner.document, base = 0, next = 1, removed = {}, file = { record }, pending = {} } } })
    eq(result.kind, "Applied", { fail_reason = result.diagnostic })
    eq(owner.snapshot.revision, 1)
    assert(buffer.find_row(replica.buffer, "after-" .. key:sub(1, 5)), "the comparison kept its old heading")
    assert(not buffer.find_row(replica.buffer, "before-" .. key:sub(1, 5)))
    local file = history.file_key(owner, 1)
    assert(nodes.set_open(replica, 0, "file:" .. file, true))
    assert(buffer.find_row(replica.buffer, "changed in " .. key:sub(1, 5)))
  end
  eq(replica.revision, 0)
  assert(replica.file[3] == held, "a comparison update rebuilt an unrelated live file")
  eq({ vim.api.nvim_get_current_line(), vim.fn.col(".") }, { "Modified C.txt", 10 })
end

T["a delayed body and its queued confirmation publish the accepted move once"] = function()
  local state, take, go = review_status("unstaged", { "@@ one", "first", "second", "@@ two", "third" })
  go("first", 3)
  keymap.invoke("S")
  local item = take("input")
  local update = accepted_edit(state, item, { "@@ two", "third" })
  local body_page = table.remove(update.body)
  item:reply({ operation_id = 17, update = update })
  local demand = take("demand")
  eq(vim.api.nvim_get_current_line(), "first")
  local status = require("forge.views.status")
  status.apply_update(state, { document = state.document, phase = "settled", operation_id = 17,
    delta = { document = state.document, base = 1, next = 2, file = {}, removed = {} }, body = {} })
  eq(state.replica.revision, 0)
  demand:reply(body_page)
  wait_until(function() return state.replica.revision == 2 end, "queued acceptance did not publish")
  eq(vim.api.nvim_get_current_line(), "@@ two")
  go("third", 2)
  status.apply_update(state, update)
  eq({ vim.api.nvim_get_current_line(), vim.fn.col(".") }, { "third", 3 })
end

T["wrapping above a surviving line keeps its display row"] = function()
  local replica = discussion_status(mock_client.new())
  vim.wo.wrap = true
  local rows = vim.tbl_map(function(i) return "prefix " .. i end, vim.fn.range(1, 20))
  vim.list_extend(rows, { "short", "read here", "end" })
  replace_rows(replica, rows, 2)
  local target = assert(buffer.find_row(replica.buffer, "read here"))
  vim.fn.winrestview({ lnum = target, col = 3, topline = target - 7 })
  local screen = vim.fn.winline()
  rows[21] = string.rep("x", vim.api.nvim_win_get_width(0) * 2 + 1)
  replace_rows(replica, rows, 3)
  eq({ vim.api.nvim_get_current_line(), vim.fn.col("."), vim.fn.winline() }, { "read here", 4, screen })
end

T["a Visual range crossing an expanded discussion sends only source coordinates"] = function()
  local host, rpc = mock_client.new(), require("forge.rpc")
  local replica, questions, workspace = discussion_status(host)
  replace_rows(replica, { "new content", "following", "tail" }, 2, "raw:new:0")
  host:respond(rpc.review_thread_list, { saved_thread(workspace) })
  host:respond(rpc.thread_exchange_list, { { exchange_id = "1", input_id = "opening", prompt = "Why?", response = "Answer text" } })
  local window = vim.api.nvim_get_current_win()
  questions.sync(window)
  local start = assert(buffer.find_row(replica.buffer, "new content"))
  vim.api.nvim_win_set_cursor(window, { start + 1, 0 })
  require("forge.views.review.draft_comments").toggle_thread_fold(replica.buffer, window)
  local answer = assert(buffer.find_row(replica.buffer, "Answer text"))
  local last = assert(buffer.find_row(replica.buffer, "following"))
  eq(start < answer and answer < last, true)
  local selection = require("forge.views.status.render").selection(replica, start - 1, last - 1, "stage")
  eq(vim.tbl_map(function(location) return location.position.row end, selection.target), { 0, 1 })
end

T["losing every selected row exits Visual mode at the gap"] = function()
  local replica = discussion_status(mock_client.new())
  replace_rows(replica, { "above", "first", "second", "below" }, 2)
  vim.api.nvim_win_set_cursor(0, { assert(buffer.find_row(replica.buffer, "first")), 1 })
  vim.cmd("normal! Vj")
  replace_rows(replica, { "above", "below" }, 3)
  eq({ vim.fn.mode(), vim.api.nvim_get_current_line(), vim.fn.col(".") }, { "n", "below", 2 })
end

local function gap_body(document, revision, down, up, direction)
  local gap = mock_client.recording("status-gap.json")
  gap.remaining = gap.remaining - down - up
  if direction then gap.up, gap.down = direction == "up", direction == "down" end
  local lines = { "@@ one", "upper" }
  for index = 1, down do lines[#lines + 1] = "line " .. index end
  if gap.remaining > 0 then lines[#lines + 1] = "" end
  for index = 37 - up, 36 do lines[#lines + 1] = "line " .. index end
  lines[#lines + 1] = "lower"
  local body_page = review_body(document, 1, lines)
  body_page.snapshot.revision = revision
  for _, block in ipairs(body_page.snapshot.block) do
    local text = block.text[1]
    if text == "" then
      block.id = "source-gap"
      block.metadata = { target = {}, decoration = {}, editable_region = {}, gaps = { gap },
        gutter = { { position = { row = 0, column = 0 }, priority = 100,
          chunk = { { text = tostring(gap.remaining), capture = "ForgeDiffGapCount" } } } } }
    else
      block.id = "source:" .. text
    end
  end
  return body_page
end

local function status_gap(direction)
  local state, take = review_status("unstaged")
  local body_page = gap_body(state.document, 1, 0, 0, direction)
  eq(require("forge.views.status.render").apply_body(state.replica, body_page, true).kind, "Applied")
  state.done[1] = true
  local _, row = state.replica.sequence:position("source-gap")
  vim.api.nvim_win_set_cursor(0, { row + 1, 0 })
  return state, take
end

T["downward expansion keeps the upper edit in place and moves the bar down"] = function()
  local state, take = status_gap("down")
  vim.wo.scrolloff = 0
  local initial = vim.fn.line(".")
  vim.fn.winrestview({ topline = 1 })
  vim.cmd.redraw()
  local top = vim.fn.line("w0")
  keymap.feed("<CR>")
  take("expand_gap"):reply(gap_body(state.document, 2, 10, 0, "down"))
  wait_until(function() return not state.request_active end, "downward expansion did not settle")
  vim.cmd.redraw()
  eq(vim.fn.line("."), initial + 10)
  eq(vim.fn.line("w0"), top)
end

T["Enter and Tab on one gap revalidate in order and stop when it closes"] = function()
  local state, take = status_gap()
  local initial = vim.fn.line(".")
  keymap.feed("<CR><Tab><CR><CR><Tab>")
  for index, step in ipairs({ { "down", 10, 0 }, { "up", 10, 10 }, { "down", 20, 10 }, { "down", 26, 10 } }) do
    local item = take("expand_gap")
    local params = item.spec.params
    eq(params.input.location, { kind = "body", file = 1, generation = 1, revision = index,
      block = "source-gap", position = { row = 0, column = 0 } })
    eq(params.gap, { id = "sample-gap", remaining = 36 - (index - 1) * 10, direction = step[1] })
    eq(vim.fn.line("."), initial + ({ 0, 10, 10, 20 })[index])
    item:reply(gap_body(state.document, index + 1, step[2], step[3]))
  end
  wait_until(function() return not state.request_active end, "context expansion did not settle")
  eq(state.replica.sequence.node["source-gap"], nil)
  eq(vim.api.nvim_get_current_line(), "line 21")
end

T["one-way controls use either key and discard queued presses on failure"] = function()
  local notices = notify.capture()
  for _, direction in ipairs({ "up", "down" }) do
    local state, take = status_gap(direction)
    local row = vim.fn.line(".")
    for _, key in ipairs({ "<CR>", "<Tab>" }) do
      keymap.feed(key .. key)
      local item = take("expand_gap")
      eq(item.spec.params.gap, { id = "sample-gap", remaining = 36, direction = direction })
      item:fail("context unavailable")
      wait_until(function() return not state.request_active end, "failed expansion replayed the next press")
      eq({ vim.fn.line("."), state.replica.file[1].body.revision }, { row, 1 })
      eq(notices:messages(), { "context unavailable" })
      notices:clear()
    end
    require("forge.views.status").close(state)
  end
end

T["a gap has no Git target and a range across it selects both source rows"] = function()
  local state = status_gap()
  local row = vim.fn.line(".")
  keymap.feed("SU")
  eq(state.request_active, false)
  eq(state.replica.advance, {})
  local selected = require("forge.views.status.render").selection(state.replica, row - 2, row, "stage")
  eq(vim.tbl_map(function(entry) return entry.block end, selected.target), { "source:upper", "source:lower" })
end

T["a commit and stash with the same gap publish only to the addressed comparison"] = function()
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local history = require("forge.status_history")
  local render, nodes = require("forge.views.status.render"), require("forge.nodes")
  local state, take = review_status("unstaged")
  local replica = state.replica
  local commit = string.rep("a", 40)
  local stash = { key = "stash:1", message = "saved", target = { object = string.rep("b", 40), position = 0 } }
  replica.stash = { stash }
  local snapshot = fixture.snapshot(state.document, { context = { issues = {}, branch = "main",
    recent = { { oid = commit, reference = "main", subject = "Earlier work" } } } })
  local saved = history.stash_comparison_key(stash, "unstaged")
  replica.commit[commit] = history.new(state.document, commit)
  for _, side in ipairs(history.stash_sides()) do
    local key = history.stash_comparison_key(stash, side)
    local owner = history.new(state.document, key, stash.target, side)
    replica.commit[key] = owner
    owner.snapshot = { file = {} }
  end
  for _, key in ipairs({ commit, saved }) do
    local owner = replica.commit[key]
    owner.snapshot = fixture.snapshot(owner.document, { revision = 7 })
  end
  eq(render.apply_snapshot(replica, snapshot).kind, "Applied")
  for _, key in ipairs({ commit, saved }) do
    local owner = replica.commit[key]
    state.done[history.file_key(owner, 1)] = true
    eq(render.apply_body(replica, gap_body(owner.document, 1, 0, 0)).kind, "Applied")
  end
  for _, id in ipairs({ "status:context:recent", "status:context:recent:" .. commit, "status:stashes", stash.key }) do
    assert(nodes.set_open(replica, 0, id, true))
  end
  for _, key in ipairs({ commit, saved }) do
    local owner = replica.commit[key]
    local file = history.file_key(owner, 1)
    assert(nodes.set_open(replica, 0, "file:" .. file, true))
    local _, row = replica.sequence:position(owner.prefix .. "source-gap")
    vim.api.nvim_win_set_cursor(0, { row + 1, 0 })
    keymap.feed("<CR>")
    local request = take("expand_gap")
    local input = request.spec.params.input
    eq({ input.document, input.revision, input.location.file, input.location.block },
      { owner.document, 7, 1, "source-gap" })
    request:reply(gap_body(owner.document, 2, 10, 0))
    wait_until(function() return replica.file[file].body.revision == 2 end, "comparison did not expand")
    eq(vim.fn.line("."), row + 11)
  end
end

T["omitted context advances as its hunk and cannot stage as a Visual line"] = function()
  local state, take, go = review_status("unstaged", { "@@ one", "first", "    ...", "second", "@@ two", "third" })
  go("    ...", 4)
  local row = vim.fn.line(".")
  vim.cmd("normal! V")
  eq(vim.fn.line("."), row)
  keymap.invoke("S", { mode = "x" })
  eq(state.request_active, false)
  eq(state.replica.advance, {})
  keymap.feed("<Esc>")
  local selected = require("forge.views.status.render").selection(state.replica, row - 2, row, "stage")
  eq(vim.tbl_map(function(entry) return entry.block end, selected.target), { "row:1:2", "row:1:4" })
  keymap.invoke("S")
  local item = take("input")
  eq(item.spec.params.input.location.block, "row:1:3")
  eq(item.spec.params.selection, nil)
  item:reply({ operation_id = 17, update = accepted_edit(state, item, { "@@ two", "third" }) })
  wait_until(function() return state.replica.revision == 1 end, "omitted context stage did not publish")
  eq({ vim.api.nvim_get_current_line(), vim.fn.col(".") }, { "@@ two", 1 })
end

T["continuation demand waits until viewport approaches the end of loaded rows"] = function()
  local status = require("forge.views.status")
  local state, take = review_status("unstaged")
  local rows = { "@@ one" }
  for index = 1, 128 do rows[#rows + 1] = "line " .. index end
  local first = review_body(state.document, 1, rows)
  first.more, first.state = true, { state = "partial" }
  eq(require("forge.views.status.render").apply_body(state.replica, first, true).kind, "Applied")
  state.done[1] = false
  vim.api.nvim_win_set_cursor(0, { 1, 0 })
  vim.cmd("normal! zt")
  status.demand(state)
  vim.wait(80, function() return next(state.demand_inflight) ~= nil end)
  eq(state.demand_inflight, {})

  -- Scrolling near the end of the loaded 128 rows triggers continuation demand.
  local total = vim.api.nvim_buf_line_count(state.replica.buffer)
  vim.api.nvim_win_set_cursor(0, { total, 0 })
  vim.cmd("normal! zb")
  status.demand(state)
  local request = take("demand")
  eq(request.spec.params.input.location.id, 1)
  request:reply({ document = state.document, file = 1, generation = 1, more = false, state = { state = "ready" } })
  wait_until(function() return state.done[1] and not next(state.demand_inflight) and not state.request_active end, "continuation did not settle")
end

T["expanding two files dispatches concurrent demand requests"] = function()
  local state, take, go = review_status("unstaged")
  go("A.txt")
  keymap.invoke("<Tab>")
  local first = take("demand")
  eq(first.spec.params.input.location.id, 1)

  -- Pressing Tab on the second file dispatches immediately without waiting for the first reply.
  go("B.txt")
  keymap.invoke("<Tab>")
  local second = take("demand")
  eq(second.spec.params.input.location.id, 2)
  eq(next(state.demand_inflight) ~= nil, true)

  local second_body = review_body(state.document, 1, { "@@ beta", "beta row" })
  second_body.file = 2
  second_body.snapshot.document = "body:2:1"
  for index, block in ipairs(second_body.snapshot.block) do block.id = "row:2:" .. index end
  second:reply(second_body)
  wait_until(function() return state.done[2] end, "second file did not apply")
  eq(next(state.demand_inflight) ~= nil, true)

  first:reply(review_body(state.document, 1, { "@@ alpha", "alpha row" }))
  wait_until(function() return state.done[1] and not next(state.demand_inflight) and not state.request_active end, "first file did not apply")
end

T["toggling a loaded file reuses its cached blocks"] = function()
  local state, _, go = review_status("unstaged", nil, true)
  local body_page = review_body(state.document, 1, { "@@ one", "first line", "second line" })
  eq(require("forge.views.status.render").apply_body(state.replica, body_page, true).kind, "Applied")
  state.done[1] = true
  local model = state.replica.file[1]
  assert(model and model.region and model.region.cache, "first expand should populate region cache")
  local cached_block = model.region.cache["row:1:2"] and model.region.cache["row:1:2"].block
  assert(cached_block, "region cache should retain body block")

  go("A.txt")
  keymap.invoke("<Tab>")
  assert(require("forge.nodes").closed(state.replica, "file:1"), "file should collapse")
  keymap.invoke("<Tab>")
  assert(not require("forge.nodes").closed(state.replica, "file:1"), "file should reopen")
  eq(state.replica.block_view.cache["row:1:2"].block, cached_block)
end

return T
