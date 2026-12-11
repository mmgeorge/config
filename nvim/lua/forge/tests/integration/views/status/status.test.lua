local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
local temp = dofile("nvim/lua/forge/tests/support/temp.lua")
local notify = dofile("nvim/lua/forge/tests/support/notify.lua")
local host = dofile("nvim/lua/forge/tests/support/host.lua")
local git_repository = dofile("nvim/lua/forge/tests/support/git_repository.lua")

local T = MiniTest.new_set({ hooks = isolation.hooks() })
local eq = MiniTest.expect.equality

T["open_places_cursor_on_first_staged_or_unstaged_heading"] = function()
  local fixture = dofile("nvim/lua/forge/tests/support/status_fixture.lua")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local client = require("forge.client")
  stub(client, "host_start", function() end)
  stub(client, "host_is_accepting", function() return true end)
  local sections
  dofile("nvim/lua/forge/tests/support/mock_client.lua").respond({
    ["repository.status.document"] = function(spec, callback)
      local params = spec.params
      if params.operation == "open" then
        local snapshot = fixture.snapshot(params.document)
        snapshot.file, snapshot.section = {}, {}
        for index, kind in ipairs(sections) do
          local file = fixture.file(kind .. ".txt", index)
          file.section = kind
          snapshot.file[index] = file
          snapshot.section[index] = { kind = kind, file = { index } }
        end
        callback(snapshot)
      elseif params.operation == "stash_list" then
        callback({ { message = "saved work", target = { object = string.rep("a", 40), position = 0 } } })
      else
        callback(nil)
      end
    end,
  }, { unknown = "record" })

  local forge = require("forge")
  local status = require("forge.status")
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
    vim.api.nvim_set_current_tabpage(origin)
    MiniTest.expect.equality(forge.open(), state)
    wait_until(function() return not state.refresh_active end, "Status refocus did not settle")
    MiniTest.expect.equality(vim.api.nvim_win_get_cursor(0), moved)
    vim.cmd.tabclose()
    MiniTest.expect.equality(forge.open(), state)
    wait_until(function() return not state.refresh_active end, "Status reopen did not settle")
    MiniTest.expect.equality(vim.api.nvim_win_get_cursor(0), { row, 0 })
    status.close(state)
  end
end

T["open_reveals_exact_changed_line_at_invoking_screen_row"] = function()
  local fixture = dofile("nvim/lua/forge/tests/support/status_fixture.lua")
  local status = require("forge.status")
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
  status._set_runner_for_test(function(_, params, callback)
    if params.operation == "open" or params.operation == "snapshot" then
      callback(fixture.snapshot(params.document))
    elseif params.operation == "reveal_line" then
      received[#received + 1] = { params.filename, params.line }
      if params.line == 99 and params.filename == path then
        callback({ body = fixture.body(params.input.document, lines),
          location = { kind = "body", file = 1, generation = 1, revision = 1,
            block = "body:1", position = { row = 99, column = 0 } } })
      else
        finished = true
        callback({})
      end
    else
      callback(nil)
    end
  end)
  local client = require("forge.client")
  client.host_start = function() end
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

-- requires-forge-host
T["refocus_keeps_the_diff_location_or_the_nearest_file_heading"] = function()
  local directory = vim.fn.getcwd()
  MiniTest.finally(function() pcall(vim.fn.chdir, directory) end)
  local repository = git_repository.create({ files = {
    ["a.txt"] = { "old first" }, ["b.txt"] = { "old target" }, ["c.txt"] = { "old last" },
  } })
  host.start({ config = true })
  dofile("nvim/lua/forge/tests/support/stub.lua")(package.loaded, "forge.views.status.status_context", {
    attach = function() return { refresh = function() end, refocus = function() end, close = function() end } end,
    producer_handlers = function() return {} end,
  })
  local forge = require("forge")
  vim.fn.chdir(repository.path)
  local function write(path, lines) vim.fn.writefile(lines, repository.path .. "/" .. path) end
  write("b.txt", { "changed target" })
  write("c.txt", { "changed last" })
  local origin = vim.api.nvim_get_current_tabpage()
  local state = assert(forge.open())
  local tab = vim.api.nvim_get_current_tabpage()
  MiniTest.finally(function() pcall(require("forge.status").close, state) end)
  wait_until(function() return state.ready end, "Status did not open", 3000)
  local buf = state.replica.buffer
  vim.api.nvim_win_set_cursor(0, { assert(buffer.find_row(buf, "b.txt")), 0 })
  keymap.feed("<Tab>")
  wait_until(function() return buffer.find_row(buf, "changed target") end, "Target diff did not open")
  vim.api.nvim_win_set_cursor(0, { assert(buffer.find_row(buf, "changed target")), 0 })

  vim.api.nvim_set_current_tabpage(origin)
  write("a.txt", { "changed first" })
  write("b.txt", { "inserted above", "changed target" })
  eq(forge.open(), state)
  wait_until(function() return buffer.find_row(buf, "inserted above") end, "Shifted diff did not open")
  eq(vim.api.nvim_win_get_cursor(0)[1], buffer.find_row(buf, "changed target"))

  vim.api.nvim_set_current_tabpage(origin)
  write("b.txt", { "inserted above", "updated target" })
  vim.api.nvim_set_current_tabpage(tab)
  wait_until(function() return buffer.find_row(buf, "updated target") end, "Replacement diff did not open")
  eq(vim.api.nvim_win_get_cursor(0)[1], buffer.find_row(buf, "updated target"))

  vim.api.nvim_set_current_tabpage(origin)
  write("b.txt", { "old target" })
  vim.api.nvim_set_current_tabpage(tab)
  wait_until(function() return not buffer.find_row(buf, "b.txt") end, "Removed file remained in Status")
  eq(vim.api.nvim_win_get_cursor(0)[1], buffer.find_row(buf, "c.txt"))
end

-- requires-forge-host
T["open_reveals_staged_and_unstaged_rows_from_worktree_coordinates"] = function()
  local lines = {}
  for index = 1, 120 do lines[index] = "line " .. index end
  local repository = git_repository.create({ files = { ["source.txt"] = lines } })
  local root = assert(vim.uv.fs_realpath(repository.path))
  local path = root .. "/source.txt"
  lines[100] = "staged change"
  vim.fn.writefile(lines, path)
  repository.run({ "add", "source.txt" })
  table.insert(lines, 10, "unstaged insertion")
  vim.fn.writefile(lines, path)

  host.start({ schedule_ensure = false })
  package.loaded["forge.views.status.status_context"] = {
    attach = function() return { refresh = function() end, refocus = function() end, close = function() end } end,
    producer_handlers = function() return {} end,
  }
  local forge = require("forge")
  forge.setup({ about_auto_generate = false })
  vim.fn.chdir(root)
  vim.api.nvim_cmd({ cmd = "edit", args = { path } }, {})
  local source = vim.api.nvim_get_current_win()
  local status = require("forge.status")
  local state
  MiniTest.finally(function() if state then pcall(status.close, state) end end)
  local function reveal(line, text, section)
    vim.api.nvim_set_current_win(source)
    vim.api.nvim_win_set_cursor(source, { line, 0 })
    state = forge.open()
    wait_until(function()
      return state.ready and vim.api.nvim_get_current_buf() == state.replica.buffer
        and vim.api.nvim_get_current_line() == text
    end, "Status did not reveal " .. text, { timeout_ms = 3000 })
    local cursor = vim.api.nvim_win_get_cursor(0)
    local location = assert(require("forge.status_render").locate(state.replica, cursor[1] - 1, cursor[2])).location
    MiniTest.expect.equality(state.replica.file[location.file].record.section, section)
  end
  reveal(101, "staged change", "staged")
  reveal(10, "unstaged insertion", "unstaged")
end

T["discard_section_and_stage_do_not_touch_unrelated_staged_rows"] = function()
    local fixture = dofile("nvim/lua/forge/tests/support/status_fixture.lua")
    local render = require("forge.status_render")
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
      section = { { kind = "unstaged", file = {} } }, pending = {} }
    local start = vim.uv.hrtime()
    local physical = require("forge.buffer")
    local publish = physical.apply_projected_patch
    local allowed = {}
    physical.apply_projected_patch = function(session, patch)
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
    MiniTest.finally(function() physical.apply_projected_patch = publish end)
    allowed[1] = true
    local applied = render.apply_patch(replica, delta)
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
        document = replica.document, base = base, next = base + 1, removed = removed, file = files, section = {},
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
  local fixture = dofile("nvim/lua/forge/tests/support/status_fixture.lua")
  local render = require("forge.status_render")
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
  local log = require("forge.startup_log")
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
  local fixture = dofile("nvim/lua/forge/tests/support/status_fixture.lua")
  local render = require("forge.status_render")
  local decorations = require("forge.decorations")
  local replica = render.open("sliced-status", {})
  MiniTest.finally(function() pcall(render.close, replica) end)
  local value = fixture.snapshot(replica.document)
  for i = 1, 2000 do
    value.file[i] = fixture.file("source-" .. i, i)
    value.section[1].file[i] = i
  end
  local original, queued, yielded, done = decorations.prepare, false, false, nil
  decorations.prepare = function(...)
    if not queued then
      queued = true
      vim.schedule(function() yielded = replica.inventory == nil and replica.revision == nil end)
    end
    return original(...)
  end
  MiniTest.finally(function() decorations.prepare = original end)
  render.apply_snapshot(replica, value, function(result) done = result.kind end)
  wait_until(function() return done end, "initial publication did not complete", 5000)
  MiniTest.expect.equality(done, "Applied")
  assert(yielded, "fold and decoration preparation blocked until the inventory was committed")
end

T["collapsed_inventory_opens_without_building_file_bodies"] = function()
  local fixture = dofile("nvim/lua/forge/tests/support/status_fixture.lua")
  local render = require("forge.status_render")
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
  assert(not replica.projection.source.block["file:1999:placeholder"], "allocated an unloaded file body before first paint")
  local row = vim.fn.search("searchable-1999$", "w")
  assert(row > 0 and render.locate(replica, row - 1, 0).location.id == 1999)
  local delivery = fixture.body(replica.document, { "inside 1999" })
  delivery.file, delivery.snapshot.document = 1999, "body:1999:1"
  assert(render.apply_body(replica, delivery, true).kind == "Applied")
  MiniTest.expect.equality(vim.api.nvim_buf_get_lines(replica.buffer, row, row + 2, true),
    { "inside 1999", "Modified searchable-2000" })
end

local function measure_file_expansion_visits(size)
  local fixture = dofile("nvim/lua/forge/tests/support/status_fixture.lua")
  local render = require("forge.status_render")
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
  local root, source = replica.root, replica.projection.source
  local function visits() return root.visits + source.sequence.visits + replica.sequence.visits end
  local first_visit = visits()
  for _, file in ipairs({ 1, math.floor(size / 2), size }) do
    local delivery = fixture.body(replica.document, { "before", "after" }, { block = "hunk:" .. file })
    delivery.file, delivery.snapshot.document = file, "body:" .. file .. ":1"
    local record = fixture.file("source-" .. file, file)
    record.stats, record.header = { state = "exact", added = 1, deleted = 1 }, fixture.header(record.path, 1, 1)
    delivery.file_record = record
    assert(render.apply_body(replica, delivery, true).kind == "Applied")
    assert(root == replica.root and source == replica.projection.source, "body delivery rebuilt the inventory")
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
  local fixture = dofile("nvim/lua/forge/tests/support/status_fixture.lua")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local status = require("forge.status")
  status._set_runner_for_test(function(_, params, callback)
    if params.operation == "open" then callback(fixture.snapshot(params.document))
    else callback(nil) end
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

  local catalog, catalog_ready, jumplist_ready, configure, configured
  local client = require("forge.client")
  stub(client, "request", function(request, callback)
    if request.method == "session.active.provider.model.list" then catalog, catalog_ready = request, callback
    elseif request.method == "provider.model.jumplist.get" then jumplist_ready = callback
    elseif request.method == "session.active.configure" then configure, configured = request, callback
    else error("Unexpected request: " .. request.method) end
  end)
  local settle
  local defer = vim.defer_fn
  stub(vim, "defer_fn", function(callback, delay)
    if delay == 400 then settle = callback else return defer(callback, delay) end
  end)

  keymap.invoke("<M-.>", { buffer = view.replica.buffer })
  eq(catalog.session_id, "editor")
  catalog_ready({ { id = "first", reasoning = { "low", "high" } } })
  jumplist_ready({})
  eq(session.active_session_status().model_status, "first high*")
  eq(configure, nil)
  settle()
  eq(configure.session_id, "editor")
  eq(configure.params, { effort = "high" })
  harness.session.effort = "high"
  configured({})
  eq(session.active_session_status().model_status, "first high")

  configure = nil
  keymap.invoke("<M-,>", { buffer = view.replica.buffer })
  jumplist_ready({})
  eq(session.active_session_status().model_status, "first low*")
  harness.runtime_epoch = "reopened"
  settle()
  eq(configure, nil)
  eq(session.harness, selected)
end

T["cursor_gates_count_pages"] = function()
  local fixture = dofile("nvim/lua/forge/tests/support/status_fixture.lua")
  local status = require("forge.status")
  local requests, state = {}, nil
  status._set_runner_for_test(function(_, params, callback)
    if params.operation == "open" then
      local snapshot = fixture.snapshot(params.document)
      snapshot.cursor_counts = true
      for id = 1, 420 do
        snapshot.file[id] = fixture.file("path-" .. id, id)
        snapshot.section[1].file[id] = id
      end
      callback(snapshot)
    elseif params.operation == "line_counts" then
      requests[#requests + 1] = { params = params, finish = callback }
    else callback(nil) end
  end)
  state = status.open({ workspace = vim.fn.getcwd() })
  MiniTest.finally(function() pcall(status.close, state) end)
  wait_until(function() return state.ready end, "file list waited for counts")
  wait_until(function() return requests[1] end, "first count page never requested")
  MiniTest.expect.equality(#requests[1].params.files, 100)
  MiniTest.expect.equality(requests[1].params.files[1].id, 1)
  local function move(id)
    local _, row = state.replica.sequence:position("file:" .. id)
    vim.api.nvim_win_set_cursor(0, { row + 1, 0 })
    vim.api.nvim_exec_autocmds("CursorMoved", { buffer = state.replica.buffer })
  end
  -- Jump over a page while the first read is still outstanding.
  move(300)
  MiniTest.expect.equality(#requests, 1)
  local tick = vim.api.nvim_buf_get_changedtick(state.replica.buffer)
  requests[1].finish({ { id = 1, generation = 1, stats = { state = "exact", added = 3, deleted = 2 },
    suffix = vim.list_slice(fixture.header("path-1", 3, 2), 3) } })
  wait_until(function() return requests[2] end, "jump did not prioritize the cursor page")
  MiniTest.expect.equality(requests[2].params.files[1].id, 201)
  MiniTest.expect.equality(state.replica.file[1].count, {
    { " ", "ForgeStatusPath" }, { "+3", "ForgeAddRange" }, { " ", "ForgeStatusPath" }, { "-2", "ForgeDeleteRange" },
  })
  MiniTest.expect.equality(vim.api.nvim_buf_get_changedtick(state.replica.buffer), tick)
  requests[2].finish({})
  wait_until(function() return requests[3] end, "nearby page did not prefetch")
  MiniTest.expect.equality(requests[3].params.files[1].id, 301)
  requests[3].finish({})
  wait_until(function() return not state.count_pending and not state.scheduled end, "count reads did not settle")
  MiniTest.expect.equality(#requests, 3) -- Page 401 is still 101 physical lines away.
  move(301)
  wait_until(function() return requests[4] end, "page exactly 100 lines ahead was not prefetched")
  MiniTest.expect.equality(requests[4].params.files[1].id, 401)
  MiniTest.expect.equality(#requests[4].params.files, 20)
end

-- Keep the cold executable handshake outside the deadline for opening a warm Status view.
local function await_status_host(client)
  local ready, failure
  client.host_start(function(_, err) ready, failure = true, err end)
  wait_until(function() return ready end, "Status host did not initialize", { timeout_ms = 10000 })
  MiniTest.expect.equality(failure, nil)
end

T["visual_line_highlights_file_path_and_counts"] = function()
  local child = MiniTest.new_child_neovim()
  child.start({ "-u", "NONE", "-i", "NONE" })
  MiniTest.finally(function() pcall(child.stop) end)
  child.api.nvim_ui_attach(80, 16, { rgb = true })
  child.lua([[
    vim.opt.runtimepath:prepend(...)
    vim.api.nvim__inspect_cell(1, 0, 0)
    local fixture = dofile("nvim/lua/forge/tests/support/status_fixture.lua")
    local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
    local render = require("forge.status_render")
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
  ]], { vim.fs.normalize(vim.fn.fnamemodify("nvim", ":p")) })

  local function heading_cells()
    return child.lua([[
      vim.cmd("redraw")
      local position = vim.fn.screenpos(0, vim.fn.line("."), 1)
      local function cell(offset)
        local column = position.col + offset
        local highlight = vim.api.nvim__inspect_cell(1, position.row - 1, column - 1)[2]
        return { vim.fn.screenstring(position.row, column), highlight.foreground, highlight.background }
      end
      return { cell(#"Modified "), cell(#"Modified source.txt ") }
    ]])
  end

  local normal = { { "s", 0xffffff, 0x202020 }, { "+", 0x00ff00, 0x002800 } }
  local selected = { { "s", 0xffffff, 0x123456 }, { "+", 0x00ff00, 0x123456 } }
  MiniTest.expect.equality(heading_cells(), normal)
  child.type_keys("V")
  MiniTest.expect.equality(heading_cells(), selected)
  child.type_keys("<Esc>")
  MiniTest.expect.equality(heading_cells(), normal)
end

local function count_columns(row)
  vim.api.nvim_win_set_cursor(0, { row, 0 })
  vim.cmd.redraw({ bang = true })
  local screen_row = vim.fn.screenpos(0, row, 1).row
  local added, deleted
  local cells = {}
  for column = 1, vim.o.columns do
    local cell = vim.fn.screenstring(screen_row, column)
    cells[column] = cell
    if cell == "+" then added = column end
    if cell == "-" then deleted = column end
  end
  assert(added and deleted, "line counts are missing from the displayed heading: " .. vim.trim(table.concat(cells)))
  return { added, deleted }
end

local function stage_from_subdirectory(literal_pathspec, whole_section)
  local original_directory = vim.fn.getcwd()
  vim.opt.runtimepath:prepend(original_directory .. "/nvim")
  MiniTest.finally(function() pcall(vim.fn.chdir, original_directory) end)
  local started = host.start({ config = true })
  local path = "nested/[tracked].txt"
  local repository = git_repository.create({ files = { [path] = { "before" } } })
  if literal_pathspec then repository.run({ "config", "gitoxide.pathspec.literal", "true" }) end
  vim.fn.writefile({ "after" }, repository.path .. "/" .. path)
  vim.fn.chdir(repository.path .. "/nested")
  require("forge").setup({ harness = { provider = "mock" }, about_auto_generate = false, diff_logging = true })
  local stage_timings = {}
  local log = require("forge.startup_log")
  local log_write = log.write
  log.write = function(event, fields, ...)
    if event:match("^status%.delivery%.") and fields.phase == "accepted" then stage_timings[event] = fields end
    return log_write(event, fields, ...)
  end
  MiniTest.finally(function() log.write = log_write end)
  local status = require("forge.status")
  local errors = notify.capture({ min_level = vim.log.levels.ERROR })
  await_status_host(started.client)
  local state = status.open()
  MiniTest.finally(function() pcall(status.close, state) end)
  wait_until(function() return state.ready end, "Status did not open", { errors = errors })
  wait_until(function() return state.replica.file[state.replica.inventory.file[1].id].count end,
    "native count page did not reach the status header", { errors = errors })
  MiniTest.expect.equality(state.replica.file[state.replica.inventory.file[1].id].count, {
    { " ", "ForgeStatusPath" }, { "+1", "ForgeAddRange" }, { " ", "ForgeStatusPath" }, { "-1", "ForgeDeleteRange" },
  })
  local accepted_counts, settled_revision
  local unsubscribe = started.client.document_events_subscribe(state.document, function(event, update)
    if event ~= "status.update" then return end
    if update.phase == "accepted" then
      local predicted = update.delta.file[1]
      accepted_counts = predicted and predicted.stats
    elseif update.phase == "settled" then
      settled_revision = update.delta.next
    end
  end)
  MiniTest.finally(function() pcall(unsubscribe) end)
  local file_row = "Modified [tracked].txt"
  local row = assert(buffer.find_row(state.replica.buffer, file_row))
  local before_columns = count_columns(row)
  local stage_row = whole_section and assert(buffer.find_row(state.replica.buffer, "Unstaged changes (1):")) or row
  vim.api.nvim_win_set_cursor(0, { stage_row, 0 })
  keymap.feed("S")
  wait_until(function()
    return settled_revision and state.replica.revision >= settled_revision
  end, "Stage did not settle", { errors = errors })
  MiniTest.expect.equality(vim.trim(repository.run({ "diff", "--cached", "--name-only" })), path)
  MiniTest.expect.equality(state.replica.inventory.file[1] and state.replica.inventory.file[1].section, "staged")
  local counts = { state = "exact", added = 1, deleted = 1 }
  MiniTest.expect.equality(accepted_counts, counts)
  MiniTest.expect.equality(state.replica.inventory.file[1].stats, counts)
  local staged_row = assert(buffer.find_row(state.replica.buffer, "Staged changes (1):"))
  MiniTest.expect.equality(buffer.find_row(state.replica.buffer, file_row .. " +1 -1"), staged_row + 1)
  MiniTest.expect.equality(count_columns(staged_row + 1), before_columns)
  wait_until(function()
    return stage_timings["status.delivery.host"] and stage_timings["status.delivery.received"] and stage_timings["status.delivery.apply"]
  end, "missing accepted delivery metrics", { errors = errors })
  local native, received, applied = stage_timings["status.delivery.host"], stage_timings["status.delivery.received"], stage_timings["status.delivery.apply"]
  MiniTest.expect.equality({ native.operation, native.revision, native.wire_bytes, native.frames },
    { received.operation, received.revision, received.wire_bytes, received.frames })
  MiniTest.expect.equality({ applied.operation, applied.revision }, { native.operation, native.revision })
  MiniTest.expect.equality({ native.frames, native.size_probe_us }, { 1, 0 })
  if whole_section then MiniTest.expect.equality({ native.moved_count, native.file_count }, { 0, 1 }) end
  assert(native.message_bytes > 0 and native.frame_encode_us >= 0 and native.capacity_wait_us >= 0 and applied.buffer_apply_us >= 0)
end

-- requires-forge-host
T["stage_from_subdirectory"] = function()
  stage_from_subdirectory(false)
end

-- requires-forge-host
T["collapsed_section_from_subdirectory_keeps_counts"] = function()
  stage_from_subdirectory(false, true)
end

-- requires-forge-host
T["staging_new_file_keeps_count_columns"] = function()
  local repository = git_repository.create({ files = { ["base.txt"] = { "base" } } })
  vim.fn.writefile({ "new content" }, repository.path .. "/source.txt")
  local original_directory = vim.fn.getcwd()
  vim.opt.runtimepath:prepend(original_directory .. "/nvim")
  MiniTest.finally(function() pcall(vim.fn.chdir, original_directory) end)
  local started = host.start({ config = true })
  vim.fn.chdir(repository.path)
  require("forge").setup({ harness = { provider = "mock" }, about_auto_generate = false })
  local status = require("forge.status")
  await_status_host(started.client)
  local state = status.open()
  MiniTest.finally(function() pcall(status.close, state) end)
  wait_until(function()
    local file = state.ready and state.replica.inventory.file[1]
    local count = file and state.replica.file[file.id].count
    return count and #count > 0
  end, "new-file counts did not load")
  local row = assert(buffer.find_row(state.replica.buffer, "source.txt new"))
  local before_columns = count_columns(row)
  vim.api.nvim_win_set_cursor(0, { row, 0 })
  keymap.feed("S")
  wait_until(function()
    return state.replica.inventory.file[1].section == "staged"
      and buffer.find_row(state.replica.buffer, "source.txt +1 -0")
  end, "new file did not move into Staged with its counts")
  local staged_row = assert(buffer.find_row(state.replica.buffer, "source.txt +1 -0"))
  MiniTest.expect.equality(count_columns(staged_row), before_columns)
end

-- requires-forge-host
T["quit_finishes_accepted_index_writes_after_editor_exit"] = function()
  local repository = git_repository.create({ files = { [".gitattributes"] = { "*.hold filter=hold" } } })
  local root = repository.path
  local gitdir = root .. "/.git/"
  repository.run({ "config", "filter.hold.required", "true" })
  repository.run({ "config", "filter.hold.clean", "touch .git/clean-started\nwhile test ! -f .git/clean-release\ndo sleep 0.05\ndone\ncat" })
  vim.fn.writefile({ "stage this" }, root .. "/test.hold")
  local executable = dofile("nvim/lua/forge/tests/support/host_executable.lua")()
  local config = vim.fn.getcwd() .. "/nvim"
  local script = temp.directory("quit-write-client") .. "/client.lua"
  vim.fn.writefile(vim.split(([[
    vim.opt.runtimepath:prepend(%q)
    require("forge.builder").ensure = function(cb) cb({ ok = true, path = %q }) end
    local client = require("forge.client")
    client._host_set_launcher_for_test(vim.system)
    local function request(params)
      local done, result, failure
      client.request({ method = "repository.status.document", params = params }, function(r, f) result, failure, done = r, f, true end)
      assert(vim.wait(10000, function() return done end), "missing host response")
      assert(not failure, failure)
      return result
    end
    request({ operation = "open", document = "detached", workspace = %q })
    local function submit(action, section, revision)
      return request({ operation = "input", accepted_via_event = true, input = {
        document = "detached", view = "view", sequence = revision + 1, revision = revision, action = action,
        location = { kind = "section", section = section } } }).accepted_revision
    end
    local revision = submit("stage", "unstaged", 0)
    assert(vim.wait(10000, function() return vim.uv.fs_stat(".git/clean-started") end))
    assert(submit("unstage", "staged", revision) == 2)
    vim.fn.writefile({ tostring(client._client.process.pid), require("forge.startup_log").path() }, ".git/accepted")
    vim.cmd("qa!")
  ]]):format(config, executable, root), "\n", { plain = true }), script)
  local result
  local editor = vim.system({ vim.v.progpath, "--headless", "--clean", "--noplugin", "-l", script },
    { cwd = root, text = true, env = { XDG_CACHE_HOME = temp.directory("quit-write-cache"),
      XDG_DATA_HOME = temp.directory("quit-write-data") } }, function(done) result = done end)
  MiniTest.finally(function()
    pcall(vim.fn.writefile, {}, gitdir .. "clean-release")
    if not result then pcall(editor.kill, editor, 15) end
  end)
  wait_until(function() return result end, "editor waited for blocked Git", { timeout_ms = 15000 })
  assert(result.code == 0, result.stderr)
  local info = vim.fn.readfile(gitdir .. "accepted")
  local pid = assert(tonumber(info[1]))
  assert(vim.uv.kill(pid, 0), "host exited while accepted stage held the index")
  assert(vim.uv.fs_stat(gitdir .. "index.lock"), "stage did not hold the index on exit")
  vim.fn.writefile({}, gitdir .. "clean-release")
  wait_until(function() return not vim.uv.kill(pid, 0) end, "detached host did not exit", { timeout_ms = 10000 })
  local settled = {}
  for _, line in ipairs(vim.fn.readfile(info[2])) do
    local event = vim.json.decode(line)
    if event.event == "status.detached.settled" then settled[#settled + 1] = { event.operation, event.success } end
  end
  MiniTest.expect.equality(settled, { { 0, true }, { 1, true } })
  MiniTest.expect.equality(repository.run({ "diff", "--cached", "--name-only" }), "")
  assert(not vim.uv.fs_stat(gitdir .. "index.lock"))
end

-- requires-forge-host
T["stage_from_subdirectory_with_literal_pathspecs"] = function()
  stage_from_subdirectory(true)
end

-- requires-forge-host
T["visual_stage_and_unstage_select_lines_within_a_hunk"] = function()
  local original_directory = vim.fn.getcwd()
  vim.opt.runtimepath:prepend(original_directory .. "/nvim")
  MiniTest.finally(function() pcall(vim.fn.chdir, original_directory) end)
  local started = host.start({ config = true })
  local repository = git_repository.create({ files = { ["source.txt"] = { "start", "end" } } })
  local path = repository.path .. "/source.txt"
  local worktree = { "start", "first addition", "second addition", "third addition", "end" }
  vim.fn.writefile(worktree, path)
  vim.fn.chdir(repository.path)
  require("forge").setup({ harness = { provider = "mock" }, about_auto_generate = false })
  local status = require("forge.status")
  local errors = notify.capture({ min_level = vim.log.levels.ERROR })
  await_status_host(started.client)
  local state = status.open()
  MiniTest.finally(function() pcall(status.close, state) end)
  wait_until(function() return state.ready end, "Status did not open", { errors = errors })

  local buf = state.replica.buffer
  local settled_revision
  local unsubscribe = started.client.document_events_subscribe(state.document, function(event, update)
    if event == "status.update" and update.phase == "settled" then settled_revision = update.delta.next end
  end)
  MiniTest.finally(function() pcall(unsubscribe) end)
  local function expand(section, line)
    local render = require("forge.status_render")
    for id, model in pairs(state.replica.file) do
      if model.record.section == section then
        local block = "file:" .. id
        if require("forge.nodes").closed(state.replica, block) then
          local _, row = state.replica.sequence:position(block)
          vim.api.nvim_win_set_cursor(0, { require("forge.buffer").physical_row(state.replica, row) + 1, 0 })
          keymap.feed("<Tab>")
        end
      end
    end
    local found
    wait_until(function()
      for row, text in ipairs(buffer.lines(buf)) do
        if text == line then
          local located = render.locate(state.replica, row - 1, 0)
          local model = located and located.location and state.replica.file[located.location.file]
          if model and model.record.section == section then found = row return true end
        end
      end
    end, "Status did not show " .. line, { errors = errors })
    return found
  end
  local function apply(row, keys, expected)
    settled_revision = nil
    vim.api.nvim_win_set_cursor(0, { row, 0 })
    keymap.feed(keys)
    wait_until(function()
      return settled_revision and state.replica.revision >= settled_revision
    end, "Index change did not settle", { errors = errors })
    MiniTest.expect.equality(repository.run({ "show", ":source.txt" }), expected)
  end

  apply(expand("unstaged", "third addition"), "VgkS", "start\nsecond addition\nthird addition\nend\n")
  apply(expand("unstaged", "first addition"), "S", table.concat(worktree, "\n") .. "\n")
  apply(expand("staged", "first addition"), "vU", "start\nsecond addition\nthird addition\nend\n")
  MiniTest.expect.equality(vim.fn.readfile(path), worktree)
end

local function open_stash_status(repository)
  local cwd = vim.fn.getcwd()
  vim.opt.runtimepath:prepend(cwd .. "/nvim")
  MiniTest.finally(function() pcall(vim.fn.chdir, cwd) end)
  host.start({ config = true })
  vim.fn.chdir(repository.path)
  require("forge").setup({ harness = { provider = "mock" }, about_auto_generate = false })
  local errors = notify.capture({ min_level = vim.log.levels.ERROR })
  local status = require("forge.status")
  local state = status.open()
  MiniTest.finally(function() pcall(status.close, state) end)
  wait_until(function() return state.replica.stash and state.ready end, "Stashes did not load",
    { errors = errors, timeout_ms = 3000 })
  local heading = buffer.find_row(state.replica.buffer, "Stashes (")
  if #state.replica.stash > 0 then
    MiniTest.expect.equality(require("forge.nodes").closed(state.replica, "status:stashes"), true)
    vim.api.nvim_win_set_cursor(0, { assert(heading), 0 })
    keymap.feed("<Tab>")
  else
    MiniTest.expect.equality(heading, nil)
  end
  return state, errors
end

-- requires-forge-host
T["stash_visual_selection_updates_the_selected_existing_entry"] = function()
  local repository = git_repository.create({ files = {
    ["source.txt"] = { "start", "end" }, ["old.txt"] = { "before" }, ["recent.txt"] = { "before" },
  } })
  vim.fn.writefile({ "old saved value" }, repository.path .. "/old.txt")
  repository.run({ "stash", "push", "-m", "older destination" })
  vim.fn.writefile({ "newer saved value" }, repository.path .. "/recent.txt")
  repository.run({ "stash", "push", "-m", "newer stash" })
  local path = repository.path .. "/source.txt"
  vim.fn.writefile({ "start", "leave this addition", "move this addition", "end" }, path)
  local state, errors = open_stash_status(repository)
  local buf = state.replica.buffer
  local before = state.replica.stash[2].target.object
  local row = assert(buffer.find_row(buf, "older destination"))
  vim.api.nvim_win_set_cursor(0, { row, 0 })
  keymap.feed("<CR>")
  MiniTest.expect.equality(buffer.line(buf, row):find("[active]", 1, true) ~= nil, true)
  vim.api.nvim_win_set_cursor(0, { assert(buffer.find_row(buf, "Modified source.txt")), 0 })
  keymap.feed("<Tab>")
  wait_until(function() return buffer.find_row(buf, "move this addition") end,
    "Live diff did not unfold", { errors = errors })
  vim.api.nvim_win_set_cursor(0, { assert(buffer.find_row(buf, "move this addition")), 0 })
  keymap.feed("VZ")
  wait_until(function() return state.replica.stash[2].target.object ~= before end,
    "Selected stash was not updated", { errors = errors, timeout_ms = 3500 })
  MiniTest.expect.equality(vim.fn.readfile(path), { "start", "leave this addition", "end" })
  MiniTest.expect.equality(repository.run({ "show", "stash@{1}:source.txt" }), "start\nmove this addition\nend\n")
  MiniTest.expect.equality(repository.run({ "show", "stash@{1}:old.txt" }), "old saved value\n")
  MiniTest.expect.equality(repository.run({ "show", "stash@{0}:recent.txt" }), "newer saved value\n")
  MiniTest.expect.equality(state.replica.active_stash, state.replica.stash[2].key)
end

-- requires-forge-host
T["stash_unfold_and_pop_preserve_the_saved_index_split"] = function()
  local repository = git_repository.create({ files = { ["source.txt"] = { "base" } } })
  local path = repository.path .. "/source.txt"
  vim.fn.writefile({ "staged version" }, path)
  repository.run({ "add", "source.txt" })
  vim.fn.writefile({ "staged version", "unstaged addition" }, path)
  vim.fn.writefile({ "new file" }, repository.path .. "/new.txt")
  repository.run({ "stash", "push", "-u", "-m", "mixed stash" })
  local state, errors = open_stash_status(repository)
  local buf = state.replica.buffer
  local function stash_row() return assert(buffer.find_row(buf, "mixed stash")) end
  vim.api.nvim_win_set_cursor(0, { stash_row(), 0 })
  keymap.feed("<Tab>")
  wait_until(function() return buffer.find_row(buf, "Unstaged changes (2):") end,
    "Saved changes did not unfold inline", { errors = errors, timeout_ms = 3000 })
  MiniTest.expect.equality(buffer.find_row(buf, "Staged changes (1):") ~= nil, true)
  MiniTest.expect.equality(buffer.find_row(buf, "New%s+new%.txt", { pattern = true }) ~= nil, true)
  vim.api.nvim_win_set_cursor(0, { stash_row(), 0 })
  keymap.invoke("<CR>")
  keymap.invoke("zp")
  wait_until(function() return #state.replica.stash == 0 end,
    "Pop did not remove the selected stash", { errors = errors, timeout_ms = 3000,
      context = function() return vim.inspect({ line = vim.api.nvim_get_current_line(), mode = vim.fn.mode(),
        active = state.replica.active_stash, status = state.replica.status, diagnostic = state.replica.diagnostic }) end })
  MiniTest.expect.equality(buffer.find_row(buf, "Stashes ("), nil)
  MiniTest.expect.equality(state.replica.active_stash, nil)
  MiniTest.expect.equality(repository.run({ "show", ":source.txt" }), "staged version\n")
  MiniTest.expect.equality(vim.fn.readfile(path), { "staged version", "unstaged addition" })
  MiniTest.expect.equality(vim.fn.readfile(repository.path .. "/new.txt"), { "new file" })
end

-- requires-forge-host
T["stash_drop_confirms_and_removes_the_stash_under_the_cursor"] = function()
  local repository = git_repository.create({ files = { ["source.txt"] = { "base" } } })
  local path = repository.path .. "/source.txt"
  vim.fn.writefile({ "drop this" }, path)
  repository.run({ "stash", "push", "-m", "drop this stash" })
  vim.fn.writefile({ "keep this" }, path)
  repository.run({ "stash", "push", "-m", "keep this stash" })
  local state, errors = open_stash_status(repository)
  local buf = state.replica.buffer
  local kept = state.replica.stash[1].target.object
  vim.api.nvim_win_set_cursor(0, { assert(buffer.find_row(buf, "keep this stash")), 0 })
  keymap.feed("<CR>")
  vim.api.nvim_win_set_cursor(0, { assert(buffer.find_row(buf, "drop this stash")), 0 })
  keymap.feed("J")
  MiniTest.expect.equality(vim.bo.filetype, "ForgeConfirm")
  MiniTest.expect.equality(buffer.find_row(0, "drop this stash") ~= nil, true)
  keymap.feed("y")
  wait_until(function() return #state.replica.stash == 1 end,
    "J did not drop the selected stash", { errors = errors })
  MiniTest.expect.equality(state.replica.stash[1].target.object, kept)
  MiniTest.expect.equality(state.replica.active_stash, state.replica.stash[1].key)
  MiniTest.expect.equality(vim.trim(repository.run({ "stash", "list", "--format=%H" })), kept)
end

-- requires-forge-host
T["stash_drop_confirms_and_removes_only_highlighted_stashes"] = function()
  local repository = git_repository.create({ files = { ["source.txt"] = { "base" } } })
  for _, name in ipairs({ "oldest selection", "middle selection", "newest stays" }) do
    vim.fn.writefile({ name }, repository.path .. "/source.txt")
    repository.run({ "stash", "push", "-m", name })
  end
  local untracked = repository.path .. "/keep-file.txt"
  vim.fn.writefile({ "keep this file" }, untracked)
  local state, errors = open_stash_status(repository)
  local buf = state.replica.buffer
  local kept = state.replica.stash[1].target.object
  local oldest = assert(buffer.find_row(buf, "oldest selection"))
  local newest = assert(buffer.find_row(buf, "newest stays"))
  vim.api.nvim_win_set_cursor(0, { assert(buffer.find_row(buf, "keep-file.txt")), 0 })
  vim.cmd("normal! V" .. newest .. "G")
  keymap.feed("j")
  MiniTest.expect.equality(vim.bo.filetype, "ForgeConfirm")
  MiniTest.expect.equality(buffer.find_row(0, "keep-file.txt") ~= nil, true)
  keymap.feed("n")
  vim.api.nvim_win_set_cursor(0, { oldest, 0 })
  keymap.feed("<CR>")
  keymap.feed("VgkJ")
  MiniTest.expect.equality(vim.bo.filetype, "ForgeConfirm")
  MiniTest.expect.equality(buffer.find_row(0, "middle selection") ~= nil, true)
  MiniTest.expect.equality(buffer.find_row(0, "oldest selection") ~= nil, true)
  MiniTest.expect.equality(buffer.find_row(0, "newest stays"), nil)
  keymap.feed("n")
  MiniTest.expect.equality(#state.replica.stash, 3)
  vim.api.nvim_win_set_cursor(0, { oldest, 0 })
  keymap.feed("Vgkj")
  MiniTest.expect.equality(vim.bo.filetype, "ForgeConfirm")
  MiniTest.expect.equality(vim.api.nvim_get_current_line(), "Drop 2 stashes?")
  keymap.feed("y")
  wait_until(function() return #state.replica.stash == 1 end,
    "Discard did not drop the highlighted stashes", { errors = errors })
  MiniTest.expect.equality(state.replica.active_stash, nil)
  MiniTest.expect.equality(vim.trim(repository.run({ "stash", "list", "--format=%H" })), kept)
  MiniTest.expect.equality(vim.fn.readfile(untracked), { "keep this file" })
end

-- requires-forge-host
T["stash_first_transfer_saves_a_new_native_entry"] = function()
  local repository = git_repository.create({ files = { ["source.txt"] = { "base" } } })
  local new_path = repository.path .. "/new.txt"
  vim.fn.writefile({ "new content" }, new_path)
  local state, errors = open_stash_status(repository)
  local buf = state.replica.buffer
  vim.api.nvim_win_set_cursor(0, { assert(buffer.find_row(buf, "new.txt")), 0 })
  keymap.feed("Z")
  local picker = require("forge.views.picker")
  MiniTest.expect.equality(picker.is_open(), true)
  keymap.invoke("<CR>", { buffer = picker._state_for_test().buf })
  local editor = picker._state_for_test()
  buffer.set(assert(editor.input_buf), { "New selection" })
  keymap.invoke("<C-s>", { buffer = editor.input_buf, mode = "i" })
  wait_until(function() return #state.replica.stash == 1 end,
    "New selection did not create a native stash", { errors = errors, timeout_ms = 3500 })
  MiniTest.expect.equality(state.replica.stash[1].message, "New selection")
  MiniTest.expect.equality(state.replica.active_stash, state.replica.stash[1].key)
  MiniTest.expect.equality(vim.uv.fs_stat(new_path), nil)
  MiniTest.expect.equality(repository.run({ "show", "stash@{0}^3:new.txt" }), "new content\n")
end

-- requires-forge-host
T["stash_restore_moves_only_the_selected_lines_back"] = function()
  local repository = git_repository.create({ files = { ["source.txt"] = { "start", "end" } } })
  local path = repository.path .. "/source.txt"
  vim.fn.writefile({ "start", "keep in stash", "put back now", "end" }, path)
  repository.run({ "stash", "push", "-m", "partial restore" })
  local state, errors = open_stash_status(repository)
  local buf = state.replica.buffer
  local oid = state.replica.stash[1].target.object
  vim.api.nvim_win_set_cursor(0, { assert(buffer.find_row(buf, "partial restore")), 0 })
  keymap.feed("<Tab>")
  wait_until(function() return buffer.find_row(buf, "Modified source.txt") end,
    "Saved file did not unfold", { errors = errors })
  vim.api.nvim_win_set_cursor(0, { assert(buffer.find_row(buf, "Modified source.txt")), 0 })
  keymap.feed("<Tab>")
  wait_until(function() return buffer.find_row(buf, "put back now") end,
    "Saved diff did not unfold", { errors = errors })
  vim.api.nvim_win_set_cursor(0, { assert(buffer.find_row(buf, "put back now")), 0 })
  keymap.feed("Vzu")
  wait_until(function() return state.replica.stash[1].target.object ~= oid end,
    "Partial restore did not settle", { errors = errors, timeout_ms = 3500 })
  MiniTest.expect.equality(vim.fn.readfile(path), { "start", "put back now", "end" })
  MiniTest.expect.equality(repository.run({ "show", "stash@{0}:source.txt" }), "start\nkeep in stash\nend\n")
end

local function discussion_status()
  local fixture = dofile("nvim/lua/forge/tests/support/status_fixture.lua")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  stub(require("forge.text"), "attach", function() end)
  local session = require("forge.session")
  local origin = session.harness
  origin.session = { id = "origin", provider = "mock", workspace = temp.directory("diff-discussion"),
    model = "mock-model", effort = "low" }
  session.harness_by_id.origin = origin
  session.activate_session("origin", "Mock model")
  local render = require("forge.status_render")
  local replica = render.open("status-discussion", {})
  local questions = require("forge.views.status.diff_questions").attach(replica)
  MiniTest.finally(function()
    pcall(questions.close)
    pcall(render.close, replica)
  end)
  vim.api.nvim_set_current_buf(replica.buffer)
  local snapshot = fixture.snapshot(replica.document, {
    context = { workspace = origin.session.workspace, issues = {}, recent = {} },
  })
  local applied = render.apply_snapshot(replica, snapshot)
  eq(applied.kind, "Applied", { fail_reason = applied.diagnostic })
  local body = fixture.body(replica.document, { "+new content" })
  local metadata = body.snapshot.block[1].metadata
  metadata.diff_question_anchor = "raw:new:0"
  metadata.source_anchor = { owner = "fixture", after = { start = 0, ["end"] = 1 } }
  eq(render.apply_body(replica, body).kind, "Applied")
  require("forge.buffer").set_expansion(replica, "file:1", true)
  return replica, questions, origin.session.workspace
end

T["diff_discussion_keeps_a_failed_draft_and_closes_after_success"] = function()
  local replica, questions = discussion_status()
  local requests = dofile("nvim/lua/forge/tests/support/mock_client.lua").record()
  vim.api.nvim_win_set_cursor(0, { assert(buffer.find_row(replica.buffer, "new content")), 0 })
  questions.open(false, "ask")
  local composer = vim.api.nvim_get_current_buf()
  eq(vim.bo[composer].filetype, "ForgeDiffQuestionInput")
  eq(vim.wo.winhighlight:find("FloatBorder:", 1, true), nil)
  local session = require("forge.session")
  local other = session.new_harness_state()
  other.session = { id = "other", provider = "mock" }
  session.harness_by_id.other = other
  session.activate_harness(other)
  session.activate_session("other", "Other model")
  vim.api.nvim_buf_set_lines(composer, 0, -1, false, { "Explain this diff." })
  keymap.invoke("<C-s>", { buffer = composer })
  local opening
  wait_until(function()
    opening = vim.iter(requests):find(function(request) return request.spec.method == "thread.open" end)
    return opening
  end, "Status did not open the captured discussion fork")
  eq(opening.spec.session_id, "origin")
  eq(opening.spec.params.reservation.anchor.fingerprint, "raw:new:0")
  eq(opening.spec.params.source_label, "diff@source.txt:1")
  local fork_id = opening.spec.params.fork_session_id
  opening.callback(nil, "Could not open the fork")
  eq(vim.api.nvim_get_current_buf(), composer)
  eq(buffer.line(composer, 1), "Explain this diff.")
  local request_count = #requests
  keymap.invoke("<C-s>", { buffer = composer })
  wait_until(function() return #requests > request_count end, "Status did not retry the draft")
  local retry = requests[request_count + 1]
  eq(retry.spec, opening.spec)
  retry.callback({ fork_session_id = fork_id })
  local input = requests[#requests]
  eq(input.spec.method, "session.active.input.get")
  input.callback({ control_revision = 0 })
  local submit = requests[#requests]
  eq(submit.spec.session_id, fork_id)
  eq(submit.spec.params.action.message.authored.text, "Explain this diff.")
  submit.callback({})
  eq(vim.api.nvim_get_current_buf(), replica.buffer)
  eq(vim.api.nvim_buf_is_valid(composer), false)
  eq(type(buffer.find_row(replica.buffer, "Explain this diff.")), "number")
end

T["saved_diff_discussion_loads_messages_only_on_expansion"] = function()
  local replica, questions, workspace = discussion_status()
  local recording = "nvim/lua/forge/tests/fixtures/protocol/standalone-thread-link.json"
  local links = vim.json.decode(table.concat(vim.fn.readfile(recording), "\n"))
  eq(links[1].origin_session_id, nil)
  eq(links[1].origin_name, nil)
  links[1].workspace = workspace
  local discussion_id = links[1].fork_session_id
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  stub(require("forge.client"), "host_is_accepting", function() return true end)
  local requests = dofile("nvim/lua/forge/tests/support/mock_client.lua").record()
  questions.sync(vim.api.nvim_get_current_win())
  eq(#requests, 1)
  eq(requests[1].spec.params, { kind = "status", workspace = workspace, base = "abc" })
  eq(requests[1].spec.session_id, nil)
  requests[1].callback(links)
  eq(requests[2].spec.method, "status.change.list")
  requests[2].callback({})
  local row = assert(buffer.find_row(replica.buffer, "new content")) + 1
  local namespace = vim.api.nvim_get_namespaces().ForgeDraftComments
  local header = vim.api.nvim_buf_get_extmarks(replica.buffer, namespace, { row - 1, 0 }, { row - 1, -1 },
    { details = true })
  assert(vim.iter(header):any(function(mark)
    return vim.iter(mark[4].virt_text or {}):any(function(segment)
      return segment[1]:find("Diff • source.txt:12-14", 1, true) ~= nil
    end)
  end), "restored diff card omitted its saved line range")
  vim.api.nvim_win_set_cursor(0, { row, 0 })
  eq(require("forge.draft_comments").toggle_thread_fold(replica.buffer, vim.api.nvim_get_current_win()), true)
  eq(requests[3].spec.method, "thread.exchange.list")
  eq(requests[3].spec.session_id, discussion_id)
  requests[3].callback({ { exchange_id = "42", prompt = "Saved prompt", prompt_stream_id = "question",
    response = "Saved answer", response_stream_id = "answer" } })
  eq(type(buffer.find_row(replica.buffer, "Saved prompt")), "number")
  local answer = assert(buffer.find_row(replica.buffer, "Saved answer"))
  vim.api.nvim_win_set_cursor(0, { answer, 0 })
  local address
  stub(require("forge.views.harness.saved_navigation"), "open_message", function(value) address = value end)
  eq(require("forge.shared.inline_thread").jump(vim.api.nvim_get_current_win()), true)
  eq(address, { session_id = discussion_id, exchange_id = "42", stream_id = "answer" })
end

T["change_request_from_an_answer_queues_on_the_active_session_and_links_the_saved_exchange"] = function()
  local replica, questions, workspace = discussion_status()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  stub(require("forge.client"), "host_is_accepting", function() return true end)
  local requests = dofile("nvim/lua/forge/tests/support/mock_client.lua").record()
  local window = vim.api.nvim_get_current_win()
  questions.sync(window)
  requests[1].callback({ { fork_session_id = "fork", origin_session_id = "another-session",
    origin_name = "Original conversation", opening_input_id = "opening",
    source_anchor = { kind = "status", path = "source.txt", fingerprint = "raw:new:0" } } })
  requests[2].callback({})
  local row = assert(buffer.find_row(replica.buffer, "new content")) + 1
  vim.api.nvim_win_set_cursor(window, { row, 0 })
  eq(require("forge.draft_comments").toggle_thread_fold(replica.buffer, window), true)
  local exchanges = {
    { exchange_id = "1", prompt = "First question", response = "First answer" },
    { exchange_id = "2", prompt = "Later question", response = "Later answer" },
  }
  requests[3].callback(exchanges)
  vim.api.nvim_win_set_cursor(window, { assert(buffer.find_row(replica.buffer, "First answer")), 0 })
  questions.open(false, "request_changes")
  local composer = vim.api.nvim_get_current_buf()
  eq(vim.bo[composer].filetype, "ForgeDiffQuestionInput")
  vim.cmd("stopinsert")
  local text = "Move this behavior to the resource owner."
  vim.api.nvim_buf_set_lines(composer, 0, -1, false, { text })
  keymap.invoke("<C-s>", { buffer = composer })
  local after = 3
  local function request(method)
    local matched
    wait_until(function()
      for index = after + 1, #requests do
        if requests[index].spec.method == method then
          after, matched = index, requests[index]
          return true
        end
      end
    end, "Status did not request " .. method)
    return matched
  end
  local read = request("thread.exchange.list")
  eq(read.spec.session_id, "fork")
  eq(read.spec.params, { include_handoff = true })
  local opened_context = vim.deepcopy(exchanges)
  opened_context[1].opening_context = "Original file selection\n-removed line\n+new content\n+selected next line"
  opened_context[1].steers = {
    { text = "Clarifying steer", after_response = false },
    { text = "Later steer", after_response = true },
  }
  read.callback(opened_context)
  local input = request("session.active.input.get")
  eq(input.spec, { session_id = "origin", method = "session.active.input.get", params = {} })
  input.callback(nil, "Session is closed", { code = "session_not_active" })
  local resume = request("session.resume")
  eq(resume.spec.session_id, "origin")
  resume.callback({ session = { id = "origin" } })
  request("session.active.input.get").callback({ control_revision = 8, messages = {} })
  local submit = request("session.active.input.apply")
  eq(submit.spec.session_id, "origin")
  eq(vim.iter(requests):any(function(item) return item.spec.method == "session.active.permission.set" end), false)
  eq(submit.spec.params.action.message.intent, "queue")
  eq(submit.spec.params.action.message.authored.text, text)
  local context = submit.spec.params.target.context
  eq(context.thread, { { request = "First question", replies = { "Steer\nClarifying steer", "First answer" } } })
  eq(context.source, { workspace = workspace, base = "abc", path = "source.txt", fingerprint = "raw:new:0",
    discussion_session_id = "fork" })
  eq(context.excerpt, { "Original file selection", "-removed line", "+new content", "+selected next line" })
  submit.callback({ error = vim.NIL })
  eq(vim.api.nvim_get_current_buf(), replica.buffer)
  local change = { session_id = "origin", input_id = submit.spec.params.action.message.id,
    exchange_id = "42", stream_id = "change", prompt = text, source = context.source }
  request("status.change.list").callback({ change })
  vim.api.nvim_win_set_cursor(window, { assert(buffer.find_row(replica.buffer, text)), 0 })
  eq(require("forge.draft_comments").message_at_cursor(window),
    { session_id = "origin", exchange_id = "42", stream_id = "change" })
  eq(require("forge.session").active_session_id(), "origin")
end

-- requires-forge-host
T["diff_discussion_opens_and_reopens_without_a_chat"] = function()
  local original_directory = vim.fn.getcwd()
  MiniTest.finally(function() pcall(vim.fn.chdir, original_directory) end)
  host.start({ config = true })
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local repository = git_repository.create({ files = { ["change.txt"] = { "old content" } } })
  vim.fn.writefile({ "standalone fixture content" }, repository.path .. "/change.txt")
  vim.fn.chdir(repository.path)
  require("forge").setup({ harness = { provider = "mock" }, about_auto_generate = false })
  stub(require("forge.harness.provider_preference"), "load", function() return "mock" end)
  local status = require("forge.status")
  local state = status.open()
  MiniTest.finally(function() pcall(status.close, state) end)
  wait_until(function() return state.ready end, "Status did not open", 4000)
  local buf = state.replica.buffer
  local session = require("forge.session")
  eq(session.active_session_id(), nil)
  vim.api.nvim_win_set_cursor(0, { assert(buffer.find_row(buf, "change.txt")), 0 })
  keymap.feed("<Tab>")
  wait_until(function() return buffer.find_row(buf, "standalone fixture content") end, "Diff did not unfold")
  vim.api.nvim_win_set_cursor(0, { assert(buffer.find_row(buf, "standalone fixture content")), 0 })
  keymap.invoke("A", { buffer = buf })
  local composer = vim.api.nvim_get_current_buf()
  eq(vim.bo[composer].filetype, "ForgeDiffQuestionInput")
  local title = vim.api.nvim_win_get_config(0).title
  assert(type(title) == "table")
  eq(title[2][1], " Read-only ")
  local prompt = "Explain this standalone change."
  vim.api.nvim_buf_set_lines(composer, 0, -1, false, { prompt })
  keymap.invoke("<C-s>", { buffer = composer })
  wait_until(function() return buffer.find_row(buf, "Mock response:") end, "Discussion answer did not arrive")
  local answer = assert(buffer.find_row(buf, "Mock response:"))
  eq(type(buffer.find_row(buf, prompt)), "number")
  local source = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_cursor(0, { answer, 0 })
  local address = assert(require("forge.draft_comments").message_at_cursor(vim.api.nvim_get_current_win()))
  local function at_timeline_answer()
    return vim.api.nvim_get_current_buf() ~= buf
      and vim.api.nvim_get_current_line():find("Mock response:", 1, true) ~= nil
  end
  keymap.invoke("<CR>", { buffer = buf })
  wait_until(at_timeline_answer, "Enter did not jump to the discussion answer")
  local discussion = assert(session.harness_by_id[address.session_id])
  eq(discussion.session.name, "diff@change.txt:1")
  eq(discussion.session.access.write_access, "off")
  eq(session.active_session_id(), nil)
  keymap.invoke(",", { buffer = vim.api.nvim_get_current_buf() })
  eq(vim.api.nvim_get_current_win(), source)
  eq(vim.api.nvim_win_get_cursor(source), { answer, 0 })
  keymap.invoke(".", { buffer = buf })
  wait_until(at_timeline_answer, "Dot did not jump to the discussion answer")
  eq(vim.api.nvim_get_current_buf(), discussion.transcript_buf)
  keymap.invoke(",", { buffer = discussion.transcript_buf })
  eq(vim.api.nvim_get_current_win(), source)
  eq(vim.api.nvim_win_get_cursor(source), { answer, 0 })
  keymap.invoke("C", { buffer = buf })
  local change_composer = vim.api.nvim_get_current_buf()
  eq(vim.bo[change_composer].filetype, "ForgeDiffQuestionInput")
  eq(discussion.session.access.write_access, "off")
  local approval = discussion.session.approval_mode
  local change = "Apply the proposed change."
  vim.api.nvim_buf_set_lines(change_composer, 0, -1, false, { change })
  keymap.invoke("<C-s>", { buffer = change_composer })
  wait_until(function()
    if vim.api.nvim_get_current_win() ~= source or not buffer.find_row(buf, change) then return false end
    local responses = 0
    for _, line in ipairs(vim.api.nvim_buf_get_lines(buf, 0, -1, false)) do
      if line:find("Mock response:", 1, true) then responses = responses + 1 end
    end
    return responses >= 2
  end, "The standalone discussion did not answer the change request")
  eq(discussion.session.access.write_access, "workspace")
  eq(discussion.session.approval_mode, approval)
  vim.api.nvim_win_set_cursor(source, { assert(buffer.find_row(buf, change)), 0 })
  keymap.invoke("A", { buffer = buf })
  local changed_title = vim.api.nvim_win_get_config(0).title
  assert(type(changed_title) == "table")
  eq(changed_title[2][1], " Discussion ")
end

-- requires-forge-host
T["diff_discussion_follows_an_intact_hunk_across_index_sides"] = function()
  local original_directory = vim.fn.getcwd()
  MiniTest.finally(function() pcall(vim.fn.chdir, original_directory) end)
  host.start({ config = true })
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local repository = git_repository.create({ files = { ["change.txt"] = { "old content" } } })
  vim.fn.writefile({ "new fixture content" }, repository.path .. "/change.txt")
  vim.fn.chdir(repository.path)
  require("forge").setup({ harness = { provider = "mock" }, about_auto_generate = false })
  stub(require("forge.harness.provider_preference"), "load", function() return "mock" end)
  require("forge.views.harness").open()
  local harness = require("forge.session").harness
  wait_until(function() return harness.ready and harness.session and harness.presentation.ready end,
    "Mock session did not open", 3000)
  require("forge.views.harness.controller").activate_for_editor(harness)
  local seeded, seed_failure
  require("forge.client").request({ session_id = harness.session.id, method = "session.active.prompt.submit",
    params = { text = "Establish the conversation boundary." } }, function(result, failure)
    seeded, seed_failure = result, failure
  end)
  wait_until(function() return seeded or seed_failure end, "Mock conversation did not reach a forkable boundary")
  assert(seeded, seed_failure)
  wait_until(function()
    return harness.status and harness.status.kind == "idle"
      and buffer.find_row(harness.transcript_buf, "Mock response:")
  end, "Mock conversation did not commit a completed turn")

  local status = require("forge.status")
  local state = status.open()
  MiniTest.finally(function() pcall(status.close, state) end)
  wait_until(function() return state.ready end, "Status did not open")
  local buf = state.replica.buffer
  vim.api.nvim_win_set_cursor(0, { assert(buffer.find_row(buf, "change.txt")), 0 })
  keymap.feed("<Tab>")
  wait_until(function() return buffer.find_row(buf, "new fixture content") end, "Diff did not unfold")
  vim.api.nvim_win_set_cursor(0, { assert(buffer.find_row(buf, "new fixture content")), 0 })
  keymap.invoke("A", { buffer = buf })
  local composer = vim.api.nvim_get_current_buf()
  eq(vim.bo[composer].filetype, "ForgeDiffQuestionInput")
  local prompt = "Explain the changed line."
  vim.api.nvim_buf_set_lines(composer, 0, -1, false, { prompt })
  keymap.invoke("<C-s>", { buffer = composer })
  wait_until(function() return buffer.find_row(buf, prompt) end, "Opening input did not attach")
  eq(vim.api.nvim_get_current_buf(), buf)
  eq(vim.api.nvim_buf_is_valid(composer), false)

  repository.run({ "add", "change.txt" })
  local refreshed
  status.refresh(state, function() refreshed = true end)
  wait_until(function() return refreshed end, "Status did not refresh after staging")
  if not buffer.find_row(buf, "new fixture content") then
    vim.api.nvim_win_set_cursor(0, { assert(buffer.find_row(buf, "change.txt")), 0 })
    keymap.feed("<Tab>")
  end
  wait_until(function() return buffer.find_row(buf, "new fixture content") end, "Staged diff did not unfold")
  wait_until(function() return buffer.find_row(buf, prompt) end, "Discussion did not follow the staged hunk")
  eq(require("forge.session").active_session_id(), harness.session.id)

  local client = require("forge.client")
  local function request(method, params, fork)
    local result, failure, done
    client.request({ method = method, session_id = fork, params = params }, function(value, error_message)
      result, failure, done = value, error_message, true
    end)
    wait_until(function() return done end, method .. " did not settle")
    assert(not failure, failure)
    return result
  end
  local inventory = state.replica.inventory
  local link = assert(request("thread.list", {
    kind = "status", workspace = inventory.context.workspace, base = inventory.head.object,
  })[1])
  eq(link.source_anchor.line_range, { 1, 1 })
  wait_until(function() return buffer.find_row(buf, "Mock response:") end, "Opening answer did not arrive")
  local source_window = vim.api.nvim_get_current_win()
  local function jump(key, message)
    vim.api.nvim_set_current_win(source_window)
    vim.api.nvim_win_set_cursor(source_window, { assert(buffer.find_row(buf, message)), 0 })
    keymap.invoke(key, { buffer = buf })
    wait_until(function()
      return vim.api.nvim_get_current_win() ~= source_window and vim.api.nvim_get_current_line():find(message, 1, true)
    end, "Jump did not reach the addressed message")
  end
  jump("<CR>", prompt)
  local timeline_window = vim.api.nvim_get_current_win()
  local timeline_buffer = vim.api.nvim_get_current_buf()
  local tabs = vim.api.nvim_list_tabpages()
  local timeline = assert(require("forge.session").harness_by_id[link.fork_session_id],
    "Opening the discussion did not resume its session")
  eq(timeline.transcript_win, timeline_window)
  eq(vim.api.nvim_win_is_valid(timeline.composer_win), true)
  eq(vim.bo[timeline.composer_buf].modifiable, true)
  eq(assert(timeline.session).access.write_access, "off")
  eq(require("forge.session").active_session_id(), harness.session.id)
  vim.api.nvim_set_current_win(source_window)

  request("session.active.provider.mock_response", { operation = "script", script = { steps = {
    { kind = "message", content = { reasoning = "summary" }, text = "Checking the staged line." },
    { kind = "barrier", id = "checking-line" },
    { kind = "message", content = { reasoning = "summary" }, text = "Verifying the anchor." },
    { kind = "barrier", id = "verifying-anchor" },
    { kind = "message", content = "response", text = "The intact hunk kept its anchor." },
  }, terminal = "completed" } }, link.fork_session_id)
  local answer = assert(buffer.find_row(buf, "Mock response:"))
  local first = assert(buffer.line(buf, answer):find("Mock response", 1, true))
  vim.api.nvim_win_set_cursor(0, { answer, first - 1 })
  keymap.feed("v12l")
  keymap.invoke("A", { buffer = buf, mode = "x" })
  local follow_up = vim.api.nvim_get_current_buf()
  eq(buffer.lines(follow_up), { "> Mock response", "", "" })
  eq(vim.api.nvim_win_get_cursor(0), { 3, 0 })
  vim.api.nvim_buf_set_lines(follow_up, 2, -1, false, { "What happened after staging?" })
  keymap.invoke("<C-s>", { buffer = follow_up })
  wait_until(function() return buffer.find_row(buf, "Checking the staged line.") end, "Initial live status did not reach the card")
  eq(vim.api.nvim_buf_is_valid(follow_up), false)
  local function release(id)
    request("session.active.provider.mock_response", { operation = "release", id = id }, link.fork_session_id)
  end
  release("checking-line")
  wait_until(function() return buffer.find_row(buf, "Verifying the anchor.") end, "Updated live status did not reach the card")
  eq(buffer.find_row(buf, "Checking the staged line."), nil)
  release("verifying-anchor")
  wait_until(function() return buffer.find_row(buf, "The intact hunk kept its anchor.") end, "Answer did not replace live status")
  eq(buffer.find_row(buf, "Verifying the anchor."), nil)

  jump("<CR>", "The intact hunk kept its anchor.")
  eq(vim.api.nvim_get_current_win(), timeline_window)
  eq(vim.api.nvim_get_current_buf(), timeline_buffer)
  jump(".", prompt)
  eq(vim.api.nvim_get_current_win(), timeline_window)
  eq(vim.api.nvim_list_tabpages(), tabs)

  vim.cmd("tabclose")
  local request_from_host = client.request
  local lease_conflict = true
  stub(client, "request", function(spec, callback, progress)
    if lease_conflict and spec.method == "session.resume" and spec.session_id == link.fork_session_id then
      lease_conflict = false
      vim.schedule(function()
        callback(nil, "lease conflict", { code = "session_lease_conflict", data = { session_id = link.fork_session_id } })
      end)
      return
    end
    return request_from_host(spec, callback, progress)
  end)
  jump(".", prompt)
  local saved_tab = vim.api.nvim_get_current_tabpage()
  local saved_transcript = require("forge.views.harness.saved_transcript")
  eq(assert(saved_transcript.in_tab(saved_tab)).session.id, link.fork_session_id)
  jump(".", "The intact hunk kept its anchor.")
  eq(vim.api.nvim_get_current_tabpage(), saved_tab)
  eq(saved_transcript.in_tab(saved_tab), nil)
  timeline = require("forge.session").harness_by_id[link.fork_session_id]
  eq(vim.api.nvim_win_is_valid(timeline.composer_win), true)
end

T["merge_about_and_commit_editor_use_git_message"] = function()
  local ai = require("forge.integrations.ai_commit")
  local context = require("forge.views.status.status_context")
  local renderer = require("forge.status_render")
  local fixture = dofile("nvim/lua/forge/tests/support/status_fixture.lua")
  local workspace = temp.directory("merge-message")
  local subject = "Merge branch 'main' into topic"
  local info = { workspace = workspace, merge = { subject = subject }, issues = {}, recent = {} }
  local replica = renderer.open("merge-message", {})
  MiniTest.finally(function() pcall(renderer.close, replica) end)
  assert(renderer.apply_snapshot(replica, fixture.snapshot(replica.document, { context = info })).kind == "Applied")
  assert(buffer.find_row(replica.buffer, subject), "first frame omitted Git's merge subject")
  local calls = 0
  ai.ensure = function() calls = calls + 1 end
  require("forge.integrations.gh").current_pr_async = function() end
  local owner = context.attach({ document_id = replica.document, workspace = workspace, get_info = function() return info end,
    is_alive = function() return true end, capture_input = function() end, is_input_current = function() return true end,
    get_about_source = function() assert(not info.merge, "scanned merge inventory for About") return { file = {} } end,
    present = function(value) renderer.present_context(replica, value) end })
  MiniTest.finally(function() owner.close() end)
  owner.refresh()
  owner.refocus()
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

-- requires-forge-host
T["linked_merge_shows_the_git_draft_and_preserves_the_hook_message"] = function()
  local root = vim.fn.getcwd()
  vim.opt.runtimepath:prepend(root .. "/nvim")
  local started = host.start({ config = true })
  local repository = git_repository.create({ files = { ["base.txt"] = { "base" } } })
  local linked = temp.directory("linked-merge")
  repository.run({ "worktree", "add", "-b", "topic", linked })
  vim.fn.writefile({ "incoming" }, repository.path .. "/incoming.txt")
  repository.run({ "add", "incoming.txt" })
  repository.run({ "commit", "-m", "incoming" })
  git_repository.run(linked, { "merge", "--no-ff", "--no-commit", "main" })
  local hook = repository.path .. "/.git/hooks/prepare-commit-msg"
  vim.fn.writefile({ "#!/bin/sh", [[printf '\nHook-authored message\n\nBody from the hook.\n' > "$1"]] }, hook)
  assert(vim.uv.fs_chmod(hook, 493))
  MiniTest.finally(function() vim.fn.chdir(root) end)
  vim.fn.chdir(linked)
  require("forge").setup({ harness = { provider = "mock" }, about_auto_generate = true, pr_lookup_mode = "mock-delay" })
  local ai = require("forge.integrations.ai_commit")
  local requests = 0
  ai.ensure = function() requests = requests + 1 end
  local diagnostics = notify.capture({ min_level = vim.log.levels.ERROR })
  await_status_host(started.client)
  local status = require("forge.status")
  local state = status.open()
  MiniTest.finally(function()
    if vim.b.forge_commit_buffer then pcall(keymap.invoke, "<C-q>") end
    pcall(status.close, state)
  end)
  wait_until(function() return state.ready and state.context.about end, "merge context did not open", { errors = diagnostics })
  local subject = state.replica.inventory.context.merge.subject
  assert(subject:match("^Merge") and buffer.find_row(state.replica.buffer, subject))
  keymap.invoke("cc")
  assert(vim.b.forge_commit_buffer, "merge draft waited for Git")
  assert(not vim.b.ai_commit_generated and not vim.b.forge_ai_commit_populate_started)
  local lines = buffer.lines(vim.api.nvim_get_current_buf())
  local prepared = vim.fn.readfile(state.replica.inventory.context.merge.message_path)
  MiniTest.expect.equality(vim.list_slice(lines, 1, #prepared), prepared)
  MiniTest.expect.equality(vim.tbl_contains(lines, "#\tnew file:   incoming.txt"), true)
  keymap.invoke("<C-c><C-c>")
  wait_until(function() return vim.trim(git_repository.run(linked, { "log", "-1", "--format=%s" })) == "Hook-authored message" end,
    "submitted merge did not run prepare-commit-msg", { errors = diagnostics, timeout_ms = 4000 })
  MiniTest.expect.equality(requests, 0)
end

T["commit"] = function()
  dofile("nvim/lua/forge/tests/support/provider_catalog.lua").install()
  local commit = require("forge.integrations.commit")
  local ai_commit = require("forge.integrations.ai_commit")
  local git_write = require("forge.git.write")
  local perf = require("forge.infra.perf")
  local event_list = {}
  perf.event = function(scope, event, payload)
    if event:match("^commit%.") then event_list[#event_list + 1] = { event = event, payload = vim.deepcopy(payload) } end
  end

  local background_settings = require("forge.integrations.commit_settings")
  background_settings.request = function(_, _, callback)
    callback({ settings = { provider = "fixture_alpha", models = {
      fixture_alpha = { model = "fixture-model", thinking = "low" },
      fixture_beta = { model = "fixture-model", thinking = "low" },
    }, auto_compaction = { enabled = true, threshold_tokens = 128000 } } })
  end
  MiniTest.finally(function()
    if commit._active then commit._active.aborted = true end
  end)

  local request_list, receipt_list = {}, {}
  ai_commit.reset_provider()
  ai_commit.set_provider({ request_async = function(params, callback)
    request_list[#request_list + 1] = { params = params, callback = callback }
  end })

  local repository = git_repository.create({ files = { ["tracked.txt"] = { "before" } } })
  vim.fn.writefile({ "after" }, repository.path .. "/tracked.txt")
  repository.run({ "add", "tracked.txt" })
  vim.fn.writefile({ "#!/bin/sh", "echo forge-pre-commit-stdout", "echo forge-pre-commit-stderr >&2" }, repository.path .. "/.git/hooks/pre-commit")
  assert(vim.uv.fs_chmod(repository.path .. "/.git/hooks/pre-commit", 493), "pre-commit hook could not become executable")

  ai_commit.ensure(repository.path, { ref = "HEAD" })
  assert(request_list[1].params.operation == "generate" and request_list[1].params.comparison == "status",
    "cold Status draft did not generate directly")

  git_write.execute = function(workspace, action, callback, progress)
    assert(workspace == repository.path, "commit host used the wrong repository")
    assert(action.kind == "commit_editor", "commit host bypassed scripted-editor admission")
    assert(type(action.command) == "string" and action.command ~= "", "commit host omitted GIT_EDITOR")
    assert(type(action.nvim_server) == "string" and action.nvim_server ~= "", "commit host omitted parent RPC address")
    local command = { "git", "-C", workspace, "commit" }
    if action.amend then vim.list_extend(command, { "--amend", "--only" }) end
    vim.system(command, {
      text = true,
      timeout = 30000,
      stderr = function(error, data)
        if error then receipt_list[#receipt_list + 1] = { stream = "stderr", text = tostring(error) } end
        if data then receipt_list[#receipt_list + 1] = { stream = "stderr", text = data } end
      end,
      env = { GIT_EDITOR = action.command, NVIM = action.nvim_server },
    }, function(result)
      vim.schedule(function()
        if result.stdout ~= "" then receipt_list[#receipt_list + 1] = { stream = "stdout", text = result.stdout } progress(result.stdout, "stdout") end
        if result.stderr and result.stderr ~= "" then receipt_list[#receipt_list + 1] = { stream = "stderr", text = result.stderr } progress(result.stderr, "stderr") end
        callback({ ok = result.code == 0, code = result.code, output = (result.stdout or "") .. (result.stderr or "") })
      end)
    end)
    return function() end
  end

  local window = vim.api.nvim_get_current_win()
  commit.commit({ win = window, workspace = repository.path })
  wait_until(function()
    return commit._active and vim.b[vim.api.nvim_win_get_buf(window)].forge_commit_buffer
  end, "real GIT_EDITOR did not open", { timeout_ms = 4000 })
  assert(#request_list == 1, "commit editor requested validation or duplicated generation")

  local editor = vim.api.nvim_win_get_buf(window)
  assert(vim.b[editor].forge_commit_buffer, "scripted editor callback did not open the real COMMIT_EDITMSG buffer")
  buffer.set(editor, { "user authored commit" })
  request_list[1].callback({ state = "ready", fingerprint = "same-content", message = "generated commit" })
  assert(buffer.line(editor, 1) == "user authored commit",
    "delayed staged generation overwrote commit editor text")
  keymap.invoke("<C-c><C-c>")

  wait_until(function() return commit._active == nil end, "real git commit did not settle", { timeout_ms = 4000,
    context = function()
      return vim.inspect({ receipts = receipt_list, console = commit._active and buffer.lines(commit._active.console) or {} })
    end })
  assert(repository.run({ "log", "-1", "--format=%B" }):find("user authored commit", 1, true) ~= nil,
    "real git commit did not receive scripted-editor text")
  local receipt = table.concat(vim.tbl_map(function(item) return item.text end, receipt_list), "\n")
  assert(receipt:find("forge%-pre%-commit%-stdout") and receipt:find("forge%-pre%-commit%-stderr"),
    "pre-commit stdout/stderr did not reach the commit receipt path: " .. receipt)

  local original_tree = vim.trim(repository.run({ "rev-parse", "HEAD^{tree}" }))
  vim.fn.writefile({ "staged but not amended" }, repository.path .. "/tracked.txt")
  repository.run({ "add", "tracked.txt" })
  commit.commit({ win = window, workspace = repository.path, amend = true })
  wait_until(function()
    return commit._active and vim.b[vim.api.nvim_win_get_buf(window)].forge_commit_buffer
  end, "amend GIT_EDITOR did not open", { timeout_ms = 4000 })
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
  keymap.invoke("<C-c><C-c>")
  wait_until(function() return commit._active == nil end, "real git amend did not settle", { timeout_ms = 4000 })
  assert(vim.trim(repository.run({ "log", "-1", "--format=%s" })) == "updated commit message",
    "amend did not replace the latest message")
  assert(vim.trim(repository.run({ "rev-parse", "HEAD^{tree}" })) == original_tree,
    "amend changed the committed tree")
  assert(repository.run({ "diff", "--cached", "--name-only" }):find("tracked.txt", 1, true) ~= nil,
    "amend consumed staged changes")

  local expected = { "commit.started", "commit.root.resolved", "commit.write.dispatch", "commit.editor.requested",
    "commit.editor.opened", "commit.editor.submit", "commit.editor.write", "commit.editor.signal", "commit.finished",
    "commit.cleanup", "commit.preview.restored" }
  assert(#event_list == #expected * 2, "commit timing event count differs: " .. vim.inspect(event_list))
  for index, event in ipairs(event_list) do
    local position = (index - 1) % #expected + 1
    assert(event.event == expected[position], "commit timing order differs: " .. event.event)
    local start = event_list[index - position + 1].payload
    assert(event.payload.request_id == start.request_id, "commit timing lost correlation")
    assert(event.payload.elapsed_ms >= 0, "commit timing missing elapsed time")
    if event.event == "commit.finished" then
      assert(type(event.payload.ms) == "number" and event.payload.ms <= event.payload.elapsed_ms,
        "post-submit timing includes pre-submit time")
    end
  end
  assert(event_list[1].payload.request_id ~= event_list[#expected + 1].payload.request_id,
    "amend reused the prior commit trace")
end

-- requires-forge-host
T["commit_large_output"] = function()
  dofile("nvim/lua/forge/tests/support/provider_catalog.lua").install()
  local commit = require("forge.integrations.commit")
  local ai_commit = require("forge.integrations.ai_commit")
  local git_write = require("forge.git.write")

  local original_execute = git_write.execute
  local background_settings = require("forge.integrations.commit_settings")
  background_settings.request = function(_, _, callback)
    callback({ settings = { provider = "fixture_alpha", models = {
      fixture_alpha = { model = "fixture-model", thinking = "low" },
      fixture_beta = { model = "fixture-model", thinking = "low" },
    }, auto_compaction = { enabled = true, threshold_tokens = 128000 } } })
  end
  MiniTest.finally(function()
    if commit._active then commit._active.aborted = true end
  end)

  local request_list, receipt_list = {}, {}
  ai_commit.reset_provider()
  ai_commit.set_provider({ request_async = function(params, callback)
    request_list[#request_list + 1] = { params = params, callback = callback }
  end })

  local repository = git_repository.create({ files = { ["tracked.txt"] = { "before" } } })
  vim.fn.writefile({ "after" }, repository.path .. "/tracked.txt")
  repository.run({ "add", "tracked.txt" })
  vim.fn.writefile({ string.rep("hook output ", 9000) }, repository.path .. "/.git/forge-hook-output")
  vim.fn.writefile({ "#!/bin/sh", "cat .git/forge-hook-output >&2" }, repository.path .. "/.git/hooks/pre-commit")
  assert(vim.uv.fs_chmod(repository.path .. "/.git/hooks/pre-commit", 493), "pre-commit hook could not become executable")

  ai_commit.ensure(repository.path, { ref = "HEAD" })
  assert(request_list[1].params.operation == "generate" and request_list[1].params.comparison == "status",
    "cold Status draft did not generate directly")

  local outcome
  git_write.execute = function(workspace, action, callback, progress)
    return original_execute(workspace, action, function(result)
      outcome = result
      callback(result)
    end, function(text, stream)
      receipt_list[#receipt_list + 1] = { stream = stream, text = text }
      progress(text, stream)
    end)
  end

  local window = vim.api.nvim_get_current_win()
  commit.commit({ win = window, workspace = repository.path })
  wait_until(function()
    return commit._active and vim.b[vim.api.nvim_win_get_buf(window)].forge_commit_buffer
  end, "real GIT_EDITOR did not open", { timeout_ms = 4000, context = function()
    return vim.inspect(outcome) .. "\n" .. buffer.text(vim.api.nvim_win_get_buf(window)):sub(-2000)
  end })
  assert(#request_list == 1, "commit editor requested validation or duplicated generation")

  local editor = vim.api.nvim_win_get_buf(window)
  assert(vim.b[editor].forge_commit_buffer, "scripted editor callback did not open the real COMMIT_EDITMSG buffer")
  local message = "test: " .. string.rep("large summary ", 9000)
  buffer.set(editor, { message })
  request_list[1].callback({ state = "ready", fingerprint = "same-content", message = "generated commit" })
  assert(buffer.line(editor, 1) == message,
    "delayed staged generation overwrote commit editor text")
  keymap.invoke("<C-c><C-c>")

  wait_until(function() return commit._active == nil end, "real git commit did not settle", { timeout_ms = 4000 })
  assert(outcome and outcome.ok, "native commit reported failure")
  assert(vim.trim(repository.run({ "log", "-1", "--format=%s" })) == vim.trim(message), "Git did not commit editor text")
  assert(vim.trim(repository.run({ "rev-list", "--count", "HEAD" })) == "2", "commit was lost or duplicated")
  for _, stream in ipairs({ "stdout", "stderr" }) do
    local chunks = {}
    for _, receipt in ipairs(receipt_list) do
      if receipt.stream == stream then chunks[#chunks + 1] = receipt.text end
    end
    local output = table.concat(chunks)
    assert(#output <= 65536, stream .. " exceeded Lua progress budget")
    assert(output:find("Command output truncated", 1, true), stream .. " omitted truncation notice")
  end
  vim.fn.writefile({ "next change" }, repository.path .. "/tracked.txt")
  repository.run({ "add", "tracked.txt" })
  vim.fn.writefile({ "#!/bin/sh", "cat .git/forge-hook-output >&2", "echo fixture-hook-rejected >&2", "exit 7" },
    repository.path .. "/.git/hooks/pre-commit")
  outcome = nil
  commit.commit({ win = window, workspace = repository.path })
  wait_until(function() return outcome ~= nil end, "failing hook did not settle", { timeout_ms = 4000 })
  assert(not outcome.ok and outcome.code ~= 0, "noisy failing hook reported success")
  assert(outcome.output:find("fixture-hook-rejected", 1, true), "failure lost final hook diagnostic: " .. outcome.output:sub(-1000))
  assert(vim.trim(repository.run({ "rev-list", "--count", "HEAD" })) == "2", "failing hook created a commit")
  local console = buffer.text(vim.api.nvim_win_get_buf(window))
  assert(console:find("fixture-hook-rejected", 1, true), "commit console omitted hook rejection")
end

-- Opens a real `git commit --amend` editor in a headless parent Neovim, ends the parent by
-- `shutdown`, and checks that Git exits promptly without changing HEAD, the index, or its lock.
local function assert_commit_parent_exit(shutdown)
  local config_root = vim.fn.getcwd() .. "/nvim"
  local parent_process, git_process, parent_channel

  MiniTest.finally(function()
    if parent_process then pcall(function() parent_process:kill(9) parent_process:wait(2000) end) end
    if git_process then pcall(function() git_process:kill(9) git_process:wait(2000) end) end
    if parent_channel then pcall(vim.fn.chanclose, parent_channel) end
  end)
  local repository = git_repository.create({ files = { ["tracked.txt"] = { "committed" } }, message = "original" })
  local original_head = repository.run({ "rev-parse", "HEAD" })
  vim.fn.writefile({ "staged" }, repository.path .. "/tracked.txt")
  repository.run({ "add", "tracked.txt" })
  local original_index = repository.run({ "write-tree" })

  local server = vim.fn.has("win32") == 1
    and ("\\\\.\\pipe\\forge-commit-parent-%d-%s"):format(vim.fn.getpid(), shutdown)
    or vim.fn.tempname()
  local setup = ([[
    require("forge.git.write").execute = function(_, action)
      vim.g.commit_parent_test_action = action
      return function() end
    end
    require("forge.integrations.commit").commit({
      win = vim.api.nvim_get_current_win(), workspace = %q, amend = true,
    })
  ]]):format(repository.path)
  parent_process = vim.system({ vim.v.progpath, "--headless", "--clean", "--noplugin",
    "--listen", server, "-c", "set runtimepath^=" .. vim.fn.fnameescape(config_root),
    "-c", "lua " .. setup }, { text = true, stdout = true, stderr = true })
  parent_channel = nil
  wait_until(function()
    local connected, channel = pcall(vim.fn.sockconnect, "pipe", server, { rpc = true })
    if connected and channel ~= 0 then parent_channel = channel return true end
    return false
  end, "parent editor server did not start", { timeout_ms = 4000 })
  local action
  wait_until(function()
    action = vim.rpcrequest(parent_channel, "nvim_exec_lua", "return vim.g.commit_parent_test_action", {})
    return type(action) == "table"
  end, "parent did not prepare commit editor", { timeout_ms = 4000 })

  local result
  git_process = vim.system({ "git", "-C", repository.path, "commit", "--amend", "--only" }, {
    text = true, stdout = true, stderr = true, timeout = 15000,
    env = { GIT_EDITOR = action.command, NVIM = action.nvim_server },
  }, function(outcome) result = outcome end)
  wait_until(function()
    return vim.rpcrequest(parent_channel, "nvim_exec_lua",
      "return vim.b.forge_commit_buffer == true", {})
  end, "commit editor did not open", { timeout_ms = 4000 })
  assert(vim.uv.fs_stat(repository.path .. "/.git/index.lock"), "amend did not hold index lock")

  local started = vim.uv.hrtime()
  if shutdown == "terminate" then
    parent_process:kill(9)
  elseif shutdown == "quit" then
    vim.rpcnotify(parent_channel, "nvim_command", "qa!")
  else
    vim.rpcrequest(parent_channel, "nvim_exec_lua",
      "vim.fn.maparg('<C-q>', 'n', false, true).callback()", {})
  end
  wait_until(function() return result ~= nil end, shutdown .. " left Git waiting", { timeout_ms = 4000 })
  assert(result.code ~= 0 and result.code ~= 124, shutdown .. " did not abort Git promptly")
  assert(not vim.uv.fs_stat(repository.path .. "/.git/index.lock"), shutdown .. " retained index.lock")
  assert(repository.run({ "rev-parse", "HEAD" }) == original_head, shutdown .. " changed HEAD")
  assert(repository.run({ "write-tree" }) == original_index, shutdown .. " changed staged content")
  MiniTest.add_note(("commit parent %s released Git and lock in %.0f ms"):format(shutdown,
    (vim.uv.hrtime() - started) / 1e6))
  if shutdown == "abort" then vim.rpcnotify(parent_channel, "nvim_command", "qa!") end
  parent_process:wait(2000)
  pcall(vim.fn.chanclose, parent_channel)
  parent_process, git_process, parent_channel = nil, nil, nil
end

T["commit_parent_exit_quit"] = function() assert_commit_parent_exit("quit") end
T["commit_parent_exit_terminate"] = function() assert_commit_parent_exit("terminate") end
T["commit_parent_exit_abort"] = function() assert_commit_parent_exit("abort") end

-- requires-forge-host
T["commit_scope"] = function()
  host.start({ schedule_ensure = false })
  local client = require("forge.client")
  local generator = require("forge.integrations.ai_commit")
  local requests = 0
  local generation_request = client.generation_request
  client.generation_request = function(...)
    requests = requests + 1
    return generation_request(...)
  end
  local repository = git_repository.create({ files = {
    ["tracked.txt"] = { "scope-before" }, [".gitignore"] = { "ignored.txt" },
  } })
  local fixture = repository.path
  local function generate()
    generator.ensure(fixture, { force = true })
    wait_until(function() return generator.state(fixture, "HEAD").state ~= "generating" end, "About did not settle",
      { timeout_ms = 4000 })
    local state = generator.state(fixture, "HEAD")
    assert(state.state == "ready", vim.inspect(state))
    return state.message
  end
  vim.fn.writefile({ "scope-staged" }, fixture .. "/tracked.txt")
  repository.run({ "add", "tracked.txt" })
  vim.fn.writefile({ "scope-unstaged" }, fixture .. "/tracked.txt")
  vim.fn.writefile({ "scope-untracked" }, fixture .. "/untracked.txt")
  vim.fn.writefile({ "scope-ignored" }, fixture .. "/ignored.txt")
  require("forge.infra.config").setup({ harness = { provider = "mock" }, background_provider = "mock",
    background_generation = { mock = { model = "mock-model", reasoning_effort = "low",
      auto_compaction = { enabled = false, threshold_tokens = 128000 } } } })
  local about = generate()
  assert(about:find("+ scope-staged", 1, true), about)
  assert(not about:find("scope-unstaged", 1, true) and not about:find("scope-untracked", 1, true)
    and not about:find("scope-ignored", 1, true), about)
  local draft_buffer = buffer.scratch()
  generator.populate_commit_buffer_when_ready(draft_buffer, fixture)
  assert(requests == 1, "commit editor regenerated instead of reusing About")
  assert(vim.trim(buffer.text(draft_buffer)) == vim.trim(about))
  generator.populate_commit_buffer_when_ready(draft_buffer, fixture, true)
  wait_until(function() return generator.state(fixture, "staged").state ~= "generating" end, "Ctrl-A did not settle",
    { timeout_ms = 4000 })
  local staged = generator.state(fixture, "staged")
  assert(staged.state == "ready" and staged.message:find("+ scope-staged", 1, true), vim.inspect(staged))
  assert(not staged.message:find("scope-unstaged", 1, true) and not staged.message:find("scope-untracked", 1, true))
  repository.run({ "reset", "--quiet" })
  about = generate()
  assert(about:find("+ scope-unstaged", 1, true) and about:find("+ scope-untracked", 1, true), about)
  assert(not about:find("scope-ignored", 1, true) and not about:find("scope-staged", 1, true), about)
  local previous = buffer.lines(draft_buffer)
  generator.populate_commit_buffer_when_ready(draft_buffer, fixture, true)
  wait_until(function() return generator.state(fixture, "staged").state ~= "generating" end,
    "empty staged request did not settle", { timeout_ms = 4000 })
  assert(generator.state(fixture, "staged").state == "none", "Ctrl-A fell back to unstaged changes")
  assert(vim.deep_equal(previous, buffer.lines(draft_buffer)), "empty staged request changed the draft")
  vim.api.nvim_buf_delete(draft_buffer, { force = true })
  assert(host.stop(), "scope test host was not collected")
end

-- requires-forge-host
T["commit_status_reuse"] = function()
  local root = vim.fn.getcwd()
  local status_closed = false
  MiniTest.finally(function()
    if not status_closed and _G.forge_reuse then pcall(require("forge.status").close, forge_reuse.state) end
    pcall(host.stop)
    vim.fn.chdir(root)
    if _G.forge_reuse then pcall(vim.fn.delete, forge_reuse.fixture, "rf") end
  end)
  dofile(root .. "/nvim/lua/forge/tests/fixtures/commit_reuse_manual.lua")
  local client = require("forge.client")
  local ai_commit = require("forge.integrations.ai_commit")
  local commit = require("forge.integrations.commit")
  local state = forge_reuse.state
  local function request(params, callback)
    forge_reuse.model_calls = forge_reuse.model_calls + 1
    vim.schedule(function()
      callback({ state = "ready", message = params.comparison == "staged"
        and "refactor: describe staged fixture" or forge_reuse.message })
    end)
  end
  local held = {}
  local generation_calls = 0
  local comparison_calls = 0
  local hold_regeneration = false
  ai_commit._provider.request_async = function(params, callback)
    if params.operation == "generate" then generation_calls = generation_calls + 1 end
    if params.operation == "fingerprint" then comparison_calls = comparison_calls + 1 end
    request(params, function(result, failure)
      if hold_regeneration and params.comparison == "staged" then
        held[#held + 1] = function() callback(result, failure) end
      else callback(result, failure) end
    end)
  end
  wait_until(function()
    return state.replica.status == "Applied" and forge_reuse.model_calls == 1
      and not state.request_active and next(client._client.pending) == nil
  end, "Status About did not finish", { timeout_ms = 4000 })
  local rendered = buffer.text(state.replica.buffer)
  assert(rendered:find("About:  " .. forge_reuse.message, 1, true), "Status did not display generated About")
  assert(generation_calls == 1, "initial Status generated more than once")
  assert(comparison_calls == 0, "cold About requested an unnecessary comparison")
  local selected
  for _, file in ipairs(state.replica.inventory.file) do
    if file.path == "tracked.txt" then selected = file end
  end
  assert(selected, "fixture tracked file missing")
  local _, row = state.replica.sequence:position(string.format("file:%.0f", selected.id))
  vim.api.nvim_win_set_cursor(0, { row + 1, 0 })
  keymap.feed("S")
  wait_until(function()
    if state.request_active or next(client._client.pending) ~= nil then return false end
    local staged, remaining = false, false
    for _, file in ipairs(state.replica.inventory.file) do
      staged = staged or (file.path == "tracked.txt" and file.section == "staged")
      remaining = remaining or file.section == "unstaged"
    end
    return staged and remaining and #(state.replica.inventory.pending or {}) == 0
  end, "partial staging did not settle with unstaged changes remaining", { timeout_ms = 4000 })
  assert(generation_calls == 1, "staging generated another About message")
  hold_regeneration = true
  keymap.feed("cc")
  assert(vim.b.forge_commit_buffer and vim.api.nvim_buf_get_name(0):match("COMMIT_EDITMSG$"), "cc did not open the local draft")
  assert(buffer.line(0, 1) == forge_reuse.message, "first editor presentation omitted cached About")
  local draft = buffer.lines(vim.api.nvim_get_current_buf())
  local footer = vim.list_slice(draft, 3)
  MiniTest.expect.equality(vim.tbl_filter(function(line)
    return not line:find("-name.txt", 1, true)
  end, footer), {
    "# Changes to be committed:",
    "#\tmodified:   tracked.txt",
    "#",
    "# Changes not staged for commit:",
    "#\tdeleted:    deleted.txt",
    "#\tuntracked:  untracked.txt",
  })
  assert(generation_calls == 1 and comparison_calls == 0 and #held == 0, "opening editor performed generation or validation")
  assert(vim.wo.winbar:find("<C-a>", 1, true) and vim.wo.winbar:find("regenerate staged", 1, true), "regeneration help is missing")
  for _, mode in ipairs({ "n", "i" }) do
    assert(type(keymap.get("<C-a>", { mode = mode }).callback) == "function", "Ctrl-A is missing in " .. mode)
  end
  keymap.feed("<C-a>")
  wait_until(function() return #held == 1 end, "Ctrl-A did not generate staged context", { timeout_ms = 4000 })
  assert(generation_calls == 2 and comparison_calls == 0, "Ctrl-A did not issue exactly one generation")
  assert(buffer.line(0, 1):find("Generating with ", 1, true), "regeneration omitted progress")
  held[1]()
  assert(buffer.line(0, 1) == "refactor: describe staged fixture", "Ctrl-A did not replace the message")
  MiniTest.expect.equality(vim.list_slice(buffer.lines(vim.api.nvim_get_current_buf()), 3), footer)
  keymap.invoke("q")
  assert(vim.api.nvim_get_current_buf() == state.replica.buffer, "abort did not restore Status")
  require("forge.status").close(state)
  status_closed = true
  assert(host.stop(), "fixture host did not stop")
end

-- requires-forge-host
T["commit_accept_preserves_status_tab"] = function()
  local root = vim.fn.getcwd()
  vim.opt.runtimepath:prepend(root .. "/nvim")
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  host.start({ config = true })
  local repository = git_repository.create({ files = { ["tracked.txt"] = { "before" } } })
  vim.fn.writefile({ "after" }, repository.path .. "/tracked.txt")
  repository.run({ "add", "tracked.txt" })
  vim.fn.chdir(repository.path)
  require("forge").setup({ about_auto_generate = false, harness = { provider = "mock" } })
  local commit = require("forge.integrations.commit")
  stub(require("forge.integrations.ai_commit"), "populate_commit_buffer_when_ready", function(message_buffer)
    vim.api.nvim_buf_set_lines(message_buffer, 0, 1, false, { "test: preserve the Status tab" })
  end)
  local github = require("forge.integrations.gh")
  stub(github, "prs_for_branch_async", function(_, _, _, callback) callback({ ok = true, prs = {} }) end)
  stub(github, "current_pr_async", function(_, callback) callback({ ok = true }) end)
  local open_errors = notify.capture({ min_level = vim.log.levels.ERROR })
  await_status_host(require("forge.client"))
  local state = require("forge.views.commands").open()
  MiniTest.finally(function()
    if commit._active then pcall(keymap.invoke, "<C-q>") end
    pcall(require("forge.status").close, state)
    pcall(host.stop)
    vim.fn.chdir(root)
  end)
  wait_until(function() return state.ready end, "Status did not open", { errors = open_errors })
  local status_window = vim.api.nvim_get_current_win()
  local status_tab = vim.api.nvim_get_current_tabpage()
  vim.fn.writefile({ "#!/bin/sh", "touch .git/commit-started",
    "while test ! -f .git/commit-release", "do sleep 0.05", "done" }, repository.path .. "/.git/hooks/pre-commit")
  assert(vim.uv.fs_chmod(repository.path .. "/.git/hooks/pre-commit", 493))
  MiniTest.finally(function() pcall(vim.fn.writefile, {}, repository.path .. "/.git/commit-release") end)
  vim.fn.writefile({ "next commit" }, repository.path .. "/next.txt")
  local refreshed
  require("forge.status").refresh(state, function(success) refreshed = success end)
  wait_until(function() return refreshed and buffer.find_row(state.replica.buffer, "next.txt") end, "missing next file")
  local client = require("forge.client")
  local request = client.request
  local submitted
  stub(client, "request", function(spec, ...)
    if spec.method == "repository.status.document" and spec.params.operation == "commit" then
      submitted = spec.params.message
    end
    return request(spec, ...)
  end)
  keymap.invoke("cc")
  assert(vim.b.forge_commit_buffer, "cc waited for Git instead of opening the draft")
  assert(not vim.uv.fs_stat(repository.path .. "/.git/commit-started"))
  vim.api.nvim_buf_set_lines(0, 1, 1, false, { "", "A body added after opening the draft." })
  keymap.invoke("<C-c><C-c>")
  MiniTest.expect.equality(vim.api.nvim_win_get_buf(status_window), state.replica.buffer)
  wait_until(function() return vim.uv.fs_stat(repository.path .. "/.git/commit-started") end, "Git never ran the hook")
  MiniTest.expect.equality(submitted, "test: preserve the Status tab\n\nA body added after opening the draft.")
  vim.api.nvim_win_set_cursor(status_window, { assert(buffer.find_row(state.replica.buffer, "next.txt")), 0 })
  keymap.invoke("S")
  vim.fn.writefile({}, repository.path .. "/.git/commit-release")
  wait_until(function() return vim.trim(repository.run({ "diff", "--cached", "--name-only" })) == "next.txt" end,
    "later stage was lost or entered the current commit", { errors = open_errors, timeout_ms = 6000 })
  MiniTest.expect.equality(vim.api.nvim_tabpage_is_valid(status_tab), true,
    { fail_reason = "accepting the commit closed the Status tab" })
  MiniTest.expect.equality(vim.api.nvim_win_is_valid(status_window), true)
  MiniTest.expect.equality(vim.api.nvim_get_current_win(), status_window)
  MiniTest.expect.equality(vim.api.nvim_win_get_buf(status_window), state.replica.buffer)
  MiniTest.expect.equality(vim.trim(repository.run({ "log", "-1", "--format=%s" })), "test: preserve the Status tab")
end

-- requires-forge-host
T["empty_diff_cursor"] = function()
  local root = vim.fs.normalize(vim.fn.getcwd())
  local status, state
  MiniTest.finally(function()
    if state then pcall(status.close, state) end
    vim.fn.chdir(root)
  end)
  local client = host.start().client
  status = require("forge.status")
  local notices = notify.capture({ min_level = vim.log.levels.ERROR })
  local repository = git_repository.create({ files = { ["sample.lua"] = { "function foo()", "", "  return 1", "end" } },
    message = "Empty row fixture" })
  local fixture = repository.path
  local function settled()
    return state.replica.status == "Applied" and not state.pending and not state.scheduled
      and next(client._client.pending) == nil
  end
  local gutter = require("forge.gutter")
  local clipboard
  vim.g.clipboard = { name = "Forge fixture", copy = {
    ["+"] = function(lines, kind) clipboard = { lines = lines, kind = kind } end,
    ["*"] = function() end,
  }, paste = { ["+"] = function() return { {}, "V" } end, ["*"] = function() return { {}, "V" } end } }
  local function mapping(key, mode)
    local value = vim.fn.maparg(key, mode or "n", false, true)
    return value.buffer == 1 and value or nil
  end
  local function moved(row)
    vim.api.nvim_win_set_cursor(0, { row, 0 })
    vim.api.nvim_exec_autocmds("CursorMoved", { buffer = state.replica.buffer })
    return vim.fn.getcurpos()
  end
  vim.fn.writefile({ "function foo()", "  return 2", "end" }, fixture .. "/sample.lua")
  vim.fn.chdir(fixture)
  require("forge").setup({ about_auto_generate = false })
  state = require("forge.views.commands").open()
  wait_until(settled, "native Status did not settle", { timeout_ms = 4000, errors = notices })
  local status_buffer = state.replica.buffer
  assert(vim.bo[status_buffer].filetype == "ForgeStatus")
  local file_row
  for row, line in ipairs(vim.api.nvim_buf_get_lines(status_buffer, 0, -1, true)) do
    local block = state.replica.source_entry["file:" .. state.replica.inventory.file[1].id]
    if block and line == block.text[1] and line:match("^Modified sample%.lua%f[%W]") then file_row = row break end
  end
  assert(file_row, "native Status omitted file header: " .. table.concat(vim.api.nvim_buf_get_lines(status_buffer, 0, -1, true), "\n"))
  moved(file_row)
  keymap.invoke("<Tab>")
  wait_until(function()
    return settled() and table.concat(vim.api.nvim_buf_get_lines(status_buffer, 0, -1, true), "\n"):find("@@", 1, true)
  end, "native diff demand did not settle", { timeout_ms = 4000 })
  local empty_row, code_row
  for row, line in ipairs(vim.api.nvim_buf_get_lines(status_buffer, 0, -1, true)) do
    if gutter.bounds(state.replica, row) then
      if line == "" then empty_row = row end
      if line == "  return 2" then code_row = row end
    end
  end
  assert(empty_row and code_row, "native diff omitted empty or changed source row")
  local tick = vim.api.nvim_buf_get_changedtick(status_buffer)
  local empty_bounds = gutter.bounds(state.replica, empty_row)
  local position = moved(empty_row)
  assert(position[2] == empty_row and position[3] == 1 and position[4] == empty_bounds.width,
    "empty row cursor lost gutter offset: " .. vim.inspect(position))
  assert(vim.api.nvim_buf_get_lines(status_buffer, empty_row - 1, empty_row, true)[1] == "", "empty row gained padding")
  local code = vim.api.nvim_buf_get_lines(status_buffer, code_row - 1, code_row, true)[1]
  local bounds = gutter.bounds(state.replica, code_row)
  position = moved(code_row)
  assert(position[2] == code_row and position[3] == bounds.column + 1 and position[4] == bounds.width,
    "code row cursor lost gutter offset: " .. vim.inspect(position))
  assert(not mapping("<Space>l", "x"), "clipboard mapping installed before W")
  keymap.invoke("W")
  assert(mapping("<Space>l", "x"), "W omitted temporary clipboard mapping")
  position = vim.fn.getcurpos()
  assert(vim.api.nvim_get_mode().mode == "V" and position[3] == 1 and position[4] == 0,
    "W did not select the actual gutter edge")
  assert(state.replica.gutter_selection.first == code_row and state.replica.gutter_selection.last == code_row,
    "gutter highlight range differs from native selection")
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = status_buffer })
  position = vim.fn.getcurpos()
  assert(position[3] == 1 and position[4] == 0 and state.replica.gutter_selection,
    "cursor normalization disturbed active gutter selection")
  local prefix = {}
  for _, entry in ipairs(bounds.insertion) do
    for _, chunk in ipairs(entry.chunk) do prefix[#prefix + 1] = chunk.text end
  end
  keymap.invoke("<Space>l", { mode = "x" })
  assert(clipboard and clipboard.kind == "V"
    and vim.deep_equal(clipboard.lines, { table.concat(prefix) .. code, "" }),
    "clipboard differs from visible source and gutter: " .. vim.inspect(clipboard))
  assert(vim.api.nvim_get_mode().mode == "n" and not mapping("<Space>l", "x")
    and state.replica.gutter_selection == nil, "clipboard completion retained selection ownership")
  keymap.invoke("W")
  assert(mapping("<Space>l", "x"), "second W omitted clipboard mapping")
  keymap.feed("<Esc>", "nx")
  vim.api.nvim_exec_autocmds("ModeChanged", {})
  assert(not mapping("<Space>l", "x") and state.replica.gutter_selection == nil,
    "Escape retained clipboard or gutter highlight ownership")
  position = vim.fn.getcurpos()
  assert(position[3] == bounds.column + 1 and position[4] == bounds.width,
    "normal cursor restriction did not resume")
  vim.fn.setpos(".", { 0, code_row, #code + 20, 20 })
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = status_buffer })
  position = vim.fn.getcurpos()
  assert(position[2] == code_row and position[3] == #code and position[4] == 0,
    "EOL clamp retained virtual text: " .. vim.inspect(position))
  assert(vim.api.nvim_buf_get_changedtick(status_buffer) == tick, "cursor or selection changed source bytes")
  notices:assert_none()
  status.close(state)
  state = nil
  assert(host.stop(), "host was not collected")
end

T["file_revision"] = function()
  local fixture = dofile(vim.fn.getcwd() .. "/nvim/lua/forge/tests/support/status_fixture.lua")

  local forge = require("forge")
  local status = require("forge.status")

  local root = temp.directory("diffreview-file-revision-root")

  local function command_key(command)
    return table.concat(command, "\t")
  end

  local captured_notifications = notify.capture()
  local function saw_notification_containing(needle)
    for _, notification in ipairs(captured_notifications) do
      if notification.message:find(needle, 1, true) then return true end
    end
    return false
  end

  --- Unified diff with one modified line ("old" -> "NEW") at line 2.
  ---@param relpath string
  ---@return string
  local function modified_diff(relpath)
    return table.concat({
      "diff --git a/" .. relpath .. " b/" .. relpath,
      "index 1111111..2222222 100644",
      "--- a/" .. relpath,
      "+++ b/" .. relpath,
      "@@ -1,3 +1,3 @@",
      " alpha " .. relpath,
      "-old " .. relpath,
      "+NEW " .. relpath,
      " omega " .. relpath,
    }, "\n")
  end

  ---@param relpath string
  ---@return string[]
  local function original_lines(relpath)
    return { "alpha " .. relpath, "old " .. relpath, "omega " .. relpath }
  end

  local function status_snapshot_text()
    return table.concat({
      "1 .M N... 100644 100644 100644 1111111 2222222 a.txt\0",
      "1 .M N... 100644 100644 100644 1111111 2222222 b.txt\0",
      "1 M. N... 100644 100644 100644 1111111 2222222 c.txt\0",
    })
  end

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

  ---@type ForgeGitProvider
  local provider = {}

  function provider.systemlist(command)
    local key = command_key(command)
    if key == "git\trev-parse\t--show-toplevel" then
      return { root }, 0
    end
    if key == "git\t-C\t" .. root .. "\trev-parse\t--short\tHEAD" then
      return { "abc1234" }, 0
    end
    if key == "git\t-C\t" .. root .. "\trev-parse\t--abbrev-ref\tHEAD" then
      return { "master" }, 0
    end
    if key == "git\t-C\t" .. root .. "\tlog\t-1\t--format=%s" then
      return { "file revision test" }, 0
    end
    if key:find("@{upstream}", 1, true) or key:find("@{push}", 1, true) then
      return {}, 1
    end
    if key == "git\t-C\t" .. root .. "\tls-files\t--others\t--exclude-standard" then
      return {}, 0
    end
    if key == "git\t-C\t" .. root .. "\tdiff\t--name-status" then
      return { "M\ta.txt", "M\tb.txt" }, 0
    end
    if key == "git\t-C\t" .. root .. "\tdiff\t--cached\t--name-status" then
      return { "M\tc.txt" }, 0
    end
    if key == "git\t-C\t" .. root .. "\t-c\tcore.quotepath=false\tdiff\t--no-color\t--no-ext-diff\t--unified=0" then
      return vim.split(modified_diff("a.txt") .. "\n" .. modified_diff("b.txt"), "\n", { plain = true }), 0
    end
    if key == "git\t-C\t" .. root .. "\t-c\tcore.quotepath=false\tdiff\t--no-color\t--no-ext-diff\t--unified=0\t--cached" then
      return vim.split(modified_diff("c.txt"), "\n", { plain = true }), 0
    end
    if key == "git\t-C\t" .. root .. "\tshow\t:0:a.txt" then
      return original_lines("a.txt"), 0
    end
    if key == "git\t-C\t" .. root .. "\tshow\tHEAD:c.txt" then
      return original_lines("c.txt"), 0
    end
    if key == "git\t-C\t" .. root .. "\trev-parse\t--short\tfeature" then
      return { "fff5678" }, 0
    end
    if key == "git\t-C\t" .. root .. "\tshow\tfeature:a.txt" then
      return original_lines("a.txt"), 0
    end
    return {}, 1
  end

  function provider.systemlist_async(command, cb)
    vim.defer_fn(function()
      local output, code = provider.systemlist(command)
      cb(output, code)
    end, 3)
  end

  function provider.system(command)
    local key = command_key(command)
    local status_key = "git\t--no-optional-locks\t-C\t" .. root .. "\tstatus\t--porcelain=v2\t-z\t--untracked-files=all"
    local diff_key = "git\t--no-optional-locks\t-C\t" .. root
      .. "\t-c\tcore.quotepath=false\tdiff\t--no-color\t--no-ext-diff\t--unified=0"
    local unstaged_key = diff_key .. "\t--diff-filter=MRC"
    if key == status_key then return status_snapshot_text(), 0 end
    if key == unstaged_key then return modified_diff("a.txt") .. "\n" .. modified_diff("b.txt"), 0 end
    if key == diff_key .. "\t--cached\t--diff-filter=MRC" then return modified_diff("c.txt"), 0 end
    if key:find("\tdiff\t", 1, true) and key:find("\t--numstat\t", 1, true) then return "", 0 end
    return "unexpected command: " .. command_key(command), 1
  end

  function provider.system_async(command, input, cb)
    vim.defer_fn(function()
      local output, code = provider.system(command)
      cb({ code = code, stdout = output, stderr = "", output = output })
    end, 3)
  end

  function provider.delete()
    return 0
  end

  ---@param expected_name string
  ---@param expected_cursor_text string
  ---@return integer buf
  local function assert_revision_buffer(expected_name, expected_cursor_text)
    local buf = vim.api.nvim_get_current_buf()
    local name = vim.api.nvim_buf_get_name(buf)
    assert(name:find(expected_name, 1, true) ~= nil, "wrong revision buffer name: " .. name)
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

  forge.set_git_provider(provider)
  forge.setup({ about_auto_generate = false })
  status._set_runner_for_test(function(method, params, callback)
    assert(method == "repository.status.document", "file revision status must use the native route")
    if params.operation == "open" then
      callback(native_status_snapshot(params.document))
    elseif params.operation == "demand" then
      local id = params.input.location.id
      local name = ({ "a", "b", "c" })[id]
      local delivery = fixture.body(params.input.document, { "old " .. name .. ".txt", "NEW " .. name .. ".txt" })
      delivery.file, delivery.snapshot.document = id, "body:" .. id .. ":1"
      delivery.snapshot.block[1].id = name .. "-hunk"
      delivery.snapshot.block[1].metadata = metadata({ { id = name .. "-deleted", start_row = 0, end_row = 1 },
        { id = name .. "-added", start_row = 1, end_row = 2 } })
      callback(delivery)
    elseif params.operation == "close_view" or params.operation == "refresh" then
      callback(nil)
    elseif params.operation == "open_target" then
      local target = params.input.location.target
      if target == "a-deleted" or target == "c-deleted" then
        local path = target == "a-deleted" and "a.txt" or "c.txt"
        callback({
          id = "open-source-" .. target, kind = "open_source", document = params.input.document,
          revision = params.input.revision, view = params.input.view, sequence = params.input.sequence,
          workspace = root, path = vim.base64.encode(path), source_revision = "abc1234", row = 1,
        })
      elseif target == "a-added" or target == "b-deleted" then
        local path = target == "a-added" and "a.txt" or "b.txt"
        callback({
          id = "open-file-" .. target, kind = "open_file", document = params.input.document,
          revision = params.input.revision, view = params.input.view, sequence = params.input.sequence,
          path = root .. "/" .. path, row = 1, column = 0,
        })
      else
        callback(nil, "unexpected status target: " .. tostring(target))
      end
    elseif params.operation == "close" then
      callback({ closed = true })
    else
      error("unexpected native status operation: " .. params.operation)
    end
  end)
  require("forge.source_document")._set_runner_for_test(function(method, params, callback)
    assert(method == "repository.source.document", "revision must use shared native source route")
    if params.operation ~= "open" then callback({ closed = true }) return end
    local path = vim.base64.decode(params.path)
    if path == "b.txt" or params.revision == "missingrev" then
      callback(nil, "revision unavailable: " .. params.revision)
      return
    end
    local object = params.revision == "feature" and "fff5678" or "abc1234"
    callback({ object = object, title = path .. " @ " .. object, state = { state = "ready" }, more = false,
      snapshot = { document = params.document, revision = 1, block = { { id = "historical", text = original_lines(path),
        metadata = { target = {}, decoration = {}, editable_region = {}, visible_decoration = {} } } } } })
  end)

  vim.wo.number, vim.wo.relativenumber = true, true
  local status_state = forge.open()
  wait_until(function()
    return status_state.replica and buffer.find_row(status_state.replica.buffer, "Unstaged changes (2)") ~= nil
  end, "status did not render")
  local status_buf = status_state.replica.buffer
  -- ── open on an unstaged deleted line lands in the index revision ───────────
  vim.api.nvim_win_set_buf(0, status_buf)
  vim.api.nvim_win_set_cursor(0, { row_containing(status_buf, "a.txt +1 -1"), 0 })
  keymap.invoke("<Tab>", { buffer = status_buf })
  wait_until(function() return buffer.find_row(status_buf, "old a.txt") ~= nil end, "a.txt hunk did not expand")
  vim.api.nvim_win_set_cursor(0, { row_containing(status_buf, "old a.txt"), 0 })
  keymap.invoke("<CR>", { buffer = status_buf })
  wait_until(function()
    return vim.api.nvim_buf_get_name(vim.api.nvim_get_current_buf()):find("ForgeFileRevision", 1, true) ~= nil
  end, "open on unstaged deleted line did not open a revision buffer",
    { context = function() return table.concat(captured_notifications:messages(), "\n") end })
  local index_buf = assert_revision_buffer("ForgeFileRevision://a.txt@abc1234", "old a.txt")
  assert(
    vim.wo.winbar:find("a.txt @ abc1234", 1, true) ~= nil,
    "revision winbar header missing: " .. vim.wo.winbar
  )
  -- ── the buffer stays alive, loaded, and listed once hidden ─────────────────
  vim.api.nvim_win_set_buf(0, status_buf)
  assert(
    vim.wo.winbar:find("read-only revision", 1, true) == nil,
    "winbar header must clear when leaving the revision buffer, got: " .. vim.wo.winbar
  )
  assert(vim.api.nvim_buf_is_valid(index_buf), "revision buffer must stay alive when hidden")
  assert(vim.api.nvim_buf_is_loaded(index_buf), "revision buffer must stay loaded when hidden")
  assert(vim.bo[index_buf].buflisted, "revision buffer must stay listed when hidden")
  -- ── re-opening reuses the same buffer ──────────────────────────────────────
  vim.api.nvim_win_set_cursor(0, { row_containing(status_buf, "old a.txt"), 0 })
  keymap.invoke("<CR>", { buffer = status_buf })
  wait_until(function() return vim.api.nvim_get_current_buf() == index_buf end, "revision buffer was not reused")
  -- ── open on a staged deleted line lands in the HEAD revision ───────────────
  vim.api.nvim_win_set_buf(0, status_buf)
  if not buffer.find_row(status_buf, "c.txt +1 -1") then
    vim.api.nvim_win_set_cursor(0, { row_containing(status_buf, "Staged changes (1)"), 0 })
    keymap.invoke("<Tab>", { buffer = status_buf })
  end
  wait_until(function() return buffer.find_row(status_buf, "c.txt +1 -1") ~= nil end, "staged section did not expand")
  vim.api.nvim_win_set_cursor(0, { row_containing(status_buf, "c.txt +1 -1"), 0 })
  keymap.invoke("<Tab>", { buffer = status_buf })
  wait_until(function() return buffer.find_row(status_buf, "old c.txt") ~= nil end, "c.txt hunk did not expand")
  vim.api.nvim_win_set_cursor(0, { row_containing(status_buf, "old c.txt"), 0 })
  keymap.invoke("<CR>", { buffer = status_buf })
  wait_until(function()
    return vim.api.nvim_buf_get_name(vim.api.nvim_get_current_buf()):find("c.txt@", 1, true) ~= nil
  end, "open on staged deleted line did not open the HEAD revision")
  assert_revision_buffer("ForgeFileRevision://c.txt@abc1234", "old c.txt")
  -- ── added lines still jump to the working-tree file ────────────────────────
  vim.api.nvim_win_set_buf(0, status_buf)
  MiniTest.expect.equality({ vim.wo.number, vim.wo.relativenumber }, { false, false })
  vim.api.nvim_create_autocmd("BufWinEnter", { pattern = "a.txt", once = true, callback = function()
    vim.opt_local.number = false
  end })
  vim.api.nvim_win_set_cursor(0, { row_containing(status_buf, "NEW a.txt"), 0 })
  keymap.invoke("<CR>", { buffer = status_buf })
  wait_until(function()
    return vim.api.nvim_buf_get_name(vim.api.nvim_get_current_buf()):find("a.txt", 1, true) ~= nil
      and vim.api.nvim_buf_get_name(vim.api.nvim_get_current_buf()):find("ForgeFileRevision", 1, true) == nil
  end, "open on added line did not edit the working-tree file")
  MiniTest.expect.equality({ vim.wo.number, vim.wo.relativenumber }, { false, true })
  -- ── failed base lookup falls back to the working-tree jump ─────────────────
  vim.api.nvim_win_set_buf(0, status_buf)
  vim.api.nvim_win_set_cursor(0, { row_containing(status_buf, "b.txt +1 -1"), 0 })
  keymap.invoke("<Tab>", { buffer = status_buf })
  wait_until(function() return buffer.find_row(status_buf, "old b.txt") ~= nil end, "b.txt hunk did not expand")
  vim.api.nvim_win_set_cursor(0, { row_containing(status_buf, "old b.txt"), 0 })
  keymap.invoke("<CR>", { buffer = status_buf })
  wait_until(function()
    local name = vim.api.nvim_buf_get_name(vim.api.nvim_get_current_buf())
    return name:find("b.txt", 1, true) ~= nil and name:find("ForgeFileRevision", 1, true) == nil
  end, "failed base lookup did not fall back to the working-tree file")
  MiniTest.expect.equality({ vim.wo.number, vim.wo.relativenumber }, { true, true })
  -- ── :ForgeFileRevision entry point names the buffer with the short sha ───────
  forge.open_file_revision(root .. "/a.txt", "feature")
  wait_until(function()
    return vim.api.nvim_buf_get_name(vim.api.nvim_get_current_buf()):find("@fff5678", 1, true) ~= nil
  end, "open_file_revision did not open the requested revision")
  assert_revision_buffer("ForgeFileRevision://a.txt@fff5678", "alpha a.txt")
  -- ── q closes the revision buffer ───────────────────────────────────────────
  local q_buf = vim.api.nvim_get_current_buf()
  keymap.invoke("q", { buffer = q_buf })
  assert(not vim.api.nvim_buf_is_valid(q_buf), "q did not close the revision buffer")
  -- ── command errors are reported ────────────────────────────────────────────
  captured_notifications:clear()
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
  plugin.config(nil, { harness = { provider = "mock" }, harness_logging = false, diff_logging = false })
  builder.ensure = function(done) done({ ok = true, path = "injected-forge" }) end
  client._host_set_launcher_for_test(function(_, options)
    host_count = host_count + 1
    local function emit(id, result)
      options.stdout(nil, vim.json.encode({ id = id, result = result }) .. "\n")
    end
    return {
      write = function(_, bytes)
        local request = vim.json.decode(bytes)
        if request.method == "host.transport.consumed" or request.method == "host.shutdown" then return end
        if request.method == "host.initialize" then
          assert(request.params.protocol_version == require("forge.protocol").VERSION)
          assert(request.params.provider == nil and request.params.data_root == nil)
          emit(request.id, { protocol_version = require("forge.protocol").VERSION })
        elseif request.method == "repository.revision.list" then
          page_count = page_count + 1
          local offset = request.params.offset or 0
          local next_offset = math.min(offset + 128 * 1024, #packed)
          emit(request.id, {
            repository = "repository-fixture", reference_digest = string.rep("1", 64),
            revision = 1, offset = offset, next_offset = next_offset, total_bytes = #packed,
            count = #expected, truncated = false, data = vim.base64.encode(packed:sub(offset + 1, next_offset)),
          })
        elseif request.method == "host.trace.configure" then
          emit(request.id, { level = "none" })
        elseif request.method == "provider.registry.list" then
          emit(request.id, dofile("nvim/lua/forge/tests/support/provider_catalog.lua").registry())
        elseif request.method == "session.initialize" then
          harness_count = harness_count + 1
          emit(request.id, { session = { id = "shared-host" } })
        else error("unexpected shared-host method " .. request.method) end
      end,
      kill = function() end,
    }
  end)
  vim.fn.systemlist = function() error("completion executed synchronous Git") end
  local first = vim.fn.getcompletion("ForgeBranchDiff branch-", "cmdline")
  assert(#first == 0 and host_count == 0, "cold command callback performed I/O")
  wait_until(function()
    local values = vim.fn.getcompletion("ForgeBranchDiff branch-", "cmdline")
    return #values == #expected
  end, "branch completion did not publish every paged candidate", { timeout_ms = 2000 })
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
  MiniTest.add_note(vim.json.encode({ completion_values = #expected, samples = #sample, p95_ms = sample[38], maximum_ms = sample[40] }))
  client.session_initialize(function(_, start_error)
    assert(not start_error, start_error)
    initialized = true
  end)
  wait_until(function() return initialized end, "Harness session did not initialize on the shared host")
  assert(host_count == 1 and harness_count == 1, "Harness launched a second host")
end

-- requires-forge-host
T["revision_commands_real"] = function()
  local client = require("forge.client")
  local builder = require("forge.builder")
  local original_directory = vim.fn.getcwd()
  MiniTest.finally(function()
    pcall(builder._set_artifact_root_for_test, nil)
    pcall(builder._host_reset_for_test)
    pcall(client._host_reset_for_test)
    pcall(vim.cmd.cd, vim.fn.fnameescape(original_directory))
  end)
  local binary = vim.fs.joinpath(original_directory, "nvim", "rust", "forge", "target", "debug", "forge.exe")
  if vim.fn.has("win32") == 0 then binary = binary:sub(1, -5) end

  assert(vim.fn.executable(binary) == 1, "build the Forge debug executable before native host tests")
  local repository = git_repository.create({ files = { file = { "content" } }, message = "base" })
  local root = repository.path
  repository.run({ "branch", "feature-é" })
  local plugin = dofile("nvim/lua/plugins/forge.lua")[1]
  vim.cmd.cd(vim.fn.fnameescape(root))
  plugin.config(nil, { harness = { provider = "mock" }, harness_logging = false, diff_logging = false })
  builder._set_artifact_root_for_test(vim.fs.joinpath(root, "forge-sidecar"))
  builder.ensure = function(done) done({ ok = true, path = binary }) end
  local notifications = notify.capture()
  assert(#vim.fn.getcompletion("ForgeBranchDiff feature-", "cmdline") == 0)
  wait_until(function()
    local values = vim.fn.getcompletion("ForgeBranchDiff feature-", "cmdline")
    return #values == 1 and values[1] == "feature-é"
  end, "native host did not publish branch candidates", { timeout_ms = 4000, context = function()
    return vim.inspect({
      notifications = notifications:messages(),
      client = client._client and {
        ready = client._client.ready,
        starting = client._client.starting,
        draining = client._client.draining,
        stderr = client._client.stderr,
        pending = vim.tbl_keys(client._client.pending),
      },
      values = vim.fn.getcompletion("ForgeBranchDiff feature-", "cmdline"),
    })
  end })
  assert(client._client.ready and not client._client.harness_ready)
  local process = client._client.process
  client.host_stop()
  local exit = process:wait(2000)
  assert(exit.code == 0, "shared host did not shut down cleanly")
end

T["diff_controls"] = function()
  vim.o.columns = 160
  require("forge.infra.config").setup({ about_auto_generate = false })
  local root = vim.fn.getcwd()
  local status = require("forge.status")
  local render = require("forge.status_render")
  local nodes = require("forge.nodes")
  local artifact = root .. "/nvim/lua/forge/tests/fixtures/protocol/status-semantic.json"
  local fixture = vim.json.decode(table.concat(vim.fn.readfile(artifact), "\n"))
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
  status._set_runner_for_test(function(method, params, callback)
    assert(method == "repository.status.document", method)
    if params.operation == "open" then
      fixture = replace_document(fixture, params.document)
      callback(fixture.initial)
    elseif params.operation == "line_counts" then callback({})
    elseif params.operation == "demand" then
      for _, delivery in ipairs(fixture.full) do
        if delivery.document == params.input.document and delivery.file == params.input.location.id then
          if not full_delivered[delivery.document] then
            full_delivered[delivery.document] = true
            callback(delivery)
          else callback({ document = delivery.document, file = delivery.file, generation = delivery.generation, more = false, state = "ready" }) end
          return
        end
      end
      error("unexpected source demand: " .. vim.inspect(params.input))
    elseif params.operation == "diff_view" then
      controls[#controls + 1] = params
      assert(#params.related == 1 and params.related[1] == fixture.child_initial.document)
      local group = ({ fixture.semantic, fixture.public, fixture.public_full, fixture.all_full })[#controls]
      assert(group, "unexpected diff control request")
      if #controls == 1 then delayed = function() callback(group) end else callback(group) end
    elseif params.operation == "source_section" then
      sections[#sections + 1] = params.input
      assert(params.input.action == "source_expand")
      callback(fixture.expanded)
    elseif params.operation == "refresh" or params.operation == "close_view" then callback(nil)
    elseif params.operation == "close" then callback({ closed = true })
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
  for _, delivery in ipairs(fixture.full) do
    assert(render.apply_body(state.replica, delivery).kind == "Applied", notice_text())
    full_delivered[delivery.document] = true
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
        second = second_window, ready = state.ready, active = state.active, pending = state.pending,
        request = state.request_active, status = state.replica.status, notices = notices:messages() })
    end })
  assert(keymap.get("ov").callback)
  assert(keymap.get("ox").callback)
  keymap.invoke("ox")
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
  wait_until(function() return #sections == 1 and not state.request_active end,
    "semantic heading did not expand its source section", { context = notice_text })
  assert(not nodes.closed(state.replica, parent_heading))
  local text = table.concat(vim.api.nvim_buf_get_lines(state.replica.buffer, 0, -1, true), "\n")
  assert(text:find("before()", 1, true) and text:find("after()", 1, true), text)
  local source_block
  for id, entry in pairs(state.replica.source_entry) do
    if state.replica.body_owner[id] == parent_file and entry.text and entry.text[1] and entry.text[1]:find("after()", 1, true) then source_block = id break end
  end
  assert(source_block)
  local _, source_row = state.replica.sequence:position(source_block)
  vim.api.nvim_win_set_cursor(second_window, { source_row + 1, 0 })
  keymap.invoke("ov")
  wait_until(function() return #controls == 2 and not state.request_active end,
    "visibility control did not apply the public view", { context = notice_text })
  assert(state.replica.inventory.diff_view.visibility == "public")
  assert(owner.snapshot.diff_view.visibility == "public")
  text = table.concat(vim.api.nvim_buf_get_lines(state.replica.buffer, 0, -1, true), "\n")
  assert(not text:find("hidden", 1, true) and not text:find("private_", 1, true), text)
  local cursor = vim.api.nvim_win_get_cursor(second_window)
  assert(render.locate(state.replica, cursor[1] - 1, cursor[2]).block == source_block, "visibility toggle moved the surviving source cursor")
  keymap.invoke("ox")
  wait_until(function() return #controls == 3 and not state.request_active end,
    "presentation control did not apply the full public view", { context = notice_text })
  assert(state.replica.inventory.diff_view.presentation == "full" and state.replica.inventory.diff_view.visibility == "public")
  assert(owner.snapshot.diff_view.presentation == "full")
  keymap.invoke("ov")
  wait_until(function() return #controls == 4 and not state.request_active end,
    "visibility control did not apply the full view of every item", { context = notice_text })
  text = table.concat(vim.api.nvim_buf_get_lines(state.replica.buffer, 0, -1, true), "\n")
  assert(text:find("private_after", 1, true) and text:find("private_before", 1, true), text)
  notices:assert_none()
  status.close(state)
  wait_until(function() return not state.request_active end, "Status close did not settle", { context = notice_text })
  status._set_runner_for_test(nil)
  local replica = render.open(fixture.initial.document, { notice = function(message) vim.notify(message) end })
  vim.api.nvim_win_set_buf(0, replica.buffer)
  local child = require("forge.status_history").new(replica.document, commit)
  child.snapshot = fixture.child_initial
  replica.commit[commit] = child
  assert(render.apply_snapshot(replica, fixture.initial).kind == "Applied")
  for _, delivery in ipairs(fixture.full) do assert(render.apply_body(replica, delivery).kind == "Applied") end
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
  local fixture = dofile("nvim/lua/forge/tests/support/status_fixture.lua")
  local status = require("forge.status")
  local notices = notify.capture()
  local state, complete
  local demand_count = 0
  MiniTest.finally(function() if state then pcall(status.close, state) end end)
  status._set_runner_for_test(function(_, params, callback)
    if params.operation == "open" then callback(fixture.snapshot(params.document))
    elseif params.operation == "demand" then
      demand_count = demand_count + 1
      if demand_count == 1 then
        callback({ document = params.input.document, file = 1, generation = 1,
          state = { state = "deferred" }, more = true })
      else
        assert(demand_count == 2, "completed body was fetched again")
        complete = function()
          callback(fixture.body(params.input.document, { "@@ -1 +1 @@", "old", "new" }))
        end
      end
    elseif params.operation == "refresh" or params.operation == "close_view" then callback(nil)
    elseif params.operation == "close" then callback({ closed = true })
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
    return state.done[1] and not state.pending and not state.request_active
  end, "retried body did not settle")
  MiniTest.expect.equality(demand_count, 2)
  assert(state.replica.file[1].body, "retry did not publish the body")
  assert(not require("forge.nodes").closed(state.replica, "file:1"), "retry lost the Tab expansion")
  MiniTest.expect.equality(vim.api.nvim_win_get_cursor(0), cursor)
  notices:assert_none()
end

-- requires-forge-host
T["status"] = function()
  local root = vim.fs.normalize(vim.fn.getcwd())
  local phase_file = vim.fn.tempname() .. ".status-host-phase.log"
  local status, state
  MiniTest.finally(function()
    if state then pcall(status.close, state) end
    vim.fn.chdir(root)
  end)
  local client = host.start({ schedule_ensure = false }).client
  status = require("forge.status")
  local phase = "setup"
  local notices = notify.capture({ min_level = vim.log.levels.ERROR })
  local function settled()
    return state.replica.status == "Applied" and not state.pending and not state.scheduled
      and #(state.replica.inventory.pending or {}) == 0
      and next(client._client.pending) == nil
  end
  local function pending_diagnostic()
    local pending = {}
    for id, request in pairs(client._client.pending) do pending[id] = request.method end
    return vim.inspect({
      phase = phase,
      replica = state and state.replica.status or nil,
      status_pending = state and state.pending or nil,
      status_scheduled = state and state.scheduled or nil,
      status_request_active = state and state.request_active or nil,
      queued_status_requests = state and #(state.request_queue or {}) or nil,
      client_pending = pending,
      client_stderr = client._client.stderr,
      notices = notices:messages(),
    })
  end
  ---@param name string
  local function record_phase(name)
    phase = name
    vim.fn.writefile({ string.format("%d %s", vim.uv.hrtime(), name) }, phase_file, "a")
  end
  ---@return string
  local function failure_diagnostic()
    return pending_diagnostic() .. "\nphase file: " .. phase_file
  end
  record_phase("setup repository")
  local repository = git_repository.create()
  local fixture = repository.path
  repository.run({ "config", "core.autocrlf", "false" })
  vim.fn.writefile({ "local value = 1", "return value" }, fixture .. "/tracked file.lua")
  repository.run({ "add", "tracked file.lua" })
  repository.run({ "commit", "--quiet", "-m", "Status fixture" })
  vim.fn.writefile({ "local value = 2", "return value" }, fixture .. "/tracked file.lua")
  vim.fn.chdir(fixture)
  record_phase("open native status")
  require("forge").setup({ about_auto_generate = false })
  state = require("forge.views.commands").open()
  record_phase("initial document application")
  wait_until(settled, "status host phase timed out: initial document application",
    { timeout_ms = 4000, context = failure_diagnostic })
  notices:assert_none()
  assert(vim.b[state.replica.buffer].forge_native_document and not client._client.harness_ready)
  assert(not vim.wo.foldenable, "Status enabled native folds")
  local file = assert(state.replica.inventory.file[1], "status file is missing")
  local _, file_row = state.replica.sequence:position("file:" .. file.id)
  vim.api.nvim_win_set_cursor(0, { file_row + 1, 0 })
  keymap.feed("<Tab>")
  record_phase("file and hunk expansion")
  wait_until(function()
    return settled() and next(state.done) ~= nil and buffer.text(state.replica.buffer):find("@@", 1, true)
  end, "status host phase timed out: file and hunk expansion", { timeout_ms = 4000, context = failure_diagnostic })
  status.navigate(state, true)
  record_phase("native hunk navigation")
  wait_until(function() return not state.navigation and settled() end,
    "status host phase timed out: native hunk navigation", { timeout_ms = 4000, context = failure_diagnostic })
  local hunk_row = buffer.find_row(state.replica.buffer, "@@")
  assert(hunk_row, "status hunk is missing")
  vim.api.nvim_win_set_cursor(0, { hunk_row, 0 })
  local nodes = require("forge.nodes")
  local hunk = assert(nodes.at(state.replica, hunk_row - 1))
  assert(nodes.set_open(state.replica, 0, hunk.fold.id, false))
  assert(nodes.closed(state.replica, hunk.fold.id), "status hunk did not collapse")
  assert(nodes.set_open(state.replica, 0, hunk.fold.id, true))
  _, file_row = state.replica.sequence:position("file:" .. file.id)
  vim.api.nvim_win_set_cursor(0, { file_row + 1, 0 })
  assert(nodes.set_open(state.replica, 0, "file:" .. file.id, false))
  assert(not state.replica.sequence.node[hunk.owner], "closed file left hunk visible")
  local closed = false
  record_phase("close native status")
  status.close(state, function() closed = true end)
  wait_until(function() return closed end, "status host phase timed out: close native status",
    { timeout_ms = 4000, context = failure_diagnostic })
  state = nil
  record_phase("collect native host")
  assert(host.stop(), "host was not collected\nphase file: " .. phase_file)
  record_phase("cleanup")
  vim.fn.delete(phase_file)
end

-- Opens native Status on the `commit_reuse_manual` fixture and returns the probes the popup cases
-- share. The case stops the host and deletes the fixture when it ends.
local function open_popup_fixture()
  local root = vim.fn.getcwd()
  local fixture = { closed = false }
  MiniTest.finally(function()
    if not fixture.closed and _G.forge_reuse then pcall(require("forge.status").close, forge_reuse.state) end
    pcall(host.stop)
    vim.fn.chdir(root)
    if _G.forge_reuse then pcall(vim.fn.delete, forge_reuse.fixture, "rf") end
  end)
  dofile(root .. "/nvim/lua/forge/tests/fixtures/commit_reuse_manual.lua")
  fixture.state = forge_reuse.state
  fixture.status = require("forge.status")
  local client = require("forge.client")
  fixture.notices = notify.capture({ min_level = vim.log.levels.ERROR })
  vim.ui.select = function() error("Status invoked a Snacks picker") end
  vim.ui.input = function() error("Status invoked a Snacks input") end
  local state = fixture.state
  function fixture.idle()
    return state.ready and not state.request_active and next(client._client.pending) == nil
  end
  function fixture.file_row(path)
    for id, model in pairs(state.replica.file) do
      if model.record.path == path then return select(2, state.replica.sequence:position("file:" .. id)) + 1 end
    end
    error("Missing fixture file " .. path)
  end
  function fixture.read(path) return vim.fn.readfile(forge_reuse.fixture .. "/" .. path) end
  function fixture.finish()
    fixture.notices:assert_none()
    fixture.status.close(state)
    fixture.closed = true
    host.stop()
  end
  wait_until(fixture.idle, "native Status did not open", { timeout_ms = 4000 })
  return fixture
end

-- requires-forge-host
T["popup"] = function()
  local fixture = open_popup_fixture()
  local state, status, notices, idle, file_row, read =
    fixture.state, fixture.status, fixture.notices, fixture.idle, fixture.file_row, fixture.read
  local origin = vim.api.nvim_get_current_win()
  vim.v.errmsg = ""
  keymap.feed("bc")
  assert(vim.bo.filetype == "ForgeBranchPrompt" and vim.api.nvim_win_get_height(0) == 1)
  assert(vim.wo.winbar == "" and vim.v.errmsg == "", "branch popup inherited a Status winbar: " .. vim.v.errmsg)
  keymap.feed("q")
  assert(vim.api.nvim_get_current_win() == origin)
  local revision = state.replica.revision
  local first, last = file_row("tracked.txt"), file_row("untracked.txt")
  vim.api.nvim_win_set_cursor(origin, { first, 0 })
  vim.cmd("normal! V" .. last .. "G")
  status.action(state, "discard", true)
  assert(vim.bo.filetype == "ForgeConfirm" and vim.api.nvim_get_current_line() == "Discard changes in 2 file(s)?")
  wait_until(idle, "Status did not drain while the confirmation was open", { timeout_ms = 4000 })
  keymap.feed("n")
  wait_until(idle, "Status did not settle after the confirmation was cancelled")
  assert(state.replica.revision == revision, "returning from confirmation refreshed and invalidated the captured selection")
  assert(read("tracked.txt")[1] == "after" and read("untracked.txt")[1] == "new content")
  vim.api.nvim_win_set_cursor(origin, { file_row("tracked.txt"), 0 })
  keymap.feed("j")
  assert(vim.bo.filetype == "ForgeConfirm", "discard mapping did not open the old confirmation")
  assert(vim.api.nvim_get_current_line() == "Discard ALL changes to file?")
  keymap.feed("n")
  assert(read("tracked.txt")[1] == "after", "cancel discarded the tracked file")
  keymap.feed("j")
  keymap.feed("y")
  wait_until(function() return idle() and read("tracked.txt")[1] == "before" end,
    "confirmed discard did not restore the tracked file", { timeout_ms = 4000, errors = notices })
  vim.api.nvim_win_set_cursor(origin, { file_row("untracked.txt"), 0 })
  keymap.feed("j")
  assert(vim.api.nvim_get_current_line() == "Delete untracked file?")
  keymap.feed("<Esc>")
  assert(read("untracked.txt")[1] == "new content")
  keymap.feed("j")
  keymap.feed("y")
  wait_until(function() return idle() and vim.fn.filereadable(forge_reuse.fixture .. "/untracked.txt") == 0 end,
    "confirmed delete did not remove the untracked file", { timeout_ms = 4000 })
  fixture.finish()
end

-- requires-forge-host
T["popup_selection_discard"] = function()
  local fixture = open_popup_fixture()
  local state, status, notices, idle, file_row, read =
    fixture.state, fixture.status, fixture.notices, fixture.idle, fixture.file_row, fixture.read
  local origin = vim.api.nvim_get_current_win()
  git_repository.run(forge_reuse.fixture, { "checkout", "--", "tracked.txt" })
  assert(vim.fn.delete(forge_reuse.fixture .. "/untracked.txt") == 0)
  local refreshed = false
  status.refresh(state, function() refreshed = true end)
  wait_until(function()
    return refreshed and idle() and not pcall(file_row, "tracked.txt") and not pcall(file_row, "untracked.txt")
  end, "Status did not drop the restored and deleted files", { timeout_ms = 4000, errors = notices })
  local first, last = file_row("deleted.txt"), file_row("old-name.txt")
  vim.api.nvim_win_set_cursor(origin, { first, 0 })
  vim.cmd("normal! V" .. last .. "G")
  status.action(state, "discard", true)
  assert(vim.api.nvim_get_current_line() == "Discard changes in 3 file(s)?")
  wait_until(idle, "Status did not drain while the confirmation was open", { timeout_ms = 4000 })
  keymap.feed("y")
  wait_until(function() return idle() and #state.replica.inventory.file == 0 end,
    "confirmed selection discard left changed files", { timeout_ms = 4000, errors = notices })
  assert(read("deleted.txt")[1] == "removed" and read("old-name.txt")[1] == "original renamed content")
  assert(vim.fn.filereadable(forge_reuse.fixture .. "/new-name.txt") == 0)
  fixture.finish()
end

-- requires-forge-host
T["popup_issues_write"] = function()
  local fixture = open_popup_fixture()
  local state, notices, idle, read = fixture.state, fixture.notices, fixture.idle, fixture.read
  local origin = vim.api.nvim_get_current_win()
  local _, issue_row = state.replica.root:position("status:context:issues")
  vim.api.nvim_win_set_cursor(origin, { issue_row + 1, 8 })
  state.replica.issues_editor.sync()
  assert(vim.bo.modifiable, "Issues is not editable inline")
  vim.api.nvim_buf_set_lines(0, issue_row, issue_row + 1, false, { "Issues: #42 #7" })
  vim.api.nvim_win_set_cursor(origin, { issue_row + 2, 0 })
  state.replica.issues_editor.sync()
  vim.cmd("write")
  wait_until(function() return idle() and not state.replica.issues_editor.dirty end,
    "inline Issues write did not settle", { timeout_ms = 4000, errors = notices })
  local persisted = vim.json.decode(table.concat(read(".forge.json"), "\n"))
  assert(vim.deep_equal(persisted.issues, { 7, 42 }), "inline Issues did not reach native persistence")
  assert(state.replica.source_entry["status:context:issues"].text[1] == "Issues: #7 #42")
  fixture.finish()
end

-- requires-forge-host
T["push"] = function()
  local root = vim.fn.getcwd()
  MiniTest.finally(function()
    if _G.forge_reuse then pcall(require("forge.status").close, forge_reuse.state) end
    pcall(host.stop)
    vim.fn.chdir(root)
    if _G.forge_reuse then pcall(vim.fn.delete, forge_reuse.fixture, "rf") end
  end)
  require("forge.infra.config").defaults.about_auto_generate = false
  dofile(root .. "/nvim/lua/forge/tests/fixtures/commit_reuse_manual.lua")
  local state = forge_reuse.state
  local repository = forge_reuse.fixture
  local client = require("forge.client")
  local writer = require("forge.git.write")
  local original_execute = writer.execute
  local errors = notify.capture({ min_level = vim.log.levels.ERROR })
  local function idle() return state.ready and not state.request_active and next(client._client.pending) == nil end
  wait_until(idle, "status did not open", { timeout_ms = 4000 })
  local remote = git_repository.create({ bare = true }).path
  git_repository.run(repository, { "remote", "add", "origin", remote })
  git_repository.run(repository, { "push", "--set-upstream", "origin", "HEAD" })
  git_repository.run(repository, { "add", "tracked.txt" })
  git_repository.run(repository, { "commit", "--quiet", "-m", "test: push fixture" })
  local expected = vim.trim(git_repository.run(repository, { "rev-parse", "HEAD" }))
  local branch = vim.trim(git_repository.run(repository, { "symbolic-ref", "--short", "HEAD" }))
  local function remote_head()
    return vim.trim(git_repository.run(remote, { "rev-parse", "refs/heads/" .. branch }))
  end
  assert(remote_head() ~= expected, "fixture remote already has the commit")
  require("forge.status").refresh(state)
  wait_until(idle, "status did not refresh", { timeout_ms = 4000 })
  local header = buffer.find_row(state.replica.buffer, "Unstaged changes")
  assert(header, "missing section header")
  vim.api.nvim_win_set_cursor(0, { header, 0 })
  local outcome, writes = nil, 0
  local left_status, progress_seen = false, false
  vim.api.nvim_create_autocmd("BufWinLeave", { buffer = state.replica.buffer, callback = function() left_status = true end })
  writer.execute = function(workspace, action, callback, progress)
    assert(action.kind == "push", "unexpected Git action: " .. tostring(action.kind))
    assert(vim.uv.fs_realpath(workspace) == assert(vim.uv.fs_realpath(repository)), "push targeted " .. workspace)
    assert(vim.api.nvim_get_current_buf() == state.replica.buffer, "push switched buffers before starting")
    assert(state.replica.presentation.remote_action.status:find(" Pushing…", 1, true), "push did not present initial progress")
    writes = writes + 1
    return original_execute(workspace, action, function(result) outcome = result callback(result) end, function(text, stream)
      progress(text, stream)
      progress_seen = true
      assert(not left_status and vim.api.nvim_get_current_buf() == state.replica.buffer, "push progress replaced Status")
      local status = state.replica.presentation.remote_action.status
      local rows = table.concat(state.replica.source_entry["status:context:push"].text, " ")
      assert(rows:find(status, 1, true) or rows:find(status:sub(1, 20), 1, true), "Git progress did not reach the Push header")
    end)
  end
  local function push_check()
    assert(outcome and outcome.ok, "push failed: " .. vim.inspect(outcome))
    assert(writes == 1, "push was not dispatched exactly once")
    errors:assert_none()
    assert(remote_head() == expected, "remote did not receive commit")
    assert(not left_status and progress_seen, "Status did not stay visible throughout streamed progress")
    assert(state.replica.presentation.remote_action == nil, "finished push retained temporary progress")
    assert(vim.api.nvim_get_current_buf() == state.replica.buffer, "push did not restore Status")
  end
  vim.o.timeout, vim.o.timeoutlen = true, 300
  keymap.feed("opp")
  wait_until(function() return outcome ~= nil end, "push did not finish", { timeout_ms = 4000, errors = errors })
  push_check()

  vim.fn.writefile({ "#!/bin/sh", "echo fixture-push-rejected >&2", "exit 1" }, remote .. "/hooks/pre-receive")
  assert(vim.uv.fs_chmod(remote .. "/hooks/pre-receive", 493))
  vim.fn.writefile({ "next rejected change" }, repository .. "/tracked.txt")
  git_repository.run(repository, { "add", "tracked.txt" })
  git_repository.run(repository, { "commit", "--quiet", "-m", "test: rejected push" })
  outcome, progress_seen = nil, false
  keymap.feed("opp")
  wait_until(function() return outcome ~= nil end, "rejected push did not finish", { timeout_ms = 4000 })
  assert(outcome and not outcome.ok and writes == 2, "rejecting hook did not fail exactly one push")
  assert(table.concat(errors:messages(), "\n"):find("fixture-push-rejected", 1, true), "rejection omitted its error notification")
  assert(remote_head() == expected, "rejected push changed the remote")
  assert(not left_status and progress_seen and vim.api.nvim_get_current_buf() == state.replica.buffer,
    "failed push replaced Status")
  assert(state.replica.presentation.remote_action == nil, "failed push retained temporary progress")
end

T["recent_commits"] = function()
  local fixture = dofile("nvim/lua/forge/tests/support/status_fixture.lua")
  local status = require("forge.status")
  local render = require("forge.status_render")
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
  status._set_runner_for_test(function(method, params, callback)
    requests[#requests + 1] = params.operation or method
    if params.operation == "open" then callback(fixture.snapshot(params.document, { context = context }))
    elseif params.operation == "comparison" then
      assert(params.worktree == false and params.reference:match("^%x+$"))
      local snapshot = fixture.snapshot(params.document, { view = { kind = "comparison", title = params.reference, worktree = false } })
      if params.reference == empty then snapshot.file, snapshot.section = {}, {} end
      if params.reference == failing then callback(nil, "comparison fixture failure")
      else pending = function() callback(snapshot) end end
    elseif params.operation == "demand" then
      demand[#demand + 1] = params.input
      assert(params.input.location.id == 1, "UI identity leaked to native comparison")
      callback(fixture.body(params.input.document, { "@@ -1 +1 @@", "old", "new" }, { block = "body:2", target = "hunk:3" }))
    elseif params.operation == "open_target" then
      assert(params.input.document == state.replica.commit[first].document)
      assert(params.input.location.block == "body:2" and params.input.location.target == "hunk:3")
      callback({ id = "effect", document = params.input.document, revision = params.input.revision,
        view = params.input.view, sequence = params.input.sequence, kind = "notify", message = "Historical source selected", level = 2 })
    elseif params.operation == "refresh" or params.operation == "close_view" then callback(nil)
    elseif params.operation == "close" then closed[params.document] = true callback({ closed = true })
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
  status.action(state, "open")
  wait_until(settled, "historical open did not settle", { context = notice_text })
  assert(notices[1].message == "Historical source selected", "historical effect was discarded")
  notices:clear()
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
    delta = { document = first_owner.document, base = 0, next = 1, removed = {}, section = {}, file = { updated_record }, pending = {} },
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

-- requires-forge-host
T["status_recent_commits"] = function()
  local root = vim.fn.getcwd()
  local status, state
  MiniTest.finally(function()
    if state then
      pcall(status.close, state)
      vim.wait(3000, function() return not state.request_active end, 10)
    end
    vim.fn.chdir(root)
  end)
  package.loaded["forge.views.status.status_context"] = { attach = function()
    return { refresh = function() end, close = function() end }
  end, producer_handlers = function() return {} end }
  local client = host.start({ schedule_ensure = false }).client
  status = require("forge.status")
  local history = require("forge.status_history")
  local notices = notify.capture({ min_level = vim.log.levels.ERROR })
  local request_host = client.request
  local demand_count = 0
  client.request = function(request_specification, callback, progress)
    local method = request_specification.method
    local params = request_specification.params or {}

    if method == "repository.status.document" and params.operation == "demand" then
      demand_count = demand_count + 1
      if demand_count > 64 then
        callback(nil, "Repeated demand: " .. vim.inspect(params))
        return
      end
    end
    return request_host({ method = method, params = params }, callback, progress)
  end
  local function idle()
    return state.ready and not state.pending and not state.scheduled
      and not state.request_active and next(client._client.pending) == nil
  end
  local function row(id) return select(2, state.replica.sequence:position(id)) + 1 end
  local function toggle(id)
    vim.api.nvim_win_set_cursor(0, { row(id) + (id == "status:context:recent-title" and 1 or 0), 0 })
    keymap.invoke("<Tab>")
    wait_until(idle, "native commit expansion timed out", { timeout_ms = 4000, errors = notices })
  end
  local function open_commit(oid)
    toggle("status:context:recent:" .. oid)
    return assert(state.replica.commit[oid], "commit was not loaded")
  end
  local repository = git_repository.create({ files = {
    ["first.lua"] = { "local value = 1", "return value" }, ["second.txt"] = { "initial" },
  }, message = "Initial files" })
  local workspace = repository.path
  local initial = vim.trim(repository.run({ "rev-parse", "HEAD" }))
  vim.fn.writefile({ "local value = 2", "return value" }, workspace .. "/first.lua")
  repository.run({ "mv", "second.txt", "renamed.txt" })
  repository.run({ "add", "." })
  repository.run({ "commit", "--quiet", "-m", "Update value and rename file" })
  local latest = vim.trim(repository.run({ "rev-parse", "HEAD" }))
  repository.run({ "commit", "--quiet", "--allow-empty", "-m", "Empty commit" })
  local empty = vim.trim(repository.run({ "rev-parse", "HEAD" }))
  vim.fn.writefile({ "local value = 3", "return value" }, workspace .. "/first.lua")
  state = status.open({ workspace = workspace })
  wait_until(idle, "native Status did not open", { timeout_ms = 4000, errors = notices })
  assert(next(state.replica.commit) == nil)
  toggle("status:context:recent-title")
  local owner = open_commit(latest)
  assert(#owner.snapshot.file == 2, "commit inventory differs from Git")
  local selected
  for _, file in ipairs(owner.snapshot.file) do
    local key = history.file_key(owner, file.id)
    assert(state.replica.file[key].body == nil, "collapsed file loaded eagerly")
    if file.path == "first.lua" then selected = key end
  end
  assert(selected)
  toggle("file:" .. selected)
  local body = assert(state.replica.file[selected].body)
  local text = {}
  for index = 0, body.sequence:count() - 1 do vim.list_extend(text, body.sequence:at(index).entry.text) end
  local rendered = table.concat(text, "\n")
  assert(rendered:find("value = 1", 1, true) and rendered:find("value = 2", 1, true), rendered)
  assert(not rendered:find("value = 3", 1, true), "commit diff read the working tree")
  assert(next(body.fold.record), "shared diff hunk folds missing")
  vim.api.nvim_win_set_cursor(0, { row("file:" .. selected), 0 })
  status.navigate(state, true)
  wait_until(idle, "native hunk navigation did not settle", { timeout_ms = 4000, errors = notices })
  local cursor = vim.api.nvim_win_get_cursor(0)
  assert(cursor[1] > row("file:" .. selected), "native hunk navigation did not enter commit diff")
  status.refresh(state)
  wait_until(idle, "Status refresh did not settle", { timeout_ms = 4000, errors = notices })
  assert(state.replica.file[selected].body, "refresh lost historical diff")
  assert(not require("forge.nodes").closed(state.replica, "file:" .. selected), "refresh closed historical file")
  local root_owner = open_commit(initial)
  assert(#root_owner.snapshot.file == 2, "root commit omitted added files")
  local root_key = history.file_key(root_owner, root_owner.snapshot.file[1].id)
  toggle("file:" .. root_key)
  assert(state.replica.file[root_key].body and state.replica.file[selected].body)
  local empty_owner = open_commit(empty)
  assert(#empty_owner.snapshot.file == 0)
  assert(state.replica.source_entry["status:context:recent:" .. empty .. ":placeholder"].text[1] == "No changed files")
  keymap.invoke("zR")
  wait_until(idle, "open-all did not settle", { timeout_ms = 4000, errors = notices })
  for _, model in pairs(state.replica.file) do assert(model.body, "open-all left a file unloaded") end
  assert(#notices == 0)
  status.close(state)
  vim.wait(3000, function() return not state.request_active end, 10)
  state = nil
  host.stop()
  notices:assert_none()
end

-- requires-forge-host
T["word_wrap"] = function()
  local root = vim.fn.getcwd()
  local closed = false
  MiniTest.finally(function()
    if not closed and _G.forge_reuse then pcall(require("forge.status").close, forge_reuse.state) end
    pcall(host.stop)
    vim.fn.chdir(root)
    if _G.forge_reuse then pcall(vim.fn.delete, forge_reuse.fixture, "rf") end
  end)
  dofile(root .. "/nvim/lua/forge/tests/fixtures/commit_reuse_manual.lua")
  local status = require("forge.status")
  local client = require("forge.client")
  local state = forge_reuse.state
  local notices = notify.capture({ min_level = vim.log.levels.ERROR })
  local function idle()
    return state.ready and not state.request_active and next(client._client.pending) == nil
  end
  local text = "The default profile is `release` for development, runtime verification, and profiling."
  vim.o.columns, vim.o.lines = 80, 40
  wait_until(idle, "native Status did not open", { timeout_ms = 4000 })
  vim.fn.writefile({ text }, forge_reuse.fixture .. "/tracked.txt")
  status.refresh(state)
  wait_until(idle, "Status refresh did not settle", { timeout_ms = 4000 })
  local file
  for _, candidate in ipairs(state.replica.inventory.file) do if candidate.path == "tracked.txt" then file = candidate end end
  local _, first = state.replica.sequence:position("file:" .. assert(file).id)
  vim.api.nvim_win_set_cursor(0, { first + 1, 0 })
  keymap.feed("<Tab>")
  local row
  wait_until(function()
    for index, line in ipairs(buffer.lines(state.replica.buffer)) do
      if line == text then row = index break end
    end
    return row and idle()
  end, "expanded file did not render the wrapped source line", { timeout_ms = 4000 })
  local function audit()
    vim.api.nvim_win_set_cursor(0, { row, 0 })
    vim.cmd("normal! zt")
    vim.cmd.redraw()
    local previous_row, continuation_count = nil, 0
    for column, word in text:gmatch("()(%S+)") do
      local first_cell = vim.fn.screenpos(0, row, column)
      local last_cell = vim.fn.screenpos(0, row, column + #word - 1)
      assert(first_cell.row > 0 and last_cell.row > 0, "wrapped source word was clipped: " .. word)
      assert(first_cell.row == last_cell.row, "native wrapping split a word: " .. word)
      if previous_row and first_cell.row ~= previous_row then
        continuation_count = continuation_count + 1
        assert(first_cell.col == vim.api.nvim_win_get_position(0)[2] + 1, "wrapped source retained a continuation-line margin")
      end
      previous_row = last_cell.row
    end
    assert(continuation_count > 0, "fixture did not wrap")
    assert(buffer.line(state.replica.buffer, row) == text, "wrapping changed source text")
  end
  audit()
  vim.cmd("enew")
  vim.api.nvim_set_current_buf(state.replica.buffer)
  wait_until(idle, "Status did not settle after returning to its buffer", { timeout_ms = 4000 })
  audit()
  vim.cmd("vsplit")
  vim.cmd("vertical resize 48")
  assert(vim.api.nvim_win_get_width(0) == 48)
  audit()
  vim.cmd("close")
  notices:assert_none()
  status.close(state)
  closed = true
  assert(host.stop(), "fixture host did not stop")
end

return T
