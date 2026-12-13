local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
local notify = dofile("nvim/lua/forge/tests/support/notify.lua")
local status_fixture = dofile("nvim/lua/forge/tests/support/status_fixture.lua")
local mock_client = dofile("nvim/lua/forge/tests/support/mock_client.lua")
local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

local function recording(name)
  return vim.json.decode(table.concat(vim.fn.readfile("nvim/lua/forge/tests/fixtures/protocol/" .. name .. ".json"), "\n"))
end

T["replaying_a_row_append_preserves_cursor_and_extmark"] = function()
  stub(require("forge.client"), "host_is_accepting", function() return true end)
  local source = require("forge.source_document")
  local deliver
  local metadata = { target = {}, decoration = {}, editable_region = {} }
  mock_client.respond({
    ["repository.source.document"] = function(spec, callback)
      local params = spec.params
      if params.operation == "open" then
        callback({ title = "HEAD", object = "HEAD", more = true, snapshot = {
          document = params.document, revision = 0,
          block = { { id = "source", text = { "λ" }, metadata = metadata } },
        } })
      elseif params.operation == "demand" then
        deliver = function()
          callback({ more = false, patch = {
            document = params.input.document, base = 0, next = 1, base_rows = 1, next_rows = 2,
            base_blocks = 1, next_blocks = 1, removed_block = {}, block_edit = {},
            text_edit = recording("buffer-row-append"),
            metadata_edit = { { block = "source", row_count = 2, metadata = metadata } },
          } })
        end
      else
        eq(params.operation, "close")
        callback({})
      end
    end,
  })
  local state = source.open({ workspace = vim.fn.getcwd(), path = "append.txt", revision = "HEAD" })
  MiniTest.finally(function() pcall(source.close, state) end)
  wait_until(function() return deliver end, "visible source did not request its next rows")
  local bufnr = vim.api.nvim_get_current_buf()
  eq(buffer.lines(bufnr), { "λ" })
  vim.api.nvim_win_set_cursor(0, { 1, 0 })
  local namespace = vim.api.nvim_create_namespace("forge-test-row-append")
  local mark = vim.api.nvim_buf_set_extmark(bufnr, namespace, 0, 0, { right_gravity = true })
  deliver()
  wait_until(function() return buffer.line(bufnr, 2) == "next" end, "recorded row append did not render")
  eq(buffer.lines(bufnr), { "λ🦀", "next" })
  eq(vim.api.nvim_win_get_cursor(0), { 1, 0 })
  eq(vim.api.nvim_buf_get_extmark_by_id(bufnr, namespace, mark, {}), { 0, 0 })
end

T["saved_diff_controls_preserve_each_split_cursor_during_delivery"] = function()
  vim.o.columns = 160
  stub(require("forge.client"), "host_is_accepting", function() return true end)
  local source = require("forge.source_document")
  local fixtures = recording("saved-diff-controls")
  local controls, notices = {}, notify.capture()
  mock_client.respond({
    ["session.active.document"] = function(spec, callback)
      eq(spec.params.operation, "open_diff")
      fixtures.initial.snapshot.document = spec.params.document
      callback(fixtures.initial)
    end,
    ["repository.source.document"] = function(spec, callback)
      local params = spec.params
      if params.operation == "demand" then
        controls[#controls + 1] = { params = params, reply = callback }
      else
        assert(params.operation == "close" or params.operation == "close_view", params.operation)
        callback({})
      end
    end,
  })
  local state = source.open_harness_diff({ session_id = "saved-fixture", input = {} })
  MiniTest.finally(function() pcall(source.close, state) end)
  local bufnr = state.replica.buffer
  wait_until(function() return vim.api.nvim_get_current_buf() == bufnr end, "saved diff did not open")
  local first = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_cursor(first, { 3, 0 })
  vim.cmd("split")
  local second = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_cursor(second, { 4, 0 })

  local revision = fixtures.initial.snapshot.revision
  for index, key in ipairs({ "ox", "ov", "ox", "ov" }) do
    keymap.invoke(key)
    wait_until(function() return controls[index] end, "missing saved diff control for " .. key)
    local control, transition = controls[index], fixtures.transition[index]
    eq(control.params.input.action, transition.action)
    eq(control.params.input.revision, revision)
    if index == 1 then
      keymap.invoke("ov")
      keymap.invoke("ov")
      vim.api.nvim_win_set_cursor(second, { 5, 0 })
    end
    local delivery = transition.delivery
    if delivery.patch ~= vim.NIL then delivery.patch.document = control.params.input.document end
    control.reply(delivery)
    wait_until(function() return not state.pending end, "saved diff control did not settle")
    revision = transition.expected.revision
    eq(state.diff_view, delivery.diff_view)
    eq(vim.api.nvim_get_current_win(), second)
    eq(vim.api.nvim_get_current_line(), "+after();")
    eq(buffer.line(bufnr, vim.api.nvim_win_get_cursor(first)[1]), "@@ -20 +20 @@")
  end
  eq(#controls, 4)
  eq(buffer.lines(bufnr), { "--- a/source.rs", "+++ b/source.rs", "@@ -20 +20 @@", "-before();", "+after();" })
  notices:assert_none()
end

T["document_host_generation"] = function()
  local generation, accepting = 1, true
  local requests = {}
  local notices = notify.capture()
  local subscription = {}
  local delayed
  package.loaded["forge.client"] = {
    host_get_generation = function() return generation end,
    host_is_accepting = function() return accepting end,
    session_events_subscribe = function(callback)
      subscription[callback] = true
      return function() subscription[callback] = nil end
    end,
    document_events_subscribe = function(document, callback)
      subscription[document] = callback
      return function() subscription[document] = nil end
    end,
    request = function(request_specification, callback)
    local method = request_specification.method
    local params = request_specification.params or {}

      assert(accepting, "document request resurrected a stopped host")
      requests[#requests + 1] = { method, params.operation }
      if params.operation == "open" then
        local snapshot = { document = params.document, revision = 1, block = {
          { id = "source", text = { "captured source" }, metadata = { target = {}, decoration = {}, editable_region = {} } },
        } }
        if method == "repository.status.document" then callback(status_fixture.snapshot(params.document, { revision = 1 }))
        else callback({ title = "HEAD", object = "HEAD", revision = "HEAD", snapshot = snapshot, more = false }) end
      elseif params.operation == "refresh" then delayed = callback
      elseif params.operation == "close_view" then callback(nil)
      else callback({}) end
    end,
  }
  local status = require("forge.status")
  local source = require("forge.source_document")
  local parent = status.open({ workspace = vim.fn.getcwd() })
  wait_until(function() return parent.replica.status == "Applied" and not parent.request_active end,
    "status document did not apply its first snapshot")
  local child = source.open({ workspace = vim.fn.getcwd(), path = "history.txt", revision = "HEAD" })
  wait_until(function() return vim.api.nvim_get_current_buf() == child.replica.buffer end,
    "source document did not become the current buffer")
  accepting = false
  local before = #requests
  source.close(child)
  wait_until(function() return vim.api.nvim_get_current_buf() == parent.replica.buffer end,
    "closing the source did not redisplay the status document")
  local settled = false
  vim.schedule(function() settled = true end)
  wait_until(function() return settled end, "source close did not settle")
  assert(#requests == before, "source close or status redisplay contacted a dead host")
  notices:assert_none()
  generation, accepting = 2, true
  status.demand(parent)
  status.refresh(parent)
  wait_until(function() return #notices > 0 end, "stale status refresh did not report the replaced host")
  assert(notices[#notices].message:find("refresh or reopen", 1, true))
  assert(#requests == before, "stale status request reached the replacement host")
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
  assert(delayed)
  generation = 3
  delayed({ document = replacement.document, base = 1, next = 2 })
  wait_until(function() return not replacement.request_active end, "old-generation refresh response did not settle")
  assert(replacement.replica.revision == 1, "old-generation response modified the replica")
  status.close(replacement)
  wait_until(function() return not replacement.request_active end, "closing the replacement status did not settle")
  local late_source = source.open({ workspace = vim.fn.getcwd(), path = "late.txt", revision = "HEAD" })
  generation = 4
  wait_until(function() return not late_source.active end, "late source open did not settle after host collection")
  assert(late_source.replica.status == "Closed", "late source open remained usable after host collection")
  assert(next(subscription) == nil, "closed status retained its document subscription")
end

T["visual_line_with_gutter_highlights_wrapped_diff_padding"] = function()
  local child = MiniTest.new_child_neovim()
  child.start({ "-u", "NONE", "-i", "NONE" })
  MiniTest.finally(function() pcall(child.stop) end)
  child.api.nvim_ui_attach(48, 16, { rgb = true })
  child.lua([[vim.api.nvim__inspect_cell(1, 0, 0)]])
  local source = "    nested " .. string.rep("word ", 10) .. "tail"
  local prefix = "    8  +    "
  child.lua([[
    local runtime, source, prefix = ...
    vim.opt.rtp:prepend(runtime)
    local replica = require("forge.buffer")
    local owner = replica.open("selected-diff")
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
    commands.attach_selection(owner, { normalize = true }).start()
    assert(vim.deep_equal(commands.selection_lines(owner), { prefix .. source }))
  ]], { vim.fs.normalize(vim.fn.fnamemodify("nvim", ":p")), source, prefix })
  local function backgrounds()
    return child.lua([[
      vim.cmd("redraw!")
      local function background(row, column)
        return vim.api.nvim__inspect_cell(1, row - 1, column - 1)[2].background or -1
      end
      return { background(1, 6), background(1, 14), background(1, 18),
        background(2, 14), background(2, 45), background(3, 14) }
    ]])
  end
  local visual, added = 0x123456, 0x002800
  MiniTest.expect.equality(backgrounds(), { visual, visual, visual, visual, visual, added })
  child.type_keys("<Esc>")
  MiniTest.expect.equality(backgrounds(), { added, added, added, added, added, added })
  child.type_keys("V")
  local native = backgrounds()
  MiniTest.expect.equality({ native[2], native[3], native[4], native[6] }, { visual, visual, visual, added })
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

T["wrapped_source_does_not_repeat_line_number"] = function()
  local runtime = vim.fs.normalize(vim.fn.fnamemodify("nvim", ":p"))
  local child = MiniTest.new_child_neovim()
  child.start({ "-u", "NONE", "-i", "NONE" })
  MiniTest.finally(function() pcall(child.stop) end)
  child.api.nvim_ui_attach(44, 16, { rgb = true })
  child.lua([[
    local runtime = ...
    vim.opt.rtp:prepend(runtime)
    vim.o.laststatus, vim.o.showtabline, vim.o.showmode, vim.o.ruler = 0, 0, false, false
    _G.fixture = require("forge.buffer").open("render-prefix")
    vim.api.nvim_set_current_buf(fixture.buffer)
    vim.wo.number, vim.wo.relativenumber, vim.wo.signcolumn, vim.wo.foldcolumn = false, false, "no", "0"
    vim.wo.linebreak, vim.wo.breakindent = true, true
    vim.api.nvim_set_hl(0, "Normal", { fg = 0xffffff, bg = 0x000000 })
    vim.api.nvim_set_hl(0, "DiffAdd", { fg = 0x00ff00, bg = 0x002800 })
  ]], { runtime })
  for _, width in ipairs({ 32, 60 }) do
    child.api.nvim_ui_try_resize(width, 16)
    for _, wrapped in ipairs({ false, true }) do
      for _, indent in ipairs({ 2, 4, 6 }) do
        child.lua([[
          local indent, wrapped = ...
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
          assert(require("forge.buffer").apply_snapshot(fixture, { document = fixture.document,
            revision = (fixture.revision or 0) + 1, block = { { id = "source", text = text, metadata = metadata } } }).kind == "Applied")
          vim.cmd("normal! gg0")
          vim.cmd("redraw!")
        ]], { indent, wrapped })
        local screenshot = child.get_screenshot()
        local screen = {}
        for row = 1, 4 do screen[row] = table.concat(screenshot.text[row]) end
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
  local child = MiniTest.new_child_neovim()
  child.start({ "-u", "NONE", "-i", "NONE" })
  MiniTest.finally(function() pcall(child.stop) end)
  child.api.nvim_ui_attach(56, 16, { rgb = true })
  child.lua([[
    vim.opt.rtp:prepend(...)
    local replica = require("forge.buffer")
    local layout = require("forge.views.harness.layout")
    local owner = replica.open("wrapped-transcript-diff")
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
    local selection = commands.attach_selection(owner, { normalize = true })
    vim.api.nvim_win_set_cursor(0, { 1, 0 })
    selection.start()
    assert(commands.selection_lines(owner)[1] == string.rep(" ", indent) .. gutter .. source)
    selection.close()
    vim.cmd("normal! \27")
  ]], { vim.fs.normalize(vim.fn.fnamemodify("nvim", ":p")) })
  for _, width in ipairs({ 56, 80 }) do
    child.api.nvim_ui_try_resize(width, 16)
    local screen = child.get_screenshot()
    local first = table.concat(screen.text[1])
    local continuation = table.concat(screen.text[2])
    local code_column = assert(first:find("START", 1, true), first)
    assert(first:find("19  +", 1, true), first)
    assert(continuation:find("word", 1, true) == code_column, first .. "\n" .. continuation)
    assert(not continuation:find("19  +", 1, true), continuation)
    assert(screen.attr[1][code_column - 1] == screen.attr[2][code_column - 1], "wrapped padding lost its diff background")
    assert(screen.attr[1][code_column] ~= screen.attr[1][code_column + #"START "], "intraline background hid the syntax color")
    assert(screen.attr[1][code_column + #"START "] ~= screen.attr[1][code_column + #"START word "], "missing intraline background")
  end
end

return T
