local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local mock_client = dofile("nvim/lua/forge/tests/support/mock_client.lua")
local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

---@return table
local function table_block()
  local path = "nvim/lua/forge/tests/fixtures/protocol/mapped-markdown.json"
  return vim.fn.json_decode(table.concat(vim.fn.readfile(path), "\n"))
end

local function open_transcript(document_request)
  local client = require("forge.client")
  stub(client, "host_is_accepting", function() return true end)
  mock_client.respond({
    ["session.active.document"] = function(spec, reply)
      local params = spec.params
      local result = document_request(params)
      if params.operation == "open" or params.operation == "sync" then
        result.status = { document = params.document .. ":status", revision = 0, block = {} }
      end
      vim.schedule(function() reply(result) end)
    end,
  }, { unknown = "record" })
  local transcript, window, composer, composer_window = require("forge.views.harness.layout").open("mapped-table")
  local owner = require("forge.views.harness.presentation").open({
    session_id = "mapped-table", transcript_buffer = transcript, transcript_window = window,
    composer_buffer = composer, composer_window = composer_window, read_only = true,
    is_alive = function() return true end,
  }, function(opened, failure) assert(opened, failure) end)
  wait_until(function() return owner.ready end, "mapped transcript did not open")
  MiniTest.finally(function() pcall(owner.close) end)
  return owner, transcript, window, composer_window
end

T["generated_transcript_works_without_markdown_plugin"] = function()
  stub(package.preload, "render-markdown", function() error("Forge loaded the Markdown plugin") end)
  stub(vim.treesitter, "get_parser", function() error("Forge opened an editor parser") end)
  local table_body = table_block()
  local node = { id = table_body.id, kind = "message", lifecycle = "settled", display = "heading",
    default_display = "heading", generation = 1, more = false, content_revision = 1,
    loaded_rows = 1, loaded_bytes = 9, order = 0 }
  local preview = { id = table_body.id, text = { "Table response" }, metadata = {
    node = node, decoration = {}, target = {}, editable_region = {},
  } }
  local history = { id = "history", text = {}, metadata = { decoration = {}, target = {}, editable_region = {} } }
  for row = 1, 80 do history.text[row] = "Earlier response " .. row end
  local expanded = false
  local owner, transcript, window = open_transcript(function(params)
    if params.operation == "node" then
      eq({ params.node, params.action, params.expanded }, { table_body.id, "set_expansion", true })
      expanded = true
      return {}
    end
    return { [params.operation == "open" and "transcript" or "snapshot"] = {
      document = params.document, revision = expanded and 1 or 0,
      block = { history, expanded and table_body or preview },
    } }
  end)
  vim.api.nvim_set_current_win(window)
  vim.cmd.normal({ args = { "G" }, bang = true })
  eq(vim.api.nvim_buf_get_lines(transcript, #history.text, -1, false), preview.text)
  owner.set_section(table_body.id, true)
  wait_until(function() return owner.transcript.revision == 1 end, "the expanded table did not publish")
  eq(vim.api.nvim_buf_get_lines(transcript, #history.text, -1, false), table_body.text)
  vim.api.nvim_win_set_cursor(window, { #history.text + 4, 12 })
  vim.cmd.normal({ args = { "vj2l\"ay" }, bang = true })
  eq(vim.fn.getreg("a"), "one two")
  eq(vim.fn.getregtype("a"), "v")

  -- Appending to a named characterwise register keeps the preceding content.
  vim.api.nvim_win_set_cursor(window, { #history.text + 4, 12 })
  vim.cmd.normal({ args = { "vj2l\"Ay" }, bang = true })
  eq(vim.fn.getreg("a"), "one twoone two")

  -- Selection direction does not change the source order of the copied fragments.
  vim.api.nvim_win_set_cursor(window, { #history.text + 5, 14 })
  vim.cmd.normal({ args = { "vk2h\"by" }, bang = true })
  eq(vim.fn.getreg("b"), "one two")

  -- A characterwise selection across columns retains native row and border bytes.
  vim.api.nvim_win_set_cursor(window, { #history.text + 4, 4 })
  vim.cmd.normal({ args = { "vj8l\"cy" }, bang = true })
  eq(vim.fn.getreg("c", 0, true), { table_body.text[4]:sub(5), table_body.text[5]:sub(1, 15) })

  local temp = dofile("nvim/lua/forge/tests/support/temp.lua")
  stub(package.loaded, "markdown_math.display_handler", {})
  local ignore = require("plugins.markdown")[1].opts().ignore
  local path = temp.file("ordinary.md", { "**File-backed Markdown**" })
  local file = vim.fn.bufadd(path)
  vim.fn.bufload(file)
  eq(ignore(file), false)
  eq(ignore(transcript), true)
end

T["live_tail_with_wrapped_table"] = function()
  local table_body = table_block()
  local link = { id = "table-link", range = table_body.metadata.markdown_segment[4].display }
  table_body.metadata.target = { link }
  local revision = 0
  local owner, transcript, window, composer = open_transcript(function(params)
    if params.operation == "input" then
      eq(params.input.target, link.id)
      return { kind = "url", url = "https://example.com" }
    end
    local rows = {}
    for index = 1, 80 + revision do rows[index] = "Earlier response " .. index end
    local blocks = {
      { id = "history", text = rows, metadata = { target = {}, decoration = {}, editable_region = {} } },
      { id = "exchange", text = { "Thinking " .. revision .. "s" }, metadata = {
        target = {}, decoration = {}, editable_region = {},
        node = { id = "exchange", kind = "exchange", lifecycle = "live", display = "full",
          default_display = "full", generation = 1, more = false, content_revision = revision,
          loaded_rows = 1, loaded_bytes = 12, order = 0 },
      } },
      table_body,
    }
    return { [params.operation == "open" and "transcript" or "snapshot"] = {
      document = params.document, revision = revision, block = blocks,
    } }
  end)
  vim.api.nvim_set_current_win(composer)
  revision = 1
  owner.sync()
  wait_until(function() return owner.transcript.revision == revision and not owner.syncing end, "table update did not settle")
  vim.cmd.redraw()
  local last = vim.api.nvim_buf_line_count(transcript)
  eq(vim.api.nvim_get_current_win(), composer)
  eq(vim.fn.screenpos(window, last, 1).row,
    vim.api.nvim_win_get_position(window)[1] + vim.api.nvim_win_get_height(window))

  vim.api.nvim_set_current_win(window)
  vim.cmd.normal({ args = { "ggG" }, bang = true })
  local position = link.range.start
  vim.api.nvim_win_set_cursor(window, { last - #table_body.text + position.row + 1, position.column })
  local action
  owner.activate(function(value) action = value end)
  wait_until(function() return action ~= nil end, "the wrapped cell link did not activate")
  eq(action.url, "https://example.com")
  eq(vim.api.nvim_buf_get_lines(transcript, -#table_body.text - 1, -1, false), table_body.text)
end

-- requires-forge-host
T["wrapped_table_stays_rendered_under_the_cursor"] = function()
  local host = dofile("nvim/lua/forge/tests/support/host.lua")
  local temp = dofile("nvim/lua/forge/tests/support/temp.lua")
  local client = host.start({ config = true }).client
  require("forge").setup({ harness = { provider = "mock" } })
  stub(require("forge.harness.provider_preference"), "load", function() return "mock" end)
  vim.fn.chdir(temp.directory("wrapped-table-selection"))
  vim.o.columns = 76
  require("forge.views.harness").open()
  local state = require("forge.session").harness
  wait_until(function() return state.ready and state.presentation and state.presentation.ready end, "Harness did not start")
  local function request(method, params)
    local done, failure
    client.request({ session_id = state.session.id, method = method, params = params }, function(_, error)
      done, failure = true, error
    end)
    wait_until(function() return done end, method .. " did not finish")
    MiniTest.expect.equality(failure, nil)
  end
  local left = string.rep("Unrelated text ", 8) .. "leftmost"
  local right = "beginning " .. string.rep("selected phrase ", 8) .. "ending"
  request("session.active.provider.mock_response", { operation = "script", script = { steps = {
    { kind = "unclassified_message_start", item = "table",
      text = "| Left | Right |\n| --- | --- |\n| " .. left .. " | " .. right .. " |" },
    { kind = "message_completion", item = "table", content = "response" },
  }, terminal = "completed" } })
  request("session.active.prompt.submit", { text = "Show a table" })
  wait_until(function()
    local rows = vim.api.nvim_buf_get_lines(state.transcript_buf, 0, -1, false)
    return state.status.kind == "idle" and table.concat(rows, "\n"):find("ending", 1, true)
  end, "the mock response did not arrive")
  vim.api.nvim_set_current_win(state.transcript_win)
  local function table_positions()
    local first, last
    for row, line in ipairs(vim.api.nvim_buf_get_lines(state.transcript_buf, 0, -1, false)) do
      local start = line:find("beginning", 1, true)
      local finish = line:find("ending", 1, true)
      if start then first = { row, start - 1 } end
      if finish then last = { row, finish + #"ending" - 2 } end
    end
    return assert(first), assert(last)
  end
  local first, last = table_positions()
  MiniTest.expect.equality(last[1] > first[1], true)
  vim.api.nvim_win_set_cursor(0, first)
  vim.cmd("normal! v")
  vim.api.nvim_win_set_cursor(0, last)
  vim.o.columns = 64
  wait_until(function()
    local resized_first, resized_last = table_positions()
    return not vim.deep_equal(resized_first, first) or not vim.deep_equal(resized_last, last)
  end, "the table did not reflow")
  local resized_first, resized_last = table_positions()
  MiniTest.expect.equality(vim.api.nvim_win_get_cursor(0), resized_last)
  local anchor = vim.fn.getpos("v")
  MiniTest.expect.equality({ anchor[2], anchor[3] - 1 }, resized_first)
  vim.cmd.redraw()
  local last_row = vim.api.nvim_buf_get_lines(state.transcript_buf, resized_last[1] - 1, resized_last[1], true)[1]
  local border = vim.api.nvim_buf_get_lines(state.transcript_buf, resized_last[1], resized_last[1] + 1, true)[1]
  MiniTest.expect.equality(last_row:find("│", 1, true) ~= nil, true)
  MiniTest.expect.equality(border:find("└", 1, true) ~= nil, true)
  MiniTest.expect.equality(vim.fn.screenpos(0, resized_last[1], resized_last[2] + 1).row > 0, true)
  vim.cmd('normal! "ay')
  MiniTest.expect.equality(vim.fn.getreg("a"), right)
  MiniTest.expect.equality(vim.fn.getregtype("a"), "v")
  MiniTest.expect.equality(host.stop(), true)
end

return T
