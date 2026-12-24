local MiniTest = require("mini.test")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local mock_client = dofile("nvim/plugins/forge/tests/support/mock_client.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local wait_until = dofile("nvim/plugins/forge/tests/support/wait.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

---@return table
local function table_block()
  return mock_client.recording("mapped-markdown.json")
end

local function open_transcript(document_request)
  local rpc = require("forge.rpc")
  local mock = mock_client.new()
  mock:handle(rpc.active.document, function(request)
    local params = request.spec.params
    local operation = params.operation
    local result
    if operation == "open" or operation == "sync" then
      result = document_request(params)
      result.status = { document = params.document .. ":status", revision = 0, block = {} }
    elseif operation == "node" or operation == "input" then
      result = document_request(params)
    elseif operation == "close" or operation == "open_view" or operation == "close_view" or operation == "resize" then
      result = {}
    else
      error("unexpected transcript operation " .. tostring(operation))
    end
    vim.schedule(function() request:reply(result) end)
  end)
  local transcript, window, composer, composer_window = require("forge.views.harness.layout").open("mapped-table")
  local owner = require("forge.views.harness.transcript_view").open({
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

  local temp = dofile("nvim/plugins/forge/tests/support/temp.lua")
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

return T
