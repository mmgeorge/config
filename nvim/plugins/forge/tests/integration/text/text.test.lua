local MiniTest = require("mini.test")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local wait_until = dofile("nvim/plugins/forge/tests/support/wait.lua")
local temp = dofile("nvim/plugins/forge/tests/support/temp.lua")
local text_fixture = dofile("nvim/plugins/forge/tests/support/text_fixture.lua")

local buffer = dofile("nvim/plugins/forge/tests/support/buffer.lua")
local harper_server = dofile("nvim/plugins/forge/tests/support/harper_server.lua")
local mock_client = dofile("nvim/plugins/forge/tests/support/mock_client.lua")
local notify = dofile("nvim/plugins/forge/tests/support/notify.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local eq = MiniTest.expect.equality

local function stop_harper()
  for _, client in ipairs(vim.lsp.get_clients({ name = "harper_ls" })) do
    pcall(client.stop, client, true)
  end
end

local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["personal spelling files share the user directory and start empty"] = function()
  local home = temp.directory("vocabulary")
  stub(vim.env, "XDG_CONFIG_HOME", home)
  local words = require("forge.text.wordlist")
  local rules = require("forge.text.harper_rules")
  local spell = vim.fs.joinpath(home, "forge", "spell")
  eq(words.default_path, vim.fs.joinpath(spell, "en-US.txt"))
  eq(rules.default_path, vim.fs.joinpath(spell, "harper-rules.json"))
  eq(vim.fn.filereadable(words.programming_path), 1)
  local done, failure
  words.load(words.default_path, function(terms, err) done, failure = terms, err end)
  wait_until(function() return done or failure end, "dictionary load stalled")
  eq(failure, nil)
  eq(done, {})
  eq(vim.fn.isdirectory(spell), 0)
  done = false
  words.add(words.default_path, "seagrass", function(err) done, failure = true, err end)
  wait_until(function() return done end, "dictionary write stalled")
  eq(failure, nil)
  eq(vim.trim(table.concat(vim.fn.readfile(words.default_path), "\n")), "seagrass")
  done = false
  rules.disable(rules.default_path, "GardenRule", function(err) done, failure = true, err end)
  wait_until(function() return done end, "rule write stalled")
  eq(failure, nil)
  eq(vim.json.decode(table.concat(vim.fn.readfile(rules.default_path))), { GardenRule = false })
end

T["shared permissions take precedence without losing an existing profile"] = function()
  local home = temp.directory("policy")
  local editor = vim.fs.joinpath(home, "editor")
  stub(vim.env, "XDG_CONFIG_HOME", home)
  local stdpath = vim.fn.stdpath
  stub(vim.fn, "stdpath", function(kind) return kind == "config" and editor or stdpath(kind) end)
  local config = require("forge.infra.user_config")
  local current = vim.fs.joinpath(home, "forge", "permissions.json")
  local previous = vim.fs.joinpath(editor, "forge", "permissions.json")
  eq(config.permission_file(), current)
  vim.fn.mkdir(vim.fs.dirname(previous), "p")
  vim.fn.writefile({ "{}" }, previous)
  eq(config.permission_file(), previous)
  vim.fn.mkdir(vim.fs.dirname(current), "p")
  vim.fn.writefile({ "{}" }, current)
  eq(config.permission_file(), current)
end

T["harper_rules"] = function()
  local root = temp.directory("harper-rules")
  vim.fn.mkdir(root .. "/first", "p")
  vim.fn.mkdir(root .. "/second", "p")
  local path = root .. "/rules.json"
  vim.fn.writefile({ "{}" }, path)
  local notices = notify.capture()
  local rule_buffers = {}
  MiniTest.finally(stop_harper)
  do
    harper_server.install()
    local previous
    previous = stub(vim.fn, "stdpath", function(kind) return kind == "cache" and root or previous(kind) end)
    require("forge").setup({ text_correction = { enabled = false }, harper = {
      enabled = true, cmd = { vim.v.progpath }, disabled_rules = path,
      settings = { linters = { SpellCheck = true } },
    } })
    for _, project in ipairs({ "first", "second" }) do
      local buffer = vim.api.nvim_create_buf(true, false)
      vim.api.nvim_buf_set_name(buffer, root .. "/" .. project .. "/text.md")
      vim.b[buffer].forge_workspace = root .. "/" .. project
      vim.api.nvim_buf_set_lines(buffer, 0, -1, false, { "The the sentence.", "Use teh spelling." })
      vim.bo[buffer].filetype = "markdown"
      rule_buffers[#rule_buffers + 1] = buffer
    end
  end
  wait_until(function()
    for _, buffer in ipairs(rule_buffers) do
      local found = false
      for _, diagnostic in ipairs(vim.diagnostic.get(buffer)) do
        if diagnostic.code == "RepeatedWords" then found = true end
      end
      if not found then return false end
    end
    return true
  end, "Harper did not publish rule identifiers in both projects", { timeout_ms = 4000 })
  local rule_error, rule_actions
  do
    local buffer = rule_buffers[1]
    local client = assert(vim.lsp.get_clients({ bufnr = buffer, name = "harper_ls" })[1])
    local other = assert(vim.lsp.get_clients({ bufnr = rule_buffers[2], name = "harper_ls" })[1])
    assert(client.id ~= other.id, "fixture did not create independent project clients")
    client:request("textDocument/codeAction", {
      textDocument = { uri = vim.uri_from_bufnr(buffer) },
      range = { start = { line = 0, character = 4 }, ["end"] = { line = 0, character = 4 } },
      context = { diagnostics = {} },
    }, function(error, actions) rule_error = error rule_actions = actions end, buffer)
  end
  wait_until(function() return rule_actions ~= nil end,
    "Harper did not answer the rule code action request", { timeout_ms = 3000 })
  do
    assert(not rule_error, vim.inspect(rule_error))
    local selected
    for _, action in ipairs(rule_actions) do
      if action.title == 'Disable Harper rule "RepeatedWords" globally' then selected = action end
    end
    assert(selected, vim.inspect(rule_actions))
    local client = assert(vim.lsp.get_clients({ bufnr = rule_buffers[1], name = "harper_ls" })[1])
    client.commands[selected.command.command](selected.command)
  end
  wait_until(function()
    for _, buffer in ipairs(rule_buffers) do
      local client = vim.lsp.get_clients({ bufnr = buffer, name = "harper_ls" })[1]
      if client.settings["harper-ls"].linters.RepeatedWords ~= false then return false end
      local other_rule = false
      for _, diagnostic in ipairs(vim.diagnostic.get(buffer)) do
        if diagnostic.code == "RepeatedWords" then return false end
        if diagnostic.code == "SpellCheck" then other_rule = true end
      end
      if not other_rule then return false end
    end
    return true
  end, "Disabling a rule did not refresh both clients while preserving other rules", { timeout_ms = 4000,
    context = function()
      local result = { errors = notices:messages(), buffers = {} }
      for _, buffer in ipairs(rule_buffers) do
        local client = vim.lsp.get_clients({ bufnr = buffer, name = "harper_ls" })[1]
        result.buffers[#result.buffers + 1] = {
          diagnostics = vim.diagnostic.get(buffer), linters = client and client.settings["harper-ls"].linters,
        }
      end
      return vim.inspect(result)
    end })
  assert(vim.json.decode(table.concat(vim.fn.readfile(path), "\n")).RepeatedWords == false)
  do
    local buffer = rule_buffers[1]
    local harper = require("forge.text.harper")
    local client = vim.lsp.get_clients({ bufnr = buffer, name = "harper_ls" })[1]
    harper.detach(buffer)
    client:stop()
    harper.attach(buffer, { kind = "markdown", root = root .. "/first" })
  end
  wait_until(function()
    local client = vim.lsp.get_clients({ bufnr = rule_buffers[1], name = "harper_ls" })[1]
    return client and client.initialized and client.settings["harper-ls"].linters.RepeatedWords == false
  end, "A new Harper client did not load persisted rules", { timeout_ms = 4000 })
  do
    vim.fn.writefile({ "{}" }, path)
    vim.api.nvim_exec_autocmds("BufWritePost", { pattern = path })
  end
  wait_until(function()
    for _, buffer in ipairs(rule_buffers) do
      local found = false
      for _, diagnostic in ipairs(vim.diagnostic.get(buffer)) do
        if diagnostic.code == "RepeatedWords" then found = true end
      end
      if not found then return false end
    end
    return true
  end, "Removing a disabled rule did not restore diagnostics", { timeout_ms = 4000 })
  notices:assert_none()
end

T["harper_scopes"] = function()
  MiniTest.finally(stop_harper)
  vim.opt.runtimepath:append(vim.fs.joinpath(vim.fn.stdpath("data"), "site"))
  local function prepare(lines,filetype,native)
    local buffer=vim.api.nvim_create_buf(true,false)
    vim.api.nvim_set_current_buf(buffer)
    vim.api.nvim_buf_set_name(buffer,(filetype=='ForgeHarnessInput' or native)
      and 'ForgeFixture://'..buffer or vim.fn.tempname()..'.'..filetype)
    vim.api.nvim_buf_set_lines(buffer,0,-1,false,lines)
    if filetype=='ForgeHarnessInput' then vim.bo.buftype='nofile' end
    vim.bo.filetype=filetype
    if filetype=='ForgeHarnessInput' then vim.api.nvim_buf_set_name(buffer,'HarnessInput://renamed-'..buffer) end
    if filetype=='lua' or filetype=='unknown-code' then
      vim.treesitter.start(buffer,'lua')
      vim.treesitter.get_parser(buffer,'lua'):parse()
    end
    if native then
      local draft=require('forge.editable').new('harper-draft')
      require('forge.editable').register(draft,'body',0)
      require('forge.editable').attach(draft,buffer,{body={start={row=1,column=0},finish={row=1,column=#lines[2]}}},{notice=error})
    end
  end
  local function expect_row(row)
    wait_until(function()
      for _, diagnostic in ipairs(vim.diagnostic.get(0)) do
        if diagnostic.code == "RepeatedWords" and diagnostic.lnum == row then return true end
      end
      return false
    end,'Harper did not report the eligible row '..row,{timeout_ms=4000})
    local diagnostics = vim.diagnostic.get(0)
    for _,diagnostic in ipairs(diagnostics) do assert(diagnostic.lnum==row,vim.inspect(diagnostics)) end
  end
  do
    harper_server.install()
    require('forge').setup({text_correction={enabled=false},harper={enabled=true,cmd={vim.v.progpath}}})
  end
  prepare({'local code = "This is the the sentence."','-- Café 😀. This is the the sentence.'},'lua')
  expect_row(1)
  prepare({'local code = "This is the the sentence."','-- This is the the sentence.'},'unknown-code')
  expect_row(1)
  prepare({'/config the the','This is the the sentence.','```lua','the the','```'},'ForgeHarnessInput')
  expect_row(1)
  prepare({'This is the the sentence.','# This is the the generated text.','# ------------------------ >8 ------------------------','# the the'},'gitcommit')
  expect_row(0)
  prepare({'Read-only the the header','This is the the sentence.','Read-only the the footer'},'forge',true)
  expect_row(1)
  local harper_readonly_actions, harper_stale_actions
  do
    local client=assert(vim.lsp.get_clients({bufnr=0,name='harper_ls'})[1])
    client:request('textDocument/codeAction',{textDocument=vim.lsp.util.make_text_document_params(),
      range={start={line=0,character=0},['end']={line=0,character=23}},context={diagnostics={}}},
      function(error,result)harper_readonly_actions=result end,0)
  end
  wait_until(function() return harper_readonly_actions ~= nil end,
    'Harper did not answer the read-only code action request')
  assert(#harper_readonly_actions==0,'read-only content exposed a code action')
  do
    local client=assert(vim.lsp.get_clients({bufnr=0,name='harper_ls'})[1])
    client:request('textDocument/codeAction',{textDocument=vim.lsp.util.make_text_document_params(),
      range={start={line=1,character=8},['end']={line=1,character=15}},context={diagnostics={}}},
      function(error,result)harper_stale_actions=result end,0)
  end
  wait_until(function() return harper_stale_actions ~= nil end,
    'Harper did not answer the stale code action request',{timeout_ms=3000})
  do
    assert(#harper_stale_actions>0)
    local client=assert(vim.lsp.get_clients({bufnr=0,name='harper_ls'})[1])
    local action=harper_stale_actions[1]
    vim.api.nvim_buf_set_text(0,1,0,1,0,{'Changed '})
    client.commands[action.command.command](action.command,{client_id=client.id,bufnr=vim.api.nvim_get_current_buf()})
  end
  MiniTest.expect.equality(buffer.text(0),
    'Read-only the the header\nChanged This is the the sentence.\nRead-only the the footer')
  local long={}
  for row=1,9000 do long[row]='Ordinary sentence.' end
  long[#long+1]='This is the the sentence.'
  prepare(long,'markdown')
  expect_row(9000)
end

local function expect_request(fixture, count)
  fixture.until_condition(function() return #fixture.requests == count end,
    "correction request " .. count .. " was not sent")
end

T["async_lifecycle"] = function()
  local host = mock_client.new()
  local fixture = text_fixture.open()
  fixture.hold = true
  text_fixture.run(function()
    fixture.type("iPlease recieve ")
    expect_request(fixture, 1)
    fixture.type("teh ")
    expect_request(fixture, 2)
    fixture.reply(2)
    fixture.reply(1)
    fixture.wait("Please recieve the ")

    fixture.type("recieve ")
    expect_request(fixture, 3)
    host.generation = host.generation + 1
    fixture.reply(3)
    fixture.wait("Please recieve the recieve ")

    fixture.type("teh ")
    expect_request(fixture, 4)
    fixture.reply(4, { profile_revision = "obsolete" })
    fixture.wait("Please recieve the recieve teh ")

    fixture.type("<BS>")
    fixture.wait("Please recieve the recieve teh")
    fixture.type(" ")
    expect_request(fixture, 5)
    fixture.reply(5, { profile = "other-project" })
    fixture.wait("Please recieve the recieve teh ")
  end)
  fixture.notices:assert_none()
end

T["eligibility"] = function()
  local fixture = text_fixture.open()
  vim.opt.runtimepath:append(vim.fs.joinpath(vim.fn.stdpath("data"), "site"))
  buffer.set(0, { 'local name = "recieve"', "-- Please recieve" })
  vim.bo.filetype = "lua"
  vim.treesitter.start(0, "lua")
  vim.api.nvim_win_set_cursor(0, { 2, 16 })
  text_fixture.run(function()
    fixture.type("A ")
    fixture.wait('local name = "recieve"\n-- Please receive ')
    local requests = #fixture.requests
    fixture.type("<Esc>")
    vim.api.nvim_win_set_cursor(0, { 1, 20 })
    fixture.type("A ")
    fixture.wait('local name = "recieve" \n-- Please receive ')
    eq(#fixture.requests, requests)

    fixture.type("<Esc>")
    buffer.set(0, { 'local value = "untouched" -- Please recieve' })
    fixture.type("A ")
    fixture.wait('local value = "untouched" -- Please receive ')
    eq(fixture.requests[#fixture.requests].occurrence.context.text, "Please recieve ")

    fixture.type("<Esc>")
    buffer.set(0, { "Read-only recieve", "Please recieve" })
    vim.bo.filetype = "forge"
    require("forge.text").attach(vim.api.nvim_get_current_buf(), { kind = "native", guard = function(first, last)
      return first.row == 1 and last.row == 1
    end })
    vim.api.nvim_win_set_cursor(0, { 2, 13 })
    fixture.type("A ")
    fixture.wait("Read-only recieve\nPlease receive ")
    requests = #fixture.requests
    fixture.type("<Esc>")
    vim.api.nvim_win_set_cursor(0, { 1, 16 })
    fixture.type("A ")
    fixture.wait("Read-only recieve \nPlease receive ")
    eq(#fixture.requests, requests)
  end)
end

T["plan_review_prompts"] = function()
  local fixture = text_fixture.open()
  local review_buf, review_win = vim.api.nvim_get_current_buf(), vim.api.nvim_get_current_win()
  vim.bo[review_buf].filetype = "forge"
  require("forge.draft_comments").attach(review_buf, review_win, { "Proposed change" }, {},
    { markdown = true, popup_input = true })
  local review_harness = {
    session = { id = "review", provider = "mock", model = "mock-model" },
    model_provider = "mock", model_list = { { id = "mock-model" } },
    capability = { model_selection = true },
  }
  local host = mock_client.new()
  host:respond("provider.model.pin.list", {})
  text_fixture.run(function()
    for _, question in ipairs({ true, false }) do
      vim.api.nvim_win_set_cursor(0, { 1, 0 })
      local target = assert(require("forge.draft_comments").input_target(review_buf))
      require("forge.shared.comment_input").open(target, question, function() end, review_harness)
      fixture.type("i ")
      fixture.wait("I ")
      fixture.type("recieve ")
      fixture.wait("I receive ")
      fixture.type("<CR>")
      fixture.wait("I receive \n")
      if question then
        fixture.type("/model<CR>")
        fixture.until_condition(function()
          local picker = require("forge.views.picker")._state_for_test()
          return picker and picker.spec.page_list[1].id == "model" and vim.api.nvim_get_mode().mode == "n"
        end, "typing /model did not open the model picker")
        fixture.type("q")
        fixture.wait("I receive \n")
        fixture.until_condition(function() return vim.api.nvim_get_mode().mode == "i" end,
          "closing the model picker did not restore Insert mode")
      end
      fixture.type("<C-c>")
      fixture.until_condition(function() return vim.api.nvim_get_current_buf() == review_buf end,
        "closing the prompt did not restore the review buffer")
    end
  end)
end

T["comment_context"] = function()
  local fixture = text_fixture.open()
  vim.opt.runtimepath:append(vim.fs.joinpath(vim.fn.stdpath("data"), "site"))
  text_fixture.run(function()
    for _, case in ipairs({
      { filetype = "lua", lines = { "-- The brown fox did a thing", "-- that" },
        context = "The brown fox did a thing that " },
      { filetype = "typescript", lines = { "// The brown fox did a thing", "// that" },
        context = "The brown fox did a thing that " },
      { filetype = "typescript", lines = { "/* The brown fox did a thing", " * that", " * continues here. */" },
        context = "The brown fox did a thing that  continues here." },
      { filetype = "markdown", lines = { "The brown fox did a thing", "that" },
        context = "The brown fox did a thing\nthat " },
    }) do
      buffer.set(0, case.lines)
      vim.bo.filetype = case.filetype
      vim.treesitter.start(0, case.filetype)
      vim.api.nvim_win_set_cursor(0, { 2, #case.lines[2] - 1 })
      local request_count = #fixture.requests
      fixture.type("A ")
      expect_request(fixture, request_count + 1)
      local context = fixture.requests[request_count + 1].occurrence.context
      eq(context.text, case.context)
      eq(context.text:sub(context.target.start + 1, context.target["end"]), "that")
      fixture.type("<Esc>")
    end
  end)
  fixture.notices:assert_none()
end

T["camel_case_rejection_preserves_one_occurrence"] = function()
  local fixture = text_fixture.open()
  fixture.hold = true
  text_fixture.run(function()
    fixture.type("itesstWriter ")
    expect_request(fixture, 1)
    fixture.reply(1, { decision = "replace", replacement = "testWriter" })
    fixture.wait("testWriter ")
    fixture.type("<BS>")
    fixture.wait("tesstWriter")
    fixture.type(" ")
    fixture.wait("tesstWriter ")
    fixture.type("tesstWriter ")
    expect_request(fixture, 2)
    fixture.reply(2, { decision = "replace", replacement = "testWriter" })
    fixture.wait("tesstWriter testWriter ")
  end)
  fixture.notices:assert_none()
end

T["punctuation_preserves_typed_spacing"] = function()
  local fixture = text_fixture.open()
  fixture.hold = true
  text_fixture.run(function()
    for index, punctuation in ipairs({ ".", ",", ";", ":", "!", "?" }) do
      fixture.type("<Esc>")
      buffer.set(0, { "Please recieve  " })
      fixture.type("A")
      fixture.until_condition(function() return vim.api.nvim_get_mode().mode == "i" end,
        "expected Insert mode")
      fixture.type(punctuation)
      expect_request(fixture, index)
      fixture.reply(index)
      eq(buffer.text(0), "Please receive  " .. punctuation)
      fixture.type("<BS>")
      fixture.wait("Please recieve  ")
      fixture.type(punctuation)
      fixture.wait("Please recieve  " .. punctuation)
    end
    fixture.notices:assert_none()
  end)
end

T["slash_waits_for_a_space"] = function()
  local fixture = text_fixture.open()
  text_fixture.run(function()
    fixture.type("iReady/")
    fixture.wait("Ready/")
    fixture.type(" now<Esc>")
    eq(buffer.text(0), "Ready? now")
    fixture.type("u")
    eq(buffer.text(0), "")

    buffer.set(0, { "Ready now" })
    vim.api.nvim_win_set_cursor(0, { 1, 5 })
    fixture.type("i/<Esc>")
    eq(buffer.text(0), "Ready? now")
  end)
end

T["backspace_preserves_a_rejected_slash_on_retyping_space"] = function()
  local fixture = text_fixture.open()
  fixture.hold = true
  text_fixture.run(function()
    fixture.type("iOpen dirname/ ")
    fixture.wait("Open dirname? ")
    fixture.type("<BS>")
    fixture.wait("Open dirname/")
    fixture.type(" other/ <BS> Ready/ <Esc>")
    eq(buffer.text(0), "Open dirname/ other/ Ready? ")
  end)
end

T["space_after_slash_completes_the_word"] = function()
  local fixture = text_fixture.open()
  fixture.hold = true
  text_fixture.run(function()
    fixture.type("iPlease recieve/ ")
    expect_request(fixture, 1)
    eq(buffer.text(0), "Please recieve? ")
    fixture.reply(1)
    eq(buffer.text(0), "Please receive? ")
    fixture.type("<BS>")
    fixture.wait("Please recieve?")
  end)
end

T["space_after_slash_requires_an_adjacent_letter_in_prose"] = function()
  local fixture = text_fixture.open()
  fixture.hold = true
  text_fixture.run(function()
    for _, case in ipairs({
      { "OK", "OK? " },
      { "1 ", "1 / " },
      { "ready ", "ready / " },
      { "row1", "row1/ " },
      { "row_", "row_/ " },
      { "", "/ " },
      { "`oak", "`oak/ " },
      { "notes/oak", "notes/oak/ " },
      { "Open .foo", "Open .foo/ " },
      { "Open foo/test", "Open foo/test/ " },
      { "https://example.org/oak", "https://example.org/oak/ " },
    }) do
      buffer.set(0, { case[1] })
      fixture.type("A/ <Esc>")
      eq(buffer.text(0), case[2], { fail_reason = "slash and space typed after " .. vim.inspect(case[1]) })
    end
  end)
end

T["non_space_input_preserves_slashes"] = function()
  local fixture = text_fixture.open()
  text_fixture.run(function()
    fixture.type("inotes/oak<CR>Ready/<CR>Ready/<Tab><Esc>")
    eq(buffer.text(0), "notes/oak\nReady/\nReady/\t")
  end)
end

T["stale_reply"] = function()
  local fixture = text_fixture.open()
  fixture.hold = true
  text_fixture.run(function()
    fixture.type("iPlease recieve ")
    expect_request(fixture, 1)
    fixture.type("more")
    fixture.wait("Please recieve more")
    fixture.reply(1)
    fixture.wait("Please recieve more")

    fixture.type(" recieve ")
    expect_request(fixture, 2)
    fixture.type("<BS>")
    fixture.wait("Please recieve more recieve")
    fixture.reply(2)
    fixture.wait("Please recieve more recieve")

    fixture.type(" teh ")
    expect_request(fixture, 3)
    require("forge.text").invalidate(vim.api.nvim_get_current_buf())
    fixture.reply(3)
    fixture.wait("Please recieve more recieve teh ")
  end)
  fixture.notices:assert_none()
end

return T
