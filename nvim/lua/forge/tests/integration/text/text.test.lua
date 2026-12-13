local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
local temp = dofile("nvim/lua/forge/tests/support/temp.lua")
local text_fixture = dofile("nvim/lua/forge/tests/support/text_fixture.lua")

local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["harper_rules"] = function()
  local root = temp.directory("harper-rules")
  vim.fn.mkdir(root .. "/first", "p")
  vim.fn.mkdir(root .. "/second", "p")
  local path = root .. "/rules.json"
  vim.fn.writefile({ "{}" }, path)
  local fixture = text_fixture.open()
  MiniTest.finally(function()
    pcall(fixture.exec, [[for _, client in ipairs(vim.lsp.get_clients({name="harper_ls"})) do client:stop(true) end]])
    pcall(fixture.close)
  end)
  fixture.exec([[
    local root, path = ...
    dofile("nvim/lua/forge/tests/support/harper_server.lua").install()
    local previous = vim.fn.stdpath
    vim.fn.stdpath = function(kind) return kind == "cache" and root or previous(kind) end
    require("forge").setup({ text_correction = { enabled = false }, harper = {
      enabled = true, cmd = { vim.v.progpath }, disabled_rules = path,
      settings = { linters = { SpellCheck = true } },
    } })
    rule_buffers = {}
    for _, project in ipairs({ "first", "second" }) do
      local buffer = vim.api.nvim_create_buf(true, false)
      vim.api.nvim_buf_set_name(buffer, root .. "/" .. project .. "/text.md")
      vim.b[buffer].forge_workspace = root .. "/" .. project
      vim.api.nvim_buf_set_lines(buffer, 0, -1, false, { "The the sentence.", "Use teh spelling." })
      vim.bo[buffer].filetype = "markdown"
      rule_buffers[#rule_buffers + 1] = buffer
    end
  ]], { root, path })
  wait_until(function()
    return fixture.exec([[
      for _, buffer in ipairs(rule_buffers) do
        local found = false
        for _, diagnostic in ipairs(vim.diagnostic.get(buffer)) do
          if diagnostic.code == "RepeatedWords" then found = true end
        end
        if not found then return false end
      end
      return true
    ]])
  end, "Harper did not publish rule identifiers in both projects", { timeout_ms = 4000 })
  fixture.exec([[
    local buffer = rule_buffers[1]
    local client = assert(vim.lsp.get_clients({ bufnr = buffer, name = "harper_ls" })[1])
    local other = assert(vim.lsp.get_clients({ bufnr = rule_buffers[2], name = "harper_ls" })[1])
    assert(client.id ~= other.id, "fixture did not create independent project clients")
    client:request("textDocument/codeAction", {
      textDocument = { uri = vim.uri_from_bufnr(buffer) },
      range = { start = { line = 0, character = 4 }, ["end"] = { line = 0, character = 4 } },
      context = { diagnostics = {} },
    }, function(error, actions) rule_error = error rule_actions = actions end, buffer)
  ]])
  wait_until(function() return fixture.exec("return rule_actions ~= nil") end,
    "Harper did not answer the rule code action request", { timeout_ms = 3000 })
  fixture.exec([[
    assert(not rule_error, vim.inspect(rule_error))
    local selected
    for _, action in ipairs(rule_actions) do
      if action.title == 'Disable Harper rule "RepeatedWords" globally' then selected = action end
    end
    assert(selected, vim.inspect(rule_actions))
    local client = assert(vim.lsp.get_clients({ bufnr = rule_buffers[1], name = "harper_ls" })[1])
    client.commands[selected.command.command](selected.command)
  ]])
  wait_until(function()
    return fixture.exec([[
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
    ]])
  end, "Disabling a rule did not refresh both clients while preserving other rules", { timeout_ms = 4000,
    context = function() return vim.inspect(fixture.exec([[
      local result = { errors = text_errors, buffers = {} }
      for _, buffer in ipairs(rule_buffers) do
        local client = vim.lsp.get_clients({ bufnr = buffer, name = "harper_ls" })[1]
        result.buffers[#result.buffers + 1] = {
          diagnostics = vim.diagnostic.get(buffer), linters = client and client.settings["harper-ls"].linters,
        }
      end
      return result
    ]])) end })
  assert(vim.json.decode(table.concat(vim.fn.readfile(path), "\n")).RepeatedWords == false)
  fixture.exec([[
    local buffer = rule_buffers[1]
    local harper = require("forge.text.harper")
    local client = vim.lsp.get_clients({ bufnr = buffer, name = "harper_ls" })[1]
    harper.detach(buffer)
    client:stop()
    harper.attach(buffer, { kind = "markdown", root = ... })
  ]], { root .. "/first" })
  wait_until(function()
    return fixture.exec([[
      local client = vim.lsp.get_clients({ bufnr = rule_buffers[1], name = "harper_ls" })[1]
      return client and client.initialized and client.settings["harper-ls"].linters.RepeatedWords == false
    ]])
  end, "A new Harper client did not load persisted rules", { timeout_ms = 4000 })
  fixture.exec([[
    local path = ...
    vim.fn.writefile({ "{}" }, path)
    vim.api.nvim_exec_autocmds("BufWritePost", { pattern = path })
  ]], { path })
  wait_until(function()
    return fixture.exec([[
      for _, buffer in ipairs(rule_buffers) do
        local found = false
        for _, diagnostic in ipairs(vim.diagnostic.get(buffer)) do
          if diagnostic.code == "RepeatedWords" then found = true end
        end
        if not found then return false end
      end
      return true
    ]])
  end, "Removing a disabled rule did not restore diagnostics", { timeout_ms = 4000 })
  assert(#fixture.exec("return text_errors") == 0, vim.inspect(fixture.exec("return text_errors")))
end

T["harper_scopes"] = function()
  local fixture=text_fixture.open()
  MiniTest.finally(fixture.close)
  local function prepare(lines,filetype,native)
    fixture.exec([[
      local lines,filetype,native=...
      local buffer=vim.api.nvim_create_buf(true,false)
      vim.api.nvim_set_current_buf(buffer)
      vim.api.nvim_buf_set_name(buffer,(filetype=='ForgeHarnessInput' or native)
        and 'ForgeFixture://'..buffer or vim.fn.tempname()..'.'..filetype)
      vim.api.nvim_buf_set_lines(buffer,0,-1,false,lines)
      if filetype=='ForgeHarnessInput' then vim.bo.buftype='nofile' end
      vim.bo.filetype=filetype
      if filetype=='ForgeHarnessInput' then vim.api.nvim_buf_set_name(buffer,'HarnessInput://renamed-'..buffer) end
      if filetype=='lua' or filetype=='unknown-code' then vim.treesitter.start(buffer,'lua') end
      if native then
        local draft=require('forge.editable').new('harper-draft')
        require('forge.editable').register(draft,'body',0)
        require('forge.editable').attach(draft,buffer,{body={start={row=1,column=0},finish={row=1,column=#lines[2]}}},{notice=error})
      end
    ]],{lines,filetype,native or false})
  end
  local function expect_row(row)
    wait_until(function()
      return fixture.exec([[for _,diagnostic in ipairs(vim.diagnostic.get(0))do
        if diagnostic.code=='RepeatedWords' and diagnostic.lnum==... then return true end
      end return false]],{row})
    end,'Harper did not report the eligible row '..row,{timeout_ms=4000})
    local diagnostics=fixture.exec('return vim.diagnostic.get(0)')
    for _,diagnostic in ipairs(diagnostics) do assert(diagnostic.lnum==row,vim.inspect(diagnostics)) end
  end
  fixture.exec([[
    dofile('nvim/lua/forge/tests/support/harper_server.lua').install()
    require('forge').setup({text_correction={enabled=false},harper={enabled=true,cmd={vim.v.progpath}}})
  ]])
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
  fixture.exec([[
    local client=assert(vim.lsp.get_clients({bufnr=0,name='harper_ls'})[1])
    client:request('textDocument/codeAction',{textDocument=vim.lsp.util.make_text_document_params(),
      range={start={line=0,character=0},['end']={line=0,character=23}},context={diagnostics={}}},
      function(error,result)harper_readonly_actions=result end,0)
  ]])
  wait_until(function()return fixture.exec('return harper_readonly_actions~=nil')end,
    'Harper did not answer the read-only code action request')
  assert(#fixture.exec('return harper_readonly_actions')==0,'read-only content exposed a code action')
  fixture.exec([[
    local client=assert(vim.lsp.get_clients({bufnr=0,name='harper_ls'})[1])
    client:request('textDocument/codeAction',{textDocument=vim.lsp.util.make_text_document_params(),
      range={start={line=1,character=8},['end']={line=1,character=15}},context={diagnostics={}}},
      function(error,result)harper_stale_actions=result end,0)
  ]])
  wait_until(function()return fixture.exec('return harper_stale_actions~=nil')end,
    'Harper did not answer the stale code action request',{timeout_ms=3000})
  fixture.exec([[
    assert(#harper_stale_actions>0)
    local client=assert(vim.lsp.get_clients({bufnr=0,name='harper_ls'})[1])
    local action=harper_stale_actions[1]
    vim.api.nvim_buf_set_text(0,1,0,1,0,{'Changed '})
    client.commands[action.command.command](action.command,{client_id=client.id,bufnr=vim.api.nvim_get_current_buf()})
  ]])
  fixture.wait('Read-only the the header\nChanged This is the the sentence.\nRead-only the the footer')
  local long={}
  for row=1,9000 do long[row]='Ordinary sentence.' end
  long[#long+1]='This is the the sentence.'
  prepare(long,'markdown')
  expect_row(9000)
  fixture.exec([[for _,client in ipairs(vim.lsp.get_clients({name='harper_ls'}))do client:stop()end]])
end

T["async_lifecycle"] = function()
  local fixture=text_fixture.open()
  MiniTest.finally(fixture.close)
  fixture.exec('text_hold=true')
  fixture.type('iPlease recieve ')
  wait_until(function()return fixture.exec('return #text_requests')==1 end,'correction request 1 was not sent')
  fixture.type('teh ')
  wait_until(function()return fixture.exec('return #text_requests')==2 end,'correction request 2 was not sent')
  fixture.exec([[
    local request=text_requests[2]
    request.callback({decision='replace',occurrence=request.occurrence.id,original='teh',replacement='the',profile='fixture',profile_revision='revision'})
    request=text_requests[1]
    request.callback({decision='replace',occurrence=request.occurrence.id,original='recieve',replacement='receive',profile='fixture',profile_revision='revision'})
  ]])
  fixture.wait('Please recieve the ')
  fixture.type('recieve ')
  wait_until(function()return fixture.exec('return #text_requests')==3 end,'correction request 3 was not sent')
  fixture.exec([[
    local client=require('forge.client')
    local generation=client.host_get_generation()+1
    client.host_get_generation=function()return generation end
    local request=text_requests[3]
    request.callback({decision='replace',occurrence=request.occurrence.id,original='recieve',replacement='receive',profile='fixture',profile_revision='revision'})
  ]])
  fixture.wait('Please recieve the recieve ')
  fixture.type('teh ')
  wait_until(function()return fixture.exec('return #text_requests')==4 end,'correction request 4 was not sent')
  fixture.exec([[
    local request=text_requests[4]
    request.callback({decision='replace',occurrence=request.occurrence.id,original='teh',replacement='the',profile='fixture',profile_revision='obsolete'})
  ]])
  fixture.wait('Please recieve the recieve teh ')
  fixture.type('<BS>')
  fixture.wait('Please recieve the recieve teh')
  fixture.type(' ')
  wait_until(function()return fixture.exec('return #text_requests')==5 end,'correction request 5 was not sent')
  fixture.exec([[
    local request=text_requests[5]
    request.callback({decision='replace',occurrence=request.occurrence.id,original='teh',replacement='the',profile='other-project',profile_revision='revision'})
  ]])
  fixture.wait('Please recieve the recieve teh ')
  assert(fixture.exec('return #text_errors')==0)
end

T["eligibility"] = function()
  local fixture=text_fixture.open()
  MiniTest.finally(fixture.close)
  fixture.exec([[
    vim.opt.runtimepath:append(vim.fs.joinpath(vim.fn.stdpath('data'),'site'))
    vim.api.nvim_buf_set_lines(0,0,-1,false,{'local name = "recieve"','-- Please recieve'})
    vim.bo.filetype='lua'
    vim.treesitter.start(0,'lua')
    vim.api.nvim_win_set_cursor(0,{2,16})
  ]])
  fixture.type('A ')
  fixture.wait('local name = "recieve"\n-- Please receive ')
  local requests=fixture.exec('return #text_requests')
  fixture.type('<Esc>')
  fixture.exec([[vim.api.nvim_win_set_cursor(0,{1,20})]])
  fixture.type('A ')
  fixture.wait('local name = "recieve" \n-- Please receive ')
  assert(fixture.exec('return #text_requests')==requests,'source code was admitted')
  fixture.type('<Esc>')
  fixture.exec([[
    vim.api.nvim_buf_set_lines(0,0,-1,false,{'local value = "untouched" -- Please recieve'})
    vim.api.nvim_win_set_cursor(0,{1,41})
  ]])
  fixture.type('A ')
  fixture.wait('local value = "untouched" -- Please receive ')
  local captured=fixture.exec('return text_requests[#text_requests].occurrence.context.text')
  assert(captured=='Please recieve ', 'unexpected inline comment context: '..vim.inspect(captured))
  fixture.type('<Esc>')
  fixture.exec([[
    vim.api.nvim_buf_set_lines(0,0,-1,false,{'Read-only recieve','Please recieve'})
    vim.bo.filetype='forge'
    require('forge.text').attach(vim.api.nvim_get_current_buf(),{kind='native',guard=function(first,last)
      return first.row==1 and last.row==1
    end})
    vim.api.nvim_win_set_cursor(0,{2,13})
  ]])
  fixture.type('A ')
  fixture.wait('Read-only recieve\nPlease receive ')
  requests=fixture.exec('return #text_requests')
  fixture.type('<Esc>')
  fixture.exec([[vim.api.nvim_win_set_cursor(0,{1,16})]])
  fixture.type('A ')
  fixture.wait('Read-only recieve \nPlease receive ')
  assert(fixture.exec('return #text_requests')==requests,'read-only native text was admitted')
end

T["plan_review_prompts"] = function()
  local fixture = text_fixture.open()
  MiniTest.finally(fixture.close)
  fixture.exec([[
    local buffer, window = vim.api.nvim_get_current_buf(), vim.api.nvim_get_current_win()
    vim.bo[buffer].filetype = 'forge'
    require('forge.draft_comments').attach(buffer, window, { 'Proposed change' }, {},
      { markdown = true, popup_input = true })
    review_harness = {
      session = { id = 'review', provider = 'mock', model = 'mock-model' },
      model_provider = 'mock', model_list = { { id = 'mock-model' } },
      capability = { model_selection = true },
    }
    require('forge.client').request = function(spec, callback)
      assert(spec.method == 'provider.model.pin.list', spec.method)
      callback({})
    end
  ]])
  for _, question in ipairs({ true, false }) do
    fixture.exec([[
      vim.api.nvim_win_set_cursor(0, { 1, 0 })
      local target = assert(require('forge.draft_comments').input_target(vim.api.nvim_get_current_buf()))
      require('forge.shared.comment_input').open(target, ..., function() end, review_harness)
    ]], { question })
    fixture.type('i ')
    fixture.wait('I ')
    fixture.type('recieve ')
    fixture.wait('I receive ')
    fixture.type('<CR>')
    fixture.wait('I receive \n')
    if question then
      fixture.type('/model<CR>')
      wait_until(function() return fixture.exec([[
        local picker = require('forge.views.picker')._state_for_test()
        return picker and picker.spec.page_list[1].id == 'model' and vim.api.nvim_get_mode().mode == 'n'
      ]]) end,
        'typing /model did not open the model picker')
      fixture.type('q')
      fixture.wait('I receive \n')
      wait_until(function() return fixture.exec('return vim.api.nvim_get_mode().mode') == 'i' end,
        'closing the model picker did not restore Insert mode')
    end
    fixture.type('<C-c>')
    wait_until(function() return fixture.exec('return vim.bo.filetype') == 'forge' end,
      'closing the prompt did not restore the review buffer')
  end
end

T["comment_context"] = function()
  local fixture = text_fixture.open()
  MiniTest.finally(fixture.close)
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
    fixture.type("<Esc>")
    fixture.exec([[
      local case = ...
      vim.opt.runtimepath:append(vim.fs.joinpath(vim.fn.stdpath("data"), "site"))
      vim.api.nvim_buf_set_lines(0, 0, -1, false, case.lines)
      vim.bo.filetype = case.filetype
      vim.treesitter.start(0, case.filetype)
      vim.api.nvim_win_set_cursor(0, { 2, #case.lines[2] - 1 })
      text_requests = {}
    ]], { case })
    fixture.type("A ")
    wait_until(function() return fixture.exec("return #text_requests") == 1 end,
      "comment word did not reach correction")
    local context = fixture.exec("return text_requests[1].occurrence.context")
    MiniTest.expect.equality(context.text, case.context)
    MiniTest.expect.equality(context.text:sub(context.target.start + 1, context.target["end"]), "that")
  end
  MiniTest.expect.equality(fixture.exec("return text_errors"), {})
end

T["punctuation_removes_spacing_until_rejection"] = function()
  local fixture = text_fixture.open()
  MiniTest.finally(fixture.close)

  for _, punctuation in ipairs({ ".", ",", ":", "!", "?" }) do
    fixture.type("<Esc>")
    fixture.exec([[vim.api.nvim_buf_set_lines(0, 0, -1, false, { "Please recieve  " })]])
    fixture.type("A" .. punctuation)
    fixture.wait("Please receive" .. punctuation)
    fixture.type("<BS>")
    fixture.wait("Please recieve  ")
    fixture.type(punctuation)
    fixture.wait("Please recieve  " .. punctuation)
  end
  MiniTest.expect.equality(fixture.exec("return text_errors"), {})
end

T["prose_slash_becomes_question_mark_and_paths_stay_literal"] = function()
  local fixture = text_fixture.open()
  MiniTest.finally(fixture.close)

  local function begin(text)
    fixture.type("<Esc>")
    fixture.exec([[vim.api.nvim_buf_set_lines(0, 0, -1, false, { ... })]], { text })
  end

  local eq = MiniTest.expect.equality
  for _, ending in ipairs({ { " ", " " }, { "<CR>", "\n" } }) do
    begin("src/foo/")
    fixture.type("A" .. ending[1])
    fixture.wait("src/foo/" .. ending[2])
  end
  eq(fixture.exec("return #text_requests"), 0)
  for _, ending in ipairs({ { " ", " " }, { "<CR>", "\n" } }) do
    begin("foo/")
    fixture.type("A" .. ending[1])
    fixture.wait("foo?" .. ending[2])
  end

  begin("Please recieve/")
  fixture.type("A ")
  fixture.wait("Please receive? ")
  eq(fixture.exec("return #text_requests"), 3)
  fixture.type("<BS>")
  fixture.wait("Please recieve/")
  fixture.type(" teh ")
  fixture.wait("Please recieve/ the ")
  eq(fixture.exec("return text_errors"), {})
end

T["stale_reply"] = function()
  local fixture=text_fixture.open()
  MiniTest.finally(fixture.close)
  fixture.exec('text_hold=true')
  fixture.type('iPlease recieve ')
  wait_until(function() return fixture.exec('return #text_requests')==1 end,'correction request 1 was not sent',{timeout_ms=1500})
  fixture.type('more')
  fixture.wait('Please recieve more')
  fixture.exec([[local request=text_requests[1]; request.callback({decision='replace',occurrence=request.occurrence.id,
    original='recieve',replacement='receive',profile='fixture',profile_revision='revision'})]])
  fixture.wait('Please recieve more')
  fixture.type(' recieve ')
  wait_until(function() return fixture.exec('return #text_requests')==2 end,'correction request 2 was not sent',{timeout_ms=1500})
  fixture.type('<BS>')
  fixture.wait('Please recieve more recieve')
  fixture.exec([[local request=text_requests[2]; request.callback({decision='replace',occurrence=request.occurrence.id,
    original='recieve',replacement='receive',profile='fixture',profile_revision='revision'})]])
  fixture.wait('Please recieve more recieve')
  fixture.type(' teh ')
  wait_until(function() return fixture.exec('return #text_requests')==3 end,'correction request 3 was not sent',{timeout_ms=1500})
  fixture.exec('require("forge.text").invalidate(vim.api.nvim_get_current_buf())')
  fixture.exec([[local request=text_requests[3]; request.callback({decision='replace',occurrence=request.occurrence.id,
    original='teh',replacement='the',profile='fixture',profile_revision='revision'})]])
  fixture.wait('Please recieve more recieve teh ')
  assert(fixture.exec('return #text_errors')==0)
end

return T
