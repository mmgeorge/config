local function verify_submission(lost)
  local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
  local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
  local kind = "antigravity"
  local runtime_version = "1.5.13"
  local root, workspace, data = vim.fn.getcwd(), vim.fn.tempname(), vim.fn.tempname()
  vim.fn.mkdir(workspace, "p")
  vim.fn.mkdir(data, "p")
  local skill = workspace .. "/.rulesync/skills/fixture/SKILL.md"
  vim.fn.mkdir(vim.fn.fnamemodify(skill, ":h"), "p")
  vim.fn.writefile({ "---", "name: fixture", "description: Timeline fixture", "targets: ['*']", "---", "Fixture instructions." }, skill)
  local executable = vim.fn.fnamemodify(require("forge.builder").binary_path(), ":p")
  assert(vim.fn.executable(executable) == 1, "build the development Forge host first")
  local peer, sent = data .. "/peer.cjs", data .. "/sent.jsonl"
  vim.fn.writefile(vim.split([[
const fs = require('node:fs');
const readline = require('node:readline');
const write = value => process.stdout.write(JSON.stringify({jsonrpc:'2.0', ...value}) + '\n');
let promptCount = 0;
readline.createInterface({input:process.stdin}).on('line', line => {
  const request = JSON.parse(line);
  if (request.id === undefined) return;
  let result = {};
  if (request.method === 'initialize') result = {protocolVersion:1,agentCapabilities:{loadSession:true,sessionCapabilities:{resume:{},close:{}},mcpCapabilities:{http:true}},
    agentInfo:{name:'fixture',version:process.argv[5]}};
  if (request.method === 'session/new' || request.method === 'session/resume') result = {sessionId:'native'};
  if (request.method === 'session/prompt') {
    const prompt = ++promptCount;
    fs.appendFileSync(process.argv[2], JSON.stringify(request.params) + '\n');
    if (process.argv[3] === 'lost') {
      process.exit(0);
      return;
    }
    // Exercise native ACP read and failed-edit updates before the final response.
    write({method:'session/update',params:{sessionId:'native',update:{sessionUpdate:'tool_call',
      toolCallId:`skill-read-${prompt}`,kind:'read',title:'Read fixture',status:'completed',rawInput:{path:process.argv[4]}}}});
    write({method:'session/update',params:{sessionId:'native',update:{sessionUpdate:'tool_call',
      toolCallId:`edit-${prompt}`,kind:'edit',title:'File changes',status:'interrupted'}}});
    if (prompt === 2) {
      const oldText = '{\n  "first": true,\n  "second": true,\n  "third": true,\n  "fourth": true,\n  "title": "Old title"\n}\n';
      write({method:'session/update',params:{sessionId:'native',update:{sessionUpdate:'tool_call',
        toolCallId:'walkthrough-edit',kind:'edit',title:'Edit walkthrough',status:'completed',
        content:[{type:'diff',path:'docs/walkthrough.json',oldText,newText:oldText.replace('Old title','New title')}]}}});
    }
    write({method:'session/update',params:{sessionId:'native',update:{sessionUpdate:'agent_message_chunk',
      content:{type:'text',text:'ACP_SUBMISSION_ACCEPTED'}}}});
    result = {stopReason:'end_turn'};
  }
  write({id:request.id,result});
});
]], "\n", { plain = true }), peer)
  local original_stdpath = vim.fn.stdpath
  vim.fn.stdpath = function(name)
    return (name == "data" or name == "config") and data or original_stdpath(name)
  end
  package.loaded["forge.builder"] = { ensure = function(callback)
    callback({ ok = true, path = executable })
    return function() end
  end }
  local client = require("forge.client")
  client._host_set_launcher_for_test(vim.system)
  local state = require("forge.session").harness
  require("forge.views.harness.controller").resolve_runtime_model = function() end
  ---@type string[]
  local errors = {}
  require("forge.infra.notifications").error = function(message) errors[#errors + 1] = message end
  local function request(method, params, expected_failure)
    local value, failure, detail, finished
    local deadline = vim.uv.hrtime() + 10000000000
    repeat
      value, failure, detail, finished = nil, nil, nil, false
      client.request({ method = method, params = params or {}, session_id = require("forge.event_contract").method_policy(method).session_context ~= "none" and assert(require("forge.session").harness.session).id or nil }, function(result, request_error, request_detail)
        value, failure, detail, finished = result, request_error, request_detail, true
      end)
      wait_until(function() return finished end, method .. " timed out", { timeout_ms = 4000 })
      -- Native initialization can still own preparation. Only its explicit pre-dispatch
      -- rejection permits retry; uncertain delivery must reach the assertions below.
      if method ~= "session.active.prompt.submit" or not detail or detail.code ~= "not_admitted" then break end
      vim.wait(20, function() return false end, 10)
    until vim.uv.hrtime() >= deadline
    if not expected_failure then assert(not failure, method .. ": " .. tostring(failure)) end
    return value, failure
  end
  local function settle(count)
    local exchanges
    wait_until(function()
      exchanges = request("session.exchange.list")
      return #exchanges == count and (exchanges[count].state == "complete" or exchanges[count].state == "failed")
    end, "exchange did not settle", { timeout_ms = 4000,
      context = function() return vim.inspect(exchanges) .. " " .. table.concat(errors, " | ") end })
    return exchanges[count]
  end
  local success, failure = xpcall(function()
    vim.fn.chdir(workspace)
    -- These peers advertise no native effort option, and an explicit effort without one is rejected.
    require("forge").setup({ harness = { provider = kind, effort = "default", config_dir = data,
      providers = { [kind] = { command = { "node", peer, sent, lost and "lost" or "ok", skill, runtime_version }, selectable = true } } } })
    require("forge.views.harness").open()
    wait_until(function() return state.ready and state.session end, "Harness did not start",
      { timeout_ms = 4000, context = function() return table.concat(errors, " | ") end })
    request("session.active.configure", { access = { sandbox = false, write_access = "workspace", writable_directory = {} } })
    request("session.active.permission.set", { change = { kind = "enable_yolo" } })
    request("session.active.prompt.submit", { text = "FIRST_SUBMISSION_MARKER" }, lost)
    local first = settle(1)
    assert(first.state == (lost and "failed" or "complete"), vim.inspect(first))
    if lost then
      local first_snapshot = assert(request("session.active.input.get"))
      local queued = assert(request("session.active.input.apply", {
        id = "queue-second-submission",
        control_revision = first_snapshot.control_revision,
        action = { kind = "submit", message = {
          id = "second-submission", text = "SECOND_SUBMISSION_MARKER", intent = "queue",
        } },
      }))
      assert(queued.error == nil or queued.error == vim.NIL, vim.inspect(queued))
      local snapshot
      wait_until(function()
        local current = assert(request("session.active.input.get"))
        snapshot = current
        local first_input, second_input
        for _, message in ipairs(current.messages) do
          if message.text == "FIRST_SUBMISSION_MARKER" then first_input = message end
          if message.id == "second-submission" then second_input = message end
        end
        return #current.messages == 2 and first_input and first_input.delivery == "failed"
          and second_input and second_input.delivery == "queued"
      end, "failed delivery did not leave the follow-up queued", { context = function() return vim.inspect(snapshot) end })
      assert(#request("session.exchange.list") == 1, "a queued input opened another exchange")
      assert(#vim.fn.readfile(sent) == 1, "the provider received another prompt after losing the reply")
      local failed = assert(vim.iter(snapshot.messages):find(function(message) return message.delivery == "failed" end))
      local failure_text = failed.error or ""
      -- The provider can report a sanitized transport message or its failure kind.
      assert(failure_text:match("^provider TurnStart failed: %S"), failure_text)
      assert(not failure_text:find("session/prompt", 1, true), "native protocol detail escaped normalization: " .. failure_text)
      local status = state.presentation.status_view.buffer
      wait_until(function()
        return buffer.text(status):find("Input needs recovery", 1, true) ~= nil
      end, "status hid the failed input blocking delivery", { context = function() return buffer.text(status) end })
      assert(not buffer.text(status):find("FIRST_SUBMISSION_MARKER", 1, true), "status repeated the transcript prompt")
    else
      request("session.active.prompt.submit", { text = "SECOND_SUBMISSION_MARKER" })
      local second = settle(2)
      assert(second.state == "complete", vim.inspect(second))
      local native = vim.fn.readfile(sent)
      assert(#native == 2, "unexpected native dispatch count: " .. #native)
      assert(not native[2]:find("FIRST_SUBMISSION_MARKER", 1, true), "accepted input was replayed as missing context")
      assert(native[2]:find("SECOND_SUBMISSION_MARKER", 1, true), "follow-up input was lost")
      local transcript = state.presentation.transcript
      local function set_activity(expanded)
        local row, selected_id
        wait_until(function()
          local count = 0
          for index = 0, transcript.sequence:count() - 1 do
            local node = transcript.sequence:at(index)
            local descriptor = node.entry.metadata.node
            if descriptor and descriptor ~= vim.NIL and descriptor.kind == "exchange" then
              if descriptor.lifecycle ~= "settled" then return false end
              count = count + 1
              local _, position = transcript.sequence:position(node.id)
              row = position
              selected_id = descriptor.id
            end
          end
          return count == 2
        end, "activity heading did not arrive", { timeout_ms = 4000 })
        vim.api.nvim_set_current_win(state.transcript_win)
        vim.api.nvim_win_set_cursor(state.transcript_win, { row + 1, 0 })
        local location = require("forge.buffer").locate(transcript, row, 0)
        local descriptor = transcript.sequence.node[location.block].entry.metadata.node
        state.presentation.set_section(descriptor.id, expanded, false)
        wait_until(function()
          for index = 0, transcript.sequence:count() - 1 do
            local node = transcript.sequence:at(index).entry.metadata.node
            if node and node ~= vim.NIL and node.id == selected_id then
              return node.display == (expanded and "full" or "heading")
            end
          end
          return false
        end, "activity expansion did not settle", { timeout_ms = 1000 })
      end
      set_activity(true)
      local read_label = "Read .rulesync/skills/fixture/SKILL.md"
      local expanded = {}
      local function assert_activity()
        local entries = {}
        for index = 0, transcript.sequence:count() - 1 do
          local entry = transcript.sequence:at(index).entry
          local node = entry.metadata.node
          if node and node ~= vim.NIL then entries[node.id] = { node = node, index = index } end
          if node and node ~= vim.NIL and (node.kind == "thought" or node.kind == "tool_group")
            and node.display ~= "full" and not expanded[node.id] then
            expanded[node.id] = true
            state.presentation.set_section(node.id, true, false)
            return false
          end
        end
        local found = {}
        for row, text in ipairs(buffer.lines(state.transcript_buf)) do
          -- Edits owns individual patch previews. Only open the group here.
          if text:find("Edits · 2 operations", 1, true) then
            local location = require("forge.buffer").locate(transcript, row - 1, 0)
            local node = transcript.sequence.node[location.block].entry.metadata.node
            if node.display ~= "full" and not expanded[node.id] then
              expanded[node.id] = true
              state.presentation.set_section(node.id, true, false)
              return false
            end
          end
          for _, label in ipairs({ read_label, "File changes", "Changed 1 file" }) do
            if text:find(label, 1, true) then
              local location = require("forge.buffer").locate(transcript, row - 1, 0)
              local entry = transcript.sequence.node[location.block].entry
              local node = entry.metadata.node
              local current = node and node ~= vim.NIL and entries[node.id]
              local parent = current and entries[node.parent]
              local group = label == read_label and "tool_group" or "changes"
              while parent and parent.node.kind ~= group do
                parent = entries[parent.node.parent]
              end
              if parent and current and parent.index < current.index then
                if label == "File changes" then
                  found[label] = vim.iter(entry.metadata.decoration or {}):any(function(decoration)
                    return decoration.capture == "ForgeHarnessToolInterrupted"
                  end)
                else
                  found[label] = true
                end
              end
            end
          end
        end
        return found[read_label] and found["File changes"] and found["Changed 1 file"]
      end
      wait_until(assert_activity, "activity events did not render", { timeout_ms = 1000,
        context = function() return buffer.text(state.transcript_buf) .. "\n" .. table.concat(errors, "\n") end })
      vim.api.nvim_set_current_win(state.transcript_win)
      local function expand_row(label, kind)
        local section
        wait_until(function()
          for row, text in ipairs(buffer.lines(state.transcript_buf)) do
            if text:find(label, 1, true) then
              local location = require("forge.buffer").locate(transcript, row - 1, 0)
              local node = location and transcript.sequence.node[location.block].entry.metadata.node
              if node and node ~= vim.NIL and node.kind == kind then
                section = node.id
                return true
              end
            end
          end
        end, label .. " did not appear")
        state.presentation.set_section(section, true, false)
      end
      expand_row("Changed 1 file", "changes")
      assert(not buffer.text(state.transcript_buf):find("New title", 1, true), "closed diff loaded its body")
      expand_row("walkthrough.json", "file")
      wait_until(function()
        for row, text in ipairs(buffer.lines(state.transcript_buf)) do
          if text:find("New title", 1, true) then
            local location = require("forge.buffer").locate(transcript, row - 1, 0)
            local entry = transcript.sequence.node[location.block].entry
            local capture = {}
            for _, span in ipairs(entry.metadata.visible_decoration or {}) do
              if span.range.start.row == location.position.row then
                capture[span.capture] = text:sub(span.range.start.column + 1, span.range["end"].column)
              end
            end
            return capture["@property.json"] == '"title"' and capture["@string.json"] == '"New title"'
              and capture.ForgeInlineAddBg ~= nil
          end
        end
        return false
      end, "opened patch hunk did not get source and diff highlights")
      for row, text in ipairs(buffer.lines(state.transcript_buf)) do
        if text:find(read_label, 1, true) or text:find("Changed 1 file", 1, true) then
          vim.api.nvim_win_set_cursor(state.transcript_win, { row, 0 })
          vim.cmd("normal! zz")
          assert(vim.api.nvim_get_current_line() == text, "activity navigation selected another row")
        end
      end
      set_activity(false)
      local visible
      wait_until(function()
        visible = buffer.text(state.transcript_buf)
        return not visible:find(read_label, 1, true) and not visible:find("Changed 1 file", 1, true)
      end, "collapsed activity left its events outside the fold", { timeout_ms = 4000 })
      assert(visible:find("ACP_SUBMISSION_ACCEPTED", 1, true), "activity collapse hid the final response")
    end
  end, debug.traceback)
  client.host_stop()
  local collected = vim.wait(6000, function() return client._client.process == nil end, 10)
  vim.fn.chdir(root)
  vim.fn.stdpath = original_stdpath
  pcall(vim.fn.delete, workspace, "rf")
  pcall(vim.fn.delete, data, "rf")
  assert(success and collected, (failure or "host was not collected") .. "\n" .. table.concat(errors, "\n"))
  return
end

local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")

local T = MiniTest.new_set({ hooks = isolation.hooks() })

-- requires-forge-host
T["submission"] = function()
  verify_submission(false)
end

-- requires-forge-host
T["unconfirmed delivery keeps the next input queued"] = function()
  verify_submission(true)
end

return T
