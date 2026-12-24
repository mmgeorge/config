local MiniTest = require("mini.test")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")

local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["harness_approval"] = function()
  vim.o.lines = 44
  local buffer = dofile("nvim/plugins/forge/tests/support/buffer.lua")
  local keymap = dofile("nvim/plugins/forge/tests/support/keymap.lua")
  vim.o.columns = 130
  local approval = require("forge.views.harness.approval")
  local picker = require("forge.views.picker")
  local command_detail = require("forge.views.harness.command_detail")
  require("forge.infra.highlights").setup()

  ---@param source string
  ---@param fragment string
  ---@return ForgeApprovalCommand
  local function context(source, fragment)
    local start, final = assert(source:find(fragment, 1, true))
    return {
      source = source, shell = "powershell",
      focus_range_list = { { start = start - 1, ["end"] = final } },
      highlight_list = { { range = { start = start - 1, ["end"] = final }, group = "ForgeHarnessCommand", priority = 1 } },
    }
  end

  ---@param instance table
  ---@param group string
  ---@return string
  local function marked_text(instance, group)
    local result = {}
    for _, span in ipairs(instance.frame.content_span_list) do
      if span.group == group then result[#result + 1] = instance.frame.lines[span.line]:sub(span.first + 1, span.last) end
    end
    return table.concat(result)
  end

  ---@param choice_id string
  local function choose(choice_id)
    local instance = picker._state_for_test()
    local page = instance.spec.page_list[instance.state.page_index]
    for _, option in ipairs(page.option_list) do
      if option.value == choice_id then
        keymap.invoke(option.key)
        if not option.confirm_on_key then keymap.invoke("<CR>") end
        return
      end
    end
    error("missing choice " .. choice_id)
  end

  ---@type ForgeApprovalRequest
  local request = { request_id = "approval", execution_kind = "managed", targets = {} }
  local complete_command = "copilot --version; cargo --version; rustup show active-toolchain"
  for index, command in ipairs({ "copilot --version", "cargo --version", "rustup show active-toolchain" }) do
    request.targets[index] = {
      target_id = tostring(index), title = "Run command", detail = command,
      commands = { context(complete_command, command) },
      choices = {
        { choice_id = "allow_once", label = "Allow once" },
        { choice_id = "allow_exact", label = "Always allow exact: shell " .. command },
        { choice_id = "deny_once", label = "Deny once" },
      },
    }
  end

  do
    local interrupted, closed, submitted = 0, 0, 0
    local accepted = false
    ---@type ForgeApprovalHost
    local host = {
      current = function() return true end,
      transcript_win = vim.api.nvim_get_current_win(),
      interrupt = function() interrupted = interrupted + 1 end,
      closed = function() closed = closed + 1 end,
      resolve = function(id, answer_list, callback)
        submitted = submitted + 1
        assert(id == request.request_id)
        assert(vim.deep_equal(answer_list, {
          { item_id = "1", choice_id = "allow_exact" },
          { item_id = "2", choice_id = "allow_once" },
          { item_id = "3", choice_id = "deny_once" },
        }), "each selected scope must remain attached to its command")
        callback(accepted)
      end,
    }
    approval.open(request, host)
    local instance = picker._state_for_test()
    assert(#instance.spec.page_list == 3, "each unapproved command needs its own page")
    local text = buffer.text(instance.buf)
    assert(text:find("Always allow exact: shell copilot --version", 1, true),
      "the persistent choice must show the exact command it saves")
    assert(text:find("cargo --version", 1, true) and text:find("rustup show active-toolchain", 1, true), "the original command context must remain visible")
    assert(not text:find("Run command", 1, true), "command permissions need no redundant label")
    assert(marked_text(instance, "ForgePermissionTarget") == "copilot --version")
    local target_style = vim.api.nvim_get_hl(0, { name = "ForgePermissionTarget", link = false })
    assert(target_style.underline and not target_style.fg, "the approval marker must retain syntax foreground colors")
    local highlighted = 0
    local base_priority, syntax_priority
    for _, namespace in pairs(vim.api.nvim_get_namespaces()) do
      for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(instance.buf, namespace, 0, -1, { details = true })) do
        if mark[4].hl_group == "ForgePermissionTarget" then highlighted = highlighted + 1 end
        if mark[4].hl_group == "ForgePickerText" then base_priority = math.max(base_priority or 0, mark[4].priority) end
        if mark[4].hl_group == "ForgeHarnessCommand" then syntax_priority = math.min(syntax_priority or 65535, mark[4].priority) end
      end
    end
    assert(highlighted > 0, "the real renderer must apply the approval marker")
    assert(base_priority and syntax_priority and base_priority < syntax_priority, "whole-line text cannot override shell syntax colors")
    -- The popup can take focus mid-typing, so an Enter before any choice decides nothing.
    keymap.invoke("<CR>")
    assert(submitted == 0 and picker._state_for_test().state.page_index == 1, "an Enter without a choice made a decision")
    choose("allow_exact")
    assert(submitted == 0, "incomplete decisions must not submit")
    assert(picker._state_for_test().state.page_index == 2)
    assert(marked_text(picker._state_for_test(), "ForgePermissionTarget") == "cargo --version", "paging must move the marker to the current command")
    choose("allow_once")
    assert(submitted == 0, "submission must wait for every decision")
    assert(picker._state_for_test().state.page_index == 3)
    choose("deny_once")
    assert(submitted == 1 and approval.is_open(), "the final decision must submit immediately and remain retryable on failure")
    assert(picker._state_for_test().spec.page_list[3].id == "3", "failed submission must retain the decision pages")
    accepted = true
    choose("deny_once")
    assert(submitted == 2 and not approval.is_open())

    local single_request = vim.deepcopy(request)
    single_request.targets = { single_request.targets[1] }
    for _, choice_id in ipairs({ "allow_once", "deny_once", "allow_exact" }) do
      local pending_callback
      host.resolve = function(id, answer_list, callback)
        submitted = submitted + 1
        assert(id == single_request.request_id)
        assert(vim.deep_equal(answer_list, { { item_id = "1", choice_id = choice_id } }))
        pending_callback = callback
      end
      approval.open(single_request, host)
      local before_submit = submitted
      choose(choice_id)
      assert(submitted == before_submit + 1, "a single decision must submit immediately")
      assert(approval.is_open(), "submission must wait for the host acknowledgement")
      choose(choice_id)
      assert(submitted == before_submit + 1, "pending submission must ignore duplicate confirmations")
      assert(pending_callback)
      pending_callback(true)
      assert(not approval.is_open(), "successful submission must close the picker")
    end

    host.resolve = function(_, answer_list, callback)
      assert(#answer_list == 3)
      for _, answer in ipairs(answer_list) do assert(answer.choice_id == "cancel") end
      callback(true)
    end
    approval.open(request, host)
    choose("allow_exact")
    choose("")
    assert(not approval.is_open(), "cancel must close without saving staged choices")

    host.resolve = function() error("closing must not approve or reject the tool") end
    for _, key in ipairs({ "q", "<Esc>" }) do
      approval.open(request, host)
      keymap.invoke(key)
      assert(not approval.is_open(), key .. " must close the permission review like other Forge popups")
    end
    host.resolve = function() error("interrupt must not approve or reject the tool") end
    approval.open(request, host)
    local previous_closed = closed
    keymap.invoke("<C-c>")
    assert(interrupted == 1 and closed == previous_closed + 1 and not approval.is_open())
    local native_request = vim.deepcopy(request)
    native_request.execution_kind = "native_observed"
    local native_cancelled = false
    ---@type ForgeApprovalHost
    local native_host = {
      current = host.current,
      transcript_win = host.transcript_win, closed = host.closed, interrupt = host.interrupt,
      resolve = function(id, answers, callback)
        assert(id == native_request.request_id)
        for _, answer in ipairs(answers) do assert(answer.choice_id == "cancel") end
        native_cancelled = true
        callback(true)
      end,
    }
    approval.open(native_request, native_host)
    keymap.invoke("<C-c>")
    assert(native_cancelled and interrupted == 1 and not approval.is_open(), "native child cancellation invoked a managed task control")


    for _, operation in ipairs({ "readable", "writable" }) do
      local directory_request = { request_id = "directory-" .. operation, execution_kind = "managed", targets = { {
        target_id = "file", title = "File access", detail = "/external/project/file",
        choices = {
          { choice_id = "allow_once", label = "Allow once" },
          { choice_id = "allow_global_directory", label = "Allow and add to global " .. operation .. " directories: /external/project" },
          },
      } } }
      host.resolve = function(id, answers, callback)
        assert(id == directory_request.request_id)
        assert(#answers == 1 and answers[1].item_id == "file" and answers[1].choice_id == "allow_global_directory")
        callback(true)
      end
      approval.open(directory_request, host)
      local rendered = buffer.text(picker._state_for_test().buf)
      assert(rendered:find("global " .. operation .. " directories", 1, true), rendered)
      choose("allow_global_directory")
      assert(not approval.is_open())
    end

    local command = [[ForEach-Object { Get-ChildItem "$_.FullName" -Directory -Filter "bevy*0.19.1"; Write-Output 'done; a|b' }]]
    assert(command_detail.format(context(command, command)).text == table.concat({
      "ForEach-Object {",
      [[  Get-ChildItem "$_.FullName" -Directory -Filter "bevy*0.19.1";]],
      [[  Write-Output 'done; a|b']],
      "}",
    }, "\n"), "formatting must keep quotes, quoted separators, and the closing brace")
    for _, fixture in ipairs({
      { shell = "powershell", source = "foreach ($iteration in 1..1) { whoami.exe /groups }", expected = "foreach ($iteration in 1..1) {\n  whoami.exe /groups\n}" },
      { shell = "nushell", source = "[1] | each {|entry| probe `a path` $entry }", expected = "[1] |\neach {|entry|\n  probe `a path` $entry\n}" },
      { shell = "bash", source = [[probe \{literal\} 'a;b|c'; probe two]], expected = [[probe \{literal\} 'a;b|c';]] .. "\nprobe two" },
      { shell = "zsh", source = [[probe `print 'a;b'`; probe two]], expected = [[probe `print 'a;b'`;]] .. "\nprobe two" },
      { shell = "powershell", source = "probe 'a`'; probe two", expected = "probe 'a`';\nprobe two" },
    }) do
      local command_context = context(fixture.source, fixture.source)
      command_context.shell = fixture.shell
      assert(command_detail.format(command_context).text == fixture.expected, "formatting must respect " .. fixture.shell .. " quoting and closures")
    end
    local long_command = "ForEach-Object {\n"
    for index = 1, 40 do long_command = long_command .. ("  Write-Output 'line %d';\n"):format(index) end
    long_command = long_command .. "}"
    local detail_request = vim.deepcopy(request)
    detail_request.targets[1].detail = long_command
    detail_request.targets[1].commands = { context(long_command, "ForEach-Object") }
    local shown = approval.open(detail_request, host)
    instance = picker._state_for_test()
    assert(#instance.frame.lines <= vim.api.nvim_win_get_height(instance.win), "details must fit the popup")
    assert(instance.frame.content_offset == 0)
    local first_selection = instance.state.selected_index_by_page["1"]
    for _ = 1, 40 do keymap.invoke("<PageDown>") end
    instance = picker._state_for_test()
    text = buffer.text(instance.buf)
    assert(text:find("line 40", 1, true) and text:find("\n  }", 1, true), "the end of long commands must be reachable")
    assert(text:find("Allow once", 1, true), "scrolling details must retain permission choices")
    assert(instance.state.selected_index_by_page["1"] == first_selection, "scrolling details must not select a decision")
    keymap.invoke("<Right>")
    assert(picker._state_for_test().frame.content_offset == 0, "each command page starts at its first line")
    approval.close(shown)

    local contextual_source = [[Write-Output 'Get-ChildItem λ'; ForEach-Object { Get-ChildItem λ -Directory -Filter 'bevy*0.19.1'; Write-Output 'done' }]]
    local active_fragment = [[Get-ChildItem λ -Directory -Filter 'bevy*0.19.1']]
    local formatted = command_detail.format(context(contextual_source, active_fragment))
    assert(formatted.text:find("Write-Output 'Get-ChildItem λ'", 1, true) and formatted.text:find("Write-Output 'done'", 1, true))
    local layout = require("forge.views.picker.layout")
    for _, width in ipairs({ 30, 60, 128 }) do
      local frame = layout.build({ content_list = { formatted }, option_list = {} }, 1, width)
      local selected, syntax = {}, {}
      for _, span in ipairs(frame.content_span_list) do
        local value = frame.lines[span.line]:sub(span.first + 1, span.last)
        if span.group == "ForgePermissionTarget" then selected[#selected + 1] = value end
        if span.group == "ForgeHarnessCommand" then syntax[#syntax + 1] = value end
      end
      assert(table.concat(selected) == active_fragment, "wrapping must mark only the active executable occurrence")
      assert(table.concat(syntax) == active_fragment, "wrapping must preserve syntax offsets alongside the marker")
    end

    detail_request.targets[1].commands = { context(long_command, "Write-Output 'line 40'") }
    approval.open(detail_request, host)
    instance = picker._state_for_test()
    assert(instance.frame.content_offset > 0, "long context must initially reveal the command being reviewed")
    assert(marked_text(instance, "ForgePermissionTarget") == "Write-Output 'line 40'")
    keymap.invoke("<PageUp>")
    instance = picker._state_for_test()
    assert(marked_text(instance, "ForgePermissionTarget") == "", "off-screen approval markers must not move to unrelated rows")
    keymap.invoke("<PageDown>")
    assert(marked_text(picker._state_for_test(), "ForgePermissionTarget") == "Write-Output 'line 40'")
    approval.close(shown)

    for _, width in ipairs({ 30, 60, 128 }) do
      local frame = layout.build({
        content_list = { { text = "  λ" .. string.rep("x", 200) .. "END", preformatted = true } }, option_list = {},
      }, 1, width)
      local rendered = {}
      for index = frame.content_range[1].first, frame.content_range[1].last do
        local line = frame.lines[index]
        assert(vim.fn.strdisplaywidth(line) <= width - 4, "long unbroken command text must wrap")
        rendered[#rendered + 1] = line:gsub("%s", "")
      end
      assert(table.concat(rendered) == "λ" .. string.rep("x", 200) .. "END", "wrapping must retain every character")
    end
  end
end

T["check_review_sections_expand_without_approving"] = function()
  local approval = require("forge.views.harness.approval")
  local picker = require("forge.views.picker")
  local layout = require("forge.views.picker.layout")
  local keymap = dofile("nvim/plugins/forge/tests/support/keymap.lua")
  local recording = vim.json.decode(table.concat(vim.fn.readfile(
    "nvim/plugins/forge/tests/fixtures/protocol/check-approval-review.json"), "\n"))
  local submitted = 0
  local shown = approval.open({ request_id = "checks", execution_kind = "managed", targets = {
    { target_id = "proposal", title = "Update project checks", detail = recording.detail, commands = {}, choices = {
      { choice_id = "allow_once", label = "Approve update" },
      { choice_id = "deny_once", label = "Reject update" },
    } },
  } }, {
    current = function() return true end,
    transcript_win = vim.api.nvim_get_current_win(), interrupt = function() end, closed = function() end,
    resolve = function(_, answers, callback)
      submitted = submitted + 1
      MiniTest.expect.equality(answers, { { item_id = "proposal", choice_id = "allow_once" } })
      callback(true)
    end,
  })
  MiniTest.finally(function() pcall(approval.close, shown) end)
  local instance = picker._state_for_test()
  local page = instance.spec.page_list[1]
  MiniTest.expect.equality(instance.state.selected_index_by_page.proposal, 0)
  MiniTest.expect.equality(page.option_list[4].review_section.expanded, true)
  MiniTest.expect.equality(page.option_list[5].review_section.expanded, false)
  MiniTest.expect.equality(page.option_list[6].review_section.expanded, false)
  local function expand(index)
    while picker._state_for_test().state.selected_index_by_page.proposal < index do keymap.invoke("<Down>") end
    while picker._state_for_test().state.selected_index_by_page.proposal > index do keymap.invoke("<Up>") end
    keymap.invoke("<CR>")
  end
  expand(5)
  MiniTest.expect.equality(submitted, 0)
  instance = picker._state_for_test()
  MiniTest.expect.equality(instance.spec.page_list[1].option_list[5].review_section.expanded, true)
  expand(5)
  expand(6)
  local current_page = picker._state_for_test().spec.page_list[1]
  MiniTest.expect.equality(current_page.option_list[6].review_section.expanded, true)
  for _, width in ipairs({ 30, 80 }) do
    local frame = layout.build(current_page, 0, width)
    local text = table.concat(frame.lines, "\n")
    local compact = text:gsub("%s", "")
    MiniTest.expect.equality(compact:find("rust-build", 1, true) ~= nil, true)
    MiniTest.expect.equality(compact:find("print'ready'", 1, true) ~= nil, true)
    MiniTest.expect.equality(text:find('"checks":', 1, true), nil)
    local additions, removals = false, false
    for _, span in ipairs(frame.content_span_list) do
      additions = additions or span.group == "ForgeAddLineNr"
      removals = removals or span.group == "ForgeDeleteLineNr"
    end
    MiniTest.expect.equality({ additions, removals }, { true, true })
  end
  MiniTest.expect.equality(submitted, 0)
  expand(1)
  MiniTest.expect.equality(submitted, 1)
end

T["background_approvals_follow_their_session"] = function()
  local session = require("forge.session")
  local picker = require("forge.views.picker")
  local approval = require("forge.views.harness.approval")
  local mock_client = dofile("nvim/plugins/forge/tests/support/mock_client.lua")
  local host, rpc = mock_client.new(), require("forge.rpc")
  host:defer(rpc.active.approval_resolve)
  local eq = MiniTest.expect.equality
  local function view(id)
    local state = session.new_harness_state()
    state.session = { id = id, name = id, provider = "mock" }
    state.transcript_win = vim.api.nvim_get_current_win()
    state.transcript_buf = vim.api.nvim_get_current_buf()
    state.timeline_tab = vim.api.nvim_get_current_tabpage()
    state.approval = { { request_id = id .. "-permission", execution_kind = "managed", targets = {
      { target_id = "color", title = "Color", detail = "Read the selected color", commands = {},
        choices = { { choice_id = "allow_once", label = "Allow once" } } },
      { target_id = "size", title = "Size", detail = "Read the selected size", commands = {},
        choices = { { choice_id = "allow_once", label = "Allow once" } } },
    } } }
    return state
  end
  local first = view("orchard")
  vim.cmd.tabnew()
  local second = view("garden")
  session.select_harness(second)
  require("forge.views.harness.session_sync").present_approval(false, first)
  eq(picker.is_open(), false)
  eq(require("forge.views.harness.plan_question.session").has_pending_decision(first), true)
  require("forge.views.harness.session_sync").present_approval(false, second)
  local previous = picker._state_for_test()
  local shown = second.approval_instance
  MiniTest.finally(function()
    pcall(approval.close, first.approval_instance)
    pcall(approval.close, second.approval_instance)
  end)
  eq(shown.host.owner_label, "Session garden")
  previous.spec.on_confirm({ page = previous.spec.page_list[1], option = { value = "allow_once" } })
  eq(picker._state_for_test().state.page_index, 2)

  vim.api.nvim_set_current_win(first.transcript_win)
  session.select_harness(first)
  assert(vim.wait(500, function() return first.approval_open end), "first approval did not appear on focus")
  eq(vim.api.nvim_get_current_tabpage(), first.timeline_tab)
  eq(first.approval_instance.host.owner_label, "Session orchard")
  approval.close(shown)
  eq(picker.is_open("approval"), true)
  previous.spec.on_confirm({ page = previous.spec.page_list[2], option = { value = "allow_once" } })
  host:expect_no_request(rpc.active.approval_resolve)

  vim.api.nvim_set_current_win(second.transcript_win)
  session.select_harness(second)
  assert(vim.wait(500, function() return second.approval_open end), "second approval did not return on focus")
  eq(picker._state_for_test().state.page_index, 2)
  eq(second.approval_instance.selection.color.choice_id, "allow_once")
end

T["check review shares adjacent gutter widths and keeps context per file"] = function()
  local rows = require("forge.views.harness.check_diff").rows(table.concat({
    "--- a/orchard", "+++ b/orchard",
    "@@ -998,2 +998,2 @@", "-pear", "+fig", " plum",
    "@@ -999,2 +999,2 @@", " plum", "--- apple", "+++ cherry",
    "--- a/pond", "+++ b/pond", "@@ -999 +999 @@", " plum",
  }, "\n"))
  local eq = MiniTest.expect.equality
  eq(#rows, 6)
  eq(rows[1].text, " 998        - pear")
  eq(rows[2].group, "ForgeAddBg")
  eq(rows[3].text, " 999   999    plum")
  eq(rows[4].text, "1000        - -- apple")
  eq(rows[5].text, "      1000  + ++ cherry")
  eq(rows[6].text, "999  999    plum")
end

return T
