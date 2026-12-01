if vim.g.forge_attachments_grid then
  local root = vim.fn.getcwd()
  local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
  local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
  local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
  local fixture_evidence = dofile("nvim/lua/forge/tests/support/evidence_directory.lua")("harness-attachments")
  local temporary = fixture_evidence.path
  local workspace, data = temporary .. "/workspace", temporary .. "/data"
  vim.fn.mkdir(workspace, "p")
  vim.fn.mkdir(data, "p")
  local owned_root = vim.uv.fs_realpath(temporary)
  vim.fn.writefile({ vim.json.encode({ checks = vim.empty_dict() }) }, workspace .. "/.forge.json")
  local image_path = workspace .. "/screen shot.png"
  local image_file = assert(io.open(image_path, "wb"))
  assert(image_file:write(vim.base64.decode("iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mP8/x8AAwMCAO+j5V8AAAAASUVORK5CYII=")))
  assert(image_file:close())
  local document_path = workspace .. "/report.pdf"
  vim.fn.writefile({ "%PDF-1.7", "attachment fixture", "%%EOF" }, document_path)
  -- Launch the shared pinned executable lease rather than a freshly scanned per-run copy.
  local binary = dofile("nvim/lua/forge/tests/support/host_executable.lua")()
  local original_stdpath = vim.fn.stdpath
  vim.fn.stdpath = function(kind) return (kind == "data" or kind == "config") and data or original_stdpath(kind) end
  package.loaded["forge.builder"] = { ensure = function(callback) callback({ ok = true, path = binary }) return function() end end }
  local client = require("forge.client")
  client._host_set_launcher_for_test(vim.system)
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local attachment = require("forge.views.harness.attachment")
  local failures, warnings = {}, {}
  require("forge.infra.notifications").error = function(message) failures[#failures + 1] = message end
  require("forge.infra.notifications").warn = function(message) warnings[#warnings + 1] = message end
  local wait_options = { timeout_ms = 4000, errors = failures }
  local success, failure = xpcall(function()
    vim.fn.chdir(workspace)
    require("forge").setup({ harness = { provider = "mock" } })
    require("forge").open_harness()
    wait_until(function() return state.ready and state.session and state.presentation and state.presentation.ready end,
      "Harness did not open", wait_options)
    vim.api.nvim_set_current_win(state.composer_win)
    vim.api.nvim_paste('"' .. image_path .. '"', false, -1)
    assert(attachment.pending(state.composer_buf), "file import did not run asynchronously")
    controller.submit()
    assert(#warnings == 1 and not require("forge.views.harness.activity").busy(state), "submission consumed an unfinished attachment")
    vim.api.nvim_buf_set_text(state.composer_buf, 0, 0, 0, 0, { "Inspect " })
    wait_until(function() return not attachment.pending(state.composer_buf) end, "image import did not finish", wait_options)
    local image_prompt = buffer.text(state.composer_buf)
    assert(image_prompt == "Inspect [Image #1]", image_prompt)
    local image_attachment = attachment.capture(state.composer_buf).attachments[1]
    assert(image_attachment and image_attachment.media_type == "image/png")
    assert(vim.fn.delete(image_path) == 0)

    vim.cmd("redraw!")
    local screen = vim.fn.screenpos(state.composer_win, 1, 1)
    assert(screen.row > 0, "composer is outside the attached editor grid")
    local rendered = ""
    for column = 1, 100 do rendered = rendered .. vim.fn.screenstring(screen.row, column) end
    assert(rendered:find("Inspect [Image #1]", 1, true) and not rendered:find("forge-attachment", 1, true),
      "attachment metadata was visible on the editor grid: " .. rendered)

    local selected = attachment.capture(state.composer_buf).attachments[1]
    vim.api.nvim_win_set_cursor(state.composer_win, { 1, selected.start })
    vim.cmd("normal! v")
    vim.api.nvim_win_set_cursor(state.composer_win, { 1, selected["end"] - 1 })
    keymap.feed("y")
    local image_reference = vim.fn.getreg('"')
    assert(image_reference == "[Image #1]", "yank copied non-text payload")
    local mock = dofile(root .. "/nvim/lua/forge/tests/support/mock_provider.lua")
    local held = mock.hold(state.session.id, "chat")
    local captured = attachment.capture(state.composer_buf)
    buffer.set(state.composer_buf, { "Attachment editing fixture" })
    controller.submit()
    assert(held:wait().prompt == "Attachment editing fixture")
    buffer.set(state.composer_buf, { image_prompt })
    attachment.restore(state.composer_buf, captured.attachments)
    controller.queue_submit()
    assert(#state.queue == 1 and state.queue[1].text == image_prompt and #state.queue[1].attachments == 1, "queued prompt lost the attachment")
    wait_until(function() return state.queue[1] and not state.queue[1].local_only end,
      "queued attachment was not acknowledged", wait_options)
    buffer.set(state.composer_buf, { "Unsent draft" })
    controller.edit_queued(-1)
    vim.api.nvim_buf_set_text(state.composer_buf, 0, 0, 0, 0, { "Edited: " })
    controller.submit()
    assert(buffer.text(state.composer_buf) == "Unsent draft", "queue edit lost its original draft")
    -- Editor drafts await host acknowledgement in `input.drafts`; the committed edit replaces the
    -- confirmed host message that carries the attachment.
    wait_until(function()
      for _, draft in ipairs(state.input.drafts) do
        if draft.draft_state == "pending" then return false end
      end
      return not state.queue_edit and vim.iter(state.input.confirmed):any(function(message)
        return message.text == "Edited: " .. image_prompt and #(message.attachments or {}) == 1
      end)
    end, "attachment edit was not acknowledged", wait_options)
    held:release()
    wait_until(function() return not require("forge.views.harness.activity").busy(state) and #state.queue == 0 end,
      "queued attachment prompt did not settle", wait_options)
    assert(state.session.name == "Attachment editing fixture", "queued input replaced the conversation name")
    wait_until(function()
      for _, line in ipairs(buffer.lines(state.transcript_buf)) do
        if line:find("Edited: Inspect [Image #1]", 1, true) and not line:find("Mock response", 1, true) then return true end
      end
      return false
    end, "prompt preview wrapped hidden attachment metadata", wait_options)

    local literal = "Explain [Image #1](forge-attachment:broken) and <image path=missing.png> as source text"
    buffer.set(state.composer_buf, { literal })
    attachment.restore(state.composer_buf, {})
    assert(#attachment.capture(state.composer_buf).attachments == 0)
    controller.submit()
    wait_until(function() return not require("forge.views.harness.activity").busy(state) end,
      "literal source prompt did not settle", wait_options)
    wait_until(function()
      return buffer.text(state.transcript_buf):find("forge-attachment:broken", 1, true) ~= nil
    end, "literal attachment syntax disappeared from the transcript", wait_options)

    buffer.set(state.composer_buf, { "" })
    vim.api.nvim_win_set_cursor(state.composer_win, { 1, 0 })
    vim.api.nvim_paste('"' .. document_path .. '"', false, -1)
    wait_until(function() return not attachment.pending(state.composer_buf) end, "PDF import did not finish", wait_options)
    local document_reference = buffer.text(state.composer_buf)
    assert(document_reference:match("^%[PDF #%d+%]$"), "PDF was not imported as an attachment")
    local document_attachment = attachment.capture(state.composer_buf).attachments[1]
    buffer.set(state.composer_buf, { "Image: " .. image_reference, "Document: " .. document_reference })
    image_attachment.start, image_attachment["end"] = 7, 7 + #image_reference
    document_attachment.start = #("Image: " .. image_reference .. "\nDocument: ")
    document_attachment["end"] = document_attachment.start + #document_reference
    attachment.restore(state.composer_buf, { image_attachment, document_attachment })
    assert(#attachment.capture(state.composer_buf).attachments == 2)
    vim.cmd("redraw!")
  end, debug.traceback)

  require("forge.views.harness.workspace").release(state)
  if state.presentation then state.presentation.close() end
  client.host_stop()
  local collected = vim.wait(5000, function() return client._client.process == nil end, 10)
  vim.fn.chdir(root)
  vim.fn.stdpath = original_stdpath
  assert(not vim.uv.fs_stat(temporary) or vim.uv.fs_realpath(temporary) == owned_root, "attachment fixture cleanup escaped its temporary root")
  if success then
    local release_failure
    wait_until(function()
      release_failure = fixture_evidence.release(true)
      return release_failure == nil
    end, "attachment fixture evidence was not released", { timeout_ms = 4000, context = function() return tostring(release_failure) end })
  end
  assert(collected, "attachment host was not collected")
  assert(success, tostring(failure) .. "\nArtifacts: " .. temporary)
  return
end

if vim.g.forge_attachments_burst then
  -- Child half of `paste_and_submit_in_one_write`: open Harness on MockProvider and expose the
  -- composer, every submission sent to the host, and the warnings, for the parent to inspect.
  local root = vim.fn.getcwd()
  local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
  local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
  local workspace, data = vim.fn.tempname(), vim.fn.tempname()
  vim.fn.mkdir(workspace, "p")
  vim.fn.mkdir(data, "p")
  vim.fn.writefile({ vim.json.encode({ checks = vim.empty_dict() }) }, workspace .. "/.forge.json")
  local file_path = workspace .. "/notes.txt"
  vim.fn.writefile({ "attachment fixture" }, file_path)
  local binary = dofile("nvim/lua/forge/tests/support/host_executable.lua")()
  local original_stdpath = vim.fn.stdpath
  vim.fn.stdpath = function(kind) return (kind == "data" or kind == "config") and data or original_stdpath(kind) end
  package.loaded["forge.builder"] = { ensure = function(callback) callback({ ok = true, path = binary }) return function() end end }
  local client = require("forge.client")
  client._host_set_launcher_for_test(vim.system)
  local state = require("forge.session").harness
  local attachment = require("forge.views.harness.attachment")
  local failures, warnings, submitted = {}, {}, {}
  require("forge.infra.notifications").error = function(message) failures[#failures + 1] = message end
  require("forge.infra.notifications").warn = function(message) warnings[#warnings + 1] = message end
  local request = client.request
  client.request = function(spec, callback)
    local action = spec.method == "session.input.apply" and spec.params.action
    if action and action.kind == "submit" then submitted[#submitted + 1] = action.message.text end
    return request(spec, callback)
  end
  vim.fn.chdir(workspace)
  require("forge").setup({ harness = { provider = "mock" } })
  require("forge").open_harness()
  wait_until(function() return state.ready and state.session and state.presentation and state.presentation.ready end,
    "Harness did not open", { timeout_ms = 4000, errors = failures })
  vim.api.nvim_set_current_win(state.composer_win)
  _G.forge_burst = {
    file_path = file_path,
    compose = function(text)
      buffer.set(state.composer_buf, { text })
      warnings, submitted = {}, {}
    end,
    observe = function()
      return { text = buffer.text(state.composer_buf), pending = attachment.pending(state.composer_buf),
        attachments = #attachment.capture(state.composer_buf).attachments, submitted = submitted,
        warnings = warnings, failures = failures }
    end,
    stop = function()
      require("forge.views.harness.workspace").release(state)
      if state.presentation then state.presentation.close() end
      client.host_stop()
      vim.wait(4000, function() return client._client.process == nil end, 10)
      vim.fn.chdir(root)
    end,
  }
  return
end

local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")

local T = MiniTest.new_set({ hooks = isolation.hooks() })

-- requires-forge-host
T["harness_attachments"] = function()
  local child = MiniTest.new_child_neovim()
  child.start({ "-u", "NONE", "-i", "NONE", "--noplugin" })
  MiniTest.finally(function() pcall(child.stop) end)
  child.api.nvim_ui_attach(100, 32, { rgb = true })
  child.lua([[
    vim.g.forge_attachments_grid = true
    vim.opt.runtimepath:prepend(vim.fn.getcwd() .. '/nvim')
    dofile('nvim/lua/forge/tests/integration/views/harness/harness_attachments.test.lua')
  ]])
end

-- The terminal UI sends a bracketed paste as a queued `nvim_paste` event and the keys after it
-- through `nvim_input`, which writes the typeahead on arrival. RPC notifications from the parent
-- reproduce one terminal write that holds both.
-- requires-forge-host
T["paste_and_submit_in_one_write"] = function()
  local child = MiniTest.new_child_neovim()
  child.start({ "-u", "NONE", "-i", "NONE", "--noplugin" })
  MiniTest.finally(function()
    pcall(child.lua, "_G.forge_burst.stop()")
    pcall(child.stop)
  end)
  child.api.nvim_ui_attach(100, 32, { rgb = true })
  child.lua([[
    vim.g.forge_attachments_burst = true
    vim.opt.runtimepath:prepend(vim.fn.getcwd() .. '/nvim')
    dofile('nvim/lua/forge/tests/integration/views/harness/harness_attachments.test.lua')
  ]])
  local function settle(done)
    local observed
    vim.wait(4000, function()
      observed = child.lua_get("_G.forge_burst.observe()")
      return done(observed)
    end, 20)
    return observed
  end
  local file_path = child.lua_get("_G.forge_burst.file_path")

  -- A path pasted before Ctrl-S belongs to the draft: the submit waits for its import.
  child.lua([[_G.forge_burst.compose("Name this file: ")]])
  child.type_keys("A")
  child.api_notify.nvim_paste(file_path, false, -1)
  child.api_notify.nvim_input("<C-s>")
  local observed = settle(function(state) return not state.pending and #state.warnings > 0 end)
  MiniTest.expect.equality({ observed.text:match("^Name this file: %[File #%d+%]$") ~= nil, observed.attachments,
    observed.submitted, observed.warnings }, { true, 1, {}, { "Wait for the attachment import to finish" } })

  -- Keys typed after Ctrl-S in the same write never join the submitted text.
  child.type_keys("<Esc>")
  child.lua([[_G.forge_burst.compose("Send this")]])
  child.type_keys("A")
  child.api_notify.nvim_input("<C-s>later")
  observed = settle(function(state) return #state.warnings > 0 or #state.submitted > 0 end)
  MiniTest.expect.equality({ observed.text, observed.submitted }, { "Send thislater", {} })

  -- A Ctrl-S with nothing after it still submits the draft.
  child.type_keys("<Esc>")
  child.lua([[_G.forge_burst.compose("Send now")]])
  child.type_keys("A")
  child.api_notify.nvim_input("<C-s>")
  observed = settle(function(state) return #state.submitted > 0 end)
  MiniTest.expect.equality({ observed.submitted, observed.failures }, { { "Send now" }, {} })
end

T["submit_leaves_insert_mode"] = function()
  local child = MiniTest.new_child_neovim()
  child.start({ "-u", "NONE", "-i", "NONE", "--noplugin" })
  MiniTest.finally(function() pcall(child.stop) end)
  local composer = child.lua([[
    vim.opt.runtimepath:prepend(vim.fn.getcwd() .. "/nvim")
    local state = require("forge.session").harness
    local controller = require("forge.views.harness.controller")
    state.session = { id = "composer-submit", provider = "mock" }
    state.capability = {}
    state.composer_win = vim.api.nvim_get_current_win()
    state.composer_buf = vim.api.nvim_get_current_buf()
    state.presentation = { capture_prompt = function()
      return { buffer = state.composer_buf, document = "composer", is_current = function() return true end }
    end }
    controller.refresh_winbar = function() end
    require("forge.views.harness.prompt_history").record = function() end
    local host = dofile("nvim/lua/forge/tests/support/input.lua").new(state)
    require("forge.client").request = function(spec, callback)
      assert(host.request(spec.method, spec.params, callback), spec.method)
    end
    require("forge.views.harness.input_state").attach(state, function() end)
    _G.submission_requests = host.requests
    vim.api.nvim_buf_set_lines(state.composer_buf, 0, -1, false, { "Send now" })
    require("forge.shared.keymaps").setup_view_keymaps(state.composer_buf, "harness", controller.command_set())
    return state.composer_win
  ]])
  child.type_keys("A")
  MiniTest.expect.equality(child.api.nvim_get_mode().mode, "i")
  child.type_keys("<C-s>")
  dofile("nvim/lua/forge/tests/support/wait.lua")(function()
    return child.lua_get("#_G.submission_requests") == 1
  end, "the composer did not submit")
  MiniTest.expect.equality(child.lua_get("_G.submission_requests[1].parameters.action.message.text"), "Send now")
  MiniTest.expect.equality({ child.api.nvim_get_mode().mode, child.api.nvim_get_current_win() }, { "n", composer })
end

return T
