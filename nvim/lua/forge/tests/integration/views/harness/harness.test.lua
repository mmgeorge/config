local MiniTest = require("mini.test")
local eq = MiniTest.expect.equality
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
local buffer = dofile("nvim/lua/forge/tests/support/buffer.lua")
local keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
local temp = dofile("nvim/lua/forge/tests/support/temp.lua")
local notify = dofile("nvim/lua/forge/tests/support/notify.lua")
local mock_client = dofile("nvim/lua/forge/tests/support/mock_client.lua")
local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
local host = dofile("nvim/lua/forge/tests/support/host.lua")
local deferred = dofile("nvim/lua/forge/tests/support/deferred.lua")
local git_repository = dofile("nvim/lua/forge/tests/support/git_repository.lua")
local check_tool_path = vim.fs.normalize(vim.fn.fnamemodify("nvim/lua/forge/tests/fixtures/check_tool.lua", ":p"))

local T = MiniTest.new_set({ hooks = isolation.hooks() })

local function stub_path_matcher()
  stub(package.loaded, "snacks.picker.core.matcher", {
    new = function()
      return {
        fuzzy = function(_, path, _, characters)
          return vim.fn.matchfuzzypos({ path }, table.concat(characters), { matchseq = 1 })[3][1]
        end,
      }
    end,
  })
end

local function stub_file_walk(root, skip, paths)
  local search = require("forge.views.harness.completion.file_search")
  stub(search, "walk", function(index, actual_skip)
    eq(index.root, vim.fs.normalize(root))
    eq(actual_skip, skip)
    index.paths = table.concat(paths, "\0") .. "\0"
    local ready = index.ready
    index.ready = nil
    ready(index.paths)
  end)
end

T["at_completion_lists_paths_through_a_pipe_and_ranks_locally"] = function()
  local root = temp.directory("completion-pipe")
  local errors = notify.capture({ min_level = vim.log.levels.ERROR })
  stub_path_matcher()
  local command, options, publish
  local process_count = 0
  local original_executable
  original_executable = stub(vim.fn, "executable", function(name)
    if name == "fd" then return 1 end
    return original_executable(name)
  end)
  stub(vim.fn, "jobstart", function() error("path discovery opened a terminal job") end)
  stub(vim, "system", function(args, settings, done)
    process_count = process_count + 1
    command, options, publish = args, settings, done
    return { is_closing = function() return true end }
  end)

  local source = require("forge.views.harness.completion.file_source").new({ menu_limit = 5 })
  local composer = buffer.scratch({}, { filetype = "ForgeHarnessInput" })
  local prompt = require("forge.shared.prompt")
  vim.api.nvim_set_current_buf(composer)
  stub(prompt, "get", function() return {} end)
  stub(prompt, "workspace", function() return root end)
  stub(prompt, "capture_owner", function() return function() return true end end)

  local token, items = "/goal impl @.PLANS", nil
  source:get_completions({ cursor = { 1, #token }, line = token, bufnr = composer, id = 1 }, function(response)
    items = response.items
  end)
  eq(command and command[1], "fd")
  eq(options.cwd, root)
  eq(options.stdout, true)
  eq(vim.tbl_contains(command, "--print0"), true)
  eq(vim.tbl_contains(command, "--exclude=.git/"), true)
  publish({ code = 0, stdout = ".plans/\0.notes/\0.notes/readme.md\0", stderr = "" })
  wait_until(function() return items end, "path completion did not publish")
  errors:assert_none()
  eq(#items, 1)
  eq(items[1].label, "@.plans/")
  eq(items[1].textEdit.range.start.character, #"/goal impl ")
  eq(items[1].kind, vim.lsp.protocol.CompletionItemKind.Folder)
  eq(process_count, 1)
end

T["slash_completion_matches_the_typed_arguments"] = function()
  local source = require("forge.views.harness.completion.command_source").new()
  local function labels(line)
    local items
    source:get_completions({ line = line, cursor = { 1, #line } }, function(result)
      items = vim.tbl_map(function(item) return item.label end, result.items)
    end)
    return items
  end

  eq(labels("/goal impl @"), {})
  eq(labels("/goal impl"), {})
  eq(labels("/goal resume Review the draft"), {})
  eq(labels("/goal "), { "/goal pause", "/goal resume", "/goal clear" })
  eq(labels("/goal   res"), { "/goal resume" })
  eq(labels("/plan accept "), { "/plan accept on", "/plan accept off" })
end

T["source_opened_from_transcript_or_composer_keeps_editor_gutter"] = function()
  local root = temp.directory("harness-gutter")
  vim.wo.number, vim.wo.relativenumber, vim.wo.statuscolumn = true, true, "%l "
  local _, transcript, _, composer = require("forge.views.harness.layout").open("gutter")
  for _, window in ipairs({ transcript, composer }) do
    vim.api.nvim_set_current_win(window)
    eq({ vim.wo.number, vim.wo.relativenumber }, { false, false })
    local file = window == transcript and "transcript.lua" or "composer.lua"
    vim.fn.writefile({ "return true" }, root .. "/" .. file)
    require("forge.views.harness.source_actions").open_file(root, { path = file })
    eq(vim.fn.expand("%:t"), file)
    eq({ vim.wo.number, vim.wo.relativenumber, vim.wo.statuscolumn }, { true, true, "%l " })
    vim.cmd.tabclose()
  end
end

T["at_completion_searches_files_and_directories_without_git"] = function()
  local errors = notify.capture({ min_level = vim.log.levels.ERROR })
  local root = temp.directory("completion")
  stub_path_matcher()
  stub_file_walk(root, { ".git", "node_modules", "generated" }, { "source/", "source/empty/", "source/café menu.lua" })
  local other = temp.directory("other-completion")
  vim.fn.writefile({}, other .. "/outside-launch-root")
  local previous = vim.fn.getcwd()
  MiniTest.finally(function() pcall(vim.api.nvim_set_current_dir, previous) end)
  vim.api.nvim_set_current_dir(root)
  local FileSource = require("forge.views.harness.completion.file_source")
  vim.api.nvim_set_current_dir(previous)
  local harness = require("forge.session").harness
  harness.session = { workspace = other }
  local source = FileSource.new({ walker_skip = { "generated" }, menu_limit = 5 })
  local composer = buffer.scratch({}, { filetype = "ForgeHarnessInput" })
  vim.api.nvim_set_current_buf(composer)
  local function matches(query, context_id)
    local line = "Look at @" .. query
    buffer.set(composer, line .. " here")
    vim.api.nvim_win_set_cursor(0, { 1, #line })
    local result
    source:get_completions({ line = line .. " here", cursor = { 1, #line }, bufnr = composer, id = context_id or 1 },
      function(response) result = response end)
    wait_until(function() return result end, "workspace completion did not finish")
    assert(#errors == 0, table.concat(errors:messages(), " "):gsub("%s+", " "))
    return result
  end
  local all = matches("")
  assert(#all.items == 3, "Expected three walked paths, got " .. #all.items)
  local fuzzy = matches("s/cfm")
  eq(#fuzzy.items, 1)
  eq(fuzzy.items[1].textEdit, {
    newText = "@source/café menu.lua",
    range = { start = { line = 0, character = 8 }, ["end"] = { line = 0, character = 14 } },
  })
  local directory = matches("s/emt")
  eq(directory.items[1].kind, vim.lsp.protocol.CompletionItemKind.Folder)
  eq(directory.items[1].textEdit.newText, "@source/empty/")
  eq(directory.is_incomplete_forward and directory.is_incomplete_backward, true)
  eq(matches("nomatch").items, {})
  harness.session = { workspace = temp.directory("empty-completion") }
  eq(#matches("", 2).items, 3)
end

T["at_completion_paths_delete_as_one_edit_with_backspace_or_opt_in_binding"] = function()
  local composer = require("forge.views.harness.layout").create_composer_buffer("completion-deletion")
  vim.api.nvim_set_current_buf(composer)
  vim.opt.backspace = { "indent", "eol", "start" }
  local commands = require("forge.views.harness.controller").composer_command_set()
  local keymaps = require("forge.shared.keymaps")
  keymaps.setup_view_keymaps(composer, "harness", commands)
  eq(keymap.find("q", { buffer = composer }), nil)
  stub(require("forge.infra.config").options.keymaps.harness, "delete_completed_path", "q")
  keymaps.setup_view_keymaps(composer, "harness", commands)
  local source = require("forge.views.harness.completion.file_source").new()
  local path = "source/café menu.é"
  local label = "@" .. path
  local function accept(prefix, suffix)
    buffer.set(composer, prefix .. "@ca" .. suffix)
    local first = #prefix
    source:execute({ bufnr = composer }, {
      data = { root = vim.fn.getcwd(), path = path },
      textEdit = { newText = label, range = {
        start = { line = 0, character = first }, ["end"] = { line = 0, character = first + 3 },
      } },
    }, function() end, function()
      vim.api.nvim_buf_set_text(composer, 0, first, 0, first + 3, { label })
    end)
  end

  accept("see ", "")
  keymap.feed("A<BS><Esc>")
  eq(vim.api.nvim_get_current_line(), "see ")
  keymap.feed("u")
  eq(vim.api.nvim_get_current_line(), "see " .. label)
  keymap.feed("A<Esc>q")
  eq(vim.api.nvim_get_current_line(), "see ")
  keymap.feed("u")
  eq(vim.api.nvim_get_current_line(), "see " .. label)
  keymap.feed("Aq<Esc>")
  eq(vim.api.nvim_get_current_line(), "see " .. label .. "q")
  keymap.feed("q")
  eq(vim.api.nvim_get_current_line(), "see " .. label)
  keymap.feed("q")
  eq(vim.api.nvim_get_current_line(), "see ")

  local input = require("forge.text.input")
  stub(require("forge.text.service"), "initialize", function() end)
  input.attach(composer, { kind = "prompt", root = vim.fn.getcwd() })
  MiniTest.finally(function() pcall(input.detach, composer) end)
  accept("open ", " please")
  keymap.feed("0iNow <Esc>")
  vim.api.nvim_win_set_cursor(0, { 1, #("Now open " .. label) })
  keymap.feed("i<BS>it<Esc>")
  eq(vim.api.nvim_get_current_line(), "Now open it please")

  buffer.set(composer, "see @draft")
  keymap.feed("A<BS>q<Esc>")
  eq(vim.api.nvim_get_current_line(), "see @drafq")
end

T["at_completion_pages_large_workspaces_without_losing_matches"] = function()
  stub_path_matcher()
  local search = require("forge.views.harness.completion.file_search")
  local walks, pending = 0, nil
  stub(search, "walk", function(index)
    walks, pending = walks + 1, index
    index.stop = function() end
  end)
  local source = require("forge.views.harness.completion.file_source").new({ menu_limit = 3 })
  local composer = buffer.scratch({}, { filetype = "ForgeHarnessInput" })
  vim.api.nvim_set_current_buf(composer)
  local function request(query, callback)
    local token = "@" .. query
    buffer.set(composer, token .. " ")
    vim.api.nvim_win_set_cursor(0, { 1, #token })
    return source:get_completions({ cursor = { 1, #token }, line = token .. " ", bufnr = composer, id = 1 }, callback)
  end
  local stale, initial = false, nil
  request("old", function() stale = true end)
  request("", function(response) initial = response.items end)
  eq(walks, 1)
  local paths = {}
  for i = 1, 4096 do paths[i] = ("src/nested/file-%d"):format(i) end
  paths[#paths + 1] = "pkg/src/needle.lua"
  pending.paths = table.concat(paths, "\0") .. "\0"
  pending.ready(pending.paths)
  wait_until(function() return initial end, "bare @ never published")
  eq(stale, false)
  eq(#initial, 3)
  local function matches(query)
    local items
    request(query, function(response) items = response.items end)
    wait_until(function() return items end, "filtered @ never published")
    return items
  end
  eq(matches("src/")[1].label, "@pkg/src/needle.lua")
  eq(matches("src/ndl")[1].label, "@pkg/src/needle.lua")
  eq(#matches("file"), 3)
  eq(matches("file-4096")[1].label, "@src/nested/file-4096")
  eq(walks, 1)
end

T["at_completion_browses_explicit_parent_paths"] = function()
  local errors = notify.capture({ min_level = vim.log.levels.ERROR })
  stub_path_matcher()
  local ancestor = temp.directory("completion-ancestor")
  local root = ancestor .. "/parent/launch"
  stub_file_walk(root, { ".git", "node_modules" }, { "local-empty/" })
  vim.fn.mkdir(root .. "/local-empty", "p")
  vim.fn.mkdir(ancestor .. "/parent/sibling/subempty", "p")
  vim.fn.mkdir(ancestor .. "/parent/node_modules", "p")
  vim.fn.writefile({}, ancestor .. "/parent/sibling/README.md")
  vim.fn.writefile({}, ancestor .. "/parent/top-level.lua")
  vim.fn.writefile({}, ancestor .. "/ancestor.txt")

  local previous = vim.fn.getcwd()
  vim.api.nvim_set_current_dir(root)
  local source = require("forge.views.harness.completion.file_source").new({ menu_limit = 10 })
  vim.api.nvim_set_current_dir(previous)

  local composer = buffer.scratch({}, { filetype = "ForgeHarnessInput" })
  vim.api.nvim_set_current_buf(composer)
  local function matches(query)
    local line = "Look at @" .. query
    buffer.set(composer, line .. " here")
    vim.api.nvim_win_set_cursor(0, { 1, #line })
    local result
    source:get_completions({ cursor = { 1, #line }, line = line .. " here", bufnr = composer, id = 1 },
      function(response) result = response.items end)
    wait_until(function() return result end, "parent completion did not finish")
    errors:assert_none()
    return result
  end
  local function labels(query)
    local result = vim.tbl_map(function(item) return item.label end, matches(query))
    table.sort(result)
    return result
  end

  eq(labels(""), { "@local-empty/" })
  eq(labels("../"), { "@../launch/", "@../sibling/", "@../top-level.lua" })
  local siblings = matches("../sib")
  eq(#siblings, 1)
  local sibling = siblings[1]
  eq(sibling.kind, vim.lsp.protocol.CompletionItemKind.Folder)
  eq(sibling.textEdit, {
    newText = "@../sibling/",
    range = { start = { line = 0, character = 8 }, ["end"] = { line = 0, character = 15 } },
  })
  eq(labels("../sibling/"), { "@../sibling/README.md", "@../sibling/subempty/" })
  eq(matches("../sibling/rea")[1].kind, vim.lsp.protocol.CompletionItemKind.File)
  eq(labels("../sibling/subempty/"), {})
  eq(labels("../missing/"), {})
  eq(labels("../../anc"), { "@../../ancestor.txt" })
  eq(labels(""), { "@local-empty/" })
end

T["editor_ask_key_appends_to_the_active_draft_without_submitting"] = function()
  local session = require("forge.session")
  local layout = require("forge.views.harness.layout")
  local client = require("forge.client")
  local function displayed_session(id, draft)
    local state = session.new_harness_state()
    state.session = { id = id }
    state.transcript_buf, state.transcript_win, state.composer_buf, state.composer_win, state.timeline_tab = layout.open(id)
    session.register_harness(id, state)
    buffer.set(state.composer_buf, draft)
    return state
  end
  local source_window = vim.api.nvim_get_current_win()
  local source_path = temp.file(".ts", { "const name = 'example'", "console.log(name)" })
  vim.cmd.edit(vim.fn.fnameescape(source_path))
  local source = vim.api.nvim_get_current_buf()
  local active = displayed_session("editor-ask-active", "Draft already in progress")
  local other = displayed_session("editor-ask-other", "Leave this draft alone")
  session.select_harness(other)
  session.activate_session(active.session.id)
  client.request = function() error("quoting editor text must not submit or amend server state") end
  local binding = assert(vim.iter(require("plugins.forge")[1].keys):find(function(mapping) return mapping[1] == "A" end))
  vim.keymap.set(binding.mode, binding[1], binding[2])

  vim.api.nvim_set_current_win(source_window)
  vim.api.nvim_win_set_cursor(source_window, { 1, 6 })
  keymap.feed("v3lA<Esc>")
  eq(vim.api.nvim_get_current_win(), active.composer_win)
  eq(buffer.lines(active.composer_buf), {
    "Draft already in progress", "", "File: " .. source_path, "Location: line 1", "", "> name", "", "",
  })

  vim.api.nvim_set_current_win(source_window)
  vim.api.nvim_win_set_cursor(source_window, { 2, 0 })
  keymap.feed("A<Esc>")
  eq(vim.api.nvim_get_current_win(), source_window)
  keymap.feed("VA<Esc>")
  eq(vim.api.nvim_get_current_win(), active.composer_win)
  eq(buffer.lines(active.composer_buf), {
    "Draft already in progress", "", "File: " .. source_path, "Location: line 1", "", "> name", "",
    "File: " .. source_path, "Location: line 2", "", "> console.log(name)", "", "",
  })
  eq(buffer.text(other.composer_buf), "Leave this draft alone")
  eq(buffer.lines(source), { "const name = 'example'", "console.log(name)" })

  local invoked = false
  vim.keymap.set("n", "A", function() invoked = true end, { buffer = source })
  vim.api.nvim_set_current_win(source_window)
  keymap.feed("A")
  eq(invoked, true)
  eq(vim.api.nvim_get_current_win(), source_window)
end

T["editor_prompt_captures_visual_text_and_active_session_before_input"] = function()
  local session = require("forge.session")
  local requests = mock_client.respond({
    ["session.active.input.get"] = { revision = 0, messages = {}, suspended = false },
    ["session.active.input.apply"] = { revision = 1, suspended = false },
  })
  require("plugins.forge")[1].config(nil, {})
  local source = temp.file(".lua", { "local naïve = true", "return naïve" })
  vim.cmd.edit(vim.fn.fnameescape(source))
  local source_buffer = vim.api.nvim_get_current_buf()
  local function bound_state(id)
    local state = session.new_harness_state()
    state.session = { id = id }
    state.composer_buf = buffer.scratch({ "Unsent composer draft" })
    session.register_harness(id, state)
    require("forge.views.harness.input_state").attach(state, function() end)
    return state
  end
  local active = bound_state("active")
  local other = bound_state("other")
  session.select_harness(other)
  session.activate_session("active", "mock")
  vim.keymap.set("x", "<F6>", "<Cmd>ForgeAsk<CR>")
  vim.api.nvim_win_set_cursor(0, { 1, 6 })
  keymap.feed("v4l<F6>")
  local editor_buffer = vim.api.nvim_get_current_buf()
  eq(vim.bo[editor_buffer].filetype, "ForgeEditorPrompt")
  local notices = notify.capture({ min_level = vim.log.levels.WARN, notifications = true })
  buffer.set(editor_buffer, { "/task refresh" })
  keymap.feed("<C-s>")
  wait_until(function() return notices[1] end, "editor prompt did not reject the retired command")
  eq(buffer.text(editor_buffer), "/task refresh")
  eq(#requests, 2)
  buffer.set(source_buffer, { "Edited while the input was open" })
  session.activate_session("other", "mock")
  buffer.set(editor_buffer, { "What does this name represent?" })
  keymap.feed("<C-s>")
  wait_until(function() return requests[3] end, "editor prompt did not submit")
  local submitted = requests[3].spec
  eq(submitted.session_id, "active")
  eq(submitted.method, "session.active.input.apply")
  local message = submitted.params.action.message
  eq(message.intent, "auto")
  eq(message.purpose, { kind = "user" })
  eq(message.text, ("Answer the question about the code below without changing files.\n\n"
    .. "What does this name represent?\n\nFile: %s\nLocation: line 1\n\n    naïve")
    :format(vim.api.nvim_buf_get_name(source_buffer)))
  eq(buffer.text(active.composer_buf), "Unsent composer draft")
  eq(buffer.text(other.composer_buf), "Unsent composer draft")
  eq(vim.api.nvim_get_current_buf(), source_buffer)
end

T["editor_and_agent_prompts_share_prompt_setup"] = function()
  stub(require("forge.text.service"), "initialize", function() end)
  local session = require("forge.session")
  local prompts = require("forge.shared.prompt")
  local model = { id = "different", label = "Different", reasoning = { "low", "high" } }
  local requests = mock_client.respond({
    ["session.active.input.get"] = { revision = 0, messages = {}, suspended = false },
    ["session.active.input.apply"] = { revision = 1, suspended = false },
    ["session.active.provider.skill.list"] = function(spec, callback)
      callback({ { name = spec.session_id .. "-skill", enabled = true } })
    end,
    ["session.active.agent.model.list"] = { models = { model }, capability = { model_selection = true } },
    ["session.active.configure"] = {},
  })
  require("plugins.forge")[1].config(nil, {})
  local first_workspace, second_workspace = temp.directory("editor-destination"), temp.directory("child-destination")
  local function state(id, workspace)
    local owner = session.new_harness_state()
    owner.session = { id = id, provider = "mock", workspace = workspace, model = model.id, effort = "low" }
    owner.capability = { model_selection = true, catalog = { skill = true } }
    owner.model_list, owner.model_provider = { model }, "mock"
    session.register_harness(id, owner)
    require("forge.views.harness.input_state").attach(owner, function() end)
    return owner
  end
  local first, second = state("editor", first_workspace), state("child-parent", second_workspace)
  local source = temp.file(".lua", { "local value = 42" })
  local image = temp.file(".png", {})
  vim.cmd.edit(vim.fn.fnameescape(source))
  session.select_harness(first)
  session.activate_session("editor", "mock")
  vim.cmd("ForgeInline")
  local editor = assert(prompts.get(vim.api.nvim_get_current_buf()))
  eq(prompts.workspace(editor), first_workspace)
  session.select_harness(second)
  local function skill_labels(owner)
    local result
    require("forge.views.harness.completion.command_source").new():get_completions({
      line = "$", cursor = { 1, 1 }, bufnr = owner.buffer,
    }, function(response) result = vim.tbl_map(function(item) return item.label end, response.items) end)
    wait_until(function() return result end, "skill lookup did not finish")
    return result
  end
  eq(skill_labels(editor), { "$editor-skill" })
  local function effort_up(owner)
    require("forge.shared.view_command_set").dispatch(owner.commands, "effort_up", {})
  end
  effort_up(editor)
  local configured = vim.iter(requests):find(function(request) return request.spec.method == "session.active.configure" end).spec
  eq({ configured.session_id, configured.params.effort }, { "editor", "high" })
  local function attach_image(owner)
    vim.api.nvim_paste(image, false, -1)
    wait_until(function() return #require("forge.views.harness.attachment").capture(owner.buffer).attachments == 1 end,
      "image did not become an attachment")
  end
  attach_image(editor)
  keymap.feed("<C-s>")
  wait_until(function()
    return vim.iter(requests):any(function(request)
      return request.spec.method == "session.active.input.apply" and request.spec.params.action.message ~= nil
    end)
  end, "editor draft did not reach Harness")
  local sent = vim.iter(requests):find(function(request)
    return request.spec.method == "session.active.input.apply" and request.spec.params.action.message ~= nil
  end).spec
  eq({ sent.session_id, sent.params.action.message.attachments }, { "editor", { image } })

  local spawned
  require("forge.views.harness.spawn_picker").open({
    host = { control_win = vim.api.nvim_get_current_win() },
    session = second, profile = "worker", access = "read",
    document = { default_profile = "worker", profiles = { worker = {
      enabled = true, description = "Worker", provider = "mock", model = model.id, reasoning_effort = "low",
    } } },
    on_spawn = function(request) spawned = request end,
  })
  local child = assert(prompts.get(vim.api.nvim_get_current_buf()))
  eq({ child.target.profile, prompts.workspace(child) }, { "worker", second_workspace })
  eq(skill_labels(child), { "$child-parent-skill" })
  effort_up(child)
  eq(child.target.selection.effort, "high")
  attach_image(child)
  keymap.feed("<C-s>")
  wait_until(function() return spawned end, "child draft did not submit")
  eq({ spawned.profile, spawned.selection.effort, spawned.draft.attachments }, { "worker", "high", { image } })
end

-- requires-forge-host
T["editor_prompts_create_an_active_timeline_and_show_its_live_status"] = function()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local original_directory = vim.fn.getcwd()
  MiniTest.finally(function() pcall(vim.fn.chdir, original_directory) end)
  local workspace = temp.directory("editor-prompt-workspace")
  local source = workspace .. "/source.lua"
  vim.fn.writefile({ "local value = 42", "return value" }, source)
  local client = host.start({ config = true }).client
  local diagnostics = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  require("plugins.forge")[1].config(nil, { harness = { provider = "mock" } })
  -- Mock is the initialized host default and cannot be selected explicitly.
  local create = client.session_create
  stub(client, "session_create", function(options, callback)
    eq(options.provider, "mock")
    local request = vim.deepcopy(options)
    request.provider = nil
    create(request, callback)
  end)
  local session = require("forge.session")
  local harness = require("forge.views.harness")
  local statusline
  stub(package.loaded, "lualine", { setup = function(options) statusline = options.sections.lualine_x[1] end })
  stub(package.loaded, "noice", { api = { status = { message = { has = function() return false end } } } })
  require("plugins.lualine")[1].config()
  vim.fn.chdir(workspace)
  vim.cmd.edit(vim.fn.fnameescape(source))
  local source_window = vim.api.nvim_get_current_win()
  local tab_count = #vim.api.nvim_list_tabpages()
  vim.api.nvim_win_set_cursor(source_window, { 2, 7 })
  vim.cmd("ForgeAsk What does it return?")
  wait_until(session.active_session_id, "ForgeAsk did not activate the new session", { errors = diagnostics })
  local id = session.active_session_id()
  local state = session.harness_by_id[id]
  eq(vim.fs.normalize(vim.uv.fs_realpath(state.session.workspace)), workspace)
  eq(vim.api.nvim_get_current_win(), source_window)
  eq(#vim.api.nvim_list_tabpages(), tab_count)

  harness.open_active()
  wait_until(function()
    return state.presentation and state.presentation.ready and state.status.kind == "idle"
      and buffer.find_row(state.transcript_buf, "Answer the question about the code below")
  end, "ForgeAsk did not appear as a prompt in the new timeline", { errors = diagnostics })
  local function request(method, params)
    local done, result, failure
    client.request({ session_id = id, method = method, params = params }, function(value, error)
      done, result, failure = true, value, error
    end)
    wait_until(function() return done end, method .. " did not finish", { errors = diagnostics })
    eq(failure, nil)
    return result
  end
  local exchanges = request("session.exchange.list")
  eq(#exchanges, 1)
  eq(exchanges[1].prompt:find("Location: line 2, byte column 8\n\n    return value", 1, true) ~= nil, true)

  local function tool_event(id, event)
    return { kind = "tool_event", id = id, event = event }
  end
  local function announce(id, title)
    return tool_event(id, { kind = "announced", descriptor = {
      name = "read_file", title = title, semantics = { kind = "other" }, arguments = vim.empty_dict(),
    } })
  end
  local function mock(params) return request("session.active.provider.mock_response", params) end
  mock({ operation = "script", script = { steps = {
    { kind = "message", content = { reasoning = "summary" }, text = "Reading scope" },
    announce("first", "Read options"),
    tool_event("first", { kind = "execution_started" }),
    announce("second", "Read"),
    tool_event("second", { kind = "execution_started" }),
    { kind = "barrier", id = "tools-running" },
    tool_event("second", { kind = "completed", outcome = { kind = "succeeded" } }),
    tool_event("first", { kind = "completed", outcome = { kind = "succeeded" } }),
    { kind = "message", content = "response", text = "Edit request received." },
  }, terminal = "completed" } })
  buffer.set(state.composer_buf, "Keep this unsent")
  vim.api.nvim_set_current_win(source_window)
  vim.cmd("1,2ForgeInline Add a comment")
  mock({ operation = "wait", id = "tools-running" })
  wait_until(function()
    return statusline():find("Reading scope · Read (+1) · ", 1, true) ~= nil
  end, "the bottom bar did not show the active session's thinking and tools", { errors = diagnostics })
  eq(vim.api.nvim_get_current_win(), source_window)
  eq(buffer.text(state.composer_buf), "Keep this unsent")
  mock({ operation = "release", id = "tools-running" })
  wait_until(function()
    return statusline() == session.active_session_status().model_status
      and buffer.find_row(state.transcript_buf, "Edit request received.")
  end, "the completed prompt did not clear live status and publish its answer", { errors = diagnostics })
  exchanges = request("session.exchange.list")
  eq(#exchanges, 2)
  local excerpt = "Location: lines 1–2\n\n```lua source.lua#L1-L2\nlocal value = 42\nreturn value\n```"
  assert(exchanges[2].prompt:find(excerpt, 1, true), exchanges[2].prompt)
  eq(host.stop(), true)
end

-- Session idle can arrive before the transcript publishes its final revision.
local function latest_exchange_settled(presentation)
  local document = presentation.transcript
  if presentation.pending or presentation.syncing or presentation.applying or document.update_pending then
    return false
  end
  for index = document.sequence:count() - 1, 0, -1 do
    local node = document.sequence:at(index).entry.metadata.node
    if node and node ~= vim.NIL and node.kind == "exchange" then return node.lifecycle == "settled" end
  end
  return false
end

-- requires-forge-host
T["transcript_distinguishes_links_and_opens_their_destinations"] = function()
  local workspace = temp.directory("harness-transcript-links")
  local path = vim.fs.joinpath(workspace, "source.rs")
  local excerpt_path = vim.fs.joinpath(workspace, "source excerpt.rs")
  vim.fn.writefile({ "first", "second" }, path)
  local parse = "        let first = parse_line(first)?.get();"
  vim.fn.writefile({ "fn example() {", "    if ready {", "        run();", parse, "    }", "}" }, excerpt_path)
  local client = host.start({ config = true }).client
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local diagnostics = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  require("forge").setup({ harness = { provider = "mock" } })
  stub(package.loaded, "nvim-web-devicons", {
    get_icon_by_filetype = function(language)
      return language == "rust" and "🦀" or "?", "Comment"
    end,
  })
  stub(require("forge.harness.provider_preference"), "load", function() return "mock" end)
  vim.fn.chdir(workspace)
  require("forge.views.harness").open()
  local state = require("forge.session").harness
  wait_until(function() return state.ready and state.session and state.presentation and state.presentation.ready end,
    "Harness did not start", { timeout_ms = 4000, errors = diagnostics })
  local function request(method, params)
    local done, failure
    client.request({ session_id = state.session.id, method = method, params = params }, function(_, error)
      done, failure = true, error
    end)
    wait_until(function() return done end, method .. " did not finish")
    eq(failure, nil)
  end
  local url = "https://example.com/reference?q=rust#types"
  local absolute = path:gsub(" ", "%%20")
  if vim.fn.has("win32") == 1 then absolute = "/" .. absolute end
  request("session.active.provider.mock_response", { operation = "script", script = { steps = {
    { kind = "unclassified_message_start", item = "excerpt",
      text = "[Rust reference](" .. url .. ") and [`source`](source.rs#L2).\n\n" ..
        "[Absolute file](" .. absolute .. ":2).\n\n" ..
        "```rust source%20excerpt.rs#L3-L4\n        run();\n" .. parse },
    { kind = "barrier", id = "inside-fence" },
    { kind = "message_delta", item = "excerpt", text = "\n```" },
    { kind = "barrier", id = "closed-fence" },
    { kind = "message_delta", item = "excerpt", text = "\n\n```rust source%20excerpt.rs#L2-L2\n    different();\n```" },
    { kind = "barrier", id = "second-fence" },
    { kind = "message_completion", item = "excerpt", content = "response" },
  }, terminal = "completed" } })
  request("session.active.prompt.submit", { text = "Show references" })
  request("session.active.provider.mock_response", { operation = "wait", id = "inside-fence" })
  wait_until(function() return buffer.find_row(state.transcript_buf, "run();") end, "the open fence did not stream")
  eq(buffer.find_row(state.transcript_buf, "fn example() {"), nil)
  request("session.active.provider.mock_response", { operation = "release", id = "inside-fence" })
  request("session.active.provider.mock_response", { operation = "wait", id = "closed-fence" })
  wait_until(function() return buffer.find_row(state.transcript_buf, "fn example() {") end,
    "the closed fence did not acquire context during streaming", { errors = diagnostics,
      context = function() return buffer.text(state.transcript_buf) end })
  local lost_context = false
  local replica = require("forge.buffer")
  local apply_patch = replica.apply_patch
  stub(replica, "apply_patch", function(document, patch)
    local result = apply_patch(document, patch)
    if document == state.presentation.transcript and buffer.find_row(state.transcript_buf, "run();")
      and not buffer.find_row(state.transcript_buf, "fn example() {") then lost_context = true end
    return result
  end)
  request("session.active.provider.mock_response", { operation = "release", id = "closed-fence" })
  request("session.active.provider.mock_response", { operation = "wait", id = "second-fence" })
  wait_until(function() return buffer.find_row(state.transcript_buf, "different();") end,
    "the second fence did not stream before completion")
  eq(lost_context, false)
  request("session.active.provider.mock_response", { operation = "release", id = "second-fence" })
  wait_until(function()
    return state.status.kind == "idle" and latest_exchange_settled(state.presentation)
      and buffer.find_row(state.transcript_buf, "Rust reference")
  end, "Harness did not render the settled mock response", { errors = diagnostics })
  eq(lost_context, false)
  local opened
  stub(vim.ui, "open", function(destination) opened = destination end)
  vim.api.nvim_set_current_win(state.transcript_win)
  local function activate(label, key)
    local row = assert(buffer.find_row(state.transcript_buf, label))
    local line = assert(buffer.line(state.transcript_buf, row))
    local column = assert(line:find(label, 1, true)) - 1
    local location = require("forge.buffer").locate(state.presentation.transcript, row - 1, column)
    MiniTest.expect.no_equality(location and location.target, nil)
    vim.api.nvim_win_set_cursor(state.transcript_win, { row, column })
    keymap.invoke(key or ".")
  end
  activate("Rust reference")
  wait_until(function() return opened end, "period did not open the HTTPS destination", { errors = diagnostics })
  eq(opened, url)
  eq(vim.api.nvim_get_current_buf(), state.transcript_buf)

  local transcript = state.presentation.transcript
  wait_until(function()
    return buffer.find_row(state.transcript_buf, "fn example() {")
  end, "the declaration signature must be a selectable buffer row", { errors = diagnostics })
  local signature = buffer.find_row(state.transcript_buf, "fn example() {")
  local location_label = "source%20excerpt.rs#L3-L4"
  local header = assert(buffer.find_row(state.transcript_buf, location_label))
  local header_text = buffer.line(state.transcript_buf, header)
  eq(vim.trim(header_text), location_label)
  local path_column = assert(header_text:find(location_label, 1, true)) - 1
  MiniTest.expect.no_equality(replica.locate(transcript, header - 1, path_column).target, nil)
  local code_marks = vim.api.nvim_buf_get_extmarks(state.transcript_buf, transcript.namespace,
    { header - 1, 0 }, { signature - 1, -1 }, { details = true, hl_name = true })
  eq(vim.iter(code_marks):any(function(mark)
    return mark[2] == signature - 1 and mark[4].hl_group == "RenderMarkdownCode"
  end), true)
  local icon = vim.iter(code_marks):find(function(mark)
    return mark[2] == header - 1
      and vim.deep_equal(mark[4].virt_text, { { "🦀 ", { "RenderMarkdownCodeBorder", "Comment" } } })
  end)
  eq(icon and { icon[3], icon[4].virt_text_pos }, { path_column, "inline" })
  vim.api.nvim_win_set_cursor(state.transcript_win, { signature, 0 })
  vim.cmd.normal({ args = { 'V5j"zy' }, bang = true })
  eq(vim.fn.getreg("z", 1, true), { "fn example() {", "        ...", "        run();", parse, "        ...", "}" })
  local node = transcript.sequence:locate(signature - 1)
  local _, start_row = transcript.sequence:position(node.id)
  local has_function_capture = vim.iter(node.entry.metadata.visible_decoration):any(function(span)
    return span.range.start.row == signature - 1 - start_row and span.capture:match("^@function")
  end)
  eq(has_function_capture, true)
  eq(buffer.find_row(state.transcript_buf, "    if ready {"), nil)
  local row = assert(buffer.find_row(state.transcript_buf, "Rust reference"))
  local line = assert(buffer.line(state.transcript_buf, row))
  local marks = vim.api.nvim_buf_get_extmarks(state.transcript_buf, transcript.namespace,
    { row - 1, 0 }, { row - 1, #line }, { details = true, hl_name = true })
  local function marked_text(group)
    local text = {}
    for _, mark in ipairs(marks) do
      if mark[4].hl_group == group then text[#text + 1] = line:sub(mark[3] + 1, mark[4].end_col) end
    end
    return text
  end
  eq(marked_text("RenderMarkdownCodeInline"), { "source" })
  eq(marked_text("RenderMarkdownLink"), { "Rust reference", "source" }, { fail_reason = function()
    local node = transcript.sequence:locate(row - 1)
    return vim.inspect({ line = line, marks = marks, decorations = node and node.entry.metadata.decoration })
  end })

  activate("source")
  wait_until(function()
    return vim.fs.normalize(vim.api.nvim_buf_get_name(0)) == vim.fs.normalize(path)
  end, "period did not open the file destination")
  eq(vim.api.nvim_win_get_cursor(0), { 2, 0 })

  vim.cmd.normal({ args = { vim.keycode("<C-o>") }, bang = true })
  eq(vim.api.nvim_get_current_buf(), state.transcript_buf)
  activate("Absolute file")
  wait_until(function()
    return vim.uv.fs_realpath(vim.api.nvim_buf_get_name(0)) == vim.uv.fs_realpath(path)
  end, "period did not open the absolute file destination", { errors = diagnostics })
  eq(vim.api.nvim_win_get_cursor(0), { 2, 0 })
  vim.cmd.normal({ args = { vim.keycode("<C-o>") }, bang = true })
  eq(vim.api.nvim_get_current_buf(), state.transcript_buf)
  local source_errors = notify.capture({ min_level = vim.log.levels.WARN, notifications = true })
  activate("parse_line", "<CR>")
  wait_until(function()
    return vim.fs.normalize(vim.api.nvim_buf_get_name(0)) == vim.fs.normalize(excerpt_path)
  end, "Enter did not open the code block's source", { errors = source_errors,
    context = function() return vim.api.nvim_buf_get_name(0) end })
  eq(vim.api.nvim_win_get_cursor(0), { 4, parse:find("parse_line", 1, true) - 1 })
  vim.cmd.normal({ args = { vim.keycode("<C-o>") }, bang = true })
  activate("example()")
  wait_until(function()
    return vim.fs.normalize(vim.api.nvim_buf_get_name(0)) == vim.fs.normalize(excerpt_path)
  end, "period did not open the declaration signature")
  eq(vim.api.nvim_win_get_cursor(0), { 1, 3 })
  vim.cmd.normal({ args = { vim.keycode("<C-o>") }, bang = true })
  activate("different();", "<CR>")
  wait_until(function()
    return vim.fs.normalize(vim.api.nvim_buf_get_name(0)) == vim.fs.normalize(excerpt_path)
  end, "Enter did not open the mismatched excerpt's declared range")
  eq(vim.api.nvim_win_get_cursor(0), { 2, 0 })
end

-- requires-forge-host
T["tabclose_hides_harness_and_keeps_the_draft"] = function()
  local workspace = temp.directory("harness-tabclose")
  host.start({ config = true })
  vim.fn.chdir(workspace)
  require("forge").setup({ harness = { provider = "mock" } })
  local diagnostics = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local harness = require("forge.views.harness")
  local session = require("forge.session")
  local origin = vim.api.nvim_get_current_tabpage()
  harness.open()
  local state = session.harness
  wait_until(function() return state.presentation and state.presentation.ready end,
    "Harness did not open", { errors = diagnostics })
  local tab, session_id = state.timeline_tab, state.session.id
  local presentation = state.presentation
  require("forge.views.harness.controller").activate_for_editor(state)
  vim.api.nvim_set_current_win(state.composer_win)
  buffer.set(state.composer_buf, "Unsent composer draft")
  keymap.feed(":tabclose<CR>")
  eq(vim.api.nvim_tabpage_is_valid(tab), false)
  eq(vim.api.nvim_get_current_tabpage(), origin)
  eq(session.active_session_id(), session_id)
  eq(buffer.text(state.composer_buf), "Unsent composer draft")
  wait_until(function() return presentation.closed end, "The closed tab kept its presentation", { errors = diagnostics })

  eq(harness.open_active(), true)
  wait_until(function()
    return not state.initial_snapshot_pending and state.presentation and state.presentation.ready
  end, "Harness did not reopen", { errors = diagnostics })
  eq(state.session.id, session_id)
  eq(state.presentation.status_view.options.composer_window, state.composer_win)
  eq(vim.api.nvim_win_get_buf(state.composer_win), state.composer_buf)
  eq(buffer.text(state.composer_buf), "Unsent composer draft")
  diagnostics:assert_none()
end

local function indexed_history_fixture()
  local session = require("forge.session")
  local state = session.new_harness_state()
  state.composer_buf = buffer.scratch({ "" })
  state.composer_win = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(state.composer_win, state.composer_buf)
  MiniTest.finally(function() pcall(vim.api.nvim_buf_delete, state.composer_buf, { force = true }) end)
  session.select_harness(state)
  require("forge.infra.config").setup({})
  require("forge.views.harness.attachment").attach(state.composer_buf, function() end)
  local history = require("forge.views.harness.prompt_history")
  history.attach(state.composer_buf)
  local response = { session = { id = "recall-session" }, runtime_epoch = "recall-owner", prompt_recall = true }
  require("forge.views.harness.snapshot").apply(state, response)
  return state, history, response
end

T["indexed_prompt_recall_reads_one_entry_per_step_and_returns_to_the_draft"] = function()
  local requests = dofile("nvim/lua/forge/tests/support/mock_client.lua").record({ copy_params = true })
  local state, history, response = indexed_history_fixture()
  local attachment = require("forge.views.harness.attachment")
  local draft = "Inspect Report"
  local newer = "C:/current/report.txt"
  local older = "C:/earlier/report.txt"
  local label = "[File #1]"
  local function recalled(path)
    return { text = draft, attachments = { path }, placement = { { offset = #draft, label = label } } }
  end
  local newest_cursor = "9007199254740995"
  local next_cursor = "9007199254740994"
  eq(#requests, 0)
  history.record({ text = draft, attachments = { newer } })
  eq(requests[1].spec, { session_id = "recall-session", method = "session.active.prompt.history.record",
    params = { text = draft, attachments = { newer } } })
  history.previous()
  history.previous()
  eq(#requests, 1)
  eq(buffer.text(state.composer_buf), "")
  requests[1].callback({ recorded = true })
  eq(requests[2].spec, { method = "session.prompt.history.recall", params = {} })
  requests[2].callback({ entry = { cursor = newest_cursor, draft = { text = draft, attachments = { newer } } } })
  eq(attachment.capture(state.composer_buf), recalled(newer))
  eq(requests[3].spec.params, { before = newest_cursor })
  requests[3].callback({ entry = { cursor = next_cursor, draft = { text = draft, attachments = { older } } } })
  eq(attachment.capture(state.composer_buf), recalled(older))
  eq(vim.api.nvim_win_get_cursor(state.composer_win), { 1, #draft + #label - 1 })
  history.previous()
  eq(requests[4].spec.params, { before = next_cursor })
  requests[4].callback({ entry = vim.NIL })
  response.snapshot_revision = 1
  require("forge.views.harness.snapshot").apply(state, response)
  history.previous()
  eq(#requests, 4)
  history.next()
  eq(attachment.capture(state.composer_buf), recalled(newer))
  history.next()
  eq(attachment.capture(state.composer_buf), { text = "", attachments = {} })
  history.previous()
  eq(requests[5].spec.params, {})
  eq(state.prompt_history, {})
  requests[5].callback({ entry = vim.NIL })
end

T["indexed_prompt_recall_ignores_responses_after_edits_navigation_or_owner_change"] = function()
  local requests = dofile("nvim/lua/forge/tests/support/mock_client.lua").record()
  local state, history, response = indexed_history_fixture()
  local recalled = { entry = { cursor = "300", draft = { text = "Recalled", attachments = {} } } }
  history.previous()
  buffer.set(state.composer_buf, "Edited while the host was reading")
  requests[1].callback(recalled)
  eq(buffer.text(state.composer_buf), "Edited while the host was reading")
  buffer.set(state.composer_buf, "")
  history.previous()
  history.next()
  history.previous()
  requests[2].callback(recalled)
  eq(buffer.text(state.composer_buf), "")
  requests[3].callback(recalled)
  eq(buffer.text(state.composer_buf), "Recalled")
  history.previous()
  response.runtime_epoch = "replacement-owner"
  require("forge.views.harness.snapshot").apply(state, response)
  requests[4].callback({ entry = { cursor = "299", draft = { text = "Earlier", attachments = {} } } })
  eq(buffer.text(state.composer_buf), "Recalled")
  eq(state.prompt_history_index, 0)
  buffer.set(state.composer_buf, "")
  history.previous()
  local session = require("forge.session")
  session.select_harness(session.new_harness_state())
  session.select_harness(state)
  requests[5].callback(recalled)
  eq(buffer.text(state.composer_buf), "")
  history.previous()
  vim.api.nvim_win_set_buf(state.composer_win, buffer.scratch({ "" }))
  requests[6].callback(recalled)
  eq(buffer.text(state.composer_buf), "")
end

-- requires-forge-host
T["composer_arrows_prioritize_completion"] = function()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local workspace = temp.directory("composer-completion")
  host.start({ config = true })
  require("forge").setup({ harness = { provider = "mock" } })
  stub(require("forge.harness.provider_preference"), "load", function() return "mock" end)
  vim.fn.chdir(workspace)
  require("forge.views.harness").open()
  local state = require("forge.session").harness
  wait_until(function() return state.ready and state.session and state.presentation and state.presentation.ready end,
    "Harness did not start", { timeout_ms = 4000 })

  local menu_visible = true
  local selection = {}
  stub(package.loaded, "blink.cmp", {
    is_menu_visible = function() return menu_visible end,
    select_prev = function() selection[#selection + 1] = "previous" end,
    select_next = function() selection[#selection + 1] = "next" end,
  })
  local history = require("forge.views.harness.prompt_history")
  if state.prompt_recall then
    history.record("Oldest prompt")
    wait_until(function() return not state.prompt_recall_writes end, "oldest prompt was not recorded")
    history.record("Earlier prompt")
    wait_until(function() return not state.prompt_recall_writes end, "earlier prompt was not recorded")
  else
    history.replace({ "Earlier prompt", "Oldest prompt" })
  end
  buffer.set(state.composer_buf, { "/" })
  local mapping = { mode = "i", window = state.composer_win }
  keymap.invoke("<Up>", mapping)
  eq(buffer.text(state.composer_buf), "/")
  keymap.invoke("<Down>", mapping)
  eq(selection, { "previous", "next" })
  eq(state.prompt_history_index, 0)

  menu_visible = false
  keymap.invoke("<Up>", mapping)
  eq(buffer.text(state.composer_buf), "/")
  eq(state.prompt_history_index, 0)

  buffer.set(state.composer_buf, { "" })
  keymap.invoke("<Up>", mapping)
  wait_until(function() return buffer.text(state.composer_buf) == "Earlier prompt" end, "Up did not recall the newest prompt")
  keymap.invoke("<Up>", mapping)
  wait_until(function() return buffer.text(state.composer_buf) == "Oldest prompt" end, "Up did not recall the previous prompt")
  keymap.invoke("<Down>", mapping)
  eq(buffer.text(state.composer_buf), "Earlier prompt")
  keymap.invoke("<Down>", mapping)
  eq(buffer.text(state.composer_buf), "")
  eq(selection, { "previous", "next" })

  keymap.feed("<Esc><Up><Up>")
  wait_until(function() return buffer.text(state.composer_buf) == "Oldest prompt" end, "rapid Up keys skipped a recall")
  keymap.feed("<Down><Left><Up>")
  eq(buffer.text(state.composer_buf), "Earlier prompt")
  eq(state.prompt_history_index, 0)
  keymap.feed("<Down>")
  eq(buffer.text(state.composer_buf), "Earlier prompt")

  buffer.set(state.composer_buf, { "" })
  keymap.feed("<Up>")
  wait_until(function() return buffer.text(state.composer_buf) == "Earlier prompt" end, "Up did not restart history")
  -- Queue the exit so headless Neovim never reads stdin while in Insert mode.
  keymap.feed("A!<Up><Esc>")
  eq(buffer.text(state.composer_buf), "Earlier prompt!")
  eq(state.prompt_history_index, 0)
end

local function mock_exchange(name)
  local workspace = temp.directory(name)
  local started = host.start({ config = true })
  vim.fn.chdir(workspace)
  require("forge").setup({ harness = { provider = "mock" } })
  local client, session_id = started.client, nil
  local function request(method, params)
    local result, failure, done
    client.request({ session_id = session_id, method = method, params = params or {} }, function(value, error)
      result, failure, done = value, error, true
    end)
    wait_until(function() return done end, method .. " did not finish")
    eq(failure, nil)
    return result
  end
  local initialized, failure
  client.session_initialize(function(result, error) initialized, failure = result, error end)
  wait_until(function() return initialized or failure end, "Harness did not initialize")
  eq(failure, nil)
  session_id = initialized.session.id
  return request
end

-- requires-forge-host
T["discussion_card_pages_keep_the_complete_suggestion"] = function()
  host.start({ config = true })
  require("forge").setup({ harness = { provider = "mock" } })
  local preview = require("forge.markdown_preview")
  local context = { request = "```lua a.lua#L5-L5\ncall()\n```" }
  local source = "```suggestion 5-5\n" .. ("new()\n"):rep(260) .. "```"
  for page, rows in ipairs({ 128, 256, 261 }) do
    local result, failure
    preview.request("discussion", source, { columns = 120, tabstop = 4 }, function(value, err)
      result, failure = value, err
    end, nil, context)
    wait_until(function() return result or failure end, "missing card page " .. page)
    eq(failure, nil)
    eq(#result.block.metadata.gutter, rows)
    eq(#result.suggestion.edit.replacement, 260)
    if page < 3 then
      local section = result.block.metadata.section[1]
      eq(section.id, result.suggestion.target)
      context.base, context.pages = result.generation, section.revision + 1
    else
      eq(#(result.block.metadata.section or {}), 0)
    end
  end
  preview.invalidate("discussion")
  eq(host.stop(), true)
end

-- requires-forge-host
T["suggestion_pages_in_live_and_reopened_documents"] = function()
  local request = mock_exchange("suggestion-pages")
  local width = { columns = 120, tabstop = 4 }
  local prompt = "```lua a.lua#L5-L5\ncall()\n```"
  local reply = "Before.\n\n```suggestion 5-5\n" .. ("new()\n"):rep(260) .. "```\n\nAfter."
  local function document(operation, id)
    return request("session.active.document", { operation = operation, document = id })
  end
  for _, id in ipairs({ "live", "reopened" }) do
    local view = id .. "-view"
    request("session.active.document", { operation = "open", document = id, view = view, width = width })
    if id == "live" then
      request("session.active.provider.mock_response", { operation = "script", script = { steps = {
        { kind = "message", content = "response", text = reply },
      }, terminal = "completed" } })
      request("session.active.prompt.submit", { text = prompt })
    end
    for page, rows in ipairs({ 128, 256, 261 }) do
      local preview
      wait_until(function()
        for _, block in ipairs(document("snapshot", id).block) do
          if #(block.metadata.gutter or {}) == rows and table.concat(block.text):find("After.", 1, true) then
            preview = block
            return true
          end
        end
      end, id .. " suggestion missing page " .. page)
      if page < 3 then
        local section = preview.metadata.section[1]
        eq(section.revision, page)
        request("session.active.document", {
          operation = "node", document = id, view = view, sequence = page, node = section.id,
          generation = preview.metadata.node.generation, action = "load_more", rows = 40, width = width,
        })
      else
        eq(#(preview.metadata.section or {}), 0)
      end
    end
    document("close", id)
  end
  eq(host.stop(), true)
end

-- requires-forge-host
T["exchange_keeps_one_response_across_empty_yields"] = function()
  local request = mock_exchange("exchange-response")
  request("session.active.provider.mock_response", { operation = "script", script = { steps = {
    { kind = "message", content = "response", text = "Initial progress" },
    { kind = "barrier", id = "first-answer" },
    { kind = "message", content = "response", text = "Completed work" },
    { kind = "message", content = "commentary", text = "Collected the remaining output" },
    { kind = "message", content = "response", text = "" },
    { kind = "barrier", id = "last-answer" },
  }, terminal = "completed" } })
  request("session.active.prompt.submit", { text = "Complete the work" })
  request("session.active.provider.mock_response", { operation = "wait", id = "first-answer" })
  local document = request("session.active.document", { operation = "open", document = "response", view = "response-view",
    width = { columns = 120, tabstop = 4 } }).transcript
  local function marked_text(snapshot, capture, marker)
    local result = {}
    for _, block in ipairs(snapshot.block) do
      local layout = block.metadata.layout
      if layout and layout ~= vim.NIL and layout.marker and layout.marker ~= vim.NIL
        and layout.marker.capture == capture then
        local text = table.concat(block.text, "\n"):gsub("^%s*" .. marker .. "%s*", "")
        result[#result + 1] = vim.trim(text)
      end
    end
    return result
  end
  local function responses(snapshot)
    return marked_text(snapshot, "ForgeHarnessResponse", "●")
  end
  wait_until(function()
    document = request("session.active.document", { operation = "snapshot", document = "response" })
    return #responses(document) > 0
  end, "first response did not reach the document")
  eq(responses(document), { "Initial progress" })
  request("session.active.provider.mock_response", { operation = "release", id = "first-answer" })
  request("session.active.provider.mock_response", { operation = "wait", id = "last-answer" })
  wait_until(function()
    document = request("session.active.document", { operation = "snapshot", document = "response" })
    return vim.tbl_contains(marked_text(document, "ForgeHarnessCommentary", "○"), "Collected the remaining output")
  end, "replacement response did not reach the document")
  eq(responses(document), { "Completed work" })
  eq(marked_text(document, "ForgeHarnessCommentary", "○"), { "Initial progress", "Collected the remaining output" })
  local late_commentary, final_answer
  for index, block in ipairs(document.block) do
    local text = table.concat(block.text, "\n")
    if text:find("Collected the remaining output", 1, true) then late_commentary = index end
    if text:find("Completed work", 1, true) then final_answer = index end
  end
  eq(late_commentary < final_answer, true)
  request("session.active.provider.mock_response", { operation = "release", id = "last-answer" })
  wait_until(function() return request("session.active.state.get").status.kind == "idle" end, "exchange did not settle")
  eq(responses(request("session.active.document", { operation = "snapshot", document = "response" })), { "Completed work" })
  request("session.active.provider.mock_response", { operation = "script", script = { steps = {
    { kind = "message", content = "response", text = "Answered the question" },
  }, terminal = "completed" } })
  request("session.active.prompt.submit", { text = "Answer a separate question" })
  wait_until(function()
    local snapshot = request("session.active.document", { operation = "snapshot", document = "response" })
    return vim.tbl_contains(responses(snapshot), "Answered the question")
      and request("session.active.state.get").status.kind == "idle"
  end, "the separate exchange did not settle with its answer")
  request("session.active.document", { operation = "close", document = "response" })
  document = request("session.active.document", { operation = "open", document = "reopened-response", view = "reopened-view",
    width = { columns = 120, tabstop = 4 } }).transcript
  eq(responses(document), { "Completed work", "Answered the question" })
  eq(host.stop(), true)
end

-- requires-forge-host
T["check_completion_with_gitlink"] = function()
  local original_directory = vim.fn.getcwd()
  local evidence = dofile("nvim/lua/forge/tests/support/evidence_directory.lua")("harness-gitlink")
  MiniTest.finally(function() pcall(vim.fn.chdir, original_directory) end)
  local repository = git_repository.create({ path = evidence.path .. "/workspace", files = {
    [".forge/checks.json"] = { vim.json.encode({ checks = { {
      name = "fixture",
      command = {
        type = "custom",
        run = { select = { { type = "all", argv = { "nu", "--no-config-file", "-c", "null" } } } },
      },
    } } }) },
  } })
  vim.fn.mkdir(repository.path .. "/submodule", "p")
  repository.run({ "update-index", "--add", "--cacheinfo",
    "160000,1725b6e1be1f349e0250000824d92d3dc2193e64,submodule" })
  repository.run({ "commit", "--quiet", "-m", "Record submodule pointer" })
  local client = host.start({ data = evidence.path .. "/data", config = true }).client
  require("forge").setup({ harness_logging = true, harness = { provider = "mock" } })
  dofile("nvim/lua/forge/tests/support/stub.lua")(require("forge.harness.provider_preference"), "load", function() return "mock" end)
  vim.fn.chdir(repository.path)
  require("forge.views.harness").open()
  local state = require("forge.session").harness
  wait_until(function() return state.ready and state.session and state.presentation and state.presentation.ready end,
    "Harness did not start", { timeout_ms = 4000 })
  local function request(method, params)
    local result, failure, done
    client.request({ session_id = state.session.id, method = method, params = params }, function(value, error)
      result, failure, done = value, error, true
    end)
    local boundary = table.concat({ method, params.operation or "", params.id or "" }, " ")
    wait_until(function() return done end, vim.trim(boundary) .. " did not finish", {
      timeout_ms = 4000,
      context = function() return "Retained host and repository evidence " .. evidence.path end,
    })
    eq(failure, nil)
    return result
  end
  request("session.active.provider.mock_response", { operation = "script", script = { steps = {
    { kind = "tool_call", name = "check_run", arguments = { check = "fixture", operation = "run", select = { type = "all" } } },
    { kind = "barrier", id = "check-requested" },
    { kind = "message", content = "response", text = "Check requested" },
  }, terminal = "completed" } })
  request("session.active.prompt.submit", { text = "Run the check in this repository" })
  request("session.active.provider.mock_response", { operation = "wait", id = "check-requested" })
  request("session.active.provider.mock_response", { operation = "script", script = { steps = {
    { kind = "barrier", id = "results-delivered" },
    { kind = "message", content = "response", text = "The repository check passed" },
  }, terminal = "completed" } })
  request("session.active.provider.mock_response", { operation = "release", id = "check-requested" })
  local delivered = request("session.active.provider.mock_response", { operation = "wait", id = "results-delivered" })
  eq(delivered.prompt:find('state="passed"', 1, true) ~= nil, true)
  local function message_marker(text)
    local document = request("session.active.document", { operation = "snapshot", document = state.presentation.transcript.document })
    for _, block in ipairs(document.block) do
      if table.concat(block.text, "\n"):find(text, 1, true) then
        return block.metadata.layout.marker.capture
      end
    end
  end
  eq(message_marker("Check requested"), "ForgeHarnessCommentary")
  local history = request("session.active.check.list", {}).history
  eq(#history, 1)
  eq(history[1].state, "passed")
  request("session.active.provider.mock_response", { operation = "release", id = "results-delivered" })
  wait_until(function()
    return not require("forge.views.harness.activity").busy(state)
      and message_marker("The repository check passed") == "ForgeHarnessResponse"
  end, "check result continuation did not settle with its answer")
  eq(host.stop(), true)
  vim.fn.chdir(original_directory)
  local release_failure = evidence.release(true)
  assert(not release_failure, release_failure)
end

-- requires-forge-host
T["live_tool_groups_stay_folded_until_opened"] = function()
  local workspace = temp.directory("folded-tools")
  vim.fn.writefile({ vim.json.encode({ checks = vim.empty_dict() }) }, workspace .. "/.forge.json")
  local client = host.start({ config = true }).client
  require("forge").setup({ harness = { provider = "mock" } })
  dofile("nvim/lua/forge/tests/support/stub.lua")(require("forge.harness.provider_preference"), "load", function() return "mock" end)
  vim.fn.chdir(workspace)
  require("forge.views.harness").open()
  local state = require("forge.session").harness
  wait_until(function() return state.ready and state.session and state.presentation and state.presentation.ready end,
    "Harness did not start", { timeout_ms = 4000 })
  local function request(method, params)
    local result, failure, done
    client.request({ session_id = state.session.id, method = method, params = params }, function(value, error)
      result, failure, done = value, error, true
    end)
    wait_until(function() return done end, method .. " did not finish")
    eq(failure, nil)
    return result
  end
  request("session.active.provider.mock_response", { operation = "script", script = { steps = {
    { kind = "message", content = "commentary", text = "Inspecting the configured checks" },
    { kind = "tool_call", name = "check_definition_list", arguments = {} },
    { kind = "barrier", id = "tools-visible" },
    { kind = "tool_call", name = "check_definition_list", arguments = {} },
    { kind = "barrier", id = "tools-updated" },
    { kind = "tool_event", id = "native-third", event = { kind = "announced",
      descriptor = { name = "inspect", title = "Inspect", semantics = { kind = "other" }, arguments = {} },
    } },
    { kind = "barrier", id = "tool-announced" },
    { kind = "tool_event", id = "native-third", event = { kind = "execution_started" } },
    { kind = "barrier", id = "tool-running" },
    { kind = "tool_event", id = "native-third", event = { kind = "completed", outcome = { kind = "succeeded" } } },
    { kind = "barrier", id = "tool-complete" },
    { kind = "message", content = "response", text = "Inspection complete" },
  }, terminal = "completed" } })
  request("session.active.prompt.submit", { text = "Inspect checks" })
  request("session.active.provider.mock_response", { operation = "wait", id = "tools-visible" })
  local function tool_group()
    local transcript = state.presentation.transcript
    for index = 0, transcript.sequence:count() - 1 do
      local node = transcript.sequence:at(index).entry.metadata.node
      if node and node ~= vim.NIL and node.kind == "tool_group" then return node end
    end
  end
  wait_until(function() return tool_group() ~= nil end, "tool group did not arrive")
  eq(tool_group().lifecycle, "live")
  eq(tool_group().display, "heading")
  state.presentation.set_section(tool_group().id, true, false)
  wait_until(function() return tool_group().display == "full" end, "explicit expansion did not open live tools")
  state.presentation.set_section(tool_group().id, false, false)
  wait_until(function() return tool_group().display == "heading" end, "explicit collapse did not close live tools")
  request("session.active.provider.mock_response", { operation = "release", id = "tools-visible" })
  request("session.active.provider.mock_response", { operation = "wait", id = "tools-updated" })
  wait_until(function() return buffer.text(state.transcript_buf):find("Tools · 2/2", 1, true) ~= nil end,
    "updated tool count did not arrive")
  eq(tool_group().display, "heading")
  request("session.active.provider.mock_response", { operation = "release", id = "tools-updated" })
  for _, stage in ipairs({
    { id = "tool-announced", count = "2/3" },
    { id = "tool-running", count = "2/3" },
    { id = "tool-complete", count = "3/3" },
  }) do
    request("session.active.provider.mock_response", { operation = "wait", id = stage.id })
    wait_until(function() return buffer.text(state.transcript_buf):find("Tools · " .. stage.count, 1, true) ~= nil end,
      "native tool stage did not arrive")
    local text = buffer.text(state.transcript_buf)
    eq(text:find("Tools · " .. stage.count .. " · %d+%.?%d*[smhd]") ~= nil, true)
    request("session.active.provider.mock_response", { operation = "release", id = stage.id })
  end
  wait_until(function() return not require("forge.views.harness.activity").busy(state) end, "inspection did not settle")
  eq(host.stop(), true)
end

-- requires-forge-host
T["inline_skill_completion_preserves_surrounding_prompt"] = function()
  local mock_provider = dofile("nvim/lua/forge/tests/support/mock_provider.lua")
  local workspace = temp.directory("inline-skill")
  local skill_path = workspace .. "/.rulesync/skills/fixture/SKILL.md"
  vim.fn.mkdir(vim.fn.fnamemodify(skill_path, ":h"), "p")
  vim.fn.writefile({ "---", "name: fixture", "description: Completion fixture", "targets: ['*']", "---" }, skill_path)
  host.start({ config = true })
  require("forge").setup({ harness = { provider = "mock" } })
  dofile("nvim/lua/forge/tests/support/stub.lua")(require("forge.harness.provider_preference"), "load", function() return "mock" end)
  vim.fn.chdir(workspace)
  require("forge.views.harness").open()
  local state = require("forge.session").harness
  wait_until(function() return state.ready and state.session and state.presentation and state.presentation.ready end,
    "Harness did not start", { timeout_ms = 4000 })

  -- MockProvider leaves catalog discovery to the host's configured resources.
  state.capability.catalog.skill = true
  vim.api.nvim_set_current_win(state.composer_win)
  local prefix = "Résumé with ($fi"
  vim.api.nvim_buf_set_lines(state.composer_buf, 0, -1, false, { "Review the draft.", prefix .. "x) before sending." })
  vim.api.nvim_win_set_cursor(0, { 2, #prefix })
  local source = require("forge.views.harness.completion.command_source").new()
  eq(source:enabled(), true)
  local completion
  source:get_completions({}, function(result) completion = result end)
  wait_until(function() return completion ~= nil end, "Skill catalog did not arrive")
  eq(#completion.items, 1)
  eq(completion.items[1].label, "$fixture")
  vim.lsp.util.apply_text_edits({ completion.items[1].textEdit }, state.composer_buf, "utf-8")
  local expected = "Review the draft.\nRésumé with ($fixture) before sending."
  eq(buffer.text(state.composer_buf), expected)

  local hold = mock_provider.hold(state.session.id)
  require("forge.views.harness.controller").submit()
  eq(hold:wait().prompt, expected)
  hold:release()
end

-- requires-forge-host
T["skill_marker_aligns_with_commentary"] = function()
  local workspace = temp.directory("skill-marker")
  local skill_path = workspace .. "/.rulesync/skills/fixture/SKILL.md"
  vim.fn.mkdir(vim.fn.fnamemodify(skill_path, ":h"), "p")
  vim.fn.writefile({ "---", "name: fixture", "description: Marker fixture", "targets: ['*']", "---", "Fixture instructions." }, skill_path)
  local client = host.start({ config = true }).client
  require("forge").setup({ harness = { provider = "mock" } })
  dofile("nvim/lua/forge/tests/support/stub.lua")(require("forge.harness.provider_preference"), "load", function() return "mock" end)
  vim.fn.chdir(workspace)
  require("forge.views.harness").open()
  local state = require("forge.session").harness
  wait_until(function() return state.ready and state.session and state.presentation and state.presentation.ready end,
    "Harness did not start", { timeout_ms = 4000 })
  local function request(method, params)
    local result, failure, done
    client.request({ session_id = state.session.id, method = method, params = params }, function(value, error)
      result, failure, done = value, error, true
    end)
    wait_until(function() return done end, method .. " did not finish")
    eq(failure, nil)
    return result
  end
  request("session.active.provider.mock_response", { operation = "script", script = { steps = {
    { kind = "message", content = "commentary", text = "Inspecting instructions" },
    { kind = "file_read", path = skill_path },
    { kind = "barrier", id = "skill-visible" },
    { kind = "message", content = "response", text = "Inspection complete" },
  }, terminal = "completed" } })
  request("session.active.prompt.submit", { text = "Inspect instructions" })
  request("session.active.provider.mock_response", { operation = "wait", id = "skill-visible" })
  local skill_entry, commentary_entry, tool_entry
  wait_until(function()
    local transcript = state.presentation.transcript
    for index = 0, transcript.sequence:count() - 1 do
      local node = transcript.sequence:at(index)
      local entry = node.entry
      local _, row = transcript.sequence:position(node.id)
      local text = table.concat(vim.api.nvim_buf_get_lines(state.transcript_buf, row, row + entry.row_count, false), "\n")
      if text:find("Skill · fixture", 1, true) then skill_entry = entry end
      if text:find("Inspecting instructions", 1, true) then commentary_entry = entry end
      if text:find("Tools · 1/1", 1, true) then tool_entry = entry end
    end
    return skill_entry and commentary_entry and tool_entry
  end, "skill and commentary did not render", { context = function() return buffer.text(state.transcript_buf) end })
  eq(skill_entry.metadata.layout.marker and skill_entry.metadata.layout.marker.text, "≡")
  eq(skill_entry.metadata.layout.indent, commentary_entry.metadata.layout.indent)
  eq(tool_entry.metadata.layout.indent, skill_entry.metadata.layout.indent + 2)
  -- The held turn keeps this row's revision current while its file action resolves.
  local skill_row = buffer.find_row(state.transcript_buf, "Skill · fixture")
  vim.api.nvim_set_current_win(state.transcript_win)
  vim.api.nvim_win_set_cursor(state.transcript_win, { skill_row, 0 })
  keymap.invoke("<CR>")
  local expected = vim.fs.normalize(skill_path)
  wait_until(function()
    return vim.fs.normalize(vim.api.nvim_buf_get_name(0)) == expected
  end, "Enter did not open the recorded skill path", { timeout_ms = 1200 })
  keymap.invoke(",")
  eq(vim.api.nvim_get_current_buf(), state.transcript_buf)
  request("session.active.provider.mock_response", { operation = "release", id = "skill-visible" })
  eq(host.stop(), true)
end

-- requires-forge-host
T["status_thought_survives_empty_summary"] = function()
  local workspace = temp.directory("thought-preview")
  vim.fn.writefile({ vim.json.encode({ checks = vim.empty_dict() }) }, workspace .. "/.forge.json")
  local client = host.start({ config = true }).client
  require("forge").setup({ harness = { provider = "mock" } })
  dofile("nvim/lua/forge/tests/support/stub.lua")(require("forge.harness.provider_preference"), "load", function() return "mock" end)
  vim.fn.chdir(workspace)
  require("forge.views.harness").open()
  local state = require("forge.session").harness
  wait_until(function() return state.ready and state.session and state.presentation and state.presentation.ready end,
    "Harness did not start", { timeout_ms = 4000 })
  local function request(method, params)
    local failure, done
    client.request({ session_id = state.session.id, method = method, params = params }, function(_, error)
      failure, done = error, true
    end)
    wait_until(function() return done end, method .. " did not finish")
    eq(failure, nil)
  end
  local function status_text()
    local status = state.presentation.status_view
    return table.concat(status and status.content and status.content.lines or {}, "\n")
  end
  request("session.active.provider.mock_response", { operation = "script", script = { steps = {
    { kind = "message", content = { reasoning = "summary" }, text = "Inspecting the current implementation" },
    { kind = "barrier", id = "first-thought" },
    { kind = "message", content = { reasoning = "summary" }, text = "" },
    { kind = "message", content = { reasoning = "summary" }, text = " \n\t" },
    { kind = "message", content = "commentary", text = "Checking the next step" },
    { kind = "barrier", id = "empty-thought" },
    { kind = "message", content = { reasoning = "summary" }, text = "Verifying the replacement" },
    { kind = "barrier", id = "next-thought" },
    { kind = "message", content = "response", text = "Done" },
  }, terminal = "completed" } })
  request("session.active.prompt.submit", { text = "Inspect the preview" })
  request("session.active.provider.mock_response", { operation = "wait", id = "first-thought" })
  wait_until(function() return status_text():find("Inspecting the current implementation", 1, true) ~= nil end,
    "first thought did not render")
  request("session.active.provider.mock_response", { operation = "release", id = "first-thought" })
  request("session.active.provider.mock_response", { operation = "wait", id = "empty-thought" })
  wait_until(function() return buffer.text(state.transcript_buf):find("Checking the next step", 1, true) ~= nil end,
    "empty summaries did not reach the editor")
  eq(status_text():find("Inspecting the current implementation", 1, true) ~= nil, true)
  request("session.active.provider.mock_response", { operation = "release", id = "empty-thought" })
  request("session.active.provider.mock_response", { operation = "wait", id = "next-thought" })
  wait_until(function() return status_text():find("Verifying the replacement", 1, true) ~= nil end,
    "next thought did not replace the previous preview")
  eq(status_text():find("Inspecting the current implementation", 1, true), nil)
  request("session.active.provider.mock_response", { operation = "release", id = "next-thought" })
  wait_until(function()
    return not require("forge.views.harness.activity").busy(state)
      and status_text():find("Verifying the replacement", 1, true) == nil
  end, "the finished turn did not clear the thought preview")
  eq(host.stop(), true)
end

T["status_tree_preserves_controls_and_question_branch"] = function()
  vim.o.columns = 120
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local current_time, tick = 0, nil
  local status
  stub(vim.uv, "now", function() return current_time end)
  stub(require("forge.infra.render_loop"), "every", function(_, callback)
    tick = function() callback(current_time) end
    return function() tick = nil end
  end)
  local snapshot = vim.json.decode(table.concat(vim.fn.readfile("nvim/lua/forge/tests/fixtures/protocol/status-layout.json"), "\n"))
  local commands = require("forge.shared.view_command_set").new()
  require("forge.shared.view_command_set").register(commands, "cancel", function() end)
  require("forge.shared.view_command_set").register(commands, "reopen_question", function() end)
  local transcript_buffer, transcript_window, composer_buffer, composer_window = require("forge.views.harness.layout").open("status-layout")
  local transcript = require("forge.buffer").open("status-layout", { buffer = transcript_buffer, generated = true,
    expected_changedtick = vim.api.nvim_buf_get_changedtick(transcript_buffer), preserve_view = true })
  status = require("forge.views.harness.status_view").new({ transcript = transcript,
    transcript_window = transcript_window, composer_window = composer_window, alive = function() return true end,
    notice = function(message) error(message) end, recover = function() error("unexpected recovery") end })
  MiniTest.finally(function() pcall(status.close, status) pcall(require("forge.buffer").close, transcript) end)
  status:render({ questions = { questions = {
    { content = { question = "Should this apply to all sessions?" }, resolution = { kind = "pending" } },
  } } }, commands)
  local applied
  status:apply(snapshot, function(result) applied = result end)
  wait_until(function() return applied ~= nil end, "status snapshot did not apply")
  eq(applied, true)
  eq(status.content.lines[1]:find("  Working · 18s · 2/4 checks finished", 1, true), 1)
  eq(status.content.lines[1]:find("<C-c> cancel · oe answer questions │ ", 1, true) ~= nil, true)
  eq(status.content.lines[2], "├ ✓ format · 1s · passed")
  eq(status.content.lines[5], "├ ○ Lua host tests · case · 1 · queued")
  eq(table.concat(status.content.lines, "\n"):find("nvim/lua/forge/tests", 1, true), nil)
  eq(status.content.lines[#status.content.lines], "└ Should this apply to all sessions?")
  eq(table.concat(status.content.lines, "\n"):find("unknown field", 1, true) ~= nil, true)
  eq(vim.api.nvim_get_current_win(), composer_window)
  eq(vim.api.nvim_buf_line_count(composer_buffer) > 0, true)
  local marks = vim.api.nvim_buf_get_extmarks(status.buffer, status.animation_namespace, 0, -1, { details = true })
  eq(#marks, 2)
  local check_mark = marks[2]
  eq(check_mark[2], 3)
  local marker_column = status.content.lines[4]:find("⠋", 1, true) - 1
  eq(check_mark[3], marker_column)
  current_time = require("forge.render.spinner").circle_frame_interval_ms
  tick()
  wait_until(function()
    return vim.api.nvim_buf_get_extmark_by_id(status.buffer, status.animation_namespace, check_mark[1], { details = true })[3].virt_text[1][1] == "◓"
  end, "check tree spinner did not advance")
end

T["status_agents_branch_coexists_with_question_branch"] = function()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  stub(vim.uv, "now", function() return 0 end)
  vim.o.columns = 200
  local snapshot = vim.json.decode(table.concat(vim.fn.readfile("nvim/lua/forge/tests/fixtures/protocol/status-agents.json"), "\n"))
  local commands = require("forge.shared.view_command_set").new()
  require("forge.shared.view_command_set").register(commands, "cancel", function() end)
  require("forge.shared.view_command_set").register(commands, "reopen_question", function() end)
  local transcript_buffer, transcript_window, _, composer_window = require("forge.views.harness.layout").open("status-agents")
  local transcript = require("forge.buffer").open("status-agents", { buffer = transcript_buffer, generated = true,
    expected_changedtick = vim.api.nvim_buf_get_changedtick(transcript_buffer), preserve_view = true })
  local status = require("forge.views.harness.status_view").new({ transcript = transcript,
    transcript_window = transcript_window, composer_window = composer_window, alive = function() return true end,
    notice = function(message) error(message) end, recover = function() error("unexpected recovery") end })
  MiniTest.finally(function() pcall(status.close, status) pcall(require("forge.buffer").close, transcript) end)
  status:render({ questions = { revision = 1, questions = {
    { content = { question = "Should this apply to all sessions?" }, resolution = { kind = "pending" } },
  } } }, commands)
  local applied
  status:apply(snapshot, function(result) applied = result end)
  wait_until(function() return applied ~= nil end, "status snapshot did not apply")
  eq(applied, true)
  local lines = status.content.lines
  eq(lines[1]:find(" │ Waiting on the explorers", 1, true) ~= nil, true)
  eq(lines[2], "├ Agents · 3 running")
  eq(lines[3], "│ ├ ⠋ 43s · code-explorer-1 · gpt-6-luna + · 6/6 tools · 2s · Tracing reservation admission")
  eq(lines[4], "│ └ ⠋ 43s · code-explorer-2 · gpt-6-luna + · 12/13 tools · 2s")
  eq(lines[5], "│   └ ⠋ 43s · nested-reviewer · gpt-6-luna +")
  eq(lines[#lines], "└ Should this apply to all sessions?")
  local thought = vim.iter(status.content.highlights):find(function(highlight)
    return highlight.capture == "ForgeHarnessAgentThought"
  end)
  eq(lines[thought.row + 1]:sub(thought.column + 1, thought.end_column), "Tracing reservation admission")
  local marks = vim.api.nvim_buf_get_extmarks(status.buffer, status.animation_namespace, 0, -1, { details = true })
  local spinner_rows = {}
  for _, mark in ipairs(marks) do
    if mark[2] > 0 then
      spinner_rows[#spinner_rows + 1] = mark[2]
      eq(mark[3], lines[mark[2] + 1]:find("⠋", 1, true) - 1)
    end
  end
  eq(spinner_rows, { 2, 3, 4 })
end

-- requires-forge-host
T["rejected_tool_expands_reason_with_orange_marker"] = function()
  local approval = dofile("nvim/lua/forge/tests/support/approval.lua")
  local workspace = temp.directory("approval-rejection")
  local config = temp.directory("approval-rejection-config")
  vim.fn.mkdir(config .. "/forge", "p")
  vim.fn.writefile({ vim.json.encode({ permission = { tool = { check_definition_edit = "ask" } } }) },
    config .. "/forge/permissions.json")
  local client = host.start({ config = config }).client
  require("forge").setup({ harness = { provider = "mock" } })
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  stub(require("forge.harness.provider_preference"), "load", function() return "mock" end)
  vim.fn.chdir(workspace)
  require("forge.views.harness").open()
  local state = require("forge.session").harness
  wait_until(function() return state.ready and state.session and state.presentation and state.presentation.ready end,
    "Harness did not start", { timeout_ms = 4000 })
  local enabled, enable_error
  client.request({ session_id = state.session.id, method = "session.active.check.editing.set",
    params = { enabled = true } }, function(_, problem) enabled, enable_error = true, problem end)
  wait_until(function() return enabled end, "check editing was not enabled")
  eq(enable_error, nil)
  local completed, failure
  client.request({ session_id = state.session.id, method = "session.active.provider.mock_response", params = {
    operation = "script", script = {
      steps = { { kind = "tool_call", name = "check_definition_edit", arguments = { operation = "inspect-rejection" } } },
      terminal = "completed",
    },
  } }, function(_, error) completed, failure = true, error end)
  wait_until(function() return completed end, "script did not register")
  eq(failure, nil)
  buffer.set(state.composer_buf, { "Inspect project checks" })
  require("forge.views.harness.controller").submit()
  local responder = approval.responder("deny_once")
  wait_until(function()
    approval.answer_pending(responder)
    return not require("forge.views.harness.activity").busy(state) and next(responder.answered) ~= nil
  end, "rejected call did not settle")
  local transcript = state.presentation.transcript
  for index = 0, transcript.sequence:count() - 1 do
    local entry = transcript.sequence:at(index).entry
    local node = entry.metadata.node
    if node and node ~= vim.NIL and node.kind == "exchange" then
      state.presentation.set_section(node.id, true, false)
    end
  end
  wait_until(function()
    for index = 0, transcript.sequence:count() - 1 do
      local node = transcript.sequence:at(index).entry.metadata.node
      if node and node ~= vim.NIL and node.kind ~= "tool" and node.display == "heading" then
        state.presentation.set_section(node.id, true, false)
      end
    end
    return buffer.text(state.transcript_buf):find("check_definition_edit", 1, true)
  end,
    "the rejected tool lost its approval reason", { context = function() return buffer.text(state.transcript_buf) end })
  eq(buffer.text(state.transcript_buf):find("1 denied", 1, true) ~= nil, true)
  eq(buffer.text(state.transcript_buf):find("Rejected by user", 1, true), nil)
  local orange = false
  for index = 0, transcript.sequence:count() - 1 do
    local entry = transcript.sequence:at(index).entry
    local node = entry.metadata.node
    if node and node ~= vim.NIL and node.kind == "tool" then
      for _, decoration in ipairs(entry.metadata.decoration or {}) do
        orange = orange or decoration.capture == "ForgeHarnessToolDenied"
      end
    end
  end
  eq(orange, true)
  for index = 0, transcript.sequence:count() - 1 do
    local node = transcript.sequence:at(index).entry.metadata.node
    if node and node ~= vim.NIL and node.kind == "tool" then
      state.presentation.set_section(node.id, true, false)
    end
  end
  wait_until(function() return buffer.text(state.transcript_buf):find("Rejected by user", 1, true) end,
    "expanding the rejected tool did not show its reason")
  eq(host.stop(), true)
end

-- requires-forge-host
T["approval_timeout_shows_original_request"] = function()
  local mock_provider = dofile("nvim/lua/forge/tests/support/mock_provider.lua")
  local workspace = temp.directory("approval-timeout")
  local config = temp.directory("approval-timeout-config")
  vim.fn.mkdir(config .. "/forge", "p")
  vim.fn.writefile({ vim.json.encode({ permission = { tool = { check_definition_edit = "ask" } } }) },
    config .. "/forge/permissions.json")
  local client = host.start({ config = config }).client
  require("forge").setup({ harness = { provider = "mock" } })
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  stub(require("forge.harness.provider_preference"), "load", function() return "mock" end)
  vim.fn.chdir(workspace)
  require("forge.views.harness").open()
  local state = require("forge.session").harness
  wait_until(function() return state.ready and state.session and state.presentation and state.presentation.ready end,
    "Harness did not start", { timeout_ms = 4000 })
  local function call(method, params)
    local result, failure, completed
    client.request({ session_id = state.session.id, method = method, params = params or {} }, function(value, error)
      result, failure, completed = value, error, true
    end)
    wait_until(function() return completed end, method .. " did not finish")
    eq(failure, nil)
    return result
  end
  call("session.active.check.editing.set", { enabled = true })
  call("session.active.provider.mock_response", { operation = "script", script = {
    steps = { { kind = "tool_call", name = "check_definition_edit", arguments = { operation = "inspect-timeout" } } },
    terminal = "completed",
  } })
  buffer.set(state.composer_buf, { "Configure project checks" })
  require("forge.views.harness.controller").submit()
  wait_until(function() return require("forge.views.harness.approval").is_open() end, "approval did not open",
    { context = function() return buffer.text(state.transcript_buf) .. vim.inspect(state.approval) end })
  eq(mock_provider.expire_approval(state.session.id), 1)
  local transcript = state.presentation.transcript
  -- Open every folded heading until the expiry row's details show; the row sits beneath the
  -- request's Tools group inside the exchange's Thought, which folds once the turn completes.
  local function expand_all()
    for index = 0, transcript.sequence:count() - 1 do
      local node = transcript.sequence:at(index).entry.metadata.node
      if node and node ~= vim.NIL and node.display == "heading" then
        state.presentation.set_section(node.id, true, false)
      end
    end
  end
  wait_until(function()
    expand_all()
    return buffer.text(state.transcript_buf):find("No user decision was recorded.", 1, true)
  end, "expanded timeout details did not arrive", { context = function() return buffer.text(state.transcript_buf) end })
  local text = buffer.text(state.transcript_buf)
  eq(text:find("An approval timed out", 1, true) ~= nil, true)
  eq(text:find("Request", 1, true) ~= nil, true)
  eq(text:find("Action", 1, true) ~= nil, true)
  eq(text:find("check_definition_edit", 1, true) ~= nil, true)
  eq(text:find('"operation": "inspect-timeout"', 1, true) ~= nil, true)
  eq(text:find("Continue authorized work", 1, true), nil)
  -- The turn completed after the expiry, so the model already answered it: no continuation.
  local exchanges = call("session.exchange.list")
  eq(#exchanges, 1)
  eq(exchanges[1].prompt, "Configure project checks")
  wait_until(function()
    local orange = false
    for index = 0, transcript.sequence:count() - 1 do
      local entry = transcript.sequence:at(index).entry
      local node = entry.metadata.node
      if node and node ~= vim.NIL then
        if node.kind == "tool" then
          for _, decoration in ipairs(entry.metadata.decoration or {}) do
            orange = orange or decoration.capture == "ForgeHarnessToolDenied"
          end
          if node.display == "heading" then state.presentation.set_section(node.id, true, false) end
        elseif node.display == "heading" then
          state.presentation.set_section(node.id, true, false)
        end
      end
    end
    return orange and buffer.text(state.transcript_buf):find("Approval timed out; automatically rejected.", 1, true)
  end, "timed-out tool did not expand its rejection details")
  eq(host.stop(), true)
end

-- requires-forge-host
T["opening_commands_use_tabs_and_clear_replaces_session"] = function()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  vim.o.columns, vim.o.lines = 140, 55
  local repository = git_repository.create()
  host.start({ config = true })
  require("forge").setup({ harness = { provider = "mock" } })
  stub(require("forge.harness.provider_preference"), "load", function() return "mock" end)
  vim.fn.chdir(repository.path)
  local failures = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local forge = require("forge")
  local session = require("forge.session")
  -- Session creation uses the real MockProvider host; document rendering is independent of tab ownership.
  local controller = require("forge.views.harness.controller")
  for _, method in ipairs({ "render", "attach", "attach_transcript", "refresh_winbar" }) do
    stub(controller, method, function() end)
  end
  stub(controller, "activate_snapshot", function(result)
    require("forge.views.harness.snapshot").apply(session.harness, result)
    session.harness.initial_snapshot_pending = nil
  end)
  MiniTest.finally(function()
    for _, state in pairs(session.harness_by_id) do
      pcall(require("forge.views.harness.workspace").release, state)
      if state.presentation then pcall(state.presentation.close) end
    end
  end)
  local origin_window = vim.api.nvim_get_current_win()
  local origin_buffer = vim.api.nvim_get_current_buf()
  local origin_tab = vim.api.nvim_get_current_tabpage()
  local tab_count = #vim.api.nvim_list_tabpages()
  forge.open_harness()
  eq(#vim.api.nvim_list_tabpages(), tab_count + 1)
  local first = session.harness
  wait_until(function() return first.session and not first.initial_snapshot_pending end,
    "Harness did not start", { errors = failures })
  eq(vim.api.nvim_win_get_buf(origin_window), origin_buffer)
  vim.api.nvim_set_current_tabpage(origin_tab)
  forge.open_harness()
  eq(vim.api.nvim_get_current_win(), first.composer_win)
  eq(#vim.api.nvim_list_tabpages(), tab_count + 1)
  forge.new_harness_session()
  eq(#vim.api.nvim_list_tabpages(), tab_count + 2)
  local second = session.harness
  wait_until(function() return second.session and not second.initial_snapshot_pending end,
    "new Harness session did not start", { errors = failures })
  local previous_id, current_tab = second.session.id, second.timeline_tab
  buffer.set(second.composer_buf, { "/clear" })
  require("forge.views.harness.controller").submit()
  wait_until(function() return second.session.id ~= previous_id end,
    "/clear did not replace the session", { errors = failures })
  eq(second.timeline_tab, current_tab)
  eq(#vim.api.nvim_list_tabpages(), tab_count + 2)
  eq(first.session.id ~= second.session.id, true)
  eq(vim.api.nvim_win_get_buf(origin_window), origin_buffer)
  failures:assert_none()
  eq(host.stop(), true)
end

-- requires-forge-host
T["provider_features_apply_on_host_restart"] = function()
  vim.o.columns, vim.o.lines = 140, 55
  local client = host.start({ config = true }).client
  require("forge").setup({ harness = { provider = "mock" } })
  for _, purpose in ipairs({ "background", "commit" }) do
    stub(require("forge.integrations." .. purpose .. "_settings"), "request", function(_, _, callback)
      callback({ revision = 0, settings = { provider = "mock", models = { mock = { model = "mock-model" } },
        auto_compaction = { enabled = true, threshold_tokens = 128000 } } })
    end)
  end
  stub(require("forge.harness.provider_preference"), "load", function() return "mock" end)
  local errors = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local picker = require("forge.views.picker")
  local function providers()
    local instance = picker._state_for_test()
    if not instance then return end
    for index, page in ipairs(instance.spec.page_list) do
      if page.id == "providers" and #page.option_list > 0 then return page, index end
    end
  end
  local function open()
    require("forge.views.harness.global_settings").open({ control_win = vim.api.nvim_get_current_win() })
    wait_until(function() return providers() ~= nil end, "provider settings did not load", { errors = errors })
    local page, index = providers()
    local instance = picker._state_for_test()
    instance.state.page_index = index
    picker.update(instance.spec)
    eq(page.option_list[1].id, "codex.async_compaction")
    return page
  end
  local page = open()
  eq(page.option_list[1].fields[1].value, false)
  eq(page.content_list, nil)
  keymap.invoke("<Space>", { buffer = picker._state_for_test().buf })
  wait_until(function() return providers().content_list ~= nil end, "provider change did not save", { errors = errors })
  eq(providers().content_list[1].group, "ForgeHarnessOption")
  picker.close()
  wait_until(function() return next(client._client.pending) == nil end, "catalog requests did not finish")
  local stopped = false
  client.host_stop(nil, function() stopped = true end)
  wait_until(function() return stopped end, "host shutdown did not finish", { errors = errors })
  -- The next settings request starts a fresh process with the same saved preferences.
  page = open()
  eq(page.option_list[1].fields[1].value, true)
  eq(page.content_list, nil)
  wait_until(function() return next(client._client.pending) == nil end, "reopened catalog did not finish")
  picker.close()
  errors:assert_none()
  eq(host.stop(), true)
end

-- requires-forge-host
T["global_timeout_preserves_resource_maps"] = function()
  vim.o.columns, vim.o.lines = 140, 55
  local workspace = temp.directory("global-timeout")
  local client = host.start({ config = true }).client
  require("forge").setup({ harness = { provider = "mock" } })
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  stub(require("forge.harness.provider_preference"), "load", function() return "mock" end)
  vim.fn.chdir(workspace)
  local errors = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local function call(method, params)
    local result, failure, done
    client.request({ method = method, params = params }, function(value, error)
      result, failure, done = value, error, true
    end)
    wait_until(function() return done end, method .. " did not finish", { errors = errors })
    eq(failure, nil)
    return result
  end
  local snapshot = call("settings.get", { provider = "mock", workspace = workspace })
  call("settings.update", { scope = "global", provider = "mock", workspace = workspace,
    expected_revision = snapshot.revision, desired = {
      approval_timeout = { amount = 10, unit = "m" }, tool_timeout = { amount = 10, unit = "m" },
      skill = vim.empty_dict(), mcp = vim.empty_dict(),
    } })
  local picker = require("forge.views.picker")
  require("forge.views.harness.global_settings").open({ control_win = vim.api.nvim_get_current_win() })
  wait_until(function() return picker.is_open("harness-config") end, "defaults did not open", { errors = errors })
  for _, timeout in ipairs({ "approval_timeout", "tool_timeout" }) do
    local completed, failure
    picker._state_for_test().spec.on_field_submit({ field = { id = timeout } }, "11m", function(error)
      failure, completed = error, true
    end)
    wait_until(function() return completed end, "timeout did not save", { errors = errors })
    eq(failure, nil)
    snapshot = call("settings.get", { provider = "mock", workspace = workspace })
    eq(snapshot.layers.global[timeout], { amount = 11, unit = "m" })
    eq(vim.json.encode(snapshot.layers.global.skill), "{}")
    eq(vim.json.encode(snapshot.layers.global.mcp), "{}")
  end
  picker.close()
  errors:assert_none()
  eq(host.stop(), true)
end

-- requires-forge-host
T["background"] = function()
local root = temp.directory("background")
local workspace = root .. "/repository"
local repository = git_repository.create({ path = workspace })
repository.run({ "commit", "-q", "--allow-empty", "-m", "feat: initial" })
vim.fn.writefile({ "local value = true" }, workspace .. "/example.lua")
local client = host.start({ data = root, config = root, schedule_ensure = false }).client
require("forge").setup({ harness = { provider = "mock" }, background_provider = "mock", background_generation = { mock = { model = "mock-model", reasoning_effort = "low" } } })
vim.fn.chdir(workspace)
local state = require("forge.session").harness
local errors = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
local function call(method, params)
  local result, failure, done
  client.request({ method = method, params = params }, function(value, error) result, failure, done = value, error, true end)
  wait_until(function() return done end, method .. " timed out", { timeout_ms = 4000 })
  assert(not failure, tostring(failure) .. "\n" .. tostring(client._client.stderr) .. "\n" .. vim.inspect(errors))
  return result
end
local generation, generation_failure
client.generation_config(function(value, failure) generation, generation_failure = value, failure end)
wait_until(function() return generation ~= nil or generation_failure ~= nil end, "generation configuration did not settle", { timeout_ms = 4000 })
assert(generation, generation_failure)
local preview = call("repository.generation", { operation = "preview", workspace = workspace, comparison = "head" })
assert(preview.prompt.system:find("Conventional Commit", 1, true))
assert(not preview.prompt.user:find("Conventional Commit", 1, true))
assert(preview.prompt.input_bytes == #preview.prompt.user + #preview.prompt.system)
local params = { operation = "generate", workspace = workspace, comparison = "head", generation = generation }
local first = call("repository.generation", params)
assert((first.session_id == nil or first.session_id == vim.NIL) and first.message and first.message ~= "")
local second = call("repository.generation", params)
assert((second.session_id == nil or second.session_id == vim.NIL) and second.message and second.message ~= "")
assert(state.session == nil, "Background generation initialized interactive Harness")
repository.run({ "switch", "-q", "-c", "feature" })
local branch = call("repository.generation", params)
assert((branch.session_id == nil or branch.session_id == vim.NIL) and branch.message and branch.message ~= "")
errors:assert_none()
assert(host.stop(), "Host did not stop")
end
-- The Background provider is its own saved setting: a chat provider that cannot run Background
-- sessions must not leak into Background settings or decide which provider generates.
-- requires-forge-host
T["background_provider_independent"] = function()
local root = temp.directory("background-provider")
local workspace = root .. "/repository"
local repository = git_repository.create({ path = workspace })
repository.run({ "commit", "-q", "--allow-empty", "-m", "feat: initial" })
vim.fn.writefile({ "local value = true" }, workspace .. "/example.lua")
host.start({ data = root, config = root, schedule_ensure = false })
require("forge").setup({ harness = { provider = "antigravity" }, background_provider = "mock",
  background_generation = { mock = { model = "mock-model", reasoning_effort = "low" } } })
vim.fn.chdir(workspace)
local client = require("forge.client")
local snapshot, failure, done
require("forge.integrations.background_settings").request(nil, nil, function(value, error)
  snapshot, failure, done = value, error, true
end)
wait_until(function() return done end, "Background settings did not settle", { timeout_ms = 4000 })
assert(snapshot, "Background settings failed under an unsupported chat provider: " .. tostring(failure))
assert(snapshot.settings.provider == "mock", vim.inspect(snapshot.settings))
assert(snapshot.settings.models.antigravity == nil, "the chat provider leaked into Background settings")
local selection = require("forge.integrations.background_settings").selection(snapshot)
local generation = assert(client.generation_get_config(selection))
assert(generation.provider.kind == "mock", "generation followed the chat provider")
local result, generation_failure, generated
client.request({ method = "repository.generation", params = { operation = "generate", workspace = workspace,
  comparison = "head", generation = generation } }, function(value, error)
  result, generation_failure, generated = value, error, true
end)
wait_until(function() return generated end, "Background generation did not settle", { timeout_ms = 4000 })
assert(result and result.message and result.message ~= "", tostring(generation_failure))
assert(host.stop(), "Host did not stop")
end
-- requires-forge-host
T["access_preferences"] = function()
local workspace = temp.directory("workspace")
git_repository.run(workspace, { "init" })
vim.fn.writefile({ vim.json.encode({ checks = vim.empty_dict() }) }, workspace .. "/.forge.json")
local data = temp.directory("data")
local errors = notify.capture({ min_level = vim.log.levels.ERROR })
local client = host.start({ data = data, config = data }).client
local state = require("forge.session").harness
local function wait_context()
  return vim.inspect({
    approval_mode = state.session and state.session.approval_mode, task_operation = state.task_operation,
    approval_timeout = state.session and state.session.approval_timeout,
  })
end
local wait_options = { timeout_ms = 4000, errors = errors, context = wait_context }
local function request(method, params)
  local result, failure, done
  client.request({ method = method, params = params, session_id = require("forge.event_contract").method_policy(method).session_context ~= "none" and assert(require("forge.session").harness.session).id or nil }, function(value, error) result, failure, done = value, error, true end)
  wait_until(function() return done end, method .. " did not settle", wait_options)
  assert(not failure, failure)
  return result
end
local picker = require("forge.views.picker")
local settings = require("forge.views.harness.settings")
local function field(id)
  local instance = assert(picker._state_for_test())
  for page_index, page in ipairs(instance.spec.page_list) do
    for index, option in ipairs(page.option_list) do
      if option.id == id then
        return { instance = instance, page = page, page_index = page_index, index = index, option = option, value = option.fields[1] }
      end
    end
  end
  error("missing field " .. id)
end
local function change(id, key)
  local selected = field(id)
  selected.instance.state.page_index = selected.page_index
  selected.instance.state.selected_index_by_page[selected.page.id] = selected.index
  picker.update(selected.instance.spec)
  keymap.invoke(key, { buffer = selected.instance.buf })
end
local function open_settings()
  settings.open(state, { window_list = { state.transcript_win, state.composer_win }, control_win = state.composer_win })
  wait_until(function() return picker.is_open("harness-config") end, "configuration did not open", wait_options)
end
vim.api.nvim_set_current_dir(workspace)
require("forge").setup({ diff_logging = false, harness_logging = false, harness = { provider = "mock" } })
require("forge.views.harness").open()
wait_until(function() return state.presentation and state.presentation.ready end, "Harness did not open", wait_options)
assert(not state.capability.os_sandbox and not state.session.access.sandbox)
local function permission_bar()
  return vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
    { use_winbar = true, maxwidth = 200 }).str
end
eq(state.tui_test, false)
buffer.set(state.composer_buf, { "/tui" })
require("forge.views.harness.controller").submit()
wait_until(function() return state.tui_test == true and permission_bar():find("rxwt", 1, true) end,
  "/tui did not enable tui-test or update the permission bar", wait_options)
open_settings()
eq(field("tui-test").value.value, true)
change("tui-test", "<CR>")
wait_until(function()
  return state.tui_test == false and field("tui-test").value.value == false
    and not permission_bar():find("rxwt", 1, true)
end, "Permissions did not toggle tui-test off", wait_options)
assert(field("sandbox").value.muted and not field("sandbox").value.disabled_reason)
change("sandbox", "<CR>")
wait_until(function() return state.access_preference.sandbox and field("sandbox").value.value end,
  "muted sandbox preference did not save", wait_options)
assert(not state.session.access.sandbox, "mock provider enabled OS isolation")
picker.close(false)
open_settings()
assert(field("sandbox").value.value and field("sandbox").value.muted, "reopening lost the selected preference")
assert(not pcall(field, "isolation-mode"), "Mock must not invent provider isolation modes")
change("readable-directories", "<CR>")
wait_until(function() return vim.bo.buftype == "acwrite" end, "directory editor did not open", wait_options)
local directory_buffer = vim.api.nvim_get_current_buf()
local directory_row = vim.api.nvim_win_get_cursor(0)[1] - 1
vim.api.nvim_buf_set_text(directory_buffer, directory_row, 0, directory_row, 0, { workspace })
vim.api.nvim_exec_autocmds("TextChanged", { buffer = directory_buffer })
vim.cmd("write")
wait_until(function() return #state.access_preference.readable_directory == 1 and not vim.bo[directory_buffer].modified end,
  "directory preference did not save", wait_options)
assert(state.access_preference.sandbox and not state.session.access.sandbox,
  "directory editing overwrote the saved sandbox preference")
keymap.invoke("q")
wait_until(function() return picker.is_open("harness-config") end, "directory editor did not return to configuration", wait_options)
for _, mode in ipairs({ "deny", "allow", "ask" }) do
  change("approval-mode", "<Right>")
  wait_until(function() return state.session.approval_mode == mode and not require("forge.views.harness.activity").busy(state) end,
    "tool approval mode did not apply: " .. mode, wait_options)
  assert(state.access_preference.sandbox and not state.session.access.sandbox,
    "approval mode overwrote saved sandbox preference or effective access")
end
for _ = 1, 3 do change("approval_timeout", "<Right>") end
-- Timeout edits are ordinary session configuration now; the confirmed session value is the
-- settled state, and the picker must show the same final selection.
wait_until(function() return state.session.approval_timeout.amount == 13 end,
  "rapid timeout edits did not retain both final values", wait_options)
wait_until(function() return field("approval_timeout").value.value == "13m" end,
  "configuration picker does not show the host-confirmed 13m",
  { timeout_ms = 4000, context = function() return "shown: " .. tostring(field("approval_timeout").value.value) end })
local selected = request("settings.get", {})
assert(selected.desired.approval_timeout.amount == 13)
assert(selected.desired.access.sandbox and not state.session.access.sandbox)
assert(request("session.active.task.get", {}) == nil, "configuration started a task")
picker.close(false)
require("forge.views.harness.workspace").release(state)
assert(state.presentation.close())
picker.close(false)
require("forge.views.harness.workspace").release(state)
assert(host.stop(), "Harness host was not collected")
end
local function slow_check_config(name)
  return vim.json.encode({ checks = { {
    name = name,
    command = { type = "custom", run = { select = {
      { type = "all", argv = { "nu", "--no-config-file", "-c", "sleep 30sec" } },
    } } },
  } } })
end

-- requires-forge-host
T["status_shows_concurrent_checks_and_a_waiting_fix"] = function()
  local workspace = temp.directory("concurrent-check-status")
  local selector = { select = { { type = "all", argv = { "nu", "--no-config-file", "-c", "sleep 30sec" } } } }
  local format_selector = { select = {
    selector.select[1],
    { type = "file", argv = { "rg", "--count", ".", "{path}" } },
  } }
  local checks = vim.json.encode({ checks = {
    { name = "first-verify", command = { type = "custom", run = selector } },
    { name = "second-verify", command = { type = "custom", run = selector } },
    { name = "waiting-fix", command = { type = "format", check = format_selector, fix = format_selector } },
  } })
  git_repository.create({ path = workspace, files = { [".forge/checks.json"] = { checks } } })
  local client = host.start({ config = true }).client
  local diagnostics = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local approval = dofile("nvim/lua/forge/tests/support/approval.lua")
  local responder = approval.responder()
  require("forge").setup({ harness = {
    provider = "mock", providers = { mock = { command = { "mock" }, selectable = true } },
  } })
  dofile("nvim/lua/forge/tests/support/stub.lua")(require("forge.harness.provider_preference"), "load",
    function() return "mock" end)
  vim.fn.chdir(workspace)
  require("forge.views.harness").open()
  local state = require("forge.session").harness
  wait_until(function() return state.presentation and state.presentation.ready end,
    "Harness did not open", { errors = diagnostics })
  local function request(method, params)
    local done, result, failure
    client.request({ session_id = state.session.id, method = method, params = params }, function(value, error)
      done, result, failure = true, value, error
    end)
    wait_until(function() return done end, method .. " did not finish", { errors = diagnostics })
    eq(failure, nil)
    return result
  end
  request("session.active.configure", { shell = "nushell" })
  local catalog = request("session.active.check.list", {})
  eq(type(catalog.error) == "string" and catalog.error or nil, nil)
  eq(#catalog.definitions, 3)
  local steps = {}
  for _, selected in ipairs({ { "first-verify", "run" }, { "second-verify", "run" }, { "waiting-fix", "fix" } }) do
    steps[#steps + 1] = { kind = "tool_call", name = "check_run",
      arguments = { check = selected[1], operation = selected[2], select = { type = "all" } } }
  end
  steps[#steps + 1] = { kind = "message", content = "commentary", text = "The formatter is queued." }
  request("session.active.provider.mock_response", { operation = "script", script = { steps = steps, terminal = "completed" } })
  request("session.active.prompt.submit", { text = "Start the checks and then queue the fix." })
  local function status_rows()
    local content = state.presentation.status_view.content
    return table.concat(content and content.lines or {}, "\n")
  end
  wait_until(function()
    approval.answer_pending(responder)
    local rows = status_rows()
    return rows:find("first%-verify[^\n]* · %d+s")
      and rows:find("second%-verify[^\n]* · %d+s")
      and rows:find("waiting%-fix[^\n]* · queued")
  end, "Status must show both running checks and the queued fix",
    { timeout_ms = 2000, errors = diagnostics, context = function()
      return status_rows() .. "\n" .. vim.inspect(request("session.active.check.list", {}).history)
        .. "\n" .. buffer.text(state.transcript_buf)
    end })
  wait_until(function()
    return buffer.text(state.transcript_buf):find("The formatter is queued.", 1, true)
  end, "check_run kept the model waiting for the formatter to start", { errors = diagnostics })
  local queued_run
  for _, run in ipairs(request("session.active.check.list", {}).history) do
    if run.state == "pending" then queued_run = run end
  end
  eq(type(queued_run and queued_run.id), "string")
  eq(request("session.active.check.status", { run_id = queued_run.id }).state, "pending")
end

-- requires-forge-host
T["check_shortcuts"] = function()
local check_tool = dofile(check_tool_path)
local workspace = temp.directory("workspace")
local client = host.start().client
local state = require("forge.session").harness
local errors = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
local function request(method, params)
  local done, result, failure
  client.request({ method = method, params = params or {}, session_id = require("forge.event_contract").method_policy(method).session_context ~= "none" and assert(require("forge.session").harness.session).id or nil }, function(value, problem) result, failure, done = value, problem, true end)
  wait_until(function() return done end, method .. " timed out", { timeout_ms = 4000 })
  assert(not failure, method .. ": " .. tostring(failure))
  return result
end
local function rows()
  return buffer.text(state.transcript_buf)
end
-- Live check progress belongs to the status split; completed results stay in the transcript.
-- The shortcuts act on a check the host reports running, so the case waits for that published
-- state and the check's status row rather than for the check process to produce output.
local function status_rows()
  local status = state.presentation and state.presentation.status_view
  return table.concat(status and status.content and status.content.lines or {}, "\n")
end
local function start_check()
  local run_id = check_tool.start(request, { check = "shortcut-check", operation = "run", select = { type = "all" } }).run_id
  wait_until(function()
    return state.checks_running and state.active_check_run == run_id and status_rows():find("shortcut-check", 1, true)
  end, "check did not become active", { timeout_ms = 4000, context = function()
    return vim.inspect({ run_id = run_id, checks_running = state.checks_running,
      active_check_run = state.active_check_run, errors = errors, status = status_rows(), transcript = rows() })
  end })
  return run_id
end
local function settled()
  return not state.checks_running and not state.stop_request_id and not require("forge.views.harness.activity").busy(state)
    and #(state.input and state.input.drafts or {}) == 0
    and #state.queue == 0 and #state.pending_steer == 0 and #(state.pending_submit or {}) == 0
end
local function compose(text)
  buffer.set(state.composer_buf, { text })
end
vim.fn.mkdir(workspace .. "/.forge", "p")
vim.fn.writefile({ slow_check_config("shortcut-check") }, workspace .. "/.forge/checks.json")
vim.api.nvim_set_current_dir(workspace)
require("forge").setup({ diff_logging = false, harness_logging = false,
  harness = { provider = "mock", providers = { mock = { command = { "mock" }, selectable = true } } } })
require("forge.views.harness").open()
wait_until(function() return state.session ~= nil end, "startup timed out", { timeout_ms = 4000 })
request("session.active.configure", { shell = "nushell" })
-- Send alongside a running check, then interrupt it explicitly and send during cleanup.
local run_id = start_check()
compose("Report progress without stopping the check")
keymap.invoke("<C-s>", { window = state.composer_win })
wait_until(function() return rows():find("Mock response: Report progress without stopping the check", 1, true) end,
  "the provider did not answer alongside the check", { context = function()
    return vim.inspect({ status = status_rows(), transcript = rows(), input = request("session.active.input.get"), errors = errors })
  end })
eq(request("session.active.check.status", { run_id = run_id }).state, "running")
compose("")
keymap.invoke("<C-c>", { window = state.composer_win })
-- Submit immediately after Stop. Both shortcuts pass through the same scheduled intake.
local text = "Replacement during pause"
compose(text)
keymap.invoke("<C-s>", { window = state.composer_win })
-- Ctrl-S acts one scheduled step later, after any paste that preceded it.
wait_until(function() return buffer.line(state.composer_buf, 1) == "" end,
  "Ctrl-S did not capture the replacement", { timeout_ms = 1000 })
wait_until(function() return settled() and rows():find(text, 1, true) end,
  "Ctrl-S did not complete its replacement", { timeout_ms = 4000, context = function()
    return vim.inspect({ operation = state.stop_request_id,
      drafts = state.input.drafts, notice = state.execution_notice, busy = require("forge.views.harness.activity").busy(state),
      input = request("session.active.input.get"), queue = state.queue,
      steering = state.pending_steer, submitting = state.pending_submit, errors = errors,
      transcript = rows() })
  end })
local stopped_run = request("session.active.check.status", {
  run_id = run_id, wait_for_completion = true, wait_ms = 1000,
})
assert(stopped_run.state == "interrupted", vim.inspect(stopped_run))
assert(buffer.line(state.composer_buf, 1) == "", "Ctrl-S left the submitted draft")
require("forge.views.harness.workspace").release(state)
if state.presentation then state.presentation.close() end
assert(host.stop(), "host did not stop")
errors:assert_none()
end
-- requires-forge-host
T["steer_during_checks_and_cancel_from_a_later_turn"] = function()
  local workspace = temp.directory("checks")
  vim.fn.mkdir(workspace .. "/.forge", "p")
  vim.fn.writefile({ slow_check_config("slow") }, workspace .. "/.forge/checks.json")
  local client = host.start({ config = true }).client
  vim.fn.chdir(workspace)
  require("forge").setup({ harness = { provider = "mock" } })
  require("forge.views.harness").open()
  local state = require("forge.session").harness
  wait_until(function() return state.ready and state.session and state.presentation.ready end, "Harness did not start", { timeout_ms = 4000 })
  local function request(method, params)
    local done, value, failure
    client.request({ session_id = state.session.id, method = method, params = params }, function(result, error)
      done, value, failure = true, result, error
    end)
    wait_until(function() return done end, method .. " did not finish")
    eq(failure, nil)
    return value
  end
  request("session.active.configure", { shell = "nushell" })
  local run = dofile(check_tool_path).start(request, { check = "slow", operation = "run", select = { type = "all" } }).run_id
  local controller = require("forge.views.harness.controller")
  local receipt_by_id = {}
  local input_by_text = {}
  local unsubscribe = client.session_events_subscribe(function(event, payload, session_id)
    if session_id ~= state.session.id then return end
    if event == "input_received" then receipt_by_id[payload.id] = payload end
    if event == "input_changed" then
      for _, entry in ipairs(payload.upsert or {}) do input_by_text[entry.text] = entry.id end
    end
  end)
  MiniTest.finally(function() pcall(unsubscribe) end)
  local queued = "Follow up after the check"
  buffer.set(state.composer_buf, { queued })
  controller.queue_submit()
  wait_until(function() return receipt_by_id[input_by_text[queued]] ~= nil end,
    "the host did not acknowledge the queued follow-up")
  request("session.active.provider.mock_response", { operation = "script", script = { steps = {
    { kind = "tool_call", name = "check_cancel", arguments = { run_id = run } },
    { kind = "message", content = "response", text = "Requested cancellation" },
    { kind = "barrier", id = "cancellation-reply" },
  }, terminal = "completed" } })
  local hold = request("session.active.provider.mock_response", { operation = "hold" })
  local prompt = "Inspect the running check"
  buffer.set(state.composer_buf, { prompt })
  controller.steer_submit()
  eq(request("session.active.provider.mock_response", { operation = "wait", id = hold.id }).prompt, prompt)
  local steer = "Stop that check"
  buffer.set(state.composer_buf, { steer })
  controller.steer_submit()
  wait_until(function() return receipt_by_id[input_by_text[steer]] ~= nil end,
    "the host did not acknowledge steering while the provider turn was held")
  eq(receipt_by_id[input_by_text[steer]].sequence > receipt_by_id[input_by_text[queued]].sequence, true)
  wait_until(function()
    local status = state.presentation.status_view
    local text = table.concat(status and status.content and status.content.lines or {}, "\n")
    return text:find("Steering active turn", 1, true) and text:find(steer, 1, true)
  end, "provider did not acknowledge the steer")
  eq(request("session.active.check.status", { run_id = run }).state, "running")
  eq(buffer.text(state.transcript_buf):find("Mock response: " .. queued, 1, true), nil)
  request("session.active.provider.mock_response", { operation = "release", id = hold.id })
  -- Observe the reply before the check result can replace it with a follow-up turn.
  request("session.active.provider.mock_response", { operation = "wait", id = "cancellation-reply" })
  wait_until(function() return buffer.text(state.transcript_buf):find("Requested cancellation", 1, true) end,
    "later turn did not answer", { context = function() return buffer.text(state.transcript_buf) end })
  wait_until(function() return request("session.active.check.status", { run_id = run }).state == "interrupted" end,
    "agent cancellation did not collect the original run")
  request("session.active.provider.mock_response", { operation = "release", id = "cancellation-reply" })
  wait_until(function() return buffer.text(state.transcript_buf):find("Mock response: " .. queued, 1, true) end,
    "queued follow-up did not run after the check")
  eq(host.stop(), true)
end
T["control_responsiveness"] = function()
local controller = require("forge.views.harness.controller")
local state = require("forge.session").harness
local client = require("forge.client")
local history = require("forge.views.harness.prompt_history")
local picker = require("forge.views.picker")
local settings = require("forge.views.harness.settings")
local catalog = require("forge.views.harness.provider_catalog")
local notifications = require("forge.infra.notifications")
local original_configure = controller.configure
local composer = buffer.scratch()
state.session = { id = "responsive", provider = "mock", model = "test", effort = "medium" }
state.composer_buf, state.composer_win = composer, vim.api.nvim_get_current_win()
dofile("nvim/lua/forge/tests/support/activity.lua").set_busy(state, true)
state.queue = {}
local routed, configured = {}, {}
do
  stub(history, "record", function() end)
  local controls = {
    { "/config", "open_config" },
    { "/skills", "open_skill_picker" }, { "/mcp", "open_mcp_picker" }, { "/rename", "rename_session" },
    { "/sessions", "open_session_picker" }, { "/s", "open_session_picker" },
    { "/provider", "select_provider" }, { "/questions", "reopen_question" },
  }
  local routed_method = {}
  for _, control in ipairs(controls) do
    local command, method = unpack(control)
    if not routed_method[method] then
      routed_method[method] = true
      stub(controller, method, function() routed[#routed + 1] = method end)
    end
    buffer.set(composer, { command })
    controller.queue_submit()
    eq(routed[#routed], method)
    eq(buffer.text(composer), "")
    assert(#state.queue == 0, command .. " waited behind active work")
  end
  mock_client.respond({
    ["host.trace.status"] = { level = "none" },
    ["settings.get"] = { provider_features = {} },
    ["background.settings"] = function(spec, callback) callback({ revision = 0, settings = spec.params.defaults }) end,
    ["session.active.provider.model.list"] = {},
  })
  controller.configure = function(params, completed)
    configured[#configured + 1] = { params = params, completed = completed }
  end
  settings.open(state, { window_list = { state.composer_win }, control_win = state.composer_win })
  local instance = picker._state_for_test()
  local options = {}
  for _, page in ipairs(instance.spec.page_list) do
    for _, option in ipairs(page.option_list) do options[option.id] = option end
  end
  assert(options["automatic-checks"] == nil)
  instance.spec.on_field_action({ field = options["status-thoughts"].fields[1] }, "toggle", 1)
  instance.spec.on_field_action({ field = options["shell"].fields[1] }, "change", 1)
  assert(#configured == 2, "configuration picker blocked a second edit before acknowledgement")
  assert(configured[1].params.status_thoughts ~= nil)
  assert(configured[2].params.shell ~= nil)
  assert(not (picker._state_for_test().spec.page_list[1].subtitle or ""):find("Changes pending", 1, true))
  configured[1].completed(false)
  assert(not (picker._state_for_test().spec.page_list[1].subtitle or ""):find("Changes pending", 1, true),
    "configuration displayed pending status after an older completion")
  state.session.shell = configured[2].params.shell
  configured[2].completed(true)
  assert(not (picker._state_for_test().spec.page_list[1].subtitle or ""):find("Changes pending", 1, true))
  picker.close()
  local discovery_requests = mock_client.record()
  state.model_provider, state.model_list = "mock", { { id = "test", reasoning = { "low", "medium", "high" } } }
  local delivered = false
  catalog.models(false, function(models) delivered = models[1].id == "test" end)
  assert(delivered and #discovery_requests == 0, "warm model controls waited for provider discovery")
  state.capability = { model_selection = true }
  state.composer_win = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(state.composer_win, composer)
  catalog.clear()
  state.model_list, state.model_provider = nil, nil
  local model_response
  mock_client.respond({
    ["provider.model.pin.list"] = {},
    ["session.active.provider.model.list"] = function(_, callback) model_response = callback end,
  })
  controller.select_model()
  assert(picker._state_for_test().spec.page_list[1].empty_text == "Loading models...",
    "cold model selection did not open immediately")
  picker.close()
  model_response({ { id = "test", reasoning = { "low", "high" } } })
  assert(not picker.is_open(), "late model discovery reopened a cancelled picker")
  state.capability.fast_mode = true
  state.model_provider, state.model_list = state.session.provider, {
    { id = "test", is_default = true, service_tiers = { "fast" },
      context_window = { { id = "small" }, { id = "large" } } },
  }
  state.session.service_tier = "default"
  controller.select_model()
  local model_page = picker._state_for_test().spec.page_list[1]
  eq(model_page.column_headers, { " ", "Model", "Context", "Speed", "Description" })
  keymap.invoke("<Right>")
  keymap.invoke("<Tab>")
  keymap.invoke("<Right>")
  keymap.invoke("<CR>")
  eq({ configured[#configured].params.context_window, configured[#configured].params.service_tier }, { "large", "fast" })
  catalog.clear()
  state.model_list, state.model_provider = nil, nil
  state.capability.effort_selection = true
  local reported
  notifications.error = function(message) reported = message end
  controller.select_effort()
  assert(picker.is_open(), "cold effort selection did not open immediately")
  model_response(nil, "catalog unavailable")
  assert(not picker.is_open() and reported == "catalog unavailable",
    "failed effort discovery left a permanent loading picker")
  controller.configure = original_configure
  -- Send the first change immediately. The next batch waits for its acknowledgement.
  local configuration_request = {}
  mock_client.respond({ ["session.active.configure"] = function(spec, callback)
    assert(spec.session_id == state.session.id)
    configuration_request[#configuration_request + 1] = { params = spec.params, callback = callback }
  end })
  local applied
  controller.configure({ effort = "high" }, function(result) applied = result end)
  assert(#configuration_request == 1 and configuration_request[1].params.effort == "high",
    "active configuration waited for work to stop before reaching the session owner")
  configuration_request[1].callback({})
  assert(applied == true, "successful active configuration was reported as unsuccessful")
  dofile("nvim/lua/forge/tests/support/activity.lua").set_busy(state, false)
  state.task_operation = nil
  configuration_request = {}
  local first_applied, second_applied
  controller.configure({ shell = "system" }, function(result) first_applied = result end)
  controller.configure({ plan_compact = true }, function(result) second_applied = result end)
  eq(#configuration_request, 1)
  eq(configuration_request[1].params, { shell = "system" })
  assert(first_applied == nil and second_applied == nil)
  state.session.shell = "system"
  configuration_request[1].callback({})
  eq(#configuration_request, 2)
  eq(configuration_request[2].params, { plan_compact = true })
  assert(first_applied == true and second_applied == nil)
  state.session.plan_compact = true
  configuration_request[2].callback({})
  assert(first_applied == true and second_applied == true,
    "successive idle configuration edits lost their completion callbacks")
  local resource_picker = require("forge.views.harness.provider_picker")
  local mutations = {}
  client.request = function(request_specification, callback)
  local method = request_specification.method
  local params = request_specification.params or {}

    if method == "session.active.provider.skill.list" then
      callback({ { name = "first", enabled = true }, { name = "second", enabled = true } })
    elseif method == "session.active.provider.mcp.list" then
      callback({ { name = "first", enabled = true, status = "connected" },
        { name = "second", enabled = true, status = "connected" } })
    else
      mutations[#mutations + 1] = { params = params, callback = callback }
    end
  end
  for _, resource in ipairs({ "skills", "mcp" }) do
    mutations = {}
    catalog.clear()
    resource_picker["open_" .. resource]({ host = { window_list = { state.composer_win }, control_win = state.composer_win } })
    for _, index in ipairs({ 1, 1, 2 }) do
      local current = picker._state_for_test()
      current.spec.action_list[1].callback({ option = current.spec.page_list[1].option_list[index] })
    end
    assert(#mutations == 3, resource .. " blocked another edit while a selection was pending")
    local current = picker._state_for_test()
    assert(current.spec.page_list[1].subtitle == "Changes pending")
    assert(current.spec.page_list[1].option_list[1].value.enabled == true
      and current.spec.page_list[1].option_list[2].value.enabled == false,
      resource .. " failed to display the newest desired selections")
    mutations[1].callback({ enabled = false })
    assert(picker._state_for_test().spec.page_list[1].option_list[1].value.enabled == true,
      resource .. " allowed an older completion to replace a newer selection")
    picker.close()
  end
end
end
local function controller_fixture()
  local client = require("forge.client")
  local controller = require("forge.views.harness.controller")
  local state = require("forge.session").harness
  local mock = {
    generation = 1, sync_count = 0, model_source = {}, initial = {},
    goal_request = {}, status_thought_request = {}, configuration_request = {},
  }
  stub(package.loaded, "blink.cmp", { hide = function() mock.completion_visible = false end })
  stub(client, "host_is_accepting", function() return true end)
  stub(client, "host_get_generation", function() return mock.generation end)
  local host_status, status_revision = { "Idle" }, 0
  function mock.publish_status(lines)
    host_status, status_revision = lines, status_revision + 1
    state.presentation.sync()
  end
  function mock.status_has(text)
    return buffer.text(state.presentation.status_view.buffer):find(text, 1, true) ~= nil
  end
  local function snapshot(document, text, composer)
    return { document = document, revision = 0, block = { { id = "body", text = type(text) == "table" and text or { text },
      metadata = { target = {}, decoration = {}, editable_region = composer and { { id = "composer", revision = 0,
        range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = #text } } } } or {} } } } }
  end
  mock.snapshot = snapshot
  local subscribers = {}
  function mock.receive(event, payload, owner)
    local current = {}
    for callback in pairs(subscribers) do current[#current + 1] = callback end
    for _, callback in ipairs(current) do callback(event, payload, owner) end
  end
  stub(client, "session_events_subscribe", function(callback)
    subscribers[callback] = true
    return function() subscribers[callback] = nil end
  end)
  stub(client, "request", function(request_specification, callback)
    local session_id = request_specification.session_id
    local method = request_specification.method
    local params = request_specification.params or {}

    if method == "text.initialize" then callback({ profile = params.profile, profile_revision = 1 }) return end
    assert(session_id == "native-controller")
    if method == "session.active.input.get" then
      callback({ revision = state.input and state.input.revision or 0, messages = {}, suspended = false })
      return
    end
    if method == "session.active.input.apply" then mock.submitted = params mock.submitted_callback = callback return end
    if method == "session.active.turn.cancel" then mock.cancellation_callback = callback return end
    if method == "session.active.configure" then
      local requests = type(params.status_thoughts) == "boolean" and mock.status_thought_request or mock.configuration_request
      requests[#requests + 1] = { params = params, callback = callback }
      return
    end
    if method == "session.active.command.apply" or method:match("^session%.active%.goal%.") then
      mock.goal_request[#mock.goal_request + 1] = { method = method, params = params, callback = callback }
      return
    end
    if method == "session.active.health.get" then callback({ responsive = true }) return end
    if method == "session.active.state.get" then callback({ session = state.session }) return end
    if method == "session.active.prompt.history.record" then vim.schedule(function() callback({}) end) return end
    if method == "session.active.provider.model.list" then callback(mock.model_source) return end
    assert(method == "session.active.document")
    if params.operation == "open" then
      mock.initial[#mock.initial + 1] = params
      vim.schedule(function() callback({ transcript = snapshot(params.document, "Native transcript"),
        status = snapshot(params.document .. ":status", "Idle") }) end)
    elseif params.operation == "navigate_prompt" then
      mock.navigated = params.input
      vim.schedule(function() callback({ anchor = { block = "body", position = { row = 0, column = 0 } } }) end)
    elseif mock.agent_timeline_fixture and params.operation == "input" then
      vim.schedule(function() callback({ kind = "agent", run_id = "child" }) end)
    elseif mock.agent_timeline_fixture and params.operation == "select_agent" then
      mock.staged_response = mock.agent_timeline_fixture(params.document, params.run_id == "child")
      vim.schedule(function() callback({}) end)
    elseif params.operation == "sync" then
      mock.sync_count = mock.sync_count + 1
      local result = mock.staged_response and { snapshot = mock.staged_response } or { patch = {} }
      result.exchange_speed = mock.exchange_speed
      result.status = snapshot(params.document .. ":status", host_status)
      result.status.revision = status_revision
      mock.staged_response = nil
      vim.schedule(function() callback(result) end)
    else vim.schedule(function() callback({ patch = {} }) end) end
  end)
  state.transcript_buf, state.transcript_win, state.composer_buf, state.composer_win, state.timeline_tab = require("forge.views.harness.layout").open("native-controller")
  state.session = { id = "native-controller", provider = "mock", provider_label = "Mock CLI", model = "mock", resolved_model = "mock", approval_mode = "ask" }
  buffer.set(state.composer_buf, { "native draft" })
  state.initial_snapshot_pending = true
  controller.attach()
  controller.render()
  return state, controller, mock
end

local function activate_controller(state, controller)
  controller.activate_snapshot({ session = state.session, access_abbreviation = "rxwx" })
  wait_until(function() return state.presentation and state.presentation.ready end, "Harness presentation did not become ready")
end

local function open_controller()
  local state, controller, mock = controller_fixture()
  activate_controller(state, controller)
  return state, controller, mock
end

T["controller_native"] = function()
  local state, controller = controller_fixture()
  assert(not state.presentation, "startup opened the retained session before synchronization")
  local pending_title = vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
    { use_winbar = true, maxwidth = 200 }).str
  assert(not pending_title:find("rxw", 1, true) and not pending_title:find("mock", 1, true),
    "startup displayed stale permissions or model: " .. pending_title)
  activate_controller(state, controller)
  assert(not state.initial_snapshot_pending, "initial snapshot did not release startup presentation")
  assert(vim.wo[state.transcript_win].breakindent, "native attachment discarded Harness continuation indentation")
  assert(vim.wo[state.composer_win].winbar == "", "composer still displays key hints")
end

T["child_timeline_navigation_restores_parent_cursor"] = function()
  local state, _, mock = open_controller()
  local function timeline(document, child)
    local result = mock.snapshot(document, child and { "Child timeline" }
      or { "Main timeline", "Spawned code-explorer-1" })
    result.revision = state.presentation.transcript.revision + 1
    if not child then
      result.block[1].metadata.target = { { id = "child", range = {
        start = { row = 1, column = 0 }, ["end"] = { row = 1, column = 23 },
      } } }
    end
    return result
  end
  mock.agent_timeline_fixture = timeline
  state.agent = { run = { { id = "child", definition = "code-explorer" } } }
  mock.staged_response = timeline(state.presentation.document, false)
  state.presentation.sync()
  vim.api.nvim_set_current_win(state.transcript_win)
  vim.keymap.set("n", ",", "<C-o>")
  local function showing(text)
    return not state.presentation.syncing and not state.presentation.applying
      and buffer.line(state.transcript_buf, 1) == text
  end
  wait_until(function() return showing("Main timeline") end, "Main timeline did not render")
  for _, key in ipairs({ ".", "<CR>" }) do
    vim.api.nvim_win_set_cursor(state.transcript_win, { 2, 8 })
    keymap.invoke(key)
    wait_until(function() return showing("Child timeline") end, "Child timeline did not render")
    keymap.feed(",")
    wait_until(function() return showing("Main timeline") end, "Comma did not return to the parent timeline")
    eq(vim.api.nvim_win_get_cursor(state.transcript_win), { 2, 8 })
    eq(state.selected_agent_run_id, nil)
  end
end

T["dismissed_plan_approval_reopens_with_committed_answers"] = function()
  local state, controller, mock = open_controller()
  local client = require("forge.client")
  local approval = { owner = "plan_review", plan_id = "review-plan", elicitation = {
    revision = 1, answer_revision = 1, question_set = { id = "approval-questions", questions = {
      { id = "mode", header = "Tool approval", question = "Which mode?", allow_freeform = false,
        options = { { label = "ask", description = "Ask for approval" }, { label = "deny", description = "Deny requests" } } },
    } },
    answer = { { question_id = "mode", response = { kind = "selected", option = "ask" }, source = "user" } },
  } }
  local opened, approval_callbacks
  stub(package.loaded, "forge.views.harness.plan_question", { open = function(elicitation, callbacks)
    assert(elicitation == approval.elicitation)
    opened = (opened or 0) + 1
    approval_callbacks = callbacks
  end, close = function() end })
  local live_request = client.request
  client.request = function(specification, callback)
    assert(specification.method == "session.active.document", "approval dialog dismissal sent a lifecycle RPC: " .. specification.method)
    return live_request(specification, callback)
  end
  state.active_elicitation = approval
  controller.present_plan_question(true)
  assert(state.plan_question_open and opened == 1)
  mock.receive("document_changed", { session_id = "native-controller",
    revision = math.max(state.timeline_revision or 0, state.status_revision or 0) + 1,
    status = { kind = "awaiting_plan_review" } }, "native-controller")
  assert(state.plan_question_open and state.active_elicitation == approval, "answered review status discarded its explicit confirmation UI")
  approval_callbacks.closed()
  assert(not state.plan_question_open and state.active_elicitation == approval)
  assert(approval.elicitation.answer[1].response.option == "ask", "dialog dismissal discarded committed answers")
  approval.owner = "plan_acceptance"
  controller.present_plan_question(true)
  assert(state.plan_question_open and opened == 2, "dismissed approval questions could not reopen")
  approval_callbacks.closed()
end

T["null_snapshot_clears_plan_state_after_rejection"] = function()
  local state, controller, mock = open_controller()
  local client = require("forge.client")
  state.access_abbreviation = nil
  local null_snapshot = vim.json.decode([[{
    "goal": null, "goal_execution": null, "active_plan": null,
    "active_elicitation": null, "active_wait": null,
    "approval": [], "artifact": [], "timeline": [], "prompt_history": null
  }]])
  null_snapshot.session = state.session
  controller.activate_snapshot(null_snapshot)
  assert(state.goal == nil and state.active_elicitation == nil, "startup retained nullable state")
  local original_state_request = client.request
  local synchronized = false
  -- These stubs own state reads only. A displayed transcript synchronizes on the same wake, so its
  -- document requests still reach the native fixture.
  client.request = function(request_specification, callback)
    local method = request_specification.method

    if method == "session.active.document" then return original_state_request(request_specification, callback) end
    if method == "session.active.input.get" then
      callback({ revision = 0, messages = {}, suspended = false })
      return
    end
    assert(method == "session.active.state.get")
    callback(null_snapshot)
    synchronized = true
  end
  mock.receive("plan_changes_requested", {}, "native-controller")
  assert(synchronized and not state.state_sync_pending, "reject snapshot synchronization did not settle")
  assert(state.goal == nil and state.active_elicitation == nil, "reject snapshot retained nullable state")
end

T["stale_snapshot_retries_without_losing_waiters"] = function()
  local state, _, mock = open_controller()
  local client = require("forge.client")
  local original_state_request = client.request
  local reads, completed = {}, 0
  state.runtime_epoch, state.timeline_revision, state.snapshot_revision = "ordering", 10, 20
  state.state_sync_callback = { function(result, failure)
    assert(result and not failure)
    completed = completed + 1
  end }
  client.request = function(request_specification, callback)
    local method = request_specification.method

    if method == "session.active.document" then return original_state_request(request_specification, callback) end
    if method == "session.active.input.get" then
      callback({ revision = 0, messages = {}, suspended = false })
      return
    end
    assert(method == "session.active.state.get")
    reads[#reads + 1] = callback
  end
  mock.receive("plan_changes_requested", {}, "native-controller")
  local stale = { session = state.session }
  stale.runtime_epoch, stale.timeline_revision, stale.snapshot_revision = "ordering", 9, 19
  reads[1](stale)
  assert(completed == 0 and not state.sync_error, "an older snapshot failed pending callers")
  wait_until(function() return #reads == 2 end, "snapshot reconciliation did not issue a second state read")
  stale.timeline_revision, stale.snapshot_revision = 10, 20
  reads[2](stale)
  assert(completed == 1 and not state.sync_error, "snapshot reconciliation lost a waiting caller")
  assert(buffer.line(state.transcript_buf, 1) == "Native transcript")
end

local function command_permission()
  return { request_id = "navigation", execution_kind = "managed", targets = { {
    target_id = "command", title = "Run command", detail = "whoami.exe /groups", commands = {},
    choices = { { choice_id = "allow_once", label = "Allow once" } },
  } } }
end

T["stale_snapshot_preserves_pending_approval_and_dismissal"] = function()
  local state, controller, mock = open_controller()
  local client = require("forge.client")
  local approval_view = require("forge.views.harness.approval")
  local permission = command_permission()
  local pending_snapshot
  local snapshot_request = client.request
  local function approval_snapshot(pending)
    return { session = state.session, approval = pending, status = { kind = "working" } }
  end
  client.request = function(request_specification, callback)
    local session_id = request_specification.session_id
    local method = request_specification.method
    local params = request_specification.params or {}

    if method == "session.active.state.get" then pending_snapshot = callback return end
    return snapshot_request(request_specification, callback)
  end
  mock.receive("state_invalidated", {}, "native-controller")
  local stale_snapshot = pending_snapshot
  mock.receive("provider_event", { kind = "approval_requested", data = permission }, "native-controller")
  wait_until(approval_view.is_open, "approval did not open")
  stale_snapshot(approval_snapshot({}))
  assert(#state.approval == 1, "a snapshot captured before approval erased the pending request")
  wait_until(function() return pending_snapshot ~= stale_snapshot end,
    "a snapshot captured before approval erased the pending request")
  pending_snapshot(approval_snapshot({ permission }))
  keymap.invoke("q")
  assert(not approval_view.is_open() and #state.approval == 1, "q must only dismiss the approval window")
  vim.api.nvim_set_current_win(state.transcript_win)
  local timeline_window = vim.api.nvim_get_current_win()
  mock.receive("state_invalidated", {}, "native-controller")
  pending_snapshot(approval_snapshot({ permission }))
  isolation.drain_scheduled_work()
  assert(not approval_view.is_open() and vim.api.nvim_get_current_win() == timeline_window,
    "snapshot refresh reopened a dismissed approval and stole timeline focus")
  local notice = require("forge.views.harness.health").notice(state)
  assert(notice == nil, "dismissed approval replaced the native lifecycle status")
  controller.reopen_question()
  assert(approval_view.is_open(), "explicit reopen must restore the pending approval")
  keymap.invoke("q")
  mock.receive("provider_event", { kind = "approval_cancelled", data = { request_id = permission.request_id } }, "native-controller")
  assert(#state.approval == 0 and not state.dismissed_approval_id)
end

T["pending_questions_move_to_status_until_resolved"] = function()
  local state, controller = open_controller()
  state.questions = { revision = 1, questions = {
    { content = { question = "Which behavior should the function provide?" }, resolution = { kind = "pending" } },
  } }
  controller.refresh_winbar()
  assert(table.concat(state.presentation.status_view.content.lines, "\n"):find(
    "└ Which behavior should the function provide?", 1, true), "controller omitted pending questions from status")
  assert(not vim.wo[state.transcript_win].winbar:find("question", 1, true), "question status remained in the winbar")
  state.questions = nil
  controller.refresh_winbar()
  assert(not table.concat(state.presentation.status_view.content.lines, "\n"):find("answer questions", 1, true))
end

T["winbar_reflects_access_and_approval_policy"] = function()
  local state, controller = open_controller()
  for _, sandbox in ipairs({ true, false }) do
    state.session.access = { sandbox = sandbox }
    for _, access in ipairs({ "r", "rx", "rw", "rxw", "rwx", "rxwx" }) do
      for _, approval in ipairs({ "ask", "deny", "allow" }) do
        for _, check_editing in ipairs({ false, true }) do
          state.check_editing = check_editing
          state.access_abbreviation, state.session.approval_mode = access, approval
          controller.refresh_winbar()
          local winbar = vim.wo[state.transcript_win].winbar
          local displayed = vim.api.nvim_eval_statusline(winbar, { use_winbar = true, maxwidth = 200 }).str
          local yolo = access == "rxwx" and approval == "allow" and not sandbox
          local policy_label = access .. (({ deny = "dx", allow = "ax" })[approval] or "")
            .. (check_editing and "ce" or "")
          assert(displayed:find(policy_label .. " · ", 1, true), displayed)
          assert(not displayed:find("check editing", 1, true), "check editing retained a separate field")
          assert(not displayed:find(" · " .. approval .. " · ", 1, true), "approval retained a separate field")
          assert((displayed:find("YOLO · ", 1, true) ~= nil) == yolo, displayed)
          local policy_capture = access:find("w", 1, true) and "ForgeHarnessPrompt" or "ForgeHarnessReadOnlyPrompt"
          assert(winbar:find("%#" .. policy_capture .. "#" .. policy_label .. "%*", 1, true),
            "policy lost its access highlight")
          assert((winbar:find("ForgeHarnessYoloIndicator", 1, true) ~= nil) == yolo)
          assert(not displayed:find("•", 1, true), "winbar mixed separator sizes")
          local _, dots = displayed:gsub("·", "")
          local _, gray_dots = winbar:gsub("%%#ForgeStatusHint# · %%%*", "")
          assert(dots > 0 and gray_dots == dots, "winbar separator inherited a value's highlight: " .. winbar)
          assert((displayed:find(" · sandbox · mock", 1, true) ~= nil) == sandbox,
            "sandbox must precede the model only when enabled")
        end
      end
    end
  end
end

T["winbar_speed_highlights_stop_at_model_name"] = function()
  local state, controller = open_controller()
  state.session.access = { sandbox = true }
  state.check_editing = false
  state.access_abbreviation, state.session.approval_mode = "rxw", "ask"
  state.session.effort = "high"
  require("forge.infra.highlights").setup()
  assert(vim.api.nvim_get_hl(0, { name = "ForgeStatusLabel", link = false }).fg == 0xc0c0c0)
  assert(vim.deep_equal(vim.api.nvim_get_hl(0, { name = "ForgeHarnessUltrafast", link = false }),
    vim.api.nvim_get_hl(0, { name = "ForgeHarnessYoloIndicator", link = false })),
    "Ultrafast must use the same neon red as YOLO")
  for _, speed in ipairs({
    { tier = "default", text = "mock high", icon = nil },
    { tier = "fast", text = "󱐌 mock high", icon = "󱐌", group = "ForgeStatusLabel" },
    { tier = "ultrafast", text = "󱐋 mock high", icon = "󱐋", group = "ForgeHarnessUltrafast" },
  }) do
    state.session.service_tier = speed.tier
    controller.refresh_winbar()
    local winbar = vim.wo[state.transcript_win].winbar
    local displayed = vim.api.nvim_eval_statusline(winbar, { use_winbar = true, maxwidth = 200 }).str
    assert(displayed:find("sandbox · " .. speed.text, 1, true), displayed)
    assert(not displayed:find(" · Main", 1, true), "main agent label remains in the winbar")
    assert(not displayed:find("+", 1, true), "legacy speed marker remains")
    if speed.icon then
      assert(winbar:find("%#" .. speed.group .. "#" .. speed.icon .. "%*", 1, true), winbar)
      assert(winbar:find("%#ForgeStatusLabel# mock high%*", 1, true), "speed color leaked into model text")
    else
      assert(not displayed:find("󱐌", 1, true) and not displayed:find("󱐋", 1, true))
    end
  end
end

T["configuration_error_appears_in_winbar"] = function()
  local state, controller = open_controller()
  state.configuration_error = "fixture rejected"
  controller.refresh_winbar()
  assert(vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
    { use_winbar = true, maxwidth = 200 }).str:find("Settings rejected: fixture rejected", 1, true),
    "configuration failure was hidden")
end

T["session_name_stays_in_tab_and_sandbox_status_in_winbar"] = function()
  local state, controller = open_controller()
  state.session.access = { sandbox = true }
  state.check_editing = false
  state.access_abbreviation, state.session.approval_mode = "rxw", "ask"
  state.session.name = "Parser 100% coverage"
  controller.refresh_winbar()
  local title = vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
    { use_winbar = true, maxwidth = 200 }).str
  assert(title:find("rxw · sandbox · mock", 1, true), "winbar lost access, sandbox order, or model")
  assert(not title:find("Mock CLI", 1, true), "winbar still shows the CLI provider")
  assert(not title:find("Parser 100% coverage", 1, true), "session name remains in top bar")
  assert(title:find(" · sandbox · ", 1, true), "sandbox indicator missing from top bar")
  state.session.access = { sandbox = false }
  controller.refresh_winbar()
  title = vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
    { use_winbar = true, maxwidth = 200 }).str
  assert(not title:find("sandbox", 1, true), "disabled sandbox remains in top bar")
  local tab_title = vim.api.nvim_eval_statusline(vim.o.tabline,
    { use_tabline = true, maxwidth = 200 }).str
  assert(tab_title:find("Parser 100% coverage", 1, true), "session name missing from tab")
  state.session.name = "123456789012345678901234567890 extra"
  controller.refresh_winbar()
  tab_title = vim.api.nvim_eval_statusline(vim.o.tabline,
    { use_tabline = true, maxwidth = 200 }).str
  assert(tab_title:find("123456789012345678901234567890", 1, true) and not tab_title:find("extra", 1, true),
    "tab must show only the first 30 session-name characters")
end

T["queue_updates_preserve_composer_and_transcript_view"] = function()
  local state, _, mock = open_controller()
  local activity_fixture = dofile("nvim/lua/forge/tests/support/activity.lua")
  activity_fixture.set_busy(state, true)
  local long_timeline = { "Native transcript" }
  for index = 1, vim.api.nvim_win_get_height(state.transcript_win) + 80 do
    long_timeline[#long_timeline + 1] = "Earlier response " .. index
  end
  local transcript = state.presentation.transcript
  assert(require("forge.buffer").apply_snapshot(transcript, {
    document = transcript.document, revision = transcript.revision + 1,
    block = { { id = "body", text = long_timeline,
      metadata = { target = {}, decoration = {}, editable_region = {} } } },
  }).kind == "Applied")
  vim.api.nvim_set_current_win(state.composer_win)
  state.presentation.follow_tail()
  local staging_cursor = vim.api.nvim_win_get_cursor(state.transcript_win)
  local composer_height = vim.api.nvim_win_get_height(state.composer_win)
  local queue_namespace = vim.api.nvim_create_namespace("ForgeHarnessQueue")
  mock.publish_status({ "Steering active turn", "steering update", "Queued follow-up inputs", "queued follow-up" })
  wait_until(function() return mock.status_has("queued follow-up") end, "pending rows did not appear in status")
  assert(#vim.api.nvim_buf_get_extmarks(state.composer_buf, queue_namespace, 0, -1, {}) == 0,
    "pending status rows entered the editable composer")
  assert(vim.api.nvim_win_get_height(state.composer_win) == composer_height,
    "refreshing status resized the composer")
  assert(vim.deep_equal(vim.api.nvim_win_get_cursor(state.transcript_win), staging_cursor),
    "passive queue refresh moved the transcript cursor")
  assert(vim.api.nvim_get_current_win() == state.composer_win,
    "passive queue refresh moved focus from the composer")
  vim.api.nvim_set_current_win(state.transcript_win)
  vim.api.nvim_win_set_cursor(state.transcript_win, { 1, 2 })
  vim.api.nvim_win_call(state.transcript_win, function() vim.cmd("normal! zt") end)
  local reading_view = vim.api.nvim_win_call(state.transcript_win, vim.fn.winsaveview)
  mock.publish_status({ "Queued follow-up inputs", "queue update while reading history" })
  wait_until(function() return mock.status_has("queue update while reading history") end,
    "queue refresh did not publish while reading history")
  assert(vim.deep_equal(vim.api.nvim_win_get_cursor(state.transcript_win), { 1, 2 }),
    "staging refresh displaced intentional transcript browsing")
  assert(vim.deep_equal(vim.api.nvim_win_call(state.transcript_win, vim.fn.winsaveview), reading_view),
    "staging refresh scrolled a history reader")
  assert(vim.api.nvim_get_current_win() == state.transcript_win,
    "staging refresh moved focus from the history reader")
  buffer.set(state.composer_buf, { "native draft" })
  mock.publish_status({ "Idle" })
  wait_until(function() return mock.status_has("Idle") and not mock.status_has("Queued follow-up inputs") end,
    "cleared messages remained in status")
  eq(vim.api.nvim_buf_line_count(state.transcript_buf), #long_timeline)
end

T["status_thought_updates_serialize_without_interrupting_work"] = function()
  local state, controller, mock = open_controller()
  local activity_fixture = dofile("nvim/lua/forge/tests/support/activity.lua")
  activity_fixture.set_busy(state, true)
  controller.configure({ status_thoughts = true })
  controller.configure({ status_thoughts = false })
  eq(#mock.status_thought_request, 1)
  eq(mock.status_thought_request[1].params, { status_thoughts = true })
  mock.status_thought_request[1].callback({ status_thoughts = true })
  assert(#mock.status_thought_request == 2 and #mock.goal_request == 0,
    "status thought configuration entered the task-transition path")
  eq(mock.status_thought_request[2].params, { status_thoughts = false })
  mock.status_thought_request[2].callback({ status_thoughts = false })
  assert(state.status_thoughts == false and require("forge.views.harness.activity").busy(state),
    "a superseded status thought response changed the preference or interrupted work")
end

T["runtime_model_prefers_live_catalog_over_saved_alias"] = function()
  local state, controller, mock = open_controller()
  state.session.model, state.session.resolved_model = "default", nil
  mock.receive("provider_event", { kind = "runtime_resolved", data = {
    session_id = "native-controller", provider = "Mock CLI", model = vim.NIL,
  } }, "native-controller")
  assert(state.session.resolved_model == nil, "nullable native model became a truthy Lua sentinel")
  local title = vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar, { use_winbar = true, maxwidth = 200 }).str
  assert(title:find("default", 1, true) and not title:find("unconfirmed", 1, true) and not title:find("vim.NIL", 1, true),
    "an unresolved session did not display its configured model")
  state.session.model, state.session.model_label = "saved-alias", "Saved Alias 5"
  controller.refresh_winbar()
  title = vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar, { use_winbar = true, maxwidth = 200 }).str
  assert(title:find("Saved Alias 5", 1, true) and not title:find("saved-alias", 1, true),
    "a session without a loaded catalog did not display its saved model label")
  state.session.model, state.session.model_label, state.session.effort = "default", nil, "default"
  mock.model_source = { { id = "resolved-model", label = "Live Model", is_default = true,
    reasoning = { "high" }, default_reasoning = "high" } }
  mock.receive("provider_event", { kind = "runtime_resolved", data = {
    session_id = "native-controller", provider = "Mock CLI", model = "resolved-model",
  } }, "native-controller")
  title = vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
    { use_winbar = true, maxwidth = 200 }).str
  MiniTest.expect.equality(title:find("Live Model high", 1, true) ~= nil, true, { fail_reason = title })
  mock.receive("provider_event", { kind = "runtime_resolved", data = {
    session_id = "other-session", model = "wrong-model",
  } }, "native-controller")
  assert(state.session.resolved_model == "resolved-model", "foreign runtime replaced the active model")
end

T["task_policy_and_phase_follow_the_active_task"] = function()
  local state, controller, mock = open_controller()
  local activity_fixture = dofile("nvim/lua/forge/tests/support/activity.lua")
  activity_fixture.set_busy(state, true)
  state.recap = { text = "Old recap" }
  mock.receive("provider_event", { kind = "turn_started" }, "native-controller")
  assert(state.recap == nil and require("forge.views.harness.activity").busy(state), "provider continuation retained recap or changed busy state")
  controller.refresh_winbar()
  assert(vim.wo[state.composer_win].winbar == "", "busy composer restored key hints")
  mock.receive("session_changed", { snapshot = { runtime_epoch = state.runtime_epoch, snapshot_revision = (state.snapshot_revision or 0) + 1, activity = state.activity,
    access_abbreviation = state.access_abbreviation, capability = state.capability,
    session = { id = "native-controller", provider = "mock", model = "mock", approval_mode = "ask",
      active_task = { revision = "execution", kind = "implement", phase = "implement", status = "running", execution = {
        title = "Implement the design", record = { state = "active", phase = "implement" } } } },
  } }, "native-controller")
  assert(require("forge.views.harness.activity").busy(state) and state.session.active_task.kind == "implement" and state.session.approval_mode == "ask")
  title = vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
    { use_winbar = true, maxwidth = 200 }).str
  assert(title:find(" · implement", 1, true), "implementation disappeared from the winbar")
  assert(not title:find("running", 1, true))
  state.access_abbreviation = "rxwx"
  for _, check_editing in ipairs({ false, true }) do
    state.check_editing = check_editing
    for _, enabled in ipairs({ true, false }) do
      state.session.active_task.auto_accept_plan = enabled
      controller.refresh_winbar()
      local displayed = vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
        { use_winbar = true, maxwidth = 200 }).str
      local policy_label = "rxwx" .. (check_editing and "ce" or "") .. (enabled and "pa" or "")
      assert(displayed:find(policy_label .. " · ", 1, true),
        "permission suffix did not follow authoritative task acceptance policy: " .. displayed)
      assert(not displayed:find("Auto-accept:", 1, true), "separate acceptance field remains in the winbar")
    end
  end
  state.access_abbreviation, state.check_editing = "rxw", false
  activity_fixture.set_busy(state, false)
  for _, status in ipairs({ "paused", "blocked" }) do
    state.session.active_task.execution.record.state = status
    state.session.active_task.status = status
    controller.refresh_winbar()
    title = vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
      { use_winbar = true, maxwidth = 200 }).str
    assert(title:find("implement · " .. status, 1, true), "task suspension lost its phase")
  end
  state.session.active_task = nil
  controller.refresh_winbar()
  assert(not vim.wo[state.transcript_win].winbar:find("rxwpa", 1, true),
    "clearing the task retained its acceptance indicator")
end

T["planning_winbar_includes_artifacts_and_acceptance_policy"] = function()
  local state, controller = open_controller()
  state.access_abbreviation, state.check_editing = "rxw", false
  state.artifact = { { id = "first" }, { id = "second" } }
  state.session.active_task = { kind = "plan", phase = "draft", status = "running", auto_accept_plan = true,
    plan = { paused = false, artifact = { title = "Plan fixture", state = "generating" } } }
  controller.refresh_winbar()
  local planning_status = vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
    { use_winbar = true, maxwidth = 200 }).str
  assert(planning_status:find("rxwpa · ", 1, true) and planning_status:find(" · plan", 1, true),
    "plan lost its task type or permission suffix")
  assert(planning_status:find("plan · draft", 1, true), "planning phase disappeared from the winbar")
  assert(planning_status:find("2 artifacts", 1, true), "artifact count disappeared from the winbar")
  local planning_winbar = vim.wo[state.transcript_win].winbar
  assert(planning_winbar:find("2 artifacts", 1, true) > planning_winbar:find("%=", 1, true),
    "artifact count remained in the left-aligned status")
end

T["context_usage_survives_exchange_speed_changes"] = function()
  local state, controller, mock = open_controller()
  mock.receive("provider_event", { kind = "context_usage", data = { used = 68000, size = 272000,
    remaining_percent = 75 } }, "native-controller")
  controller.refresh_winbar()
  local context_winbar = vim.wo[state.transcript_win].winbar
  assert(context_winbar:find("272K", 1, true) > context_winbar:find("%=", 1, true))
  assert(vim.api.nvim_eval_statusline(context_winbar, { use_winbar = true, maxwidth = 200 }).str
    :find("75% free · 272K", 1, true), "right winbar did not show free context and capacity")
  state.show_token_usage, mock.exchange_speed = false, "42 tps"
  state.presentation.sync()
  local function displayed_winbar()
    return vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
      { use_winbar = true, maxwidth = 300 }).str
  end
  wait_until(function() return displayed_winbar():find("42 tps · 75% free", 1, true) end,
    "timeline usage toggle hid winbar speed")
  mock.exchange_speed = nil
  state.presentation.sync()
  wait_until(function() return not displayed_winbar():find("42 tps", 1, true) end, "stale exchange speed")
end

T["compaction_threshold_changes_remaining_context"] = function()
  local state, controller, mock = open_controller()
  mock.receive("provider_event", { kind = "context_usage", data = { used = 68000, size = 272000,
    remaining_percent = 75 } }, "native-controller")
  state.capability = vim.tbl_extend("force", state.capability or {}, { native_compact = true })
  for _, case in ipairs({
    { true, 100000, "32% free · 100K (A)" },
    { true, 64000, "0% free · 64K (A)" },
    { true, 272000, "75% free · 272K" },
    { true, 500000, "75% free · 272K" },
    { false, 136000, "75% free · 272K" },
  }) do
    state.session.auto_compaction = { enabled = case[1], threshold_tokens = case[2] }
    controller.refresh_winbar()
    local bar = vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
      { use_winbar = true, maxwidth = 200 }).str
    assert(bar:find(case[3], 1, true) and (bar:find("(A)", 1, true) ~= nil) == (case[1] and case[2] < 272000), bar)
  end
end

T["autocompact_commands_configure_the_main_session"] = function()
  local state, controller, mock = open_controller()
  state.capability = vim.tbl_extend("force", state.capability or {}, { native_compact = true })
  for _, case in ipairs({ { "100", true }, { "clear", false } }) do
    local count = #mock.configuration_request
    buffer.set(state.composer_buf, { "/autocompact " .. case[1] })
    controller.submit()
    assert(#mock.configuration_request == count + 1, "autocompact did not configure the main session")
    local request = mock.configuration_request[#mock.configuration_request]
    eq(request.params.auto_compaction, { enabled = case[2], threshold_tokens = 100000 })
    state.session.auto_compaction = vim.deepcopy(request.params.auto_compaction)
    request.callback({})
  end
end

T["prompt_navigation_targets_only_the_secondary_view"] = function()
  local state, controller, mock = open_controller()
  local original_window = state.transcript_win
  vim.api.nvim_set_current_win(original_window)
  vim.cmd("vsplit")
  local secondary = vim.api.nvim_get_current_win()
  state.presentation.refresh_views()
  wait_until(function() return state.presentation.views[secondary] ~= nil end, "secondary window did not become a Harness view")
  assert(vim.wo[secondary].breakindent and vim.wo[secondary].breakindentopt
    == require("forge.views.harness.layout").transcript_wrapping.options,
    "secondary Harness view did not retain continuation indentation")
  vim.api.nvim_win_set_cursor(original_window, { 1, 3 })
  vim.api.nvim_win_set_cursor(secondary, { 1, 5 })
  controller.jump_prompt(1)
  wait_until(function() return mock.navigated ~= nil and vim.api.nvim_win_get_cursor(secondary)[2] == 0 end, "prompt navigation did not move the secondary view")
  assert(mock.navigated.view == state.presentation.views[secondary].id)
  assert(vim.api.nvim_win_get_cursor(original_window)[2] == 3, "secondary navigation moved the initiating window")
  vim.api.nvim_win_close(original_window, true)
  wait_until(function() return state.presentation.views[original_window] == nil end, "closed window remained a Harness view")
  assert(not state.presentation.closed and state.presentation.views[secondary])
end

T["rejected_submission_preserves_newer_draft_and_retry_identity"] = function()
  local state, controller, mock = open_controller()
  local activity_fixture = dofile("nvim/lua/forge/tests/support/activity.lua")
  local sync_before_submission = mock.sync_count
  activity_fixture.set_busy(state, false)
  state.status = { kind = "idle" }
  vim.api.nvim_set_current_win(state.composer_win)
  mock.completion_visible = true
  controller.submit()
  assert(not mock.completion_visible, "native submission retained completion for the consumed draft")
  assert(mock.submitted and mock.submitted.action.kind == "submit" and mock.submitted.action.message.text == "native draft")
  assert(#state.queue == 0 and #state.pending_steer == 0 and #state.pending_submit == 1,
    "idle Ctrl-S entered a queue instead of submitting directly")
  assert(not require("forge.views.harness").provider_switch_available(),
    "direct submission lost the pending-input provider-switch guard")
  wait_until(function() return mock.sync_count > sync_before_submission end,
    "submission did not refresh the native transcript", { timeout_ms = 2500 })
  assert(not mock.status_has("native draft"), "idle submission flashed in status")
  assert(buffer.line(state.composer_buf, 1) == "")
  -- Newer typing holds the composer, so the rejected prompt stays as a failed row to retry.
  buffer.set(state.composer_buf, { "newer unsent draft" })
  mock.submitted_callback({ operation_id = mock.submitted.id, revision = state.input.revision + 1,
    suspended = false, upsert = {}, removed = {}, error = "simulated admission failure" })
  assert(#state.input.drafts == 1, "failed input draft was not retained")
  eq(buffer.find_row(state.transcript_buf, "native draft"), nil)
  assert(buffer.line(state.composer_buf, 1) == "newer unsent draft")
  local input_state = require("forge.views.harness.input_state")
  local failed_id = state.input.drafts[1].id
  keymap.invoke("<M-r>", { mode = "i" })
  assert(mock.submitted.action.message.id == failed_id, "retry shortcut changed message identity")
  assert(buffer.line(state.composer_buf, 1) == "newer unsent draft",
    "retry shortcut overwrote newer typing")
  mock.submitted_callback({ operation_id = mock.submitted.id, revision = state.input.revision + 1,
    suspended = false, upsert = {}, removed = {}, error = "still rejected" })
  input_state.discard_rejected(state, state.input.drafts[1].id)
end

T["steering_acceptance_leaves_explicit_queue_intact"] = function()
  local state, controller, mock = open_controller()
  local activity_fixture = dofile("nvim/lua/forge/tests/support/activity.lua")
  activity_fixture.set_busy(state, true)
  buffer.set(state.composer_buf, { "explicit queued followup" })
  controller.queue_submit()
  local queued_message = vim.deepcopy(mock.submitted.action.message)
  queued_message.revision = 1
  mock.submitted_callback({ operation_id = mock.submitted.id, revision = state.input.revision + 1,
    suspended = false, upsert = { queued_message }, removed = {} })
  buffer.set(state.composer_buf, { "steer the current turn" })
  controller.steer_submit()
  local steering_message = vim.deepcopy(mock.submitted.action.message)
  steering_message.revision, steering_message.delivery, steering_message.route = 1, "delivering", "steering"
  mock.submitted_callback({ operation_id = mock.submitted.id, revision = state.input.revision + 1,
    suspended = false, upsert = { steering_message }, removed = {} })
  assert(steering_message.intent == "auto" and #state.queue == 1 and #state.pending_steer == 1,
    "Ctrl-S behind a queued message joined the explicit queue")
  mock.publish_status({ "Steering active turn", "steer the current turn", "Queued follow-up inputs", "explicit queued followup" })
  wait_until(function()
    local text = buffer.text(state.presentation.status_view.buffer)
    local steering = text:find("Steering active turn", 1, true)
    local queue = text:find("Queued follow-up inputs", 1, true)
    return steering and queue and steering < queue and text:find("steer the current turn", 1, true)
      and text:find("explicit queued followup", 1, true)
  end, "the separate steering section did not render above the explicit queue", { timeout_ms = 2500 })
  steering_message.delivery = "delivering"
  mock.receive("input_changed", { revision = state.input.revision + 1, suspended = false,
    upsert = { steering_message }, removed = {} }, "native-controller")
  assert(#state.pending_steer == 1 and #state.queue == 1, "in-flight steering vanished before acceptance")
  steering_message.delivery = "accepted"
  mock.receive("input_changed", { revision = state.input.revision + 1, suspended = false,
    upsert = { steering_message }, removed = {} }, "native-controller")
  assert(#state.pending_steer == 0 and #state.queue == 1, "steering acceptance changed the explicit queue")
  assert(mock.status_has("steer the current turn"), "acceptance removed the host's pending row before echo")
end

T["restarting_host_keeps_draft_local"] = function()
  local state, controller, mock = open_controller()
  buffer.set(state.composer_buf, { "" })
  vim.api.nvim_buf_set_text(state.composer_buf, 0, 0, 0, 0, { "draft after host collection" })
  mock.generation = 2
  controller.render()
  wait_until(function() return state.presentation and state.presentation.ready and state.presentation.host_generation == 2 end, "presentation did not reopen on the new host generation")
  assert(mock.initial[2].initial == nil, "new host received an unsent draft")
  assert(buffer.line(state.composer_buf, 1) == "draft after host collection")
end

T["finalization_never_drains_the_host_queue"] = function()
  local state, controller, mock = open_controller()
  local activity_fixture = dofile("nvim/lua/forge/tests/support/activity.lua")
  activity_fixture.set_busy(state, false)
  state.queue = { "queued while finalizing" }
  state.status = { kind = "finalizing", exchange_id = "exchange-1", error = "cleanup pending" }
  controller.render()
  assert(#state.queue == 1 and mock.submitted == nil, "finalizing status drained queued input")
  state.status = { kind = "idle" }
  controller.render()
  assert(#state.queue == 1 and mock.submitted == nil, "Lua independently dispatched host-owned input")
end

T["cancel_waits_for_owner_idle_event"] = function()
  local state, controller, mock = open_controller()
  local activity_fixture = dofile("nvim/lua/forge/tests/support/activity.lua")
  activity_fixture.set_busy(state, true)
  controller.cancel_turn()
  assert(mock.cancellation_callback and require("forge.views.harness.activity").busy(state), "cancellation cleared busy state before settlement")
  mock.cancellation_callback({})
  assert(require("forge.views.harness.activity").busy(state), "command reply manufactured idle activity")
  mock.receive("activity_changed", { runtime_epoch = state.runtime_epoch,
    activity = { revision = (state.activity and state.activity.revision or 0) + 1, phase = "idle" } }, "native-controller")
  assert(not require("forge.views.harness.activity").busy(state), "owner idle event did not settle cancellation")
end

T["child_interrupt_and_approval_target_the_execution_owner"] = function()
  local state, controller, mock = open_controller()
  local client = require("forge.client")
  local activity_fixture = dofile("nvim/lua/forge/tests/support/activity.lua")
  local approval_view = require("forge.views.harness.approval")
  local permission = command_permission()
  local child_request = {}
  client.request = function(request_specification, callback)
    local method = request_specification.method
    local params = request_specification.params or {}

    if method == "session.active.prompt.history.record" or method == "session.active.state.get" then return end
    child_request[#child_request + 1] = { method = method, params = params }
    if method == "session.active.agent.interrupt" then callback({ status = "interrupting" }) end
  end
  activity_fixture.set_busy(state, true)
  state.capability = { native_steer = true }
  state.selected_agent_run_id = "child"
  state.agent = { run = { { id = "child", definition = "explorer", state = "ready" } }, exchange = {} }
  local child_exchange = { id = "child-exchange", agent_id = "child", state = "running",
    turn = { { state = { kind = "running" }, provider = { thread_id = "child-thread", turn_id = "child-turn" } } } }
  state.timeline = { { kind = "agent_lifecycle", run = state.agent.run[1], exchange = { child_exchange }, agent = {} } }
  state.agent.summary = { child = { state = "running", target = { thread_id = "child-thread", turn_id = "child-turn" } } }
  buffer.set(state.composer_buf, { "" })
  controller.cancel_turn()
  assert(child_request[1].method == "session.active.agent.interrupt" and child_request[1].params.target == "child")
  assert(not state.cancel_requested, "settled child cancellation retained the parent cancellation flag")
  buffer.set(state.composer_buf, { "child instruction" })
  controller.steer_submit()
  assert(child_request[2].method == "session.active.agent.message.send" and child_request[2].params.target == "child")
  state.cancel_requested = false
  child_exchange.state = "complete"
  state.agent.summary.child = { state = "complete" }
  buffer.set(state.composer_buf, { "" })
  controller.cancel_turn()
  assert(child_request[#child_request].method == "session.active.agent.interrupt" and child_request[#child_request].params.target == "child",
    "completed-child interruption must remain scoped to the child")
  state.agent.run[1].task_name = "parser-review"
  state.agent.run[1].created_at_ms = os.time() * 1000
  state.agent.summary.child = { state = "running", elapsed_ms = 0, tool_label = "1/1 tools" }
  controller.open_agent_picker()
  local picker = require("forge.views.picker")
  local picker_state = require("forge.views.picker.state")
  local picker_instance = picker._state_for_test()
  assert(picker_state.selected_option(picker_instance.state,picker_instance.spec).value.run.id == "child")
  local updated_agent = vim.deepcopy(state.agent)
  updated_agent.summary.child = { state = "running", elapsed_ms = 0, tool_label = "6/7 tools" }
  mock.receive("provider_event", {kind="agent_updated",data=updated_agent},"native-controller")
  picker_instance = picker._state_for_test()
  local selected = picker_state.selected_option(picker_instance.state,picker_instance.spec)
  assert(selected.value.run.id == "child" and selected.detail:find("6/7 tools",1,true),
    "live agent events must refresh metrics without changing selection or polling state")
  picker.close(true)
  local child_permission = vim.deepcopy(permission)
  child_permission.request_id = "child-approval"
  child_permission.provider = "Fixture Alpha"
  child_permission.execution_owner = {session_id="native-controller",agent_id="child"}
  state.selected_agent_run_id = "different-child"
  mock.receive("provider_event", {kind="approval_requested",data=child_permission},"native-controller")
  wait_until(approval_view.is_open, "child approval did not open")
  picker_instance = picker._state_for_test()
  local approval_page = picker_state.page(picker_instance.state,picker_instance.spec)
  assert(approval_page.content_list[1].text == "Agent parser-review · Fixture Alpha",
    "approval must identify its requesting child")
  local interrupt_key = require("forge.shared.keymaps").view_keys_for("harness","cancel")[1]
  keymap.invoke(interrupt_key)
  assert(child_request[#child_request].params.target == "child",
    "approval interruption must ignore the selected timeline and target its owner")
  mock.receive("provider_event", {kind="approval_cancelled",data={request_id=child_permission.request_id}},"native-controller")
  state.cancel_requested = false
  local root_permission = vim.deepcopy(permission)
  root_permission.request_id = "root-approval"
  root_permission.execution_owner = {session_id="native-controller",agent_id="native-controller:agent:primary"}
  mock.receive("provider_event", {kind="approval_requested",data=root_permission},"native-controller")
  wait_until(approval_view.is_open, "root approval did not open")
  keymap.invoke(interrupt_key)
  assert(child_request[#child_request].method == "session.active.turn.cancel",
    "root approval interruption must remain root-owned while a child is selected")
  mock.receive("provider_event", {kind="approval_cancelled",data={request_id=root_permission.request_id}},"native-controller")
end

T["configuration_events_commit_subagent_tools_before_reply"] = function()
  local state, controller, mock = open_controller()
  state.subagent_tools = false
  for _, enabled in ipairs({true,false}) do
    local applied
    controller.configure({subagent_tools=enabled},function(result) applied = result end)
    local request = mock.configuration_request[#mock.configuration_request]
    assert(applied == nil and state.subagent_tools ~= enabled, "unacknowledged command changed committed tools")
    local revision = (state.snapshot_revision or 0) + 1
    local committed = { session=vim.deepcopy(state.session), runtime_epoch=state.runtime_epoch,
      snapshot_revision=revision, subagent_tools=enabled, capability=state.capability }
    mock.receive("session_configured", {snapshot=committed},"native-controller")
    assert(state.subagent_tools == enabled and applied == nil, "configuration event did not update tools independently of its waiter")
    local stale = vim.deepcopy(committed)
    stale.snapshot_revision, stale.subagent_tools = revision - 1, not enabled
    mock.receive("session_configured", {snapshot=stale},"native-controller")
    assert(state.subagent_tools == enabled, "stale configuration replaced committed tools")
    request.callback({})
    assert(applied == true, "configuration command did not notify its waiter")
  end
end

local function busy_composer()
  local state, controller, mock = open_controller()
  local activity_fixture = dofile("nvim/lua/forge/tests/support/activity.lua")
  require("forge.views.harness.workspace").release(state)
  state.presentation.close()
  state.presentation = nil
  state.composer_buf = buffer.scratch()
  state.composer_win = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_buf(state.composer_win, state.composer_buf)
  activity_fixture.set_busy(state, true)
  state.queue = { "keep queued work" }
  return state, controller, mock
end

T["queue_key_enqueues_a_follow_up_while_waiting"] = function()
  local state, controller, mock = busy_composer()
  state.active_wait, state.selected_agent_run_id = {}, "child"
  state.queue = {}
  buffer.set(state.composer_buf, { "explicit follow-up" })
  require("forge.shared.keymaps").setup_view_keymaps(state.composer_buf, "harness", controller.command_set())
  keymap.invoke("<C-q>", { mode = "i" })
  -- The queue key acts one scheduled step later, after any paste that preceded it.
  wait_until(function() return mock.submitted ~= nil end, "queue key did not act", { timeout_ms = 1000 })
  local queued = assert(mock.submitted).action.message
  eq({ queued.text, queued.intent }, { "explicit follow-up", "queue" })
  eq(state.queue, {})
  assert(buffer.line(state.composer_buf, 1) == "")
  assert(keymap.get("<C-s>", { mode = "i" }).desc == "Submit the composer")
end

T["goal_commands_bypass_queued_work"] = function()
  local state, controller, mock = busy_composer()
  for _, command in ipairs({ "pause", "clear" }) do
    buffer.set(state.composer_buf, { "/goal " .. command })
    controller.submit()
    assert(mock.goal_request[#mock.goal_request] and mock.goal_request[#mock.goal_request].method == "session.active.goal." .. command,
      "goal control was queued behind active work")
    assert(#state.queue == 1 and state.queue[1] == "keep queued work")
    assert(require("forge.views.harness.activity").busy(state), "goal control cleared the running turn state")
    mock.goal_request[#mock.goal_request].callback({ state = "accepted" })
    assert(require("forge.views.harness.activity").busy(state), "goal acknowledgement cleared the running turn state")
  end
end

T["agents_command_routes_without_queueing_a_prompt"] = function()
  local state, controller = busy_composer()
  local profiles = require("forge.views.harness.subagent_profiles")
  local routed = {}
  profiles.open = function(selected_state, _, profile) assert(selected_state == state) routed = { "edit", profile } end
  controller.spawn_agent = function(profile, text, access) routed = { "spawn", profile, text, access } end
  controller.open_spawn_picker = function(profile, access) routed = { "spawn_picker", profile, access } end
  controller.open_agent_picker = function() routed = { "agents" } end
  controller.select_agent = function(name) routed = { "select", name } end
  controller.configure = function(params)
    assert(vim.deep_equal(params, { subagent_tools = params.subagent_tools }))
    routed = { "tools", params.subagent_tools }
  end
  state.selected_agent_run_id = "child"
  for _, command in ipairs({
    { "/agents on", { "tools", true } },
    { "/agents off", { "tools", false } },
    { "/agents edit", { "edit" } },
    { "/agents edit reviewer", { "edit", "reviewer" } },
    { "/agents spawn reviewer Inspect parser", { "spawn", "reviewer", "Inspect parser" } },
    { "/agents spawn --read worker Inspect parser", { "spawn", "worker", "Inspect parser", "read" } },
    { "/agents spawn --write worker", { "spawn_picker", "worker", "write" } },
    { "/agents spawn reviewer", { "spawn_picker", "reviewer" } },
    { "/agents spawn", { "spawn_picker" } },
    { "/agents", { "agents" } },
    { "/agents main", { "select", "main" } },
  }) do
    buffer.set(state.composer_buf, { command[1] })
    controller.submit()
    assert(vim.deep_equal(routed, command[2]), "incorrect route for " .. command[1])
    assert(buffer.line(state.composer_buf, 1) == "")
    assert(#state.queue == 1 and state.queue[1] == "keep queued work", "agent command was queued as a prompt")
  end
  for _, text in ipairs({ "/agent edit", "/agent edit reviewer" }) do
    routed = {}
    buffer.set(state.composer_buf, { text })
    controller.submit()
    assert(vim.tbl_isempty(routed), "singular agent command must not route")
    assert(buffer.line(state.composer_buf, 1) == text)
    assert(#state.queue == 1 and state.queue[1] == "keep queued work", "singular agent command was queued")
  end
end
T["ask_about_timeline_selection"] = function()
  local child = MiniTest.new_child_neovim()
  child.start({ "-u", "NONE", "-i", "NONE", "--noplugin" })
  MiniTest.finally(function() pcall(child.stop) end)
  local transcript, composer = unpack(child.lua([[
    vim.opt.rtp:prepend(...)
    require("forge.infra.config").setup({})
    local state = require("forge.session").harness
    state.transcript_buf, state.transcript_win, state.composer_buf, state.composer_win, state.timeline_tab =
      require("forge.views.harness.layout").open("ask-selection")
    require("forge.views.harness.controller").attach_transcript(state.transcript_buf)
    vim.bo[state.transcript_buf].modifiable = true
    vim.api.nvim_buf_set_lines(state.transcript_buf, 0, -1, true, { "prefix café", "", "last suffix" })
    vim.bo[state.transcript_buf].modifiable = false
    vim.api.nvim_buf_set_lines(state.composer_buf, 0, -1, true, { "Existing draft" })
    vim.api.nvim_set_current_win(state.transcript_win)
    vim.fn.setreg('"', "keep register")
    return { state.transcript_win, state.composer_win }
  ]], { vim.fs.normalize(vim.fn.fnamemodify("nvim", ":p")) }))

  -- Select backwards, ending partway through each nonempty line.
  child.api.nvim_win_set_cursor(transcript, { 3, 3 })
  child.type_keys("v")
  child.api.nvim_win_set_cursor(transcript, { 1, 7 })
  child.type_keys("A")
  eq(child.api.nvim_get_current_win(), composer)
  eq(child.api.nvim_get_mode().mode, "i")
  eq(child.api.nvim_win_get_cursor(composer), { 7, 0 })
  child.type_keys("Why?")
  eq(child.api.nvim_buf_get_lines(0, 0, -1, true),
    { "Existing draft", "", "> café", ">", "> last", "", "Why?" })
  eq(child.fn.getreg('"'), "keep register")

  child.type_keys("<Esc>")
  child.api.nvim_buf_set_lines(0, 0, -1, true, { "" })
  child.api.nvim_set_current_win(transcript)
  child.api.nvim_win_set_cursor(transcript, { 3, 0 })
  child.type_keys("<C-v>2lA")
  eq(child.api.nvim_buf_get_lines(0, 0, -1, true), { "> las", "", "" })
  child.type_keys("<Esc>")
  child.api.nvim_set_current_win(transcript)
  child.type_keys("VA")
  eq(child.api.nvim_buf_get_lines(0, 0, -1, true), { "> las", "", "> last suffix", "", "" })
end

-- requires-forge-host
T["transcript_guide_continues_to_compaction"] = function()
  local workspace = temp.directory("compaction-guide")
  host.start({ config = true })
  vim.fn.chdir(workspace)
  require("forge").setup({ harness = { provider = "mock" } })
  require("forge.views.harness").open()
  local state = require("forge.session").harness
  MiniTest.finally(function()
    pcall(require("forge.views.harness.workspace").release, state)
    if state.presentation then pcall(state.presentation.close) end
  end)
  wait_until(function()
    return state.ready and state.session and state.presentation and state.presentation.ready and state.input
  end, "Harness did not start")
  local configured, failure
  require("forge.client").request({ session_id = state.session.id, method = "session.active.provider.mock_response",
    params = { operation = "script", script = { steps = {
      { kind = "message", content = "response", text = "First paragraph.\n\nLast paragraph." },
    }, terminal = "completed" } },
  }, function(_, diagnostic) configured, failure = true, diagnostic end)
  wait_until(function() return configured end, "Mock response did not configure")
  eq(failure, nil)
  local controller = require("forge.views.harness.controller")
  buffer.set(state.composer_buf, { "Write two paragraphs." })
  controller.submit()
  wait_until(function()
    return state.status.kind == "idle" and buffer.find_row(state.transcript_buf, "Last paragraph.")
  end, "Final response did not settle")
  local function guide(text)
    local row = assert(buffer.find_row(state.transcript_buf, text))
    return vim.trim(vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].statuscolumn, {
      winid = state.transcript_win, use_statuscol_lnum = row,
    }).str)
  end
  eq(guide("Last paragraph."), "╰")
  controller.compact()
  wait_until(function() return buffer.find_row(state.transcript_buf, "Context compacted") end,
    "Compaction did not reach the transcript")
  eq(buffer.find_row(state.transcript_buf, "Context compacted") > buffer.find_row(state.transcript_buf, "Last paragraph."), true)
  eq(guide("Last paragraph."), "│")
end

T["transcript_screen_rows_stay_stable_through_content_and_status_shrinkage"] = function()
  local child = MiniTest.new_child_neovim()
  child.start({ "-u", "NONE", "-i", "NONE", "--noplugin" })
  MiniTest.finally(function() pcall(child.stop) end)
  child.api.nvim_ui_attach(100, 30, { rgb = true })
  child.lua([[
    vim.opt.rtp:prepend(...)
    local layout = require("forge.views.harness.layout")
    local buffer = require("forge.buffer")
    local transcript, window, _, composer = layout.open("stable-screen")
    local document = buffer.open("stable-screen", { buffer = transcript, generated = true,
      expected_changedtick = vim.api.nvim_buf_get_changedtick(transcript),
      preserve_view = true, preserve_topline = true })
    local status = require("forge.views.harness.status_view").new({
      transcript = document, transcript_window = window, composer_window = composer,
      alive = function() return true end, notice = error, recover = function() end,
    })
    function _G.screen_status(rows)
      status.snapshot = { block = #rows > 0 and { { text = rows, metadata = {} } } or {} }
      status:render()
      vim.cmd("redraw!")
    end
    function _G.screen_content(count)
      local body = {}
      for index = 1, count do body[index] = "Progress " .. index end
      assert(buffer.apply_snapshot(document, { document = document.document, revision = (document.revision or 0) + 1,
        block = {
          { id = "history", text = vim.tbl_map(tostring, vim.fn.range(1, 40)), metadata = { target = {}, decoration = {}, editable_region = {} } },
          { id = "prompt", text = { "Keep this prompt still" }, metadata = { target = {}, decoration = {}, editable_region = {} } },
          { id = "progress", text = body, metadata = { target = {}, decoration = {}, editable_region = {} } },
          { id = "response", text = { "Response" }, metadata = { target = {}, decoration = {}, editable_region = {} } },
        } }).kind == "Applied")
      layout.follow_tail(transcript, window)
      vim.cmd("redraw!")
    end
    function _G.screen_position()
      return { prompt = vim.fn.screenpos(window, 41, 1).row, top = vim.fn.line("w0", window),
        focused = vim.api.nvim_get_current_win() == composer }
    end
    screen_status({ "Working", "First check", "Second check", "Third check" })
    screen_content(10)
  ]], { vim.fn.getcwd() .. "/nvim" })
  local before = child.lua_get("screen_position()")
  assert(before.prompt > 0, "the prompt must be visible before folding")
  child.lua("screen_content(1)")
  eq(child.lua_get("screen_position()"), before)
  for _, rows in ipairs({ { "Working" }, {}, { "Working", "Question" }, {}, { "Questions", "Choose a model" } }) do
    child.lua("screen_status(...)", { rows })
    eq(child.lua_get("screen_position()"), before)
  end
  child.lua("screen_content(40)")
  local grown = child.lua_get("screen_position()")
  assert(grown.top > before.top, "new content must scroll into view")
  eq(grown.focused, true)
end

T["transcript_message_guides"] = function()
  local child = MiniTest.new_child_neovim()
  child.start({ "-u", "NONE", "-i", "NONE", "--noplugin" })
  MiniTest.finally(function() pcall(child.stop) end)
  child.api.nvim_ui_attach(36, 28, { rgb = true })
  child.lua([[vim.api.nvim__inspect_cell(1, 0, 0)]])
  local observed = child.lua([[
    vim.opt.rtp:prepend(...)
    vim.o.laststatus, vim.o.showtabline = 0, 0
    require("forge.infra.highlights").setup()
    local replica = require("forge.buffer")
    local transcript = replica.open("message-guides", { filetype = "ForgeHarness", source_projected = true })
    local window = vim.api.nvim_get_current_win()
    vim.api.nvim_win_set_buf(window, transcript.buffer)
    local function block(id, rows, marker, capture, indent, preview)
      return { id = id, text = rows, metadata = {
        target = {}, decoration = {}, editable_region = {},
        layout = { indent = indent or 2, marker = { text = marker, capture = capture } },
        node = preview and {
          id = id, kind = "message", lifecycle = "settled", display = "preview", default_display = "preview",
          generation = 1, content_revision = 1, loaded_rows = #rows, loaded_bytes = #table.concat(rows, "\n"),
          order = 0, more = true,
        } or nil,
      } }
    end
    local function section(id, heading, body, capture, kind)
      local parent = block(id, { heading }, "▸", capture)
      local child = block(id .. "-body", { body }, "▸", "Normal", 4)
      parent.metadata.node = {
        id = id, kind = kind, lifecycle = "settled", display = "full", default_display = "full",
        generation = 1, content_revision = 1, loaded_rows = 1, loaded_bytes = #heading, order = 0, more = false,
      }
      parent.metadata.fold = {
        { id = id, start = { row = 0, column = 0 },
          ["end"] = { block = child.id, position = { row = 1, column = 0 } }, closed = false },
      }
      child.metadata.content_node = id
      return { parent, child }
    end
    local blocks = {
      block("expanded:prompt", { "First prompt", "", "End of prompt" }, "●", "ForgeHarnessPrompt"),
      block("steer", { "Short prompt" }, "●", "ForgeHarnessPrompt"),
      block("response", { "First response", "This last line wraps onto a second screen row." }, "▸", "ForgeHarnessResponse"),
      block("nested", { "Nested response", "No top-level gutter" }, "●", "ForgeHarnessResponse", 4),
      block("prompt-preview", { "Prompt preview", "", "End of visible prompt" }, "▸", "ForgeHarnessPrompt", 2, true),
      block("response-preview", { "Response preview", "This last line wraps onto a second screen row." },
        "▸", "ForgeHarnessResponse", 2, true),
    }
    for index = 1, 4 do blocks[index].metadata.transcript_exchange = "expanded" end
    for index = 5, 6 do blocks[index].metadata.transcript_exchange = "preview" end
    local thought = section("thought", "Thinking", "Tools", "ForgeHarnessThinking", "exchange")
    thought[1].metadata.node.lifecycle = "live"
    for _, part in ipairs(thought) do part.metadata.transcript_exchange = "live" end
    vim.list_extend(blocks, thought)
    vim.list_extend(blocks, section("edits", "Edits", "Modified file", "Normal", "group"))
    vim.list_extend(blocks, section("checks", "Checks", "Tests", "Normal", "group"))
    for index = 9, 12 do blocks[index].metadata.transcript_exchange = "checked" end
    blocks[#blocks + 1] = {
      id = "separator", text = { " " }, metadata = { target = {}, decoration = {}, editable_region = {} },
    }
    assert(replica.apply_snapshot(transcript, { document = transcript.document, revision = 0, block = blocks }).kind == "Applied")
    local settings = require("forge.views.harness.layout")
    require("forge.input").open(transcript, window, {
      columns = { signcolumn = "yes:1" }, fold_markers = true,
      wrapping = settings.transcript_wrapping,
    })
    vim.cmd("redraw!")
    local first = vim.fn.screenpos(window, 1, 1).row
    local visible_rows = vim.api.nvim_buf_line_count(transcript.buffer)
    local last = vim.api.nvim_buf_get_lines(transcript.buffer, visible_rows - 1, visible_rows, false)[1]
    local finish = vim.fn.screenpos(window, visible_rows, #last).row
    local guide, styles = {}, {}
    for row = first, finish do
      local cell = vim.api.nvim__inspect_cell(1, row - 1, 0)
      guide[#guide + 1] = cell[1]
      styles[#guide] = cell[2]
    end
    local edge_column = vim.api.nvim_win_get_width(window) - 1
    local steering = vim.api.nvim__inspect_cell(1, first + 2, edge_column)
    for row = first, first + 2 do
      local edge = vim.api.nvim__inspect_cell(1, row - 1, edge_column)
      assert(edge[2].background == steering[2].background, "opening prompt must use the transcript background")
    end
    local state = { session = { id = "message-guides" }, transcript_buf = transcript.buffer }
    local snapshot = require("forge.views.harness.snapshot")
    local function set_guides(enabled)
      assert(snapshot.apply(state, { session = state.session, show_transcript_guides = enabled }))
      vim.cmd("redraw!")
    end
    local tools = vim.fn.screenpos(window, 15, 1).row - 1
    set_guides(false)
    local hidden = vim.api.nvim__inspect_cell(1, tools, 0)[1]
    local heading = vim.api.nvim__inspect_cell(1, tools - 1, 0)[1]
    set_guides(true)
    local restored = vim.api.nvim__inspect_cell(1, tools, 0)[1]
    thought[2].text = { "Tools", "New tool output" }
    thought[1].metadata.fold[1]["end"].position.row = 2
    local update = replica.apply_snapshot(transcript, { document = transcript.document, revision = 1, block = blocks })
    assert(update.kind == "Applied", vim.inspect(update))
    vim.cmd("redraw!")
    local continued = vim.api.nvim__inspect_cell(1, tools, 0)[1]
    local new_end = vim.api.nvim__inspect_cell(1, tools + 1, 0)[1]
    local folded_checks = block("folded-checks", { "Checks (collapsed)" }, "▸", "Normal")
    folded_checks.metadata.transcript_exchange = "live"
    folded_checks.metadata.node = {
      id = "folded-checks", kind = "group", lifecycle = "settled", display = "heading", default_display = "heading",
      generation = 1, content_revision = 1, loaded_rows = 1, loaded_bytes = 18, order = 0, more = false,
    }
    table.insert(blocks, 9, folded_checks)
    local folded = replica.apply_snapshot(transcript, { document = transcript.document, revision = 2, block = blocks })
    assert(folded.kind == "Applied", vim.inspect(folded))
    vim.cmd("redraw!")
    local before_heading = vim.api.nvim__inspect_cell(1, tools + 1, 0)[1]
    local last_marker = vim.api.nvim__inspect_cell(1, tools + 2, 0)[1]
    return {
      guide = guide, styles = styles,
      toggled = { hidden, heading, restored, continued, new_end, before_heading, last_marker },
      prompt_color = vim.api.nvim_get_hl(0, { name = "ForgeHarnessPrompt", link = false }).fg,
      response_guide_color = vim.api.nvim_get_hl(0, { name = "ForgeHarnessMessageGuide", link = false }).fg,
      rows = vim.api.nvim_buf_get_lines(transcript.buffer, 0, -1, false),
    }
  ]], { vim.fs.normalize(vim.fn.fnamemodify("nvim", ":p")) })
  eq(observed.guide, { "●", "│", "│", "●", "▾", "│", "╰", " ", " ",
    "▸", "│", "│", "▸", "│", "╰", "▾", "╰", "▾", "│", "▾", "╰", " " })
  eq(observed.toggled, { " ", "▾", "╰", "│", "╰", "│", "▸" })
  for _, row in ipairs({ 1, 2, 3, 10, 11, 12 }) do
    eq(observed.styles[row].foreground, observed.prompt_color, { fail_reason = "prompt gutter row " .. row })
  end
  for _, row in ipairs({ 6, 7, 14, 15, 17, 19, 21 }) do
    eq(observed.styles[row].foreground, observed.response_guide_color, { fail_reason = "neutral gutter row " .. row })
  end
  eq(observed.rows, { "First prompt", "", "End of prompt", "Short prompt",
    "First response", "This last line wraps onto a second screen row.", "Nested response", "No top-level gutter",
    "Prompt preview", "", "End of visible prompt", "Response preview", "This last line wraps onto a second screen row.",
    "Thinking", "Tools", "New tool output", "Checks (collapsed)", "Edits", "Modified file", "Checks", "Tests", " " })
end

local function gutter_editor()
  local runtime = vim.fs.normalize(vim.fn.fnamemodify("nvim", ":p"))
  local child = MiniTest.new_child_neovim()
  child.start({ "-u", "NONE", "-i", "NONE", "--noplugin" })
  MiniTest.finally(function() pcall(child.stop) end)
  local run = child.lua
  child.api.nvim_ui_attach(72, 28, { rgb = true })
  run([[vim.api.nvim__inspect_cell(1, 0, 0)]])
  run([[
    local runtime = ...
    vim.opt.rtp:prepend(runtime)
    _G.keymap = dofile("nvim/lua/forge/tests/support/keymap.lua")
    _G.wait_until = dofile("nvim/lua/forge/tests/support/wait.lua")
    vim.o.laststatus, vim.o.showtabline, vim.o.showmode, vim.o.ruler = 0, 0, false, false
    vim.api.nvim_set_hl(0, "Normal", { fg = 0xffffff, bg = 0x000000 })
    vim.api.nvim_set_hl(0, "Visual", { bg = 0x123456 })
    vim.api.nvim_set_hl(0, "DiffAdd", { fg = 0x00ff00, bg = 0x002800 })
    vim.api.nvim_set_hl(0, "DiffDelete", { fg = 0xff0000, bg = 0x280000 })
    vim.g.clipboard = { name = "Harness fixture", copy = {
      ["+"] = function(lines, kind) _G.clipboard = { lines = lines, kind = kind } end,
      ["*"] = function() end,
    }, paste = { ["+"] = function() return { {}, "V" } end, ["*"] = function() return { {}, "V" } end } }
  ]], { runtime })
  return run
end

local function gutter_transcript()
  local run = gutter_editor()
  run([[
    local config = require("forge.infra.config")
    config.setup({})
    local client = require("forge.client")
    client.host_is_accepting = function() return true end
    client.host_get_generation = function() return 1 end
    client.session_events_subscribe = function() return function() end end
    _G.open_response = nil
    client.request = function(request_specification, callback)
      local method = request_specification.method
      local params = request_specification.params or {}

      callback = dofile("nvim/lua/forge/tests/support/presentation_status.lua")(params, callback)
      if method == "session.active.document" and params.operation == "open" then
        open_response = { document = params.document, callback = callback }
      elseif method == "session.active.document" and params.operation == "background_terminals" then
        callback({ supported = false })
      elseif method == "session.active.health.get" then callback({ responsive = true })
      elseif method == "session.active.input.get" then
        callback({ revision = 0, messages = {}, suspended = false, execution_busy = false })
      else callback({ patch = {} }) end
    end
    _G.state = require("forge.session").harness
    state.session = { id = "gutter-selection", provider = "mock", model = "mock", approval_mode = "ask" }
    state.transcript_buf, state.transcript_win, state.composer_buf, state.composer_win, state.timeline_tab =
      require("forge.views.harness.layout").open("gutter-selection")
    _G.controller = require("forge.views.harness.controller")
    controller.attach()
    vim.api.nvim_set_current_win(state.transcript_win)
    _G.presentation = require("forge.views.harness.presentation").open({
      session_id = state.session.id, transcript_buffer = state.transcript_buf,
      transcript_window = state.transcript_win, composer_buffer = state.composer_buf,
      is_alive = function() return true end, notice = function(message) error(message) end,
    }, function(owner, message) assert(owner, message) end)
    state.presentation = presentation
    _G.source = {
      "Modified src/presentation.rs +14 -7", "@@ -6,2 +6,3 @@",
      "use bevy::prelude::*;", "use bevy::text::FontSize;",
      "use bevy::transform::TransformSystems;", "",
      "    a long source line that wraps across the narrow transcript window and continues onto another screen row",
    }
    local metadata = { target = {}, editable_region = {}, decoration = {}, gutter = {}, layout = { indent = 4 } }
    for row = 2, 6 do
      local capture = row == 3 and "DiffDelete" or row == 4 and "DiffAdd" or "LineNr"
      local sign = row == 3 and "-" or row == 4 and "+" or " "
      metadata.gutter[#metadata.gutter + 1] = { position = { row = row, column = 0 }, priority = 100,
        chunk = { { text = "  6", capture = capture }, { text = "  ", capture = capture },
          { text = "7 " .. sign .. " ", capture = capture } } }
    end
    open_response.callback({ transcript = { document = open_response.document, revision = 0,
      block = { { id = "diff", text = source, metadata = metadata } } } })
    assert(presentation.ready)
    _G.prior_copy_count = 0
    vim.keymap.set("x", "<Space>l", function() prior_copy_count = prior_copy_count + 1 end,
      { buffer = state.transcript_buf })
    _G.move = function(row)
      vim.api.nvim_win_set_cursor(state.transcript_win, { row, 0 })
      vim.api.nvim_exec_autocmds("CursorMoved", { buffer = state.transcript_buf })
    end
    _G.escape = function()
      keymap.feed("<Esc>", "nx")
      vim.api.nvim_exec_autocmds("ModeChanged", {})
    end
    _G.start = function(row)
      move(row)
      keymap.invoke("W")
      assert(vim.api.nvim_get_mode().mode == "V")
    end
    vim.wo[state.transcript_win].winbar = ""
  ]])
  return run
end

T["gutter_selection"] = function()
  local run = gutter_transcript()
  run([[
    move(3)
    assert(vim.fn.getcurpos()[4] == 0, "ordinary timeline cursor gained a gutter offset")
    start(4)
    move(6)
    assert(presentation.transcript.gutter_selection.first == 4 and presentation.transcript.gutter_selection.last == 6)
    move(3)
    assert(presentation.transcript.gutter_selection.first == 3 and presentation.transcript.gutter_selection.last == 4)
    escape()
    start(3)
    move(5)
  ]])
  run([[
    assert(vim.api.nvim_get_mode().mode == "V", "selection mode changed between RPC calls: " .. vim.inspect(vim.api.nvim_get_mode()))
    vim.cmd("redraw!")
    local selection = presentation.transcript.gutter_selection
    for row = selection.first, selection.last do
      local position = vim.fn.screenpos(state.transcript_win, row, 1)
      local cursor_column = position.col + require("forge.gutter").bounds(presentation.transcript, row).width
      for column = position.col, cursor_column + #source[row] - 1 do
        if row ~= vim.fn.line(".") or column ~= cursor_column then
          assert(vim.api.nvim__inspect_cell(1, position.row - 1, column - 1)[2].background == 0x123456,
            "selected text or gutter cell lost Visual at " .. row .. ":" .. column)
        end
      end
    end
    escape()
    assert(presentation.transcript.gutter_selection == nil)
    keymap.invoke("<Space>l", { mode = "x" })
    assert(prior_copy_count == 1)
  ]])
end

T["gutter_copy_and_ask_include_the_displayed_prefix"] = function()
  local run = gutter_transcript()
  run([[
    start(3)
    move(6)
    local selected_column = {}
    for row = 3, 6 do
      selected_column[row] = vim.api.nvim_eval_statusline(vim.wo.statuscolumn, {
        winid = state.transcript_win, use_statuscol_lnum = row,
      }).str
    end
    keymap.invoke("<Space>l", { mode = "x" })
    assert(clipboard.kind == "V")
    for index = 1, 4 do
      local layout = require("forge.gutter").bounds(presentation.transcript, index + 2)
      local prefix = {}
      for _, insertion in ipairs(layout.insertion) do
        for _, chunk in ipairs(insertion.chunk) do prefix[#prefix + 1] = chunk.text end
      end
      local column = selected_column[index + 2]
      assert(clipboard.lines[index] == column .. table.concat(prefix) .. source[index + 2],
        "copied gutter differs from display: " .. vim.inspect({
          actual = clipboard.lines[index], expected = column .. table.concat(prefix) .. source[index + 2],
        }))
    end
    assert(presentation.transcript.gutter_selection == nil and vim.api.nvim_get_mode().mode == "n")
    assert(vim.deep_equal(vim.api.nvim_buf_get_lines(state.transcript_buf, 0, -1, true), source))
    start(3)
    move(6)
    keymap.invoke("A", { mode = "x" })
    assert(vim.api.nvim_get_current_win() == state.composer_win and presentation.transcript.gutter_selection == nil)
    local quoted = {}
    for index = 1, 4 do quoted[index] = "> " .. clipboard.lines[index] end
    local draft = vim.api.nvim_buf_get_lines(state.composer_buf, 0, -1, true)
    vim.list_extend(quoted, { "", "" })
    assert(vim.deep_equal(draft, quoted), vim.inspect({ draft = draft, expected = quoted }))
    assert(vim.fn.maparg("A", "x", false, true).buffer ~= 1, "composer binds timeline ask")
  ]])
end

T["gutter_selection_highlights_empty_rows_and_wrapped_continuations"] = function()
  local run = gutter_transcript()
  run([[
    start(6)
    vim.cmd("redraw!")
    local position = vim.fn.screenpos(state.transcript_win, 6, 1)
    assert(vim.api.nvim__inspect_cell(1, position.row - 1, position.col - 1)[2].background == 0x123456,
      "empty row gutter lost Visual")
    escape()
    start(7)
    vim.cmd("redraw!")
    position = vim.fn.screenpos(state.transcript_win, 7, 1)
    assert(vim.api.nvim__inspect_cell(1, position.row, position.col + 11)[2].background == 0x123456,
      "wrapped continuation lost Visual")
    escape()
  ]])
end

T["gutter_selection_is_local_to_the_transcript_window"] = function()
  local run = gutter_transcript()
  run([[
    vim.cmd("vsplit")
    _G.other_window = vim.api.nvim_get_current_win()
    vim.api.nvim_set_current_win(state.transcript_win)
    start(4)
    vim.cmd("redraw!")
    local other = vim.fn.screenpos(other_window, 4, 1)
    assert(vim.api.nvim__inspect_cell(1, other.row - 1, other.col - 1)[2].background ~= 0x123456,
      "selection leaked into another split")
    escape()
    vim.api.nvim_win_close(other_window, true)
    start(4)
    vim.api.nvim_set_current_win(state.composer_win)
    assert(presentation.transcript.gutter_selection == nil, "buffer leave retained selection")
    assert(vim.fn.maparg("W", "n", false, true).buffer ~= 1, "composer binds gutter selection")
    escape()
  ]])
end

T["gutter_key_can_be_remapped_or_disabled"] = function()
  local run = gutter_transcript()
  run([[
    keymap.invoke("?")
    local help = table.concat(vim.api.nvim_buf_get_lines(0, 0, -1, true), "\n")
    assert(help:find("W", 1, true) and help:find("including the diff gutter", 1, true), "help omitted W: " .. help)
    keymap.invoke("q")
    local config = require("forge.infra.config")
    config.setup({ keymaps = { harness = { visual_line_with_gutter = "gW" } } })
    vim.keymap.del("n", "W", { buffer = state.transcript_buf })
    controller.attach_transcript(state.transcript_buf)
    assert(keymap.get("gW").buffer == 1)
    config.setup({ keymaps = { harness = { visual_line_with_gutter = false } } })
    vim.keymap.del("n", "gW", { buffer = state.transcript_buf })
    controller.attach_transcript(state.transcript_buf)
    assert(vim.fn.maparg("gW", "n", false, true).buffer ~= 1 and vim.fn.maparg("W", "n", false, true).buffer ~= 1)
  ]])
end

T["gutter_selection_restores_mappings_on_close_and_failed_startup"] = function()
  local run = gutter_transcript()
  run([[
    start(4)
    presentation.close({ preserve_buffer = true })
    assert(presentation.selection.closed and presentation.transcript.gutter_selection == nil)
    keymap.invoke("<Space>l", { mode = "x" })
    assert(prior_copy_count == 1, "close did not restore prior clipboard mapping")
    escape()
    local rejected = false
    local pending = require("forge.views.harness.presentation").open({
      session_id = state.session.id, transcript_buffer = state.transcript_buf,
      transcript_window = state.transcript_win, composer_buffer = state.composer_buf,
      is_alive = function() return true end, notice = function(message) error(message) end,
    }, function(owner, message) rejected = owner == nil and message == "fixture rejection" end)
    state.presentation = pending
    keymap.invoke("W")
    assert(vim.api.nvim_get_mode().mode == "n", "pending presentation admitted selection")
    open_response.callback(nil, "fixture rejection", { code = "invalid_state" })
    assert(rejected and pending.selection.closed, "rejected startup retained selection owner")
    assert(vim.fn.exists("#ForgeGutterSelection" .. state.transcript_buf) == 0,
      "rejected startup retained selection callbacks")
    wait_until(function() return pending.closed end, "rejected presentation did not close")
  ]])
end

T["prompt_selection_aligns_and_copies_the_displayed_markers"] = function()
  local run = gutter_editor()
  run([[
    local replica = require("forge.buffer")
    local input = require("forge.input")
    for _, indent in ipairs({ 2, 4, 6 }) do
      vim.cmd("tabnew")
      local prompt_window = vim.api.nvim_get_current_win()
      local prompt = replica.open("prompt-alignment-" .. indent)
      vim.api.nvim_set_current_win(prompt_window)
      vim.api.nvim_win_set_buf(prompt_window, prompt.buffer)
      assert(replica.apply_snapshot(prompt, { document = prompt.document, revision = 0, block = {
        { id = "prompt", text = { "● first prompt line", "second prompt line", "third prompt line" },
          metadata = { target = {}, decoration = {}, editable_region = {},
            layout = { indent = indent, marker = { text = "●", capture = "Normal" } },
            conceal = { { range = { start = { row = 0, column = 0 },
              ["end"] = { row = 0, column = #"● " } }, replacement = "", line = false, priority = 100 } },
          } },
        { id = "activity", text = { "▸ Thinking" },
          metadata = { target = {}, decoration = {}, editable_region = {},
            layout = { indent = indent, marker = { text = "▸", capture = "Normal" } },
            conceal = { { range = { start = { row = 0, column = 0 },
              ["end"] = { row = 0, column = #"▸ " } }, replacement = "", line = false, priority = 100 } },
          } },
        { id = "status", text = { "Idle" }, metadata = {
          target = {}, decoration = {}, editable_region = {}, status = { row = 0, animated = false },
        } },
      } }).kind == "Applied")
      vim.api.nvim_buf_set_extmark(prompt.buffer, vim.api.nvim_create_namespace("GutterSelectionStatusMarker"), 4, 0, {
        sign_text = "◇", sign_hl_group = "Normal",
      })
      local view = input.open(prompt, prompt_window, { margin = 0,
        columns = { signcolumn = "yes:1", statuscolumn = "%s" },
        fold_markers = true,
        conceal = { level = 3, cursor = "nvic" },
      })
      vim.cmd("normal! ggzt")
      vim.cmd("redraw!")
      local first = vim.fn.screenpos(prompt_window, 1, 1)
      local text_column = vim.api.nvim_win_get_position(prompt_window)[2] + indent
      assert(vim.api.nvim__inspect_cell(1, first.row - 1, text_column)[1] == "f",
        "prompt text does not follow its displayed marker at indent " .. indent)
      for row = 2, 3 do
        local continuation = vim.fn.screenpos(prompt_window, row, 1)
        local expected = row == 2 and "s" or "t"
        assert(vim.api.nvim__inspect_cell(1, continuation.row - 1, text_column)[1] == expected,
          "prompt continuation does not align with first-line text at indent " .. indent)
      end
      local selection = require("forge.document_commands").attach_selection(prompt, { normalize = false })
      vim.api.nvim_win_set_cursor(prompt_window, { 1, 0 })
      selection.start()
      vim.api.nvim_win_set_cursor(prompt_window, { 5, 0 })
      vim.api.nvim_exec_autocmds("CursorMoved", { buffer = prompt.buffer })
      vim.cmd("redraw!")
      for row = 1, 5 do
        local position = vim.fn.screenpos(prompt_window, row, 1)
        local left = vim.api.nvim_win_get_position(prompt_window)[2]
        for column = left, left + indent - 1 do
          assert(vim.api.nvim__inspect_cell(1, position.row - 1, column)[2].background == 0x123456,
            "timeline gutter lost Visual at indent " .. indent .. " row " .. row .. " column " .. column)
        end
        local right = left + vim.api.nvim_win_get_width(prompt_window) - 1
        assert(vim.api.nvim__inspect_cell(1, position.row - 1, right)[2].background == 0x123456,
          "whole-line selection stopped before the right edge")
      end
      keymap.invoke("<Space>l", { mode = "x" })
      local marker_indent = string.rep(" ", math.max(0, indent - 2))
      assert(clipboard.lines[1] == marker_indent .. "● first prompt line",
        "copied prompt lost its displayed marker: " .. vim.inspect(clipboard.lines))
      assert(clipboard.lines[2] == string.rep(" ", indent) .. "second prompt line",
        "copied continuation lost its indentation")
      assert(clipboard.lines[4] == marker_indent .. "▾ Thinking",
        "copied activity did not use its displayed expansion marker: " .. vim.inspect(clipboard.lines))
      assert(clipboard.lines[5] == "◇ Idle", "copy lost the displayed status sign: " .. vim.inspect(clipboard.lines))
      selection.close()
      input.close(view)
      replica.close(prompt)
    end
  ]])
end
T["input_timeout"] = function()
  vim.o.columns = 130
  require("forge").setup({ harness = { provider = "mock" } })
  local picker = require("forge.views.picker")
  local approval = require("forge.views.harness.approval")
  local host = { window_list = { vim.api.nvim_get_current_win() }, control_win = vim.api.nvim_get_current_win(), closed = function() end }
  -- The picker measures elapsed countdown time with `vim.uv.hrtime` and redraws from a libuv
  -- timer. The fixture advances that clock by hand and captures the tick instead of waiting
  -- for a real second to pass.
  local original_hrtime, original_new_timer = vim.uv.hrtime, vim.uv.new_timer
  local elapsed_ns = 0
  local countdown_tick ---@type fun()?
  stub(vim.uv, "hrtime", function() return original_hrtime() + elapsed_ns end)
  stub(vim.uv, "new_timer", function()
    local timer = assert(original_new_timer())
    return {
      start = function(_, _, _, callback) countdown_tick = callback return 0 end,
      stop = function() return timer:stop() end,
      close = function() return timer:close() end,
      is_closing = function() return timer:is_closing() end,
    }
  end)
  local seconds, microseconds = vim.uv.gettimeofday()
  local deadline = seconds * 1000 + microseconds / 1000 + 62000
  approval.open({ request_id = "timeout-request", execution_kind = "managed", deadline = { expires_at_ms = deadline }, targets = {
    { target_id = "item", title = "Read", detail = "Inspect source", commands = {}, choices = { { choice_id = "deny_once", label = "Deny once" } } },
  } },vim.tbl_extend("force", host, { resolve = function() error("UI must not resolve the deadline") end }))
  vim.uv.new_timer = original_new_timer
  local instance = picker._state_for_test()
  local before = vim.api.nvim_buf_get_changedtick(instance.buf)
  local cursor = vim.api.nvim_win_get_cursor(instance.win)
  local function title()
    local chunks = vim.api.nvim_win_get_config(instance.win).title
    local text = {}
    for _, chunk in ipairs(chunks) do text[#text + 1] = chunk[1] end
    return table.concat(text)
  end
  assert(title():find("01:02", 1, true), title())
  assert(countdown_tick, "picker did not start its countdown timer")
  elapsed_ns = 1000 * 1000000
  countdown_tick()
  -- The tick is schedule-wrapped, so the wait only drains the scheduled redraw.
  wait_until(function() return title():find("01:01", 1, true) ~= nil end, "countdown did not redraw to 01:01", { context = title })
  vim.uv.hrtime = original_hrtime
  assert(vim.api.nvim_buf_get_changedtick(instance.buf) == before, "countdown rewrote the body")
  assert(vim.deep_equal(vim.api.nvim_win_get_cursor(instance.win), cursor), "countdown moved cursor")
  local timer = instance.timer
  picker.close(false)
  assert(timer:is_closing(), "picker timer leaked")
end

local function timeout_editor(id)
  vim.o.columns = 130
  require("forge").setup({ harness = { provider = "mock" } })
  local picker = require("forge.views.picker")
  local settings = require("forge.views.harness.settings")
  local controller = require("forge.views.harness.controller")
  local host = { window_list = { vim.api.nvim_get_current_win() }, control_win = vim.api.nvim_get_current_win(), closed = function() end }
  local configured = { id = "timeout-settings", provider = "mock", approval_timeout = { amount = 10, unit = "m" } }
  local state = { session = configured }
  local timeout = { configured = configured, count = 0 }
  mock_client.respond({
    ["host.trace.status"] = { level = "none" },
    ["settings.get"] = { provider_features = {} },
    ["session.active.provider.model.list"] = {},
    ["background.settings"] = function(spec, callback) callback({ revision = 0, settings = spec.params.defaults }) end,
  })
  stub(controller, "configure", function(value, completed)
    timeout.count = timeout.count + 1
    local function complete(applied)
      if applied then for key, entry in pairs(value) do configured[key] = entry end end
      completed(applied)
    end
    if timeout.defer then timeout.complete = complete else complete(true) end
  end)
  local function edit(id)
    local current = picker._state_for_test()
    for page_index, page in ipairs(current.spec.page_list) do
      for index, option in ipairs(page.option_list) do
        if option.id == id then
          assert(#option.fields == 1, "timeout uses separate amount and unit fields")
          current.state.page_index = page_index
          current.state.selected_index_by_page[page.id] = index
          picker.update(current.spec)
          keymap.invoke("<CR>", { buffer = current.buf })
          return assert(current.field_editor)
        end
      end
    end
    error("missing timeout " .. id)
  end
  MiniTest.finally(function() pcall(picker.close, false) end)
  settings.open(state, host)
  function timeout.open()
    timeout.editor = edit(id)
  end
  function timeout.press(key)
    keymap.invoke(key, { buffer = timeout.editor.buffer })
  end
  function timeout.shown() return buffer.line(timeout.editor.buffer, 1) end
  timeout.open()
  return timeout
end

T["cancel_timeout_edit_keeps_original_duration"] = function()
  local timeout = timeout_editor("approval_timeout")
  assert(timeout.shown() == "10m" and not vim.bo[timeout.editor.buffer].modifiable)
  timeout.press("<Up>")
  assert(timeout.shown() == "11m")
  timeout.press("<Down>")
  assert(timeout.shown() == "10m")
  timeout.press("<Esc>")
  assert(timeout.count == 0 and timeout.configured.approval_timeout.amount == 10, "cancel saved the draft")
end

T["approval_timeout_steps_down_to_fifteen_seconds"] = function()
  local timeout = timeout_editor("approval_timeout")
  for minute = 9, 2, -1 do
    timeout.press("<Down>")
    assert(timeout.shown() == minute .. "m")
  end
  for _, label in ipairs({ "60s", "45s", "30s", "15s", "15s" }) do
    timeout.press("<Down>")
    assert(timeout.shown() == label, "incorrect lower-bound step: " .. timeout.shown())
  end
  assert(timeout.count == 0, "stepping saved before confirmation")
  timeout.press("<CR>")
  assert(timeout.count == 1 and timeout.configured.approval_timeout.amount == 15 and timeout.configured.approval_timeout.unit == "s")
end

T["approval_timeout_steps_up_to_sixty_minutes"] = function()
  local timeout = timeout_editor("approval_timeout")
  local choices = require("forge.views.harness.duration").choices()
  assert(#choices == 63)
  for index = vim.fn.index(choices, "10m") + 2, #choices do
    timeout.press("<Up>")
    assert(timeout.shown() == choices[index], "incorrect increment at " .. choices[index])
  end
  timeout.press("<Up>")
  assert(timeout.shown() == "60m", "maximum wrapped or exceeded 60 minutes")
  timeout.press("<CR>")
  assert(timeout.count == 1 and timeout.configured.approval_timeout.amount == 60 and timeout.configured.approval_timeout.unit == "m")
end

T["pending_timeout_rejects_input_until_retry"] = function()
  local timeout = timeout_editor("approval_timeout")
  timeout.press("<Down>")
  timeout.press("<CR>")
  assert(timeout.count == 1 and timeout.configured.approval_timeout.amount == 9 and timeout.configured.approval_timeout.unit == "m")
  timeout.defer = true
  timeout.open()
  timeout.press("<Down>")
  assert(timeout.shown() == "8m")
  timeout.press("<CR>")
  timeout.press("<Up>")
  timeout.press("<Esc>")
  assert(timeout.editor.pending and timeout.shown() == "8m" and timeout.count == 2, "pending choice changed or closed")
  timeout.complete(false)
  assert(not timeout.editor.pending and not vim.bo[timeout.editor.buffer].modifiable, "failed choice save enabled free text")
  timeout.press("<Down>")
  assert(timeout.shown() == "7m")
  timeout.press("<CR>")
  timeout.complete(true)
  assert(timeout.count == 3 and timeout.configured.approval_timeout.amount == 7 and not require("forge.views.picker")._state_for_test().field_editor)
end

T["tool_timeout_saves_independently_of_approval_timeout"] = function()
  local timeout = timeout_editor("tool_timeout")
  assert(timeout.shown() == "10m", "tool and shell timeout did not default to ten minutes")
  timeout.press("<Up>")
  timeout.press("<CR>")
  assert(timeout.count == 1 and timeout.configured.tool_timeout.amount == 11 and timeout.configured.tool_timeout.unit == "m",
    "tool and shell deadline was not saved through the timeout editor")
  eq(timeout.configured.approval_timeout.amount, 10)
end

T["duration_choices_round_trip_and_clamp"] = function()
  local duration = require("forge.views.harness.duration")
  local choices = duration.choices()
  for index, choice in ipairs(choices) do
    local value = duration.parse(choice)
    assert(duration.render(value) == choice)
    assert(duration.render(duration.change(value, 1)) == choices[math.min(#choices, index + 1)])
    assert(duration.render(duration.change(value, -1)) == choices[math.max(1, index - 1)])
  end
  assert(duration.render({ amount = 1, unit = "m" }) == "60s")
  assert(duration.render(duration.change({ amount = 0, unit = "s" }, -1)) == "15s")
  assert(duration.render(duration.change({ amount = 10, unit = "h" }, 1)) == "60m")
end

local function pending_timeouts()
  local timeout_configuration = require("forge.views.harness.timeout_configuration")
  local timeout_state = { session = { id = "ordered-timeouts", approval_timeout = { amount = 10, unit = "m" },
    status_thoughts = true } }
  local completions, failures = {}, {}
  local requests = mock_client.record()
  local function configure_timeout(values)
    timeout_configuration.configure(timeout_state, values, function(applied) completions[#completions + 1] = applied end,
      function(message) failures[#failures + 1] = message end)
  end
  return timeout_state, requests, configure_timeout, completions, failures
end

T["rapid_timeout_edits_coalesce_to_latest_value"] = function()
  local timeout_state, requests, configure_timeout, completions = pending_timeouts()
  configure_timeout({ approval_timeout = { amount = 11, unit = "m" } })
  configure_timeout({ approval_timeout = { amount = 12, unit = "m" } })
  configure_timeout({ approval_timeout = { amount = 14, unit = "m" } })
  configure_timeout({ approval_timeout = { amount = 13, unit = "m" } })
  assert(#requests == 1, "rapid edits sent concurrent timeout writes")
  requests[1].callback({ approval_timeout = { amount = 11, unit = "m" } })
  assert(#requests == 2 and requests[2].spec.params.approval_timeout.amount == 13,
    "pending edits lost the newest value")
  assert(timeout_state.session.approval_timeout.amount == 10, "older response replaced a pending edit")
  requests[2].callback({ approval_timeout = { amount = 13, unit = "m" } })
  assert(timeout_state.session.approval_timeout.amount == 13 and timeout_state.session.status_thoughts == true)
  assert(#completions == 4 and not vim.tbl_contains(completions, false))
end

T["failed_timeout_write_continues_with_pending_edit"] = function()
  local timeout_state, requests, configure_timeout, completions, failures = pending_timeouts()
  configure_timeout({ approval_timeout = { amount = 14, unit = "m" } })
  configure_timeout({ approval_timeout = { amount = 15, unit = "m" } })
  requests[1].callback(nil, "write failed")
  assert(#failures == 1 and completions[1] == false and #requests == 2, "a failed write stranded pending edits")
  requests[2].callback({ approval_timeout = { amount = 15, unit = "m" }, status_thoughts = false })
  assert(timeout_state.session.approval_timeout.amount == 15 and timeout_state.session.status_thoughts == true,
    "timeout response overwrote another setting")
end

T["session_replacement_rejects_pending_timeout_edits"] = function()
  local timeout_state, requests, configure_timeout, completions = pending_timeouts()
  configure_timeout({ approval_timeout = { amount = 16, unit = "m" } })
  configure_timeout({ approval_timeout = { amount = 17, unit = "m" } })
  timeout_state.session = { id = "replacement-session", approval_timeout = { amount = 10, unit = "m" } }
  requests[1].callback({ approval_timeout = { amount = 16, unit = "m" } })
  assert(#requests == 1 and timeout_state.session.approval_timeout.amount == 10,
    "a stale timeout callback wrote to the replacement session")
  assert(completions[1] == false and completions[2] == false)
end
T["model_pins"] = function()
local pins = require("forge.views.harness.model_pins")
local model_picker = require("forge.views.harness.model_picker")
local picker = require("forge.views.picker")
local picker_state = require("forge.views.picker.state")
local confirmed
local errors = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
local request_list = mock_client.record()
local function selected()
  local instance = picker._state_for_test()
  return picker_state.selected_option(instance.state, instance.spec)
end
local source = {
  { id = "older", reasoning = { "low", "high" }, default_reasoning = "low" },
  { id = "newer", reasoning = { "low", "high" }, default_reasoning = "low" },
  { id = "third" },
}
local function load_pins(current, is_current, on_close)
  model_picker.open({ host = { win = vim.api.nvim_get_current_win() }, model_list = source,
    provider = "fixture_alpha", current_model = current, is_current = is_current,
    on_confirm = function(config) confirmed = config end, on_close = on_close })
  local read = request_list[#request_list]
  eq({ read.spec.method, read.spec.params.provider }, { "provider.model.pin.list", "fixture_alpha" })
  eq(picker._state_for_test().spec.page_list[1].option_list, {})
  return read.callback
end
local function first()
  return picker._state_for_test().spec.page_list[1].option_list[1]
end
do
  require("forge").setup({ harness = { provider = "mock" } })
  load_pins("newer")({})
  assert(selected().id == "newer" and first().id == "older")
  keymap.invoke("<Right>")
  assert(selected().value.picker_reasoning == "high")
  keymap.invoke("p")
  local write = request_list[#request_list]
  assert(write.spec.method == "provider.model.pin.set" and write.spec.params.model == "newer" and write.spec.params.pinned)
  local count = #request_list
  keymap.invoke("p")
  assert(#request_list == count, "pin writes overlapped")
  assert(first().id == "older", "unacknowledged pin changed ordering")
  write.callback({ "newer" })
  eq({ first().id, first().columns[1], first().columns[2] }, { "newer", "", "newer" })
  assert(selected().id == "newer" and selected().value.picker_reasoning == "high")
  assert(confirmed == nil, "pinning configured the model")
  keymap.invoke("p")
  write = request_list[#request_list]
  write.callback(nil, "database failure")
  assert(#errors == 1 and errors[1].message:find("database failure", 1, true))
  assert(first().id == "newer" and pins.get("fixture_alpha").newer)
  keymap.invoke("p")
  write = request_list[#request_list]
  write.callback({})
  assert(first().id == "older" and selected().id == "newer", "unpin lost the original order or selection")
  eq(selected().columns[1], "")
  keymap.invoke("p")
  write = request_list[#request_list]
  picker.close()
  load_pins("third")({})
  write.callback({ "newer" })
  assert(first().id == "older" and selected().id == "third", "late response updated a replacement picker")
  picker.close()
  local current = true
  load_pins("third", function() return current end)({ "newer" })
  keymap.invoke("p")
  write = request_list[#request_list]
  current = false
  write.callback({ "newer", "third" })
  assert(first().id == "newer", "provider-stale response changed the picker")
  assert(pins.get("fixture_alpha").third, "successful stale write was not retained")
  picker.close()

  local receive_pins = load_pins("third")
  picker.open({ owner = "replacement", page_list = { { id = "replacement", option_list = {} } } })
  receive_pins({ "third" })
  eq(picker.is_open("replacement"), true)
  picker.close()

  local closed = false
  load_pins("third", nil, function() closed = true end)(nil, "pin read failed")
  eq(picker.is_open(), false)
  eq(closed, true)
  eq(errors[#errors].message, "Failed to load Harness model pins: pin read failed")

  pins.refresh("fixture_alpha", function(_, pin_error) assert(not pin_error) end)
  local read = request_list[#request_list]
  pins.set("fixture_alpha", "older", true, function(_, pin_error) assert(not pin_error) end)
  request_list[#request_list].callback({ "older" })
  read.callback({ "third" })
  assert(pins.get("fixture_alpha").older and not pins.get("fixture_alpha").third, "late read replaced a newer write")

  local state = require("forge.session").harness
  state.session = { id = "pin-completion", provider = "fixture_alpha" }
  state.model_provider, state.model_list = "fixture_alpha", source
  local completion = require("forge.views.harness.completion.command_source").new()
  local result
  completion:request_model_list(function(model_list) result = model_list end)
  assert(result[1].id == "older")
  pins.set("fixture_alpha", "third", true, function(_, pin_error) assert(not pin_error) end)
  request_list[#request_list].callback({ "third" })
  completion:request_model_list(function(model_list) result = model_list end)
  assert(result[1].id == "third" and state.model_list[1].id == "older", "completion changed the raw catalog")
  buffer.set(0, { "/model " })
  vim.o.virtualedit = "onemore"
  vim.api.nvim_win_set_cursor(0, { 1, 7 })
  completion:get_completions({}, function(value) result = value.items end)
  assert(result[1].label == "third" and result[1].sortText == "000001", "model completion lost pin ordering")
end
end
local function session_broker()
  local builder = require("forge.builder")
  local client = require("forge.client")
  local forge = require("forge")
  local session = require("forge.session")
  local broker = { initialize_count = 0, session_new_count = 0 }
  local session_sequence = 0
  local snapshot_by_id = {}

  local function snapshot(name)
    session_sequence = session_sequence + 1
    local result = {
      session = {
        id = "session-" .. session_sequence,
        name = name or "",
        workspace = vim.fn.getcwd(),
        provider = "mock",
        model = "mock-model",
        provider_label = "Mock CLI",
        resolved_model = "mock-model",
        effort = "low",
        approval_mode = "ask",
        native_fork = false,
        native_compact = true,
      },
      interaction = {},
      timeline = {},
      capability = { native_fork = false, native_compact = true },
      no_checkpoint = false,
      artifact = {},
      approval = {},
      agent = { definition = {}, run = {}, turn = {} },
      prompt_history = {},
    }
    snapshot_by_id[result.session.id] = result
    return result
  end

  local function emit(options, message)
    options.stdout(nil, vim.json.encode(message) .. "\n")
  end

  local function mock_launcher(_, options, _)
    local process = {}
    function process:write(payload)
      local request = vim.json.decode(vim.trim(payload))
      if request.method == "host.transport.consumed" then return end
      if request.method == "host.initialize" then
        emit(options, { id = request.id, result = { protocol_version = require("forge.protocol").VERSION } })
      elseif request.method == "provider.registry.list" then
        emit(options, { id = request.id, result = dofile("nvim/lua/forge/tests/support/provider_catalog.lua").registry() })
      elseif request.method == "text.initialize" then
        emit(options, { id = request.id, result = {} })
      elseif request.method == "session.active.input.get" then
        emit(options, { id = request.id, result = { revision = 0, messages = {} } })
      elseif request.method == "session.active.state.get" then
        emit(options, { id = request.id, result = assert(snapshot_by_id[request.session_id]) })
      elseif request.method == "session.initialize" then
        broker.initialize_count = broker.initialize_count + 1
        broker.initialize_request = request
        local initialized = request.params.session_id and assert(snapshot_by_id[request.params.session_id])
          or snapshot(request.params.new_session_name)
        emit(options, { id = request.id, result = initialized })
      elseif request.method == "session.new" then
        broker.session_new_count = broker.session_new_count + 1
        if request.params.name == "fail" then
          emit(options, { id = request.id, error = { code = "request_failed", message = "mock new-session failure" } })
        else
          emit(options, { id = request.id, result = snapshot(request.params.name) })
        end
      elseif request.method == "session.resume" then
        emit(options, { id = request.id, result = assert(snapshot_by_id[request.params.session_id]) })
      elseif request.method == "host.trace.configure" then
        emit(options, { id = request.id, result = { level = request.params.level } })
      elseif request.method == "host.shutdown" then
        emit(options, { id = request.id, result = { shutdown = true } })
      else
        error("unexpected Harness request: " .. request.method)
      end
    end
    function process:kill() end
    return process
  end

  MiniTest.finally(function()
    pcall(client._host_reset_for_test)
  end)
  stub(builder, "ensure", function(callback) callback({ ok = true, path = "mock-forge" }) end)
  forge.setup({ diff_logging = false, harness_logging = false, harness = { provider = "mock" } })
  client._host_set_launcher_for_test(mock_launcher)

  broker.baseline_tab_count = vim.fn.tabpagenr("$")
  broker.original_tab = vim.api.nvim_get_current_tabpage()
  function broker.close_panes()
    local state = session.harness
    vim.cmd("tabclose " .. vim.api.nvim_tabpage_get_number(state.timeline_tab))
  end
  function broker.open()
    local expected = "session-" .. (session_sequence == 0 and 2 or session_sequence + 1)
    forge.new_harness_session()
    wait_until(function() return session.harness.session and session.harness.session.id == expected end,
      "session.new did not open " .. expected)
    return session.harness
  end
  return broker, session
end

T["new"] = function()
  local broker = session_broker()
  local first = broker.open()
  eq(vim.fn.tabpagenr("$"), broker.baseline_tab_count + 1,
    { fail_reason = "cold ForgeHarnessNew should open a new tab" })
  eq(broker.initialize_count, 1, { fail_reason = "cold ForgeHarnessNew should initialize one broker" })
  eq(broker.session_new_count, 1, { fail_reason = "cold ForgeHarnessNew should create its fresh session through session.new" })
  eq(broker.initialize_request.params.new_session_name, nil,
    { fail_reason = "cold startup should restore the broker without naming a session. session.new owns creation" })
  eq(first.timeline_tab ~= broker.original_tab, true)
  local second = broker.open()
  eq(vim.fn.tabpagenr("$"), broker.baseline_tab_count + 2,
    { fail_reason = "warm ForgeHarnessNew should open another tab" })
  eq(broker.initialize_count, 1, { fail_reason = "warm ForgeHarnessNew should reuse the running broker" })
  eq(broker.session_new_count, 2, { fail_reason = "warm ForgeHarnessNew should create one broker session" })
  eq(second.timeline_tab ~= first.timeline_tab, true)
end

T["composer_completes_and_activates_current_session"] = function()
  local broker, session = session_broker()
  local first = broker.open()
  vim.api.nvim_set_current_win(first.composer_win)
  buffer.set(first.composer_buf, { "/a" })
  vim.api.nvim_win_set_cursor(first.composer_win, { 1, 1 })
  local completion
  require("forge.views.harness.completion.command_source").new():get_completions({}, function(result)
    completion = vim.tbl_map(function(item) return item.label end, result.items)
  end)
  wait_until(function() return completion ~= nil end, "Harness commands did not complete")
  assert(vim.tbl_contains(completion, "/activate") and vim.tbl_contains(completion, "/deactivate"))
  buffer.set(first.composer_buf, { "/activate" })
  keymap.invoke("<C-s>", { mode = "i", window = first.composer_win })
  wait_until(function() return session.active_session_id() == "session-2" end, "composer did not activate its session")
end

T["switching_active_session_updates_both_winbars"] = function()
  local broker, session = session_broker()
  local first = broker.open()
  keymap.invoke("oa", { window = first.transcript_win })
  local second = broker.open()
  eq(session.active_session_id(), "session-2")
  local second_tab = session.harness.timeline_tab
  local second_composer = session.harness.composer_win
  local function winbar_text(state)
    return vim.api.nvim_eval_statusline(vim.wo[state.transcript_win].winbar,
      { use_winbar = true, winid = state.transcript_win, maxwidth = 300 }).str
  end
  local function marked_active(state) return winbar_text(state):match("%f[%a]active%f[%A]") ~= nil end
  keymap.invoke("oa", { window = second.transcript_win })
  eq(session.active_session_id(), "session-3")
  eq({ marked_active(first), marked_active(second) }, { false, true },
    { fail_reason = vim.inspect({ winbar_text(first), winbar_text(second) }) })
  keymap.invoke("oa", { window = second.transcript_win })
  eq(session.active_session_id(), nil)
  eq(marked_active(second), false)
  keymap.invoke("oa", { window = first.transcript_win })
  eq(marked_active(first), true)
  vim.api.nvim_set_current_tabpage(second_tab)
  keymap.invoke("oa", { window = second_composer })
  eq(vim.api.nvim_get_current_win(), first.composer_win)
end

T["active_session_reopens_after_its_tab_closes"] = function()
  local broker, session = session_broker()
  local first = broker.open()
  keymap.invoke("oa", { window = first.transcript_win })
  broker.close_panes()
  eq(session.active_session_id(), "session-2")
  assert(session.active_session_status())
  eq(vim.fn.tabpagenr("$"), broker.baseline_tab_count, { fail_reason = "closing Harness timelines should restore the baseline" })
  local open_active = assert(vim.iter(require("plugins.forge")[1].keys):find(function(mapping)
    return mapping[1] == "oa"
  end))[2]
  open_active()
  wait_until(function() return vim.api.nvim_get_current_win() == first.composer_win
    and not first.initial_snapshot_pending end, "oa did not reopen the active session")
  eq(first.session.id, "session-2")
  keymap.invoke("<Tab>", { window = first.composer_win })
  eq(vim.api.nvim_get_current_win(), first.transcript_win)
  session.deactivate_session()
  keymap.invoke("oa", { window = first.composer_win })
  eq(vim.api.nvim_get_current_win(), first.transcript_win)
  open_active()
  eq(vim.api.nvim_get_current_win(), first.composer_win)
end

T["broker_creates_new_session_after_last_timeline_closes"] = function()
  local broker = session_broker()
  broker.open()
  broker.close_panes()
  broker.open()
  eq(vim.fn.tabpagenr("$"), broker.baseline_tab_count + 1,
    { fail_reason = "ForgeHarnessNew after closing every timeline should open a new tab" })
  eq(broker.session_new_count, 2, { fail_reason = "ForgeHarnessNew after tab closure should reuse the running broker" })
end

T["failed_session_replacement_keeps_current_tab"] = function()
  local broker, session = session_broker()
  broker.open()
  local successful_tab = session.harness.timeline_tab
  local errors = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  require("forge.views.harness").new_session("fail", { open_mode = "current" })
  eq(vim.fn.tabpagenr("$"), broker.baseline_tab_count + 1,
    { fail_reason = "a failed current-tab replacement should not add a tab" })
  wait_until(function()
    return vim.tbl_contains(errors:messages(), "mock new-session failure")
  end, "a failed ForgeHarnessNew should report its failure")
  eq(session.harness.session.id, "session-2",
    { fail_reason = "a failed ForgeHarnessNew should preserve the current session" })
  eq(session.harness.timeline_tab, successful_tab)
  assert(vim.api.nvim_tabpage_is_valid(successful_tab),
    "a failed ForgeHarnessNew should preserve the previously active timeline")
end

T["repeated_harness_open_focuses_existing_tab"] = function()
  local broker, session = session_broker()
  local forge = require("forge")
  broker.open()
  broker.close_panes()
  forge.open_harness()
  wait_until(function()
    return session.harness.session and session.harness.initial_snapshot_pending == nil
  end, "ForgeHarness should reopen the retained session")
  eq(vim.fn.tabpagenr("$"), broker.baseline_tab_count + 1,
    { fail_reason = "ForgeHarness should reopen in a new tab" })
  eq(session.harness.timeline_tab ~= broker.original_tab, true)
  forge.open_harness()
  eq(vim.fn.tabpagenr("$"), broker.baseline_tab_count + 1,
    { fail_reason = "repeated ForgeHarness should focus the existing tab" })
end
-- requires-forge-host
T["stop_reads_idle_at_once_and_keeps_stopped_prompts_in_history"] = function()
  local mock_provider = dofile("nvim/lua/forge/tests/support/mock_provider.lua")
  local workspace = temp.directory("cancellation-workspace")
  vim.fn.writefile({ '{"checks":{}}' }, workspace .. "/.forge.json")
  host.start({ config = true })
  require("forge.harness.provider_preference").load = function() return "mock" end
  vim.api.nvim_set_current_dir(workspace)
  local options = vim.deepcopy(require("forge.infra.config").defaults)
  options.harness.provider = "mock"
  require("forge").setup(options)
  require("forge.views.harness").open()
  ---@type table
  local state = require("forge.session").harness
  wait_until(function() return state.ready and state.presentation and state.presentation.ready end,
    "Harness did not start", { timeout_ms = 4000 })
  local client = require("forge.client")
  local controller = require("forge.views.harness.controller")
  local warnings = notify.capture({ min_level = vim.log.levels.WARN, notifications = true })
  local function request(parameters)
    local completion = {}
    client.request({ session_id = state.session.id, method = "session.active.provider.mock_response", params = parameters },
      function(result, failure) completion.result, completion.failure, completion.done = result, failure, true end)
    wait_until(function() return completion.done end, "Mock provider control did not finish")
    eq(completion.failure, nil)
    return completion.result
  end
  for scenario_index, scenario in ipairs({
    { prompt = "Keep the accepted prompt in history", acceptance = "before_response" },
    { prompt = "Unanswered start\n日本語", acceptance = "after_response", unanswered = true },
    { prompt = "Preserve newer typing", acceptance = "before_response", newer = "Keep newer typing" },
  }) do
    local barrier = "cancel-boundary-" .. scenario_index
    -- An accepted prompt stays in its exchange only once the provider has shown that it took
    -- the prompt, so the confirmed scenarios stream output before the Stop. The unanswered
    -- scenario stops a turn whose start the provider has not answered yet.
    local started = "Started turn " .. scenario_index
    local steps = { { kind = "barrier", id = barrier } }
    if not scenario.unanswered then
      table.insert(steps, 1, { kind = "message", content = "response", text = started })
    end
    request({ operation = "script", script = { acceptance = scenario.acceptance,
      steps = steps, terminal = "completed" } })
    local previous_foreground = state.activity and state.activity.last_foreground_id
    vim.api.nvim_set_current_win(state.composer_win)
    buffer.set(state.composer_buf, vim.split(scenario.prompt, "\n", { plain = true }))
    keymap.invoke("<C-s>")
    request({ operation = "wait", id = barrier })
    if not scenario.unanswered then
      wait_until(function() return buffer.text(state.transcript_buf):find(started, 1, true) ~= nil end,
        "The turn's output did not render")
    end
    wait_until(function()
      local foreground = state.activity and state.activity.foreground_id
      return foreground and foreground ~= previous_foreground
    end, "The turn did not become the editor's active foreground", { errors = warnings })
    if scenario.newer then buffer.set(state.composer_buf, { scenario.newer }) end
    local status_kinds = {}
    local unsubscribe = client.session_events_subscribe(function(event, payload)
      if event == "document_changed" and type(payload.status) == "table" then
        status_kinds[#status_kinds + 1] = payload.status.kind
      end
    end)
    controller.cancel_turn()
    local operation = state.stop_request_id
    controller.cancel_turn()
    eq(state.stop_request_id, operation)
    wait_until(function()
      return state.stop_request_id == nil and state.status.kind == "idle"
        and #state.input.confirmed == 0
    end, "Stop did not settle its status and input", { errors = warnings })
    eq(vim.tbl_contains(status_kinds, "stopping"), false)
    eq(buffer.text(state.composer_buf), scenario.newer or "")
    eq(state.input.suspended, true)
    if scenario.unanswered then
      -- The provider acknowledged the prompt while the Stop interrupted it, so the prompt is
      -- part of the cancelled exchange and no copy waits to be sent again.
      eq(#state.queue, 0)
      wait_until(function()
        return buffer.text(state.transcript_buf):find(scenario.prompt .. "\n● Cancelled", 1, true) ~= nil
      end, "The stopped prompt left the history")
    end
    controller.cancel_turn()
    wait_until(function() return state.stop_request_id == nil end, "Idle Stop stayed pending")
    unsubscribe()
    eq(vim.tbl_contains(status_kinds, "stopping"), false)
    -- The Stop reply can precede the last status publication of the stopped work.
    wait_until(function() return state.status.kind == "idle" end, "Idle Stop did not leave the session idle")
    eq(buffer.text(state.composer_buf), scenario.newer or "")
  end
  local held = mock_provider.hold(state.session.id)
  buffer.set(state.composer_buf, { "Continue after cancellation" })
  controller.submit()
  held:wait()
  eq(buffer.text(state.composer_buf), "")
  held:release()
  wait_until(function() return state.status.kind == "idle" and not require("forge.views.harness.activity").busy(state)
    and #state.input.confirmed == 0 end,
    "Session could not finish another prompt after cancellation")
  eq(#state.queue, 0)
  warnings:assert_none()
end
T["prompt_lifecycle"] = function()
local state = require("forge.session").harness
local client = require("forge.client")
local controller = require("forge.views.harness.controller")
local input = require("forge.views.harness.input_state")
local submission = require("forge.views.harness.prompt_submission")
local host = dofile("nvim/lua/forge/tests/support/input.lua").new(state)
local controls = {}
local errors = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
require("forge.views.harness.prompt_history").record = function() end
require("forge.views.harness.agent_picker").refresh = function() end
controller.render = function() end
controller.refresh_winbar = function() end
controller.attach_transcript = function() end
state.session = { id = "prompt-lifecycle", provider = "mock" }
state.capability = { native_steer = true }
state.composer_buf = buffer.scratch()
state.queue, state.pending_steer = {}, {}
local current = true
state.presentation = { capture_prompt = function()
  return { buffer = state.composer_buf, document = "original", is_current = function() return current end }
end }
client.request = function(request_specification, callback)
  local method = request_specification.method
  local parameters = request_specification.params or {}

  if host.request(method, parameters, callback) then return end
  if method == "session.active.state.get" then
    callback({ session = state.session, capability = state.capability,
      status = { kind = "idle" }, runtime_epoch = state.runtime_epoch })
    return
  end
  controls[#controls + 1] = { method = method, parameters = parameters, callback = callback }
end
input.attach(state, function() end)
local function compose(text)
  buffer.set(state.composer_buf, vim.split(text, "\n", { plain = true }))
end
local function composer_text() return buffer.text(state.composer_buf) end
---@param text string
---@return {id: string, text: string, delivery?: string}?
local function retained_message(text)
  for _, messages in ipairs({ state.queue, state.pending_steer, state.pending_submit }) do
    for _, message in ipairs(messages or {}) do
      if type(message) == "table" then
        ---@cast message {id: string, text: string, delivery?: string}
        if message.text == text then
          assert(type(message.id) == "string", "fixture host message requires its original input identity")
          return message
        end
      end
    end
  end
end
local function route_message(id, delivery, route)
  for _, message in ipairs(host.messages) do
    if message.id == id then
      message.revision = message.revision + 1
      message.delivery, message.route = delivery, route
      host.revision = host.revision + 1
      input.receive(state, { revision = host.revision, suspended = false,
        upsert = { vim.deepcopy(message) }, removed = {} })
      return
    end
  end
  error("host message is missing: " .. id)
end
local path_prompt = "/workspace/Screen shot.png\n[Image #1]\n\n"
compose(path_prompt)
controller.submit()
assert(composer_text() == "" and state.pending_submit[1].text == path_prompt and #state.queue == 0)
local first = host.requests[1]
compose("first follow-up")
controller.queue_submit()
compose("second follow-up")
controller.queue_submit()
assert(#state.queue == 0 and #state.pending_submit == 3 and #host.requests == 3,
  "queued drafts must submit independent host commands before earlier acknowledgements")
compose("newer draft")
current = false
host.flush()
assert(composer_text() == "newer draft", "retired capture overwrote the replacement composer")
assert(#state.queue == 3 and #state.pending_submit == 0,
  "host input updates must replace the captured drafts")
host.complete(first)
assert(#state.queue == 3 and #state.pending_submit == 0 and #host.messages == 3,
  "duplicate receipt removed another message or duplicated host input")
current = true

controller.cancel_turn()
assert(#state.queue == 3, "requesting cancellation must preserve queued input")
local cancellation = controls[#controls]
assert(cancellation.method == "session.active.turn.cancel" and cancellation.parameters.restore_prompt_if_no_output)
cancellation.callback({ cancel_requested = true })
local count = #host.requests
controller.render()
assert(#host.requests == count and composer_text() == "newer draft", "pause drained queued input or overwrote typing")
controller.task_transition({ action = "resume" })
local resume = controls[#controls]
assert(resume.method == "session.active.goal.resume")
resume.callback({ state = "completed" })

compose("active-turn addition")
dofile("nvim/lua/forge/tests/support/activity.lua").set_busy(state, false)
state.execution_busy = true
controller.submit()
---@type { id: string, text: string, delivery?: string }
local addition = assert(state.pending_submit[#state.pending_submit])
assert(addition.text == "active-turn addition" and #state.pending_steer == 0,
  "local busy state must not invent host steering admission")
assert(host.requests[#host.requests].parameters.action.message.intent == "auto",
  "stale local busy state bypassed host routing")
host.flush()
assert(assert(retained_message("active-turn addition")).delivery == "queued" and #state.pending_steer == 0,
  "a queued receipt must not imply native steering")
route_message(addition.id, "delivering", "steering")
assert(#state.pending_steer == 1 and state.pending_steer[1].id == addition.id and #state.pending_submit == 0,
  "host routing must move the original message into pending steering")
route_message(addition.id, "accepted", "steering")
assert(not retained_message("active-turn addition") and #state.pending_steer == 0,
  "host acceptance must remove only the accepted steering message")
assert(#state.queue == 3 and composer_text() == "", "steering acceptance changed unrelated queued input")

state.checks_running, state.active_check_run = true, "check"
compose("replace check")
local control_count = #controls
controller.submit()
assert(#controls == control_count, "Lua interrupted checks instead of submitting input")
assert(host.requests[#host.requests].parameters.action.message.text == "replace check"
  and host.requests[#host.requests].parameters.action.message.intent == "auto")
compose("draft after cancellation")
controller.cancel_turn()
assert(controls[#controls].method == "session.active.turn.cancel")
controls[#controls].callback({ cancel_requested = true })
assert(composer_text() == "draft after cancellation")
host.flush()
assert(retained_message("replace check"), "cancellation discarded pending input")
state.checks_running, state.active_check_run = false, nil

compose("retract before output")
submission.start(state, { text = "retract before output", context = state.presentation.capture_prompt() }, function() end)
host.flush()
local retracted = assert(retained_message("retract before output"))
local retraction_requests = #host.requests
host.retract(retracted.id)
host.flush()
-- A returned prompt stays in the queue as the host's unsent entry; the composer is not written.
eq(composer_text(), "")
eq(#host.requests, retraction_requests)
local returned = assert(retained_message("retract before output"), "retraction lost the prompt")
assert(returned.id ~= retracted.id and returned.delivery == "failed")
compose("retract while typing")
submission.start(state, { text = "retract while typing", context = state.presentation.capture_prompt() }, function() end)
host.flush()
retracted = assert(retained_message("retract while typing"))
compose("preserve this")
local request_count = #host.requests
host.retract(retracted.id)
local unsent = assert(retained_message("retract while typing"), "retraction over newer text lost the prompt")
assert(composer_text() == "preserve this" and unsent.id ~= retracted.id and unsent.delivery == "failed")
assert(#host.requests == request_count, "the editor removed an unsent prompt its composer never took")
errors:assert_none()
end
-- requires-forge-host
T["provider_todos"] = function()
-- Exercise live provider todos and startup binding reuse through a real host and mock provider.
local original_directory = vim.fn.getcwd()
local fixture_evidence = dofile("nvim/lua/forge/tests/support/evidence_directory.lua")("harness-provider-todos")
local evidence = fixture_evidence.path
local workspace, data = evidence .. "/workspace", evidence .. "/data"
vim.fn.mkdir(data, "p")
git_repository.create({ path = workspace, files = { ["README.md"] = { "Todo fixture" } }, message = "Fixture baseline" })
local client = host.start({ data = data, config = data }).client
local state = require("forge.session").harness
local last_snapshot
local diagnostics = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })

---@param method string
---@param params? table
---@return any
local state_snapshot = dofile("nvim/lua/forge/tests/support/state.lua")
local function request(method, params)
  -- Snapshot reads replay their publication page; see support/state.lua.
  if method == "session.active.state.get" then last_snapshot = state_snapshot.get() return last_snapshot end
  local completion = {}
  client.request({ method = method, params = params or {},
    session_id = require("forge.event_contract").method_policy(method).session_context ~= "none"
      and assert(state.session).id or nil }, function(value, failure)
    completion.value, completion.failure, completion.done = value, failure, true
  end)
  wait_until(function() return completion.done end, method .. " did not finish", { timeout_ms = 4000 })
  assert(not completion.failure, tostring(completion.failure))
  if method == "session.active.state.get" then last_snapshot = completion.value end
  return completion.value
end

---@return string[]
local function transcript()
  return buffer.lines(state.transcript_buf)
end

---@param pattern string
---@return integer
local function count(pattern)
  local total = 0
  for _, line in ipairs(transcript()) do
    if line:find(pattern, 1, true) then total = total + 1 end
  end
  return total
end

---@param steps table[]
---@param text string
local function prompt(steps, text)
  local reply = "Fixture reply: " .. text
  table.insert(steps, { kind = "message", content = "response", text = reply })
  request("session.active.provider.mock_response", { operation = "script",
    script = { steps = steps, terminal = "completed" } })
  request("session.active.prompt.submit", { text = text })
  wait_until(function()
    return count(reply) > 0 and request("session.active.state.get").status.kind == "idle"
  end, "scripted prompt did not settle: " .. text, { timeout_ms = 4000 })
end

local success, failure = xpcall(function()
  vim.api.nvim_set_current_dir(workspace)
  require("forge").setup({ diff_logging = false, harness_logging = true, harness = { provider = "mock" } })
  require("forge.views.harness").open()
  wait_until(function() return state.ready and state.session ~= nil end, "startup timeout", { timeout_ms = 4000 })

  local native_identity
  wait_until(function()
    native_identity = request("session.active.state.get").session.provider_session_id
    return type(native_identity) == "string" and native_identity ~= ""
  end, "startup did not open the native conversation", { timeout_ms = 4000 })
  eq(request("session.exchange.list"), {}, { fail_reason = "startup admitted work before the first input" })

  local function status_text()
    return buffer.text(state.presentation.status_view.buffer)
  end
  local method = "session.active.provider.mock_response"
  request(method, { operation = "script", script = { terminal = "completed", steps = {
    { kind = "todos", todos = { { text = "Read the owner", status = "pending" } } },
    { kind = "barrier", id = "first-list" },
    { kind = "todos", todos = {
      { text = "Ship it", status = "completed" },
      { text = "Verify it", status = "in_progress" },
      { text = "Document it", status = "pending" },
    } },
    { kind = "barrier", id = "second-list" },
    { kind = "message", content = "response", text = "Finished the work." },
  } } })
  request("session.active.prompt.submit", { text = "Report progress." })
  request(method, { operation = "wait", id = "first-list" })
  wait_until(function() return status_text():find("○ Read the owner", 1, true) end, "missing initial todos")
  request(method, { operation = "release", id = "first-list" })
  request(method, { operation = "wait", id = "second-list" })
  wait_until(function() return status_text():find("○ Document it", 1, true) end, "missing replacement todos")
  local rows = status_text()
  for _, row in ipairs({ "Todos", "✓ Ship it", "◐ Verify it", "○ Document it" }) do
    assert(rows:find(row, 1, true), rows)
    eq(count(row), 0)
  end
  eq(rows:find("Read the owner", 1, true), nil)
  request(method, { operation = "release", id = "second-list" })
  wait_until(function()
    return count("Finished the work.") == 1 and not status_text():find("Verify it", 1, true)
      and request("session.active.state.get").status.kind == "idle"
  end, "todos survived settlement")
  eq(request("session.active.state.get").session.provider_session_id, native_identity)
  local transcript_window = vim.fn.bufwinid(state.transcript_buf)
  assert(transcript_window ~= -1, "transcript window is not displayed")
  -- Read the transcript directly so the input window's automatic follow is inactive.
  vim.api.nvim_set_current_win(transcript_window)
  vim.api.nvim_win_set_cursor(transcript_window, { 1, 0 })
  prompt({}, "Answer without todos.")
  eq(count("Verify it"), 0)
  assert(vim.api.nvim_win_get_cursor(transcript_window)[1] == 1, "transcript refresh moved the cursor")
  request(method, { operation = "script", script = { terminal = "completed", steps = {
    { kind = "todos", todos = { { text = "Interrupt me", status = "in_progress" } } },
    { kind = "barrier", id = "before-stop" },
  } } })
  request("session.active.prompt.submit", { text = "Stop during progress." })
  request(method, { operation = "wait", id = "before-stop" })
  wait_until(function() return status_text():find("Interrupt me", 1, true) end, "missing todos before Stop")
  require("forge.views.harness.controller").cancel_turn()
  wait_until(function()
    return not state.stop_request_id and not status_text():find("Interrupt me", 1, true)
  end, "todos survived Stop")
  eq(count("Interrupt me"), 0)
  diagnostics:assert_none()
end, debug.traceback)
if not success then
  local diagnostic = { workspace = workspace, data = data, snapshot = last_snapshot, errors = diagnostics,
    host_stderr = client._client.stderr, failure = failure,
    transcript = state.transcript_buf and vim.api.nvim_buf_is_valid(state.transcript_buf) and transcript() or nil }
  vim.fn.writefile(vim.split(vim.inspect(diagnostic), "\n", { plain = true }), evidence .. "/failure.txt")
  failure = tostring(failure) .. "\nRetained diagnostics: " .. evidence .. "/failure.txt"
end
require("forge.views.harness.workspace").release(state)
if state.presentation then state.presentation.close() end
local collected = host.stop()
vim.api.nvim_set_current_dir(original_directory)
-- Remove passing evidence only after the host exits and releases its files.
local release_failure = fixture_evidence.release(success and collected)
assert(success and collected, failure or "host was not collected")
assert(not release_failure, release_failure)
end
-- requires-forge-host
T["aside_fork"] = function()
-- `/btw` opens its own provider conversation and keeps the origin's running turn alive.
local original_directory = vim.fn.getcwd()
local fixture_evidence = dofile("nvim/lua/forge/tests/support/evidence_directory.lua")("harness-aside-fork")
local evidence = fixture_evidence.path
local workspace, data = evidence .. "/workspace", evidence .. "/data"
vim.fn.mkdir(workspace, "p")
vim.fn.mkdir(data, "p")
vim.fn.writefile({ vim.json.encode({ checks = vim.empty_dict() }) }, workspace .. "/.forge.json")
local client = host.start({ data = data, config = data }).client
local mock_provider = dofile("nvim/lua/forge/tests/support/mock_provider.lua")
local session = require("forge.session")
local diagnostics = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
local wait_options = { timeout_ms = 4000 }
---@type ForgeHarnessPresentationState?, ForgeHarnessPresentationState?
local origin_state, aside_state

---@param state ForgeHarnessPresentationState?
---@return string?
local function transcript_text(state)
  local transcript_buffer = state and state.transcript_buf
  return transcript_buffer and vim.api.nvim_buf_is_valid(transcript_buffer) and buffer.text(transcript_buffer) or nil
end

local success, failure = xpcall(function()
  vim.api.nvim_set_current_dir(workspace)
  require("forge").setup({ diff_logging = false, harness = { provider = "mock" } })
  require("forge.views.harness").open()
  wait_until(function()
    local state = session.harness
    return state.ready and state.session ~= nil and state.presentation and state.presentation.ready
  end, "startup timeout", wait_options)
  origin_state = session.harness
  local origin_id = origin_state.session.id
  local controller = require("forge.views.harness.controller")
  local activity = require("forge.views.harness.activity")

  ---@param text string
  local function submit_from_origin(text)
    buffer.set(origin_state.composer_buf, { text })
    controller.submit()
  end

  local held_prompt = "Keep working on the task"
  local aside_prompt = "What is the origin doing?"
  submit_from_origin("Describe the fixture")
  wait_until(function()
    return transcript_text(origin_state):find("Mock response", 1, true) ~= nil and not activity.busy(origin_state)
  end, "the origin's first exchange did not settle", wait_options)
  local origin_native_id = assert(origin_state.session.provider_session_id)
  local origin_hold = mock_provider.hold(origin_id, "chat")
  submit_from_origin(held_prompt)
  eq(origin_hold:wait().prompt, held_prompt)

  -- The aside's ID does not exist yet, so its hold matches the next prompt of any session.
  local aside_hold = mock_provider.hold(origin_id, "chat", true)
  local tab_count_before_aside = #vim.api.nvim_list_tabpages()
  submit_from_origin("/btw " .. aside_prompt)
  wait_until(function()
    aside_state = session.harness
    return aside_state ~= origin_state and aside_state.session ~= nil and aside_state.session.aside ~= nil
  end, "the aside did not open", wait_options)
  local aside_id = aside_state.session.id
  assert(aside_id ~= origin_id, "the aside reused its origin's session")
  eq(aside_state.session.aside.session_id, origin_id)
  eq(origin_state.session.id, origin_id)
  eq(#vim.api.nvim_list_tabpages(), tab_count_before_aside + 1)
  eq(vim.api.nvim_get_current_tabpage(), aside_state.timeline_tab)
  assert(origin_state.timeline_tab ~= aside_state.timeline_tab, "the aside replaced its origin's tab")

  -- The aside forks the origin's last completed turn, so it never waits for the running one.
  local fork_state = aside_state.session.provider_fork_state
  assert(not fork_state or fork_state.state ~= "waiting_for_turn", "the aside waited for its origin's running turn")
  assert(not (transcript_text(aside_state) or ""):find(held_prompt, 1, true),
    "the aside displayed the origin's running turn")

  -- The question runs in the aside's own provider conversation while the origin's turn is held.
  local aside_pending = aside_hold:wait()
  eq(aside_pending.prompt, aside_prompt)
  -- The hold reports its owner's runtime key, which embeds the session ID.
  assert(aside_pending.session_id:find(aside_id, 1, true) and not aside_pending.session_id:find(origin_id, 1, true),
    "the question ran outside the aside: " .. aside_pending.session_id)

  wait_until(function()
    local transcript = transcript_text(aside_state) or ""
    return transcript:find("● " .. aside_prompt, 1, true)
  end, "the aside did not render its local question", wait_options)
  local aside_transcript = assert(transcript_text(aside_state))
  local inherited_prompt = assert(aside_transcript:find("● Describe the fixture", 1, true))
  local local_prompt = assert(aside_transcript:find("● " .. aside_prompt, 1, true))
  eq(inherited_prompt < local_prompt, true)
  eq(aside_transcript:find("● " .. held_prompt, 1, true), nil)
  -- Releasing a cancelled hold fails, so release proves the fork left the origin running.
  origin_hold:release()
  aside_hold:release()
  wait_until(function() return not activity.busy(origin_state) and not activity.busy(aside_state) end,
    "the origin and its aside did not settle", wait_options)
  eq(origin_state.session.provider_session_id, origin_native_id)
  local aside_native_id = assert(aside_state.session.provider_session_id)
  assert(aside_native_id ~= origin_native_id, "the aside reused its origin's native conversation")
  assert(not transcript_text(origin_state):find(aside_prompt, 1, true), "the aside's question entered its origin")
  diagnostics:assert_none()
end, debug.traceback)
if not success then
  local diagnostic = { workspace = workspace, data = data, errors = diagnostics, host_stderr = client._client.stderr,
    failure = failure, origin_transcript = transcript_text(origin_state), aside_transcript = transcript_text(aside_state) }
  vim.fn.writefile(vim.split(vim.inspect(diagnostic), "\n", { plain = true }), evidence .. "/failure.txt")
  failure = tostring(failure) .. "\nRetained diagnostics: " .. evidence .. "/failure.txt"
end
-- The origin comes first because a failure before the fork leaves no aside to release.
for _, state in ipairs({ origin_state, aside_state }) do
  require("forge.views.harness.workspace").release(state)
  if state.presentation then state.presentation.close() end
end
local collected = host.stop()
vim.api.nvim_set_current_dir(original_directory)
-- Remove passing evidence only after the host exits and releases its files.
local release_failure = fixture_evidence.release(success and collected)
assert(success and collected, failure or "host was not collected")
assert(not release_failure, release_failure)
end
-- requires-forge-host
T["session_picker_preview_draws_the_live_timeline_guides"] = function()
  vim.o.lines, vim.o.columns = 34, 100
  local workspace = temp.directory("session-preview-workspace")
  local client = host.start({ config = true }).client
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local diagnostics = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  require("forge").setup({ harness = { provider = "mock" } })
  stub(require("forge.harness.provider_preference"), "load", function() return "mock" end)
  vim.fn.chdir(workspace)
  local harness = require("forge.views.harness")
  local controller = require("forge.views.harness.controller")
  local session = require("forge.session")
  harness.open()
  local target = session.harness
  wait_until(function() return target.presentation and target.presentation.ready end,
    "Harness did not open", { errors = diagnostics })
  local configured, failure
  client.request({ session_id = target.session.id, method = "session.active.provider.mock_response",
    params = { operation = "script", script = { steps = {
      { kind = "message", content = "response",
        text = ("Earlier paragraph.\n\n"):rep(24) .. "Example\n\n```lua\nlocal preview_value = 42\n```\n\nDone." },
    }, terminal = "completed" } } }, function(_, error)
      configured, failure = true, error
    end)
  wait_until(function() return configured end, "Mock response did not configure")
  eq(failure, nil)
  buffer.set(target.composer_buf, { "Show an example" })
  controller.submit()
  local code = "local preview_value = 42"
  wait_until(function()
    return target.status.kind == "idle" and buffer.find_row(target.transcript_buf, code)
  end, "The saved exchange did not settle", { errors = diagnostics })
  local function guide(window)
    local row = assert(buffer.find_row(vim.api.nvim_win_get_buf(window), code))
    return vim.trim(vim.api.nvim_eval_statusline(vim.wo[window].statuscolumn,
      { winid = window, use_statuscol_lnum = row }).str)
  end
  eq(guide(target.transcript_win), "│")
  harness.new_session("Preview caller")
  wait_until(function()
    local current = session.harness
    return current ~= target and current.presentation and current.presentation.ready
  end, "The caller did not open", { errors = diagnostics })
  local caller = session.harness
  vim.wo[caller.transcript_win].winbar = "Session preview host"
  controller.open_session_picker()
  local preview_window
  wait_until(function()
    preview_window = vim.iter(vim.api.nvim_tabpage_list_wins(0)):find(function(window)
      return vim.api.nvim_win_get_config(window).relative ~= ""
        and buffer.find_row(vim.api.nvim_win_get_buf(window), code) ~= nil
    end)
    return preview_window
  end, "The picker did not show the saved exchange", { errors = diagnostics })
  eq(guide(preview_window), "│")
  local picker_window = require("forge.views.picker")._state_for_test().win
  local tail_row = assert(buffer.find_row(vim.api.nvim_win_get_buf(preview_window), "Done."))
  local function tail_gap()
    vim.cmd.redraw()
    local picker_top = vim.api.nvim_win_get_config(picker_window).row
    return picker_top - vim.fn.screenpos(preview_window, tail_row, 1).row
  end
  eq(tail_gap(), 1,
    { fail_reason = "Leave one empty screen row between the preview tail and picker border" })
  local picker_top = vim.api.nvim_win_get_config(picker_window).row
  vim.o.lines = 40
  vim.api.nvim_exec_autocmds("VimResized", {})
  wait_until(function()
    return vim.api.nvim_win_get_config(picker_window).row ~= picker_top and tail_gap() == 1
  end, "The preview did not keep its one-row gap after resizing", { errors = diagnostics })

  local preview_height = vim.api.nvim_win_get_height(preview_window)
  vim.o.lines = 100
  vim.api.nvim_exec_autocmds("VimResized", {})
  wait_until(function()
    return vim.api.nvim_win_get_height(preview_window) > preview_height
  end, "The preview did not grow with the editor", { errors = diagnostics })
  vim.cmd.redraw()
  eq(vim.fn.screenpos(preview_window, 1, 1).row, vim.fn.win_screenpos(preview_window)[1],
    { fail_reason = "A preview that fits must begin on its first screen row" })
  eq(vim.fn.line("w$", preview_window), vim.api.nvim_buf_line_count(vim.api.nvim_win_get_buf(preview_window)))
  eq(session.harness, caller)
end

-- requires-forge-host
T["provider_switch_skips_destination_for_empty_chat"] = function()
  local client = host.start({ config = true }).client
  vim.fn.chdir(temp.directory("provider-switch"))
  require("forge").setup({ harness = { provider = "mock" } })
  local harness = require("forge.views.harness")
  local controller = require("forge.views.harness.controller")
  local picker = require("forge.views.picker")
  harness.open()
  local state = require("forge.session").harness
  wait_until(function()
    return state.presentation and state.presentation.ready and harness.provider_switch_available()
  end, "Harness did not open")
  eq(state.session.provider, "mock")

  local history_received, switched
  local request = client.request
  stub(client, "request", function(spec, callback, progress)
    if spec.method ~= "session.exchange.list" then return request(spec, callback, progress) end
    return request(spec, function(exchanges, failure, detail)
      callback(exchanges, failure, detail)
      history_received = true
    end, progress)
  end)
  stub(harness, "switch_provider", function(provider, destination)
    switched = { provider = provider, kind = destination.kind }
    return true
  end)
  vim.api.nvim_set_current_win(state.composer_win)
  buffer.set(state.composer_buf, "/provider")
  controller.submit()
  local provider_picker = assert(picker._state_for_test())
  local option = assert(provider_picker.spec.page_list[1].option_list[1])
  keymap.invoke("<CR>", { buffer = provider_picker.buf })
  eq(vim.api.nvim_get_current_win(), state.composer_win)
  wait_until(function() return history_received end, "The source session's exchange list did not arrive")
  eq(switched, { provider = option.value, kind = "new" })
end

-- requires-forge-host
T["session_picker_opens_an_active_session_directly"] = function()
  host.start({ config = true })
  vim.fn.chdir(temp.directory("active-session-picker"))
  require("forge").setup({ harness = { provider = "mock" } })
  local harness = require("forge.views.harness")
  local session = require("forge.session")
  local picker = require("forge.views.picker")
  local session_picker = require("forge.views.harness.session_picker")
  local errors = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  harness.open()
  local first = session.harness
  wait_until(function() return first.session and first.presentation and first.presentation.ready end,
    "The first session did not open", { errors = errors })
  harness.new_session()
  local second = session.harness
  wait_until(function() return second.session and second.presentation and second.presentation.ready end,
    "The second session did not open", { errors = errors })

  local first_tab, second_tab = first.timeline_tab, second.timeline_tab
  for _, key in ipairs({ "<CR>", "<S-CR>" }) do
    vim.api.nvim_set_current_tabpage(second_tab)
    session.select_harness(second)
    session_picker.open({ transcript_win = second.transcript_win, control_win = second.composer_win,
      window_list = { second.transcript_win, second.composer_win } })
    wait_until(function() return picker.is_open("sessions") end, "The session picker did not open", { errors = errors })
    local page = assert(picker._state_for_test()).spec.page_list[1]
    local option = assert(vim.iter(page.option_list):find(function(row) return row.id == first.session.id end))
    local navigation = assert(vim.iter(page.action_list):find(function(action) return action.command == "select_tab" end))
    if key == "<CR>" then
      assert(picker._state_for_test()).spec.on_confirm({ option = option })
    else
      navigation.callback({ option = option })
    end
    eq(picker.is_open(), false)
    eq(vim.api.nvim_get_current_tabpage(), first_tab)
    eq(session.selected_harness(), first)
    eq(second.timeline_tab, second_tab)
  end
end

T["provider_destination"] = function()
local session = require('forge.session')
local client = require('forge.client')
dofile("nvim/lua/forge/tests/support/provider_catalog.lua").install()
local picker = require('forge.views.picker')
local harness = require('forge.views.harness')
local controller = require('forge.views.harness.controller')
local session_picker = require('forge.views.harness.session_picker')
local preview = require('forge.views.harness.session_preview')
local state = session.harness
state.session = { id = 'source', provider = 'fixture_alpha', workspace = 'workspace' }
dofile("nvim/lua/forge/tests/support/activity.lua").set_busy(state, false)
state.queue, state.pending_steer = {}, {}
local spec, selected, list_failure, empty_list, previewed, notifications
local preview_request_list = {}
local deferred_preview_list = {}
local defer_preview = false
require('forge.infra.notifications').error = function(message) notifications = message end
require('forge.infra.notifications').warn = function(message) notifications = message end
preview.open = function() end
preview.close = function() end
preview.render = function(result) previewed = result end
picker.open = function(next_spec) spec = next_spec end
picker.update = function(next_spec) spec = next_spec end
picker.is_open = function() return false end
picker.close = function(notify)
  if notify ~= false and spec and spec.on_close then spec.on_close() end
end
harness.switch_provider = function(provider, destination)
  selected = { provider = provider, destination = destination }
  return true
end
client.request = function(request_specification, callback)
  local method = request_specification.method
  local params = request_specification.params or {}

  if method == 'session.exchange.list' then
    assert(request_specification.session_id == 'source')
    callback({ { id = '1' } })
    return
  end
  if method == 'session.preview' then
    assert(request_specification.session_id == nil, 'preview should only identify the saved timeline in params')
    preview_request_list[#preview_request_list + 1] = vim.deepcopy(request_specification)
    if defer_preview then
      deferred_preview_list[#deferred_preview_list + 1] = function() callback({ preview = params.session_id }) end
    else
      callback({ preview = params.session_id })
    end
    return
  end
  assert(method == 'session.list' and params.scope == 'repo')
  if list_failure then callback(nil, 'list failed') return end
  callback(empty_list and {} or {
    { id = 'chosen', provider = 'fixture_beta', workspace = 'workspace', name = 'Chosen', created_at_ms = 1 },
    { id = 'fixture_alpha', provider = 'fixture_alpha', workspace = 'workspace', name = 'Fixture Alpha', created_at_ms = 2 },
    { id = 'other-workspace', provider = 'fixture_beta', workspace = 'elsewhere', name = 'Other', created_at_ms = 3 },
  })
end
local function choose_provider()
  controller.select_provider()
  for _, option in ipairs(spec.page_list[1].option_list) do
    if option.value == 'fixture_beta' then spec.on_confirm({ option = option }) return end
  end
  error('missing Fixture Beta provider')
end
local function choose_destination(kind)
  for _, option in ipairs(spec.page_list[1].option_list) do
    if option.value == kind then spec.on_confirm({ option = option }) return end
  end
  error('missing destination')
end
controller.select_provider()
for _, option in ipairs(spec.page_list[1].option_list) do
  if option.value == 'fixture_alpha' then spec.on_confirm({ option = option }) break end
end
assert(spec.page_list[1].title == 'Select Harness' and selected == nil)
choose_provider()
assert(spec.page_list[1].title == 'Select Chat' and selected == nil)
choose_destination('resume')
assert(spec.title == 'Select Session' and spec.page_navigation == 'tabs')
assert(#spec.page_list[1].option_list == 1)
local option = spec.page_list[1].option_list[1]
assert(option.id == 'chosen')
local source_session = state.session
state.session = { id = 'later-view', provider = 'fixture_alpha', workspace = 'workspace' }
spec.on_change({ page = spec.page_list[1], option = option })
state.session = source_session
assert(previewed.preview == 'chosen')
assert(preview_request_list[#preview_request_list].params.session_id == 'chosen',
  'the cross-provider candidate belongs in preview params')
assert(selected == nil and state.session.id == 'source', 'preview must not switch sessions')
defer_preview = true
spec.on_change({ page = spec.page_list[1], option = option })
spec.on_change({ page = spec.page_list[1], option = nil })
previewed = nil
deferred_preview_list[#deferred_preview_list]()
assert(previewed == nil, 'clearing selection must invalidate an outstanding preview')
spec.on_change({ page = spec.page_list[1], option = option })
local closed_preview = deferred_preview_list[#deferred_preview_list]
defer_preview = false
spec.on_confirm({ option = option })
selected.destination.on_settled()
closed_preview()
assert(previewed == nil, 'a closed destination picker must reject late preview callbacks')
assert(selected.provider == 'fixture_beta' and selected.destination.session_id == 'chosen')
assert(selected.destination.open_mode == 'current')
assert(state.session.id == 'source', 'selection changed the source before startup')
selected = nil
choose_provider()
choose_destination('resume')
local select_tab = assert(vim.iter(spec.page_list[1].action_list):find(function(action)
  return action.command == 'select_tab'
end))
select_tab.callback({ option = spec.page_list[1].option_list[1] })
assert(selected.provider == 'fixture_beta' and selected.destination.session_id == 'chosen')
assert(selected.destination.open_mode == 'tab')
selected = nil
choose_provider()
empty_list = true
choose_destination('resume')
assert(#spec.page_list[1].option_list == 0)
spec.on_close()
wait_until(function() return spec.page_list[1].title == 'Select Chat' end, 'closing an empty session list did not return to destinations')
assert(selected == nil and spec.page_list[1].title == 'Select Chat')
choose_destination('new')
assert(selected.destination.kind == 'new')
selected = nil
choose_provider()
list_failure = true
choose_destination('resume')
wait_until(function() return spec.page_list[1].title == 'Select Chat' end, 'a failed session list did not return to destinations')
assert(notifications == 'list failed' and selected == nil)
assert(session_picker._state_for_test() == nil)
list_failure, empty_list = false, false
state.session = nil
session_picker.open({})
local preview_request_count = #preview_request_list
previewed, notifications = nil, nil
for _, candidate in ipairs(spec.page_list[1].option_list) do
  spec.on_change({ page = spec.page_list[1], option = candidate })
  assert(previewed and previewed.preview == candidate.id, 'hover must preview saved history without a caller')
end
assert(#preview_request_list == preview_request_count + #spec.page_list[1].option_list)
assert(notifications == nil and state.session == nil, 'preview must not warn or initialize a caller')
session_picker.close()
state.session = source_session
state.pending_steer = { { prompt = 'pending' } }
assert(not harness.provider_switch_available())
end
-- requires-forge-host
T["queue_viewport"] = function()
vim.o.lines, vim.o.columns = 30, 80
local workspace, data = temp.directory("workspace"), temp.directory("data")
local client = host.start({ data = data, config = data }).client
local state = require("forge.session").harness
local controller = require("forge.views.harness.controller")
local failures = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
local wait_options = { timeout_ms = 4000, errors = failures, context = function()
  return vim.inspect({
    ready = state.ready, session = state.session, initial_snapshot_pending = state.initial_snapshot_pending,
    presentation = state.presentation and { ready = state.presentation.ready, failure = state.presentation.failure,
      syncing = state.presentation.syncing, pending = state.presentation.pending },
    input = state.input, host = { ready = client._client.ready, runtime_ready = client._client.runtime_ready },
  })
end }
local function drafts_pending()
  for _, draft in ipairs(state.input.drafts) do
    if draft.draft_state == "pending" then return true end
  end
  return false
end
-- Settled also means no queue reservation or edit commit awaits the host. A displayed transcript
-- synchronizes without delay, so presentation idleness alone no longer spans those round trips.
local function settled()
  wait_until(function()
    local reserving = state.queue_edit and state.queue_edit.reserving
    return state.input and not drafts_pending() and not state.input.refreshing
      and not (reserving and next(reserving)) and not next(state.input.committing)
      and state.presentation and not state.presentation.syncing and not state.presentation.pending
      and not state.presentation.applying
  end, "queue presentation did not settle", wait_options)
end
local function compose(text)
  buffer.set(state.composer_buf, vim.split(text, "\n", { plain = true }))
end
local function text()
  return buffer.text(state.composer_buf)
end
do
  vim.fn.chdir(workspace)
  require("forge").setup({ harness_logging = false, harness = { provider = "mock",
    providers = { mock = { command = { "mock" }, selectable = true } } } })
  require("forge.views.harness").open()
  wait_until(function() return state.ready and state.presentation and state.presentation.ready and state.input end, "startup", wait_options)
  -- A turn the mock holds keeps the queued follow-ups waiting; a cancel with nothing running
  -- pauses nothing.
  local function mock_response(params)
    local result, done
    require("forge.client").request({ session_id = state.session.id, method = "session.active.provider.mock_response",
      params = params }, function(value) result, done = value, true end)
    wait_until(function() return done end, "mock response " .. params.operation, wait_options)
    return result
  end
  local hold = mock_response({ operation = "hold" })
  compose("Hold this turn")
  controller.submit()
  mock_response({ operation = "wait", id = hold.id })
  local original = "first queued line\nfirst hidden line"
  local selected = "second queued line\n" .. string.rep("complete draft line 界\n", 12) .. "last draft line"
  compose(original)
  controller.queue_submit()
  compose(selected)
  controller.queue_submit()
  settled()
  local transcript = buffer.text(state.transcript_buf)
  local status = buffer.text(state.presentation.status_view.buffer)
  assert(status:find("first queued line", 1, true) and status:find("second queued line", 1, true))
  assert(not status:find("first hidden line", 1, true) and not status:find("last draft line", 1, true))
  assert(not transcript:find("first queued line", 1, true) and not transcript:find("second queued line", 1, true))
  assert(state.presentation.status_view.window ~= nil, "waiting queue did not keep the split visible")
  controller.edit_queued(-1)
  assert(text() == selected, "editing waited for acknowledgement or lost the complete draft")
  settled()
  assert(vim.api.nvim_get_current_win() == state.composer_win)
  controller.edit_queued(-1)
  assert(text() == original)
  settled()
  controller.edit_queued(1)
  settled()
  assert(text() == selected)
  vim.api.nvim_set_current_win(state.transcript_win)
  vim.api.nvim_win_set_cursor(state.transcript_win, { 1, 2 })
  vim.api.nvim_win_call(state.transcript_win, function() vim.cmd("normal! zt") end)
  local view = vim.api.nvim_win_call(state.transcript_win, vim.fn.winsaveview)
  controller.refresh_winbar()
  settled()
  assert(vim.deep_equal(view, vim.api.nvim_win_call(state.transcript_win, vim.fn.winsaveview)),
    "passive queue refresh moved a history reader")
  controller.submit()
  -- Committing the edit is a host input mutation; the published queue releases its reservation.
  wait_until(function()
    for _, entry in ipairs(state.queue) do if entry.reservation then return false end end
    return true
  end, "edit commit never released its reservation", wait_options)
  settled()
  assert(not state.queue_edit and #state.queue == 2)
  -- Unqueueing while an unqueued draft waits keeps both: the message in the composer and the
  -- earlier draft as the newest prompt-history entry, which Up recalls.
  local saved_draft = "earlier unqueued draft"
  compose(saved_draft)
  controller.edit_queued(-1)
  controller.queue_submit()
  -- Unqueueing is a host input mutation rather than a draft, so wait for the published queue.
  wait_until(function() return #state.queue == 1 end, "unqueue never reached the host queue", wait_options)
  settled()
  assert(not state.queue_edit and #state.queue == 1 and text() == selected,
    "unqueue lost the complete message or removed another entry")
  compose("")
  require("forge.views.harness.prompt_history").previous()
  wait_until(function() return text() == saved_draft end, "Up did not recall the saved draft", wait_options)
  require("forge.views.harness.prompt_history").next()
  assert(text() == "", "Down did not return to the empty composer")
end
require("forge.views.harness.workspace").release(state)
if state.presentation then state.presentation.close() end
assert(host.stop(), "fixture host did not stop")
end
local function session_tabs()
  require("forge.infra.config").setup({})
  require("forge.infra.highlights").setup()

  local client = require("forge.client")
  local controller = require("forge.views.harness.controller")
  local navigation = require("forge.views.harness.session_navigation")
  local picker = require("forge.views.picker")
  local session = require("forge.session")

  local workspace_path = vim.fn.getcwd()
  local deleted_by_id = {}
  local document_request_by_session = {}
  local failures = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  client.host_get_generation = function() return 1 end
  client.host_is_accepting = function() return true end
  client.session_events_subscribe = function() return function() end end

  ---@param session_id string
  ---@return table
  local function session_record(session_id)
    return { id = session_id, name = session_id .. " name", provider = "mock", model = "mock",
      approval_mode = "ask", workspace = workspace_path, created_at_ms = 1 }
  end

  ---Build a native document response for the production presentation adapter.
  local function document_snapshot(document, text)
    return { document = document, revision = 0, block = { { id = "body", text = { text },
      metadata = { target = {}, decoration = {}, editable_region = {} } } } }
  end

  local listed_id_list = {}
  client.request = function(request, callback)
    local params = request.params or {}
    local method = request.method
    local result, failure, detail
    if method == "session.active.input.get" then
      result = { revision = 0, messages = {}, suspended = true, execution_busy = false }
    elseif method == "session.active.health.get" then result = { responsive = true }
    elseif method == "session.active.provider.model.list" then result = {}
    elseif method == "session.list" then
      result = {}
      for _, session_id in ipairs(listed_id_list) do
        if not deleted_by_id[session_id] then result[#result + 1] = session_record(session_id) end
      end
    elseif method == "session.preview" then
      result = { document = "session-preview", revision = 0, block = {
        { id = "preview", text = { "preview " .. params.session_id },
          metadata = { decoration = {}, target = {}, editable_region = {} } },
      } }
    elseif method == "session.delete" then
      deleted_by_id[params.session_id] = true
      result = { deleted = params.session_id }
    elseif method == "session.resume" then result = { session = session_record(params.session_id) }
    elseif method == "session.active.state.get" then result = { session = session_record(request.session_id) }
    elseif method == "text.initialize" then result = { profile = params.profile, profile_revision = 1 }
    elseif method == "session.active.document" then
      if params.operation ~= "close" then
        document_request_by_session[request.session_id] = (document_request_by_session[request.session_id] or 0) + 1
      end
      if deleted_by_id[request.session_id] then
        -- The host reports a deleted session's documents with its generic request failure code.
        failure, detail = "session not found", { code = "request_failed" }
      elseif params.operation == "open" then
        result = { transcript = document_snapshot(params.document, request.session_id .. " transcript"),
          status = document_snapshot(params.document .. ":status", "Waiting") }
      elseif params.operation == "background_terminals" then result = { supported = false }
      elseif params.operation == "sync" then
        result = { patch = {}, status = document_snapshot(params.document .. ":status", "Waiting") }
      elseif params.operation == "close" then result = { closed = true }
      else result = { patch = {} } end
    else error("Unexpected native request: " .. method) end
    vim.schedule(function() callback(result, failure, detail) end)
  end

  ---@param state ForgeHarnessPresentationState
  local function settled(state)
    wait_until(function() return state.presentation and state.presentation.ready end,
      "presentation did not become ready", { timeout_ms = 2000 })
  end

  ---Construct a session in its own tab with a real presentation.
  ---@param session_id string
  ---@return ForgeHarnessPresentationState
  local function create_session(session_id)
    local pending = navigation.begin_new(session_id)
    local state = pending.state
    state.ready = true
    navigation.complete_pending(pending, { session = session_record(session_id) })
    settled(state)
    listed_id_list[#listed_id_list + 1] = session_id
    return state
  end

  ---Open /sessions from `state`, filter to `session_id`, and run the `key` action.
  ---@param state ForgeHarnessPresentationState
  ---@param session_id string
  ---@param key string
  ---@param mode? "n"|"i"
  local function picker_action(state, session_id, key, mode)
    vim.api.nvim_set_current_win(state.composer_win)
    controller.open_session_picker()
    wait_until(function() return picker.is_open("sessions") end, "session picker did not open")
    keymap.invoke("/")
    local active_picker = picker._state_for_test()
    buffer.set(active_picker.search_buf, { session_id })
    vim.api.nvim_exec_autocmds("TextChangedI", { buffer = active_picker.search_buf })
    keymap.invoke(key, { mode = mode or "i", window = mode == "n" and active_picker.win or active_picker.search_win })
  end
  return {
    create = create_session, action = picker_action, registry = navigation._registry_for_test(),
    deleted = deleted_by_id, requests = document_request_by_session, failures = failures,
    controller = controller, session = session, picker = picker, client = client,
  }
end

T["session_picker_tabs"] = function()
  local tabs = session_tabs()
  local alpha = tabs.create("alpha")
  local bravo = tabs.create("bravo")
  local bravo_tab, bravo_presentation = bravo.timeline_tab, bravo.presentation
  local bravo_buffer_list = { bravo.transcript_buf, bravo.composer_buf }
  tabs.action(alpha, "bravo", "J", "n")
  wait_until(function() return tabs.deleted.bravo end, "picker did not delete bravo")
  local requests_at_deletion = tabs.requests.bravo
  wait_until(function() return not vim.api.nvim_tabpage_is_valid(bravo_tab) end,
    "the tab showing the deleted session stayed open")
  assert(bravo_presentation.closed, "the deleted session's presentation kept syncing")
  assert(tabs.registry.bravo == nil and tabs.session.harness_by_id.bravo == nil, "the deleted session stayed registered")
  for _, buffer in ipairs(bravo_buffer_list) do
    assert(not vim.api.nvim_buf_is_valid(buffer), "the deleted session retained its buffer")
  end
  assert(tabs.requests.bravo == requests_at_deletion,
    "the deleted session's presentation issued document reads after deletion")
  assert(not vim.api.nvim_eval_statusline(vim.o.tabline, { use_tabline = true, maxwidth = 300 }).str:find("bravo", 1, true),
    "a tab label still names the deleted session")
  tabs.picker.close(true)
  tabs.failures:assert_none()
end

T["retained_session_replaces_current_tab_with_draft_intact"] = function()
  local tabs = session_tabs()
  local charlie = tabs.create("charlie")
  local delta = tabs.create("delta")
  buffer.set(delta.composer_buf, { "delta draft" })
  assert(require("forge.shared.view_command_set").dispatch(tabs.controller.command_set(), "close", delta))
  assert(tabs.registry.delta == delta and vim.api.nvim_buf_is_valid(delta.composer_buf), "closing delta did not retain it")
  local charlie_tab = charlie.timeline_tab
  local charlie_tab_number = vim.api.nvim_tabpage_get_number(charlie_tab)
  local tab_count = #vim.api.nvim_list_tabpages()
  tabs.action(charlie, "delta", "<CR>")
  wait_until(function() return delta.presentation and delta.presentation.ready end,
    "delta did not open")
  assert(#vim.api.nvim_list_tabpages() == tab_count, "opening in the current tab changed the tab count")
  assert(delta.timeline_tab == charlie_tab and vim.api.nvim_tabpage_is_valid(charlie_tab),
    "opening in the current tab moved the session to a new tab")
  assert(vim.api.nvim_get_current_tabpage() == charlie_tab
    and vim.api.nvim_tabpage_get_number(charlie_tab) == charlie_tab_number, "the current tab changed position")
  assert(vim.api.nvim_win_get_buf(delta.composer_win) == delta.composer_buf
    and buffer.line(delta.composer_buf, 1) == "delta draft",
    "the retained session lost its draft")
  assert(tabs.session.harness == delta, "the current tab did not select the chosen session")
  tabs.failures:assert_none()
end

T["session_hidden_by_tabclose_reopens_in_place"] = function()
  local tabs = session_tabs()
  local echo = tabs.create("echo")
  local foxtrot = tabs.create("foxtrot")
  vim.cmd("tabclose " .. vim.api.nvim_tabpage_get_number(echo.timeline_tab))
  local foxtrot_tab = foxtrot.timeline_tab
  local tab_count = #vim.api.nvim_list_tabpages()
  tabs.action(foxtrot, "echo", "<CR>")
  wait_until(function() return tabs.session.harness.session and tabs.session.harness.session.id == "echo" end,
    "echo did not open")
  assert(#vim.api.nvim_list_tabpages() == tab_count,
    ("opening a tab-closed session in the current tab changed the tab count from %d to %d")
      :format(tab_count, #vim.api.nvim_list_tabpages()))
  assert(vim.api.nvim_get_current_tabpage() == foxtrot_tab, "the tab-closed session opened outside the current tab")
  tabs.failures:assert_none()
end

T["opening_session_after_insert_leaves_composer_in_normal_mode"] = function()
  local tabs = session_tabs()
  local golf = tabs.create("golf")
  local hotel = tabs.create("hotel")
  local mode_command_list = {}
  local original_cmd = vim.cmd
  vim.cmd = setmetatable({}, {
    __index = original_cmd,
    __call = function(_, command)
      if type(command) == "string" and command:find("insert", 1, true) then
        mode_command_list[#mode_command_list + 1] = { command = command, window = vim.api.nvim_get_current_win() }
      end
      return original_cmd(command)
    end,
  })
  MiniTest.finally(function() vim.cmd = original_cmd end)
  local original_mode = vim.fn.mode
  vim.fn.mode = function() return "i" end
  vim.api.nvim_set_current_win(golf.composer_win)
  tabs.controller.open_session_picker()
  wait_until(function() return tabs.picker.is_open("sessions") end, "session picker did not open")
  vim.fn.mode = original_mode
  keymap.invoke("/")
  local hotel_picker = tabs.picker._state_for_test()
  buffer.set(hotel_picker.search_buf, { "hotel" })
  vim.api.nvim_exec_autocmds("TextChangedI", { buffer = hotel_picker.search_buf })
  mode_command_list = {}
  keymap.invoke("<CR>", { mode = "i" })
  wait_until(function() return tabs.session.harness == hotel and not tabs.picker.is_open() end, "hotel did not open")
  eq(vim.api.nvim_get_current_win(), hotel.composer_win)
  eq(vim.api.nvim_get_mode().mode, "n")
  eq(vim.tbl_filter(function(entry) return entry.command:find("^startinsert") end, mode_command_list), {},
    { fail_reason = "opening the chosen session should not schedule Insert mode" })
  tabs.failures:assert_none()
end

T["session_preview_preserves_transcript_view"] = function()
  local tabs = session_tabs()
  -- The preview draws over the transcript and leaves its window alone. Swapping the window's
  -- buffer closed the transcript's view, and the host discards a closed view's expanded sections,
  -- so closing the picker redrew the transcript with the user's expansions folded again.
  local india = tabs.create("india")
  tabs.create("juliet")
  local view_close_count = 0
  local request = tabs.client.request
  tabs.client.request = function(spec, callback)
    if spec.session_id == "india" and spec.method == "session.active.document" and (spec.params or {}).operation == "close_view" then
      view_close_count = view_close_count + 1
    end
    return request(spec, callback)
  end
  vim.api.nvim_win_call(india.transcript_win, function() vim.fn.winrestview({ topline = 1, lnum = 1, col = 2 }) end)
  local india_view = vim.api.nvim_win_call(india.transcript_win, vim.fn.winsaveview)
  local window_buffer_list = {}
  local leave_group = vim.api.nvim_create_augroup("PreviewKeepsTranscript", { clear = true })
  vim.api.nvim_create_autocmd("BufWinLeave", { group = leave_group, buffer = india.transcript_buf,
    callback = function() window_buffer_list[#window_buffer_list + 1] = "left" end })
  ---@return string[]? lines of the float that previews a session, when one is shown
  local function preview_lines()
    for _, window in ipairs(vim.api.nvim_tabpage_list_wins(0)) do
      local lines = vim.api.nvim_buf_get_lines(vim.api.nvim_win_get_buf(window), 0, -1, false)
      if vim.api.nvim_win_get_config(window).relative ~= "" and (lines[1] or ""):find("^preview ") then return lines end
    end
  end
  local function highlight(session_id)
    local search = tabs.picker._state_for_test().search_buf
    buffer.set(search, { session_id })
    vim.api.nvim_exec_autocmds("TextChangedI", { buffer = search })
  end
  vim.api.nvim_set_current_win(india.composer_win)
  tabs.controller.open_session_picker()
  wait_until(function() return tabs.picker.is_open("sessions") end, "session picker did not open")
  keymap.invoke("/")
  highlight("juliet")
  wait_until(function() return vim.deep_equal(preview_lines(), { "preview juliet" }) end,
    "the highlighted session was not previewed")
  eq(vim.api.nvim_win_get_buf(india.transcript_win), india.transcript_buf)
  -- The current session's own transcript is already on screen, so its entry shows no preview.
  highlight("india")
  wait_until(function() return preview_lines() == nil end, "the current session was previewed over itself")
  highlight("juliet")
  wait_until(function() return preview_lines() ~= nil end, "the preview did not return")
  tabs.picker.close(true)
  eq(preview_lines(), nil)
  tabs.client.request = request
  vim.api.nvim_del_augroup_by_id(leave_group)
  eq({ window_buffer_list, view_close_count }, { {}, 0 })
  eq(vim.api.nvim_win_get_buf(india.transcript_win), india.transcript_buf)
  local restored_view = vim.api.nvim_win_call(india.transcript_win, vim.fn.winsaveview)
  eq({ restored_view.topline, restored_view.lnum, restored_view.col }, { india_view.topline, india_view.lnum, india_view.col })
  tabs.failures:assert_none()
end
T["subagent_spawn_access"] = function()
  local picker = require("forge.views.picker")
  local spawn_picker = require("forge.views.harness.spawn_picker")
  local control_win = vim.api.nvim_get_current_win()
  local spawned
  local options = {
    host = { window_list = { control_win }, control_win = control_win },
    profile = "worker",
    document = { profiles = { worker = { enabled = true, description = "Implement a task" } }, default_profile = "worker" },
    on_spawn = function(request) spawned = request end,
  }
  eq(spawn_picker.open(options), true)
  local spec = picker._state_for_test().spec
  local access = spec.page_list[1]
  eq(access.id, "spawn-access")
  eq(vim.tbl_map(function(option) return option.id end, access.option_list), { "inherit", "read", "write" })
  spec.on_confirm({ option = access.option_list[2] })
  local task = picker._state_for_test().spec
  eq(task.page_list[1].id, "spawn-task")
  task.on_confirm({ text = "Inspect the sources" })
  eq(spawned, { profile = "worker", text = "Inspect the sources", access = "read" })
  picker.close()
end

local function mock_session_requests(name)
  local workspace = temp.directory(name)
  local started = host.start({ config = true })
  vim.fn.chdir(workspace)
  require("forge").setup({ harness = { provider = "mock" } })
  local client, session_id = started.client, nil
  local function request(method, params)
    local result, failure, done
    client.request({ session_id = session_id, method = method, params = params or {} }, function(value, error)
      result, failure, done = value, error, true
    end)
    wait_until(function() return done end, method .. " did not finish")
    eq(failure, nil)
    return result
  end
  local initialized, failure
  client.session_initialize(function(result, error) initialized, failure = result, error end)
  wait_until(function() return initialized or failure end, "Harness did not initialize")
  eq(failure, nil)
  session_id = initialized.session.id
  return request
end

-- requires-forge-host
T["manual_child_forks_a_finished_parent_turn_by_default"] = function()
  local request = mock_session_requests("manual-native-history")
  local method = "session.active.provider.mock_response"
  request(method, { operation = "script", script = { terminal = "completed", steps = {
    { kind = "message", content = "response", text = "Found the entry point." },
    { kind = "barrier", id = "finish-parent" },
  } } })
  request("session.active.prompt.submit", { text = "Find the entry point." })
  request(method, { operation = "wait", id = "finish-parent" })
  request(method, { operation = "release", id = "finish-parent" })
  wait_until(function()
    return request("session.active.state.get").status.kind == "idle"
  end, "parent did not finish")
  local parent = request("session.active.state.get").session
  local child = request("session.active.agent.start", {
    operation_id = "manual-native", profile = "worker", access = "read", text = "Explain the entry point.",
  }).agent
  eq(child.selection.forked, true)
  eq(type(child.provider_thread_id), "string")
  eq(child.provider_thread_id ~= parent.provider_session_id, true)
  eq(request("session.active.state.get").session.provider_session_id, parent.provider_session_id)
  eq(host.stop(), true)
end

-- requires-forge-host
T["manual_child_reuses_its_conversation_after_history_changes"] = function()
  local request = mock_session_requests("agent-history")
  local snapshot = request("agent.profile.get")
  local function worker(settings)
    for _, source in ipairs(settings.sources) do
      if source.id == "builtin:worker" then return source end
    end
    error("Missing worker profile")
  end
  eq(worker(snapshot).history, "fork")
  local saved = request("agent.profile.save", { id = "builtin:worker", mode = snapshot.mode, history = "fresh" })
  eq(worker(saved).history, "fresh")
  eq(worker(saved).history_overridden, true)
  local params = { operation_id = "manual-history", profile = "worker", access = "read", text = "Inspect the workspace." }
  local first = request("session.active.agent.start", params)
  eq(first.command_result.id, params.operation_id)
  eq(first.agent.selection.forked, nil)
  eq(first.task.ordinal, 1)
  local reset = request("agent.profile.save", { id = "builtin:worker", mode = snapshot.mode, reset_history = true })
  eq(worker(reset).history, "fork")
  eq(worker(reset).history_overridden, false)
  local replay = request("session.active.agent.start", params)
  eq(replay.agent.id, first.agent.id)
  eq(replay.task.id, first.task.id)
  local next_assignment = request("session.active.agent.followup", {
    operation_id = "continue-history", target = first.agent.id, message = "Summarize the result.",
  })
  eq(next_assignment.command_result.id, "continue-history")
  eq(next_assignment.task.ordinal, 2)
  eq(next_assignment.agent.id, first.agent.id)
  eq(next_assignment.task.id ~= first.task.id, true)
  eq(host.stop(), true)
end

-- requires-forge-host
T["question_answer_opens_new_exchange_once"] = function()
  local request = mock_session_requests("answer-opener")
  request("session.active.provider.mock_response", { operation = "script", script = {
    steps = { { kind = "tool_call", name = "question_ask", arguments = { questions = {
      { header = "Layout", question = "Which layout?", options = {} },
      { header = "Color", question = "Which color?", options = {} },
    } } } }, terminal = "completed",
  } })
  request("session.active.prompt.submit", { text = "Ask two optional questions." })
  local current
  wait_until(function()
    current = request("session.active.state.get")
    return current.status.kind == "idle" and current.questions and #current.questions.questions == 2
  end, "questions did not settle")
  local answers = {}
  for index, question in ipairs(current.questions.questions) do
    answers[#answers + 1] = { question_id = question.id, revision = question.content.revision,
      action = { kind = "answer", answer = { kind = "other", text = index == 1 and "Tabs" or "Blue" } } }
  end
  local held = request("session.active.provider.mock_response", { operation = "hold" })
  request("session.active.question.answer_batch", { operation_id = "answer-opener", answers = answers })
  request("session.active.provider.mock_response", { operation = "wait", id = held.id })
  local document = request("session.active.document", { operation = "open", document = "opener", view = "opener-view",
    width = { columns = 120, tabstop = 4 } }).transcript
  local expansion_sequence = 0
  local function assert_opener(snapshot, document_id)
    for _, block in ipairs(snapshot.block) do
      local node = block.metadata.node
      if node and node ~= vim.NIL and node.kind == "exchange" then
        expansion_sequence = expansion_sequence + 1
        request("session.active.document", { operation = "node", document = document_id,
          view = document_id == "opener" and "opener-view" or "reopened-view",
          sequence = expansion_sequence, node = node.id, generation = node.generation,
          action = "set_expansion", expanded = true, rows = 100,
          width = { columns = 120, tabstop = 4 } })
      end
    end
    snapshot = request("session.active.document", { operation = "snapshot", document = document_id })
    local heading, thought, count = nil, nil, 0
    for index, block in ipairs(snapshot.block) do
      for _, row in ipairs(block.text) do
        if row:find("Answered 2 questions", 1, true) then
          heading, count = index, count + 1
          eq(block.metadata.node.parent, nil)
        end
      end
      if block.metadata.node and block.metadata.node ~= vim.NIL and block.metadata.node.kind == "exchange" then thought = index end
    end
    eq(count, 1)
    eq(heading < thought, true)
  end
  assert_opener(document, "opener")
  request("session.active.provider.mock_response", { operation = "release", id = held.id })
  wait_until(function() return request("session.active.state.get").status.kind == "idle" end, "answer exchange did not settle")
  request("session.active.state.get")
  document = request("session.active.document", { operation = "snapshot", document = "opener" })
  assert_opener(document, "opener")
  request("session.active.document", { operation = "close", document = "opener" })
  document = request("session.active.document", { operation = "open", document = "reopened-opener", view = "reopened-view",
    width = { columns = 120, tabstop = 4 } }).transcript
  assert_opener(document, "reopened-opener")
  eq(host.stop(), true)
end

-- Both delivery forms preserve the same rendered question category.
local function verify_answered_question_group(batched)
  local workspace = temp.directory("answered-question-group")
  local started = host.start({ config = true })
  vim.fn.chdir(workspace)
  require("forge").setup({ harness = { provider = "mock" } })
  local client, session_id = started.client, nil
  local function request(method, params)
    local result, failure, done
    client.request({ session_id = session_id, method = method, params = params or {} }, function(value, error)
      result, failure, done = value, error, true
    end)
    wait_until(function() return done end, method .. " did not finish")
    eq(failure, nil)
    return result
  end
  local initialized, initialization_error
  client.session_initialize(function(result, failure) initialized, initialization_error = result, failure end)
  wait_until(function() return initialized or initialization_error end, "Harness did not initialize", { timeout_ms = 4000 })
  eq(initialization_error, nil)
  session_id = initialized.session.id
  local completed
  local unsubscribe = client.session_events_subscribe(function(event, payload, event_session_id)
    if event == "exchange_complete" and event_session_id == session_id then completed = payload end
  end)
  MiniTest.finally(function() pcall(unsubscribe) end)
  request("session.active.provider.mock_response", { operation = "script", script = {
    steps = { { kind = "tool_call", name = "question_ask", arguments = { wait = true, questions = {
      { header = "Layout", question = "Which layout?", options = {} },
      { header = "Color", question = "Which color?", options = {} },
    } } } }, terminal = "completed",
  } })
  request("session.active.prompt.submit", { text = "Ask about layout and color." })
  local current
  wait_until(function()
    current = request("session.active.state.get")
    return current.questions and #current.questions.questions == 2
  end, "MockProvider did not publish the question set")
  local decisions = {}
  for index, answer in ipairs({ "Tabs", "Blue" }) do
    local question = current.questions.questions[index]
    decisions[#decisions + 1] = { question_id = question.id, revision = question.content.revision,
      action = { kind = "answer", answer = { kind = "other", text = answer } } }
    if not batched then
      request("session.active.question.answer", { command = vim.tbl_extend("force", decisions[index], {
        operation_id = "answer-" .. index,
      }) })
    end
  end
  if batched then request("session.active.question.answer_batch", { operation_id = "answer-batch", answers = decisions }) end
  wait_until(function() return completed end, "question exchange did not complete")
  eq(completed.state, "complete")
  local document = request("session.active.document", { operation = "open", document = "questions", view = "questions-view",
    width = { columns = 120, tabstop = 4 } }).transcript
  for _, block in ipairs(document.block) do
    local node = block.metadata.node
    if node and node ~= vim.NIL and node.kind == "exchange" then
      request("session.active.document", { operation = "node", document = "questions", view = "questions-view",
        sequence = 1, node = node.id, generation = node.generation, action = "set_expansion", expanded = true,
        rows = 100, width = { columns = 120, tabstop = 4 } })
      break
    end
  end
  document = request("session.active.document", { operation = "snapshot", document = "questions" })
  local text = vim.json.encode(document)
  local _, headings = text:gsub("Answered %d+ questions?", "")
  eq(headings, 1)
  eq(text:find("Answered 2 questions", 1, true) ~= nil, true)
  local answer_group
  for _, block in ipairs(document.block) do
    if vim.json.encode(block):find("Answered 2 questions", 1, true) then
      answer_group = block.metadata.node
      eq(answer_group.display, "heading")
      eq(vim.json.encode(block.metadata.decoration):find("ForgeHarnessPrompt", 1, true) ~= nil, true)
    end
  end
  eq(type(answer_group), "table")
  request("session.active.document", { operation = "node", document = "questions", view = "questions-view",
    sequence = 2, node = answer_group.id, generation = answer_group.generation,
    action = "set_expansion", expanded = true, rows = 100, width = { columns = 120, tabstop = 4 } })
  document = request("session.active.document", { operation = "snapshot", document = "questions" })
  local rows = {}
  for _, block in ipairs(document.block) do
    for _, row in ipairs(block.text) do rows[#rows + 1] = row end
  end
  text = table.concat(rows, "\n")
  for _, answer in ipairs({ "Tabs", "Blue" }) do
    local _, copies = text:gsub("You answered: " .. answer, "")
    eq(copies, 1)
  end
  eq(host.stop(), true)
end

-- requires-forge-host
T["answered_questions_share_one_transcript_group"] = function()
  verify_answered_question_group(false)
end

-- requires-forge-host
T["batched_answers_share_one_transcript_group"] = function()
  verify_answered_question_group(true)
end

-- A prompt submitted to an idle session starts its turn at once, so it never belongs in the
-- "Queued follow-up inputs" section; showing it there opened the status split for one frame. A
-- prompt that does wait keeps its row from the moment it is queued until its own turn shows it,
-- and the session never reports idle in between, because either gap closed the split and reopened
-- it. Every input render is sampled, since the coalesced screen render shows only some of them.
-- requires-forge-host
T["submitted_prompts_stage_without_a_flash_or_a_gap"] = function()
  local workspace = temp.directory("staging-continuity")
  vim.fn.writefile({ vim.json.encode({ checks = vim.empty_dict() }) }, workspace .. "/.forge.json")
  host.start({ config = true })
  local mock_provider = dofile("nvim/lua/forge/tests/support/mock_provider.lua")
  local session = require("forge.session")
  local diagnostics = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  vim.fn.chdir(workspace)
  require("forge").setup({ diff_logging = false, harness = { provider = "mock" } })
  require("forge.views.harness").open()
  local state = session.harness
  MiniTest.finally(function()
    pcall(require("forge.views.harness.workspace").release, session.harness)
    if session.harness.presentation then pcall(session.harness.presentation.close) end
  end)
  wait_until(function()
    return state.ready and state.session ~= nil and state.presentation and state.presentation.ready
      and state.input ~= nil
  end, "Harness did not start", { timeout_ms = 4000 })
  local controller = require("forge.views.harness.controller")
  local function status_text()
    local status = state.presentation.status_view
    return status and vim.api.nvim_buf_is_valid(status.buffer) and buffer.text(status.buffer) or ""
  end
  local function texts(entries)
    return vim.tbl_map(function(entry) return entry.text end, entries)
  end
  local samples = {}
  local changed = state.input.changed
  state.input.changed = function()
    samples[#samples + 1] = { queue = texts(state.queue), handoff = texts(state.pending_handoff),
      status = state.status and state.status.kind or "idle" }
    changed()
  end

  local first = mock_provider.hold(state.session.id)
  buffer.set(state.composer_buf, { "Start the task" })
  controller.submit()
  eq(first:wait().prompt, "Start the task")
  wait_until(function()
    return buffer.find_row(state.transcript_buf, "Start the task") ~= nil
  end, "the admitted prompt did not reach the transcript")
  wait_until(function() return #state.pending_submit == 0 end, "the started prompt never left the input projection")
  for _, sample in ipairs(samples) do
    eq(sample.handoff, {})
  end
  eq(status_text():find("Queued follow-up inputs", 1, true), nil)

  local second = mock_provider.hold(state.session.id)
  buffer.set(state.composer_buf, { "Then summarize it" })
  controller.queue_submit()
  -- The local draft is staged before the host commits it; the hand-off needs the committed entry.
  wait_until(function()
    return #state.queue == 1 and not state.queue[1].local_only
      and status_text():find("Then summarize it", 1, true) ~= nil
  end, "the queued follow-up never reached the status section")
  local status = state.presentation.status_view
  local queue_row = assert(buffer.find_row(status.buffer, "Queued follow-up inputs"))
  local working_row = assert(buffer.find_row(status.buffer, "Working"))
  eq(queue_row < working_row, true)
  local spinner = vim.api.nvim_buf_get_extmark_by_id(status.buffer, status.animation_namespace, 1, {})
  eq(spinner[1], working_row - 1)
  samples = {}
  first:release()
  eq(second:wait().prompt, "Then summarize it")
  wait_until(function() return #state.pending_handoff == 0 and #state.queue == 0 end,
    "the started follow-up never left the input projection")
  -- The row leaves once, at the acceptance that follows the transcript row, and never returns.
  local handed_off, left = false, false
  for _, sample in ipairs(samples) do
    local staged = vim.list_extend(vim.list_slice(sample.handoff), sample.queue)
    if #staged == 0 then left = true else eq({ left, staged }, { false, { "Then summarize it" } }) end
    handed_off = handed_off or #sample.handoff == 1
    eq(sample.status ~= "idle", true)
  end
  eq({ handed_off, left }, { true, true })
  wait_until(function()
    return buffer.text(state.transcript_buf):find("Then summarize it", 1, true) ~= nil
      and status_text():find("Queued follow-up inputs", 1, true) == nil
  end, "the started follow-up stayed in the status section")
  second:release()
  wait_until(function()
    return state.status.kind == "idle" and not require("forge.views.harness.activity").busy(state)
  end, "the follow-up turn did not settle")
  diagnostics:assert_none()
  eq(host.stop(), true)
end

-- requires-forge-host
T["idle_prompt_uses_the_transcript_renderer_from_its_first_render"] = function()
  local workspace = temp.directory("prompt-rendering")
  vim.fn.writefile({ vim.json.encode({ checks = vim.empty_dict() }) }, workspace .. "/.forge.json")
  local client = host.start({ config = true }).client
  vim.fn.chdir(workspace)
  require("forge").setup({ diff_logging = false, harness = { provider = "mock" } })
  require("forge.views.harness").open()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  wait_until(function()
    return state.ready and state.session and state.presentation and state.presentation.ready
      and state.input and state.activity and state.activity.phase == "idle"
  end, "Harness did not start", { timeout_ms = 4000 })

  local function submit(lines)
    local transcript = buffer.lines(state.transcript_buf)
    buffer.set(state.composer_buf, lines)
    controller.submit()
    eq(buffer.lines(state.transcript_buf), transcript)
    local marks = vim.api.nvim_buf_get_extmarks(state.transcript_buf, -1, 0, -1, { details = true })
    eq(vim.iter(marks):any(function(mark)
      return mark[4].virt_lines ~= nil and vim.inspect(mark[4].virt_lines):find(lines[1], 1, true) ~= nil
    end), false)
    eq(buffer.text(state.composer_buf), "")
  end

  submit({ "First prompt" })
  wait_until(function()
    return state.status.kind == "idle" and state.activity.phase == "idle" and #state.pending_submit == 0
      and buffer.find_row(state.transcript_buf, "Mock response: First prompt") ~= nil
  end, "The first exchange did not settle")

  eq(buffer.find_row(state.transcript_buf, "● First prompt") ~= nil, true)
  buffer.set(state.composer_buf, { "/write" })
  controller.submit()
  wait_until(function() return state.access_abbreviation == "rx" end, "The read-only scope did not commit")

  local function mock(params)
    local done, failure
    client.request({ session_id = state.session.id, method = "session.active.provider.mock_response", params = params },
      function(_, error) done, failure = true, error end)
    wait_until(function() return done end, "Mock provider did not " .. params.operation, { timeout_ms = 4000 })
    eq(failure, nil)
  end
  mock({ operation = "script", script = { acceptance = "after_response", steps = {
    { kind = "barrier", id = "read-only-before-acceptance" },
    { kind = "message", content = "response", text = "Read-only response" },
  }, terminal = "completed" } })
  submit({ "Next prompt", "Continuation" })
  local message_id = state.pending_submit[1].id
  mock({ operation = "wait", id = "read-only-before-acceptance" })
  local transcript = state.presentation.transcript
  local prompt, prompt_id
  wait_until(function()
    for id, block in pairs(transcript.block) do
      if block.metadata.prompt_input_id == message_id then prompt, prompt_id = block, id return true end
    end
  end, "The admitted prompt did not render while the provider was held")
  eq(prompt.metadata.marker_highlight, "ForgeHarnessReadOnlyPrompt")
  local prompt_row = assert(buffer.find_row(state.transcript_buf, "Next prompt"))
  eq(vim.list_slice(buffer.lines(state.transcript_buf), prompt_row - 1, prompt_row + 1),
    { "", "● Next prompt", "Continuation" })
  eq(prompt.metadata.layout.indent, 2)
  eq(prompt.metadata.layout.marker, { text = "●", capture = "ForgeHarnessPrompt" })
  local marks = vim.api.nvim_buf_get_extmarks(state.transcript_buf, transcript.namespace,
    { prompt_row - 1, 0 }, { prompt_row - 1, 0 }, { details = true, hl_name = true })
  eq(vim.iter(marks):any(function(mark)
    return mark[4].hl_group == "ForgeHarnessReadOnlyPrompt"
      and mark[4].end_row == prompt_row + 1 and mark[4].end_col == 0
  end), true)
  mock({ operation = "release", id = "read-only-before-acceptance" })
  wait_until(function()
    return state.status.kind == "idle" and buffer.find_row(state.transcript_buf, "Read-only response") ~= nil
  end, "The read-only exchange did not settle")
  eq(transcript.block[prompt_id].metadata.marker_highlight, "ForgeHarnessReadOnlyPrompt")
  eq(host.stop(), true)
end

-- A long finished exchange that hands off to a queued follow-up stays at the tail while the
-- composer follows the stream. Revealing its prompt at the top of the window, as a final
-- settlement does, moved the transcript up and back down within a tenth of a second.
-- requires-forge-host
T["queued_hand_off_never_reveals_the_finished_prompt"] = function()
  vim.o.lines, vim.o.columns = 30, 80
  local workspace = temp.directory("hand-off-reveal")
  vim.fn.writefile({ vim.json.encode({ checks = vim.empty_dict() }) }, workspace .. "/.forge.json")
  host.start({ config = true })
  local mock_provider = dofile("nvim/lua/forge/tests/support/mock_provider.lua")
  local session = require("forge.session")
  local diagnostics = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  vim.fn.chdir(workspace)
  require("forge").setup({ diff_logging = false, harness = { provider = "mock" } })
  -- The reveal owns the move, so the top row is sampled after each of its publications.
  local top_lines
  local Reveal = require("forge.views.harness.response_reveal")
  local publish = Reveal.publish
  Reveal.publish = function(self, document, views, reset, handoff)
    publish(self, document, views, reset, handoff)
    if not top_lines then return end
    local top = vim.fn.line("w0", session.harness.transcript_win)
    top_lines[#top_lines + 1] = vim.api.nvim_buf_get_lines(document.buffer, top - 1, top, false)[1]
  end
  require("forge.views.harness").open()
  local state = session.harness
  MiniTest.finally(function()
    pcall(require("forge.views.harness.workspace").release, session.harness)
    if session.harness.presentation then pcall(session.harness.presentation.close) end
  end)
  wait_until(function()
    return state.ready and state.session ~= nil and state.presentation and state.presentation.ready
      and state.input ~= nil
  end, "Harness did not start", { timeout_ms = 4000 })
  local controller = require("forge.views.harness.controller")
  local function mock_response(params)
    local done, failure
    require("forge.client").request({ session_id = state.session.id, method = "session.active.provider.mock_response",
      params = params }, function(_, diagnostic) done, failure = true, diagnostic end)
    wait_until(function() return done end, "mock response " .. params.operation)
    assert(not failure, failure)
  end
  local paragraphs = {}
  for index = 1, 15 do paragraphs[index] = "Paragraph " .. index .. " of the long reply." end
  mock_response({ operation = "script", script = { steps = {
    { kind = "message", content = "response", text = table.concat(paragraphs, "\n\n") },
    { kind = "barrier", id = "long-reply-end" },
  }, terminal = "completed" } })
  buffer.set(state.composer_buf, { "Write the long reply" })
  controller.submit()
  mock_response({ operation = "wait", id = "long-reply-end" })
  wait_until(function()
    return buffer.text(state.transcript_buf):find("Paragraph 15 of the long reply.", 1, true) ~= nil
  end, "the long reply never reached the transcript")
  local follow_up = mock_provider.hold(state.session.id)
  buffer.set(state.composer_buf, { "Then reply briefly" })
  controller.queue_submit()
  wait_until(function() return #state.queue == 1 and not state.queue[1].local_only end,
    "the queued follow-up never reached the host")
  eq(vim.api.nvim_get_current_win(), state.composer_win)
  top_lines = {}
  mock_response({ operation = "release", id = "long-reply-end" })
  eq(follow_up:wait().prompt, "Then reply briefly")
  wait_until(function()
    return buffer.text(state.transcript_buf):find("Then reply briefly", 1, true) ~= nil
      and not state.presentation.syncing and not state.presentation.pending
  end, "the follow-up never reached the transcript")
  eq(#top_lines > 0, true)
  for _, line in ipairs(top_lines) do
    eq(line:find("Write the long reply", 1, true), nil)
  end
  follow_up:release()
  wait_until(function()
    return state.status.kind == "idle" and not require("forge.views.harness.activity").busy(state)
  end, "the follow-up turn did not settle")
  diagnostics:assert_none()
  eq(host.stop(), true)
end

-- While the composer follows a stream, every committed revision keeps the rows the previous one
-- showed at the tail of the live exchange. A revision that dropped a tail row for one frame and
-- restored it in the next bounced the followed view up and back.
-- requires-forge-host
T["first_reply_never_drops_a_tail_row_between_revisions"] = function()
  vim.o.lines, vim.o.columns = 30, 80
  local workspace = temp.directory("first-reply-tail")
  vim.fn.writefile({ vim.json.encode({ checks = vim.empty_dict() }) }, workspace .. "/.forge.json")
  host.start({ config = true })
  local session = require("forge.session")
  local diagnostics = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  vim.fn.chdir(workspace)
  require("forge").setup({ diff_logging = false, harness = { provider = "mock" } })
  require("forge.views.harness").open()
  local state = session.harness
  MiniTest.finally(function()
    pcall(require("forge.views.harness.workspace").release, session.harness)
    if session.harness.presentation then pcall(session.harness.presentation.close) end
  end)
  wait_until(function()
    return state.ready and state.session ~= nil and state.presentation and state.presentation.ready
      and state.input ~= nil
  end, "Harness did not start", { timeout_ms = 4000 })
  local controller = require("forge.views.harness.controller")
  local function mock_response(params)
    local done, failure
    require("forge.client").request({ session_id = state.session.id, method = "session.active.provider.mock_response",
      params = params }, function(_, diagnostic) done, failure = true, diagnostic end)
    wait_until(function() return done end, "mock response " .. params.operation)
    assert(not failure, failure)
  end
  -- Each committed revision is sampled from the prompt down, which is what a followed window
  -- shows at its bottom.
  local samples = {}
  local replica = require("forge.buffer")
  local apply_patch, apply_snapshot = replica.apply_patch, replica.apply_snapshot
  local function sample(document)
    if document.buffer == state.transcript_buf then
      local lines = vim.api.nvim_buf_get_lines(document.buffer, 0, -1, false)
      local tail = {}
      for index = #lines, 1, -1 do
        table.insert(tail, 1, lines[index])
        if lines[index]:find("Explain the first reply", 1, true) then break end
      end
      samples[#samples + 1] = tail
    end
  end
  -- Patches and the snapshots of a full reflow both commit revisions the window can draw.
  replica.apply_patch = function(document, patch)
    local result = apply_patch(document, patch)
    sample(document)
    return result
  end
  replica.apply_snapshot = function(document, snapshot, render_source)
    local result = apply_snapshot(document, snapshot, render_source)
    sample(document)
    return result
  end
  -- Copilot streams prose before its role is known and names the phase only in the final
  -- snapshot, so the reply is unclassified while it arrives and classified at completion.
  local barriers, steps = {}, {
    { kind = "message", content = { reasoning = "summary" }, text = "Weighing the request" },
    { kind = "unclassified_message_start", item = "reply", text = "The first reply" },
  }
  local function barrier(id)
    barriers[#barriers + 1] = id
    steps[#steps + 1] = { kind = "barrier", id = id }
  end
  barrier("after-start")
  steps[#steps + 1] = { kind = "message_delta", item = "reply", text = " begins here." }
  barrier("after-first-delta")
  -- The reply grows past the folded preview while it streams, one paragraph per delta.
  for paragraph = 1, 8 do
    -- Copilot's concise reasoning stream interleaves with the message it accompanies.
    steps[#steps + 1] = { kind = "message", content = { reasoning = "summary" }, text = "Checking paragraph " .. paragraph }
    steps[#steps + 1] = { kind = "message_delta", item = "reply",
      text = "\n\nParagraph " .. paragraph .. " of the streamed reply." }
    barrier("after-paragraph-" .. paragraph)
  end
  steps[#steps + 1] = { kind = "message_completion", item = "reply", content = "response" }
  barrier("after-reply")
  mock_response({ operation = "script", script = { steps = steps, terminal = "completed" } })
  buffer.set(state.composer_buf, { "Explain the first reply" })
  controller.submit()
  for _, barrier in ipairs(barriers) do
    mock_response({ operation = "wait", id = barrier })
    wait_until(function()
      return not state.presentation.syncing and not state.presentation.pending and not state.presentation.applying
    end, "the transcript never settled at " .. barrier)
    local paragraph = barrier:match("^after%-paragraph%-(%d+)$")
    if paragraph then
      wait_until(function()
        return buffer.text(state.transcript_buf):find("Paragraph " .. paragraph .. " of the streamed reply.", 1, true) ~= nil
      end, "streamed paragraph " .. paragraph .. " never reached the transcript")
    end
    if barrier ~= "after-reply" then mock_response({ operation = "release", id = barrier }) end
  end
  wait_until(function()
    return buffer.text(state.transcript_buf):find("The first reply begins here.", 1, true) ~= nil
  end, "the first reply never reached the transcript")
  replica.apply_patch, replica.apply_snapshot = apply_patch, apply_snapshot
  -- The samples reach the reply, so the comparison below covers its arrival.
  eq(table.concat(samples[#samples], "\n"):find("The first reply begins here.", 1, true) ~= nil, true)
  -- A row present in one revision stays in the next, so the tail grows or changes in place.
  local first = 1
  while first <= #samples and #samples[first] <= 1 do first = first + 1 end
  for index = first + 1, #samples do
    local previous, current = samples[index - 1], samples[index]
    if #current < #previous then
      error(("revision %d dropped tail rows:\n%s\n--- became ---\n%s"):format(index,
        table.concat(previous, "\n"), table.concat(current, "\n")))
    end
  end
  mock_response({ operation = "release", id = "after-reply" })
  wait_until(function()
    return state.status.kind == "idle" and not require("forge.views.harness.activity").busy(state)
  end, "the reply turn did not settle")
  diagnostics:assert_none()
  eq(host.stop(), true)
end

-- requires-forge-host
T["completion_reveals_exchange_after_progress_folds"] = function()
  local workspace = temp.directory("stable-transcript")
  vim.fn.writefile({ vim.json.encode({ checks = vim.empty_dict() }) }, workspace .. "/.forge.json")
  host.start({ config = true })
  vim.fn.chdir(workspace)
  require("forge").setup({ diff_logging = false, harness = { provider = "mock" } })
  require("forge.views.harness").open()
  local state = require("forge.session").harness
  MiniTest.finally(function()
    pcall(require("forge.views.harness.workspace").release, state)
    if state.presentation then pcall(state.presentation.close) end
  end)
  wait_until(function() return state.ready and state.presentation and state.presentation.ready and state.input end,
    "Harness did not start")
  local function mock(params)
    local done, failure
    require("forge.client").request({ session_id = state.session.id, method = "session.active.provider.mock_response",
      params = params }, function(_, diagnostic) done, failure = true, diagnostic end)
    wait_until(function() return done end, "mock " .. params.operation)
    eq(failure, nil)
  end
  local function settled()
    return not state.presentation.syncing and not state.presentation.pending and not state.presentation.applying
  end
  mock({ operation = "script", script = { steps = {
    { kind = "message", content = "response", text = ("Earlier history.\n\n"):rep(20) .. "History end." },
  }, terminal = "completed" } })
  buffer.set(state.composer_buf, { "Previous exchange" })
  vim.api.nvim_set_current_win(state.composer_win)
  require("forge.views.harness.controller").submit()
  wait_until(function() return buffer.text(state.transcript_buf):find("History end.", 1, true)
    and settled() and state.presentation.status_view.content and #state.presentation.status_view.content.lines == 0 end,
    "history did not settle")
  mock({ operation = "script", script = { steps = {
    { kind = "message", content = "commentary", text = ("Progress paragraph.\n\n"):rep(4) .. "Progress end." },
    { kind = "barrier", id = "expanded" },
    { kind = "message", content = "response", text = "Finished response." },
  }, terminal = "completed" } })
  buffer.set(state.composer_buf, { "Keep this prompt still" })
  vim.api.nvim_set_current_win(state.composer_win)
  require("forge.views.harness.controller").submit()
  mock({ operation = "wait", id = "expanded" })
  wait_until(function() return buffer.text(state.transcript_buf):find("Progress end.", 1, true) and settled() end,
    "expanded progress did not render")
  local function prompt_screen_row()
    for row, line in ipairs(buffer.lines(state.transcript_buf)) do
      if line:find("Keep this prompt still", 1, true) then
        local top = vim.fn.line("w0", state.transcript_win)
        if row < top then return 0 end
        return vim.api.nvim_win_text_height(state.transcript_win, { start_row = top - 1, end_row = row - 1 }).all
      end
    end
  end
  local before = prompt_screen_row()
  assert(before and before > 0, "prompt must be visible before folding")
  local height = vim.api.nvim_win_get_height(state.transcript_win)
  mock({ operation = "release", id = "expanded" })
  wait_until(function()
    return buffer.text(state.transcript_buf):find("Finished response.", 1, true)
      and not buffer.text(state.transcript_buf):find("Progress end.", 1, true)
      and state.status.kind == "idle" and settled()
  end, "progress did not fold")
  assert(prompt_screen_row() > before, "completion must bottom-align the shortened exchange")
  eq(vim.fn.line("w0", state.transcript_win),
    require("forge.views.harness.layout").maximum_content_topline(state.transcript_buf, state.transcript_win))
  eq(vim.api.nvim_win_get_height(state.transcript_win), height)
  eq(host.stop(), true)
end

-- A followed transcript that started inside a wrapped line bounced between that partial row and
-- the paragraph start on every update while the composer stayed in Insert mode. The transcript
-- window positions in whole lines, so its view only ever moves forward while a paragraph grows.
-- requires-forge-host
T["followed_transcript_view_only_moves_forward_while_a_wrapped_paragraph_grows"] = function()
  vim.o.lines, vim.o.columns = 24, 60
  -- An earlier Harness tab or the user's own setting can leave smooth scrolling on globally.
  local global_smoothscroll = vim.go.smoothscroll
  MiniTest.finally(function() vim.go.smoothscroll = global_smoothscroll end)
  vim.go.smoothscroll = true
  local workspace = temp.directory("wrapped-tail")
  vim.fn.writefile({ vim.json.encode({ checks = vim.empty_dict() }) }, workspace .. "/.forge.json")
  host.start({ config = true })
  local session = require("forge.session")
  vim.fn.chdir(workspace)
  require("forge").setup({ diff_logging = false, harness = { provider = "mock" } })
  require("forge.views.harness").open()
  local state = session.harness
  MiniTest.finally(function()
    pcall(vim.cmd.stopinsert)
    pcall(require("forge.views.harness.workspace").release, session.harness)
    if session.harness.presentation then pcall(session.harness.presentation.close) end
  end)
  wait_until(function()
    return state.ready and state.session ~= nil and state.presentation and state.presentation.ready
      and state.input ~= nil
  end, "Harness did not start", { timeout_ms = 4000 })
  eq(vim.wo[state.transcript_win].smoothscroll, false)
  local function mock_response(params)
    local done, failure
    require("forge.client").request({ session_id = state.session.id, method = "session.active.provider.mock_response",
      params = params }, function(_, diagnostic) done, failure = true, diagnostic end)
    wait_until(function() return done end, "mock response " .. params.operation)
    assert(not failure, failure)
  end
  local barriers, steps = {}, {
    { kind = "unclassified_message_start", item = "reply", text = "Growing reply begins" },
  }
  for chunk = 1, 24 do
    steps[#steps + 1] = { kind = "message_delta", item = "reply",
      text = (" chunk %02d widens the one paragraph that keeps wrapping"):format(chunk) }
    barriers[#barriers + 1] = "after-chunk-" .. chunk
    steps[#steps + 1] = { kind = "barrier", id = barriers[#barriers] }
  end
  steps[#steps + 1] = { kind = "message_completion", item = "reply", content = "response" }
  mock_response({ operation = "script", script = { steps = steps, terminal = "completed" } })
  buffer.set(state.composer_buf, { "Write one long paragraph" })
  vim.api.nvim_set_current_win(state.composer_win)
  require("forge.views.harness.controller").submit()
  local function observe_growth()
    eq(vim.fn.mode(), "i")
    local previous
    for index, barrier in ipairs(barriers) do
      mock_response({ operation = "wait", id = barrier })
      local marker = ("chunk %02d"):format(index)
      wait_until(function()
        return buffer.text(state.transcript_buf):find(marker, 1, true) ~= nil
          and not state.presentation.syncing and not state.presentation.pending and not state.presentation.applying
      end, "the transcript never showed " .. marker)
      vim.cmd("redraw")
      local view = vim.api.nvim_win_call(state.transcript_win, vim.fn.winsaveview)
      local current = { view.topline, view.skipcol }
      if previous and (current[1] < previous[1] or current[1] == previous[1] and current[2] < previous[2]) then
        error(("the transcript view moved back at %s: %s after %s"):format(barrier, vim.inspect(current), vim.inspect(previous)))
      end
      previous = current
      mock_response({ operation = "release", id = barrier })
    end
    eq(vim.fn.mode(), "i")
  end
  local observed, failure
  vim.keymap.set("i", "<F24>", function()
    observed, failure = xpcall(observe_growth, debug.traceback)
  end, { buffer = state.composer_buf })
  -- Queue the exit with the insert-mode observation so headless Neovim never reads stdin.
  keymap.feed("A<F24><Esc>")
  assert(observed, failure or "the insert-mode observation did not run")
  eq(vim.go.smoothscroll, true)
  eq(host.stop(), true)
end

-- requires-forge-host
T["steer_keeps_harness_commands_in_the_composer"] = function()
  local workspace = temp.directory("steer-command")
  vim.fn.writefile({ vim.json.encode({ checks = vim.empty_dict() }) }, workspace .. "/.forge.json")
  host.start({ config = true })
  local session = require("forge.session")
  vim.fn.chdir(workspace)
  require("forge").setup({ diff_logging = false, harness = { provider = "mock" } })
  require("forge.views.harness").open()
  local state = session.harness
  MiniTest.finally(function()
    pcall(require("forge.views.harness.workspace").release, state)
    if state.presentation then pcall(state.presentation.close) end
  end)
  wait_until(function()
    return state.ready and state.session ~= nil and state.presentation and state.presentation.ready
  end, "Harness did not start", { timeout_ms = 1500 })

  buffer.set(state.composer_buf, { "/goal resume Use the existing task" })
  require("forge.views.harness.controller").steer_submit()
  eq(buffer.text(state.composer_buf), "/goal resume Use the existing task")
  eq(#state.pending_submit, 0)
end

-- An acknowledged steer has reached the provider but not the model. MockProvider consumes
-- steering only when its held response begins, so until then the message belongs in the
-- "Steering active turn" status section, and the transcript row appears at consumption.
-- Saved exchange metadata records acceptance. The live status tracks consumption.
local function has_saved_steer(exchange, text)
  for _, node in ipairs(exchange.node_list or {}) do
    if node.kind == "exchange_input" and node.prompt.text == text then return true end
  end
  return false
end

-- requires-forge-host
T["steering_waits_for_consumption"] = function()
  local workspace = temp.directory("steering-consumption")
  vim.fn.writefile({ vim.json.encode({ checks = vim.empty_dict() }) }, workspace .. "/.forge.json")
  local client = host.start({ config = true }).client
  local mock_provider = dofile("nvim/lua/forge/tests/support/mock_provider.lua")
  local session = require("forge.session")
  local diagnostics = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local function transcript_text()
    local current = session.harness
    return current.transcript_buf and vim.api.nvim_buf_is_valid(current.transcript_buf)
      and buffer.text(current.transcript_buf) or ""
  end
  local function status_text()
    local status = session.harness.presentation and session.harness.presentation.status_view
    return status and vim.api.nvim_buf_is_valid(status.buffer) and buffer.text(status.buffer) or ""
  end
  local wait_options = { timeout_ms = 1500, context = function()
    return "transcript:\n" .. transcript_text() .. "\nstatus:\n" .. status_text()
  end }
  vim.fn.chdir(workspace)
  require("forge").setup({ diff_logging = false, harness = { provider = "mock" } })
  require("forge.views.harness").open()
  local state = session.harness
  MiniTest.finally(function()
    pcall(require("forge.views.harness.workspace").release, session.harness)
    if session.harness.presentation then pcall(session.harness.presentation.close) end
  end)
  wait_until(function()
    return state.ready and state.session ~= nil and state.presentation and state.presentation.ready
  end, "Harness did not start", wait_options)
  local controller = require("forge.views.harness.controller")
  local activity = require("forge.views.harness.activity")
  local steer_text = "Prefer the shortest answer"
  ---Report the acknowledged steer exactly once, in the status section, and not in the transcript.
  local function waiting_in_status()
    local status = status_text()
    local section = status:find("Steering active turn", 1, true)
    local _, occurrences = status:gsub(vim.pesc(steer_text), "")
    return #session.harness.pending_steer == 0 and section ~= nil and occurrences == 1
      and status:find(steer_text, section, true) ~= nil and not transcript_text():find(steer_text, 1, true)
  end

  local function request(method, params)
    local result, failure, done
    client.request({ session_id = state.session.id, method = method, params = params },
      function(value, error) result, failure, done = value, error, true end)
    wait_until(function() return done end, method .. " did not finish", wait_options)
    eq(failure, nil)
    return result
  end
  local function mock_response(params) return request("session.active.provider.mock_response", params) end
  -- The response starts at the hold, where the mock consumes steering, and the scripted barrier
  -- then keeps the turn live so the consumed row is visible before the response exists.
  mock_response({ operation = "script", script = { steps = {
    { kind = "barrier", id = "after-consumption" },
    { kind = "message", content = "response", text = "Short answer" },
  }, terminal = "completed" } })
  local hold = mock_provider.hold(state.session.id)
  buffer.set(state.composer_buf, { "Start the task" })
  controller.submit()
  eq(hold:wait().prompt, "Start the task")
  buffer.set(state.composer_buf, { steer_text })
  controller.steer_submit()
  wait_until(function()
    return waiting_in_status() and has_saved_steer(request("session.exchange.list", {})[1], steer_text)
  end, "the provider did not acknowledge the steer before consumption", wait_options)
  local status = status_text()
  eq(assert(status:find("Steering active turn", 1, true)) < assert(status:find("Working", 1, true)), true)
  eq(status:find("Queued follow-up inputs", 1, true), nil)

  -- Closing the panes and reopening the retained session keeps the steer waiting.
  vim.cmd("aboveleft new")
  vim.api.nvim_win_close(state.composer_win, true)
  vim.api.nvim_win_close(state.transcript_win, true)
  require("forge.views.harness").open()
  wait_until(function()
    local current = session.harness
    return current.initial_snapshot_pending == nil and current.presentation and current.presentation.ready
      and waiting_in_status()
  end, "reopening lost the waiting steer", wait_options)

  -- Let the editor redraw before transcript preparation resumes. A sync may yield here
  -- even when this small fixture would normally fit in one slice.
  local samples = {}
  local replica = require("forge.buffer")
  local apply_async = replica.apply_async
  local transcript = session.harness.presentation.transcript
  local status_view = session.harness.presentation.status_view
  local render, compositions, handoff_compositions = status_view.render, 0, nil
  stub(status_view, "render", function(...)
    compositions = compositions + 1
    return render(...)
  end)
  stub(replica, "apply_async", function(document, update, alive, done)
    if document ~= transcript then
      return apply_async(document, update, alive, done)
    end
    vim.schedule(function()
      local _, copies = (status_text() .. "\n" .. transcript_text()):gsub(vim.pesc(steer_text), "")
      samples[#samples + 1] = copies
      apply_async(document, update, alive, function(result)
        local before = compositions
        done(result)
        if not handoff_compositions and transcript_text():find(steer_text, 1, true) then
          handoff_compositions = compositions - before
        end
      end)
    end)
  end)
  hold:release()
  mock_response({ operation = "wait", id = "after-consumption" })
  wait_until(function()
    return transcript_text():find(steer_text, 1, true) ~= nil
      and not status_text():find("Steering active turn", 1, true)
  end, "consumption did not move the steer from status into the transcript", wait_options)
  replica.apply_async = apply_async
  eq(#samples > 0, true)
  for _, copies in ipairs(samples) do eq(copies, 1) end
  eq(handoff_compositions, 1)
  eq(transcript_text():find("Steering: " .. steer_text, 1, true), nil)
  assert(not transcript_text():find("Short answer", 1, true), "the response preceded its consumed steering")
  mock_response({ operation = "release", id = "after-consumption" })
  -- Settlement arrives on the session event stream, while the response reaches the transcript
  -- through a later `sync` read that `replica.apply_async` applies across loop iterations, so
  -- the turn can read as settled before its response is drawn.
  wait_until(function()
    return not activity.busy(session.harness) and transcript_text():find("Short answer", 1, true) ~= nil
  end, "the steered turn did not settle with its response rendered", wait_options)
  -- A settled exchange can fold the consumed steer with the activity that preceded its answer.
  wait_until(function()
    local presentation = session.harness.presentation
    if presentation.syncing or presentation.pending or presentation.applying then return false end
    local sequence = presentation.transcript.sequence
    for index = 0, sequence:count() - 1 do
      local node = sequence:at(index).entry.metadata.node
      if node and node ~= vim.NIL and node.display == "heading"
        and (node.kind == "exchange" or node.kind == "thought") then
        presentation.set_section(node.id, true, false)
        return false
      end
    end
    return true
  end, "the steered exchange's activity did not expand", wait_options)
  local steering_rows = {}
  local answer_row
  for row, line in ipairs(buffer.lines(session.harness.transcript_buf)) do
    if line:find(steer_text, 1, true) then steering_rows[#steering_rows + 1] = row end
    if not answer_row and line:find("Short answer", 1, true) then answer_row = row end
  end
  eq(#steering_rows, 1)
  eq(steering_rows[1] < assert(answer_row), true)
  assert(not status_text():find("Steering active turn", 1, true),
    "consumed steering returned to the status section:\n" .. status_text())
  diagnostics:assert_none()
  eq(host.stop(), true)
end

-- requires-forge-host
T["interrupt_sends_acknowledged_steering_before_queued_follow_ups"] = function()
  local workspace = temp.directory("interrupt-steering")
  local evidence = dofile("nvim/lua/forge/tests/support/evidence_directory.lua")("interrupt-steering")
  vim.fn.writefile({ vim.json.encode({ checks = vim.empty_dict() }) }, workspace .. "/.forge.json")
  local client = host.start({ config = true, data = evidence.path .. "/data" }).client
  local mock_provider = dofile("nvim/lua/forge/tests/support/mock_provider.lua")
  local diagnostics = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  vim.fn.chdir(workspace)
  require("forge").setup({ diff_logging = false, harness_logging = true, harness = { provider = "mock" } })
  require("forge.views.harness").open()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local function status_text()
    local view = state.presentation and state.presentation.status_view
    return view and view.content and table.concat(view.content.lines, "\n") or ""
  end
  wait_until(function()
    return state.ready and state.session and state.presentation and state.presentation.ready
  end, "Harness did not start", { timeout_ms = 10000, errors = diagnostics })
  local first = mock_provider.hold(state.session.id)
  buffer.set(state.composer_buf, { "Wait on the first turn" })
  controller.submit()
  eq(first:wait().prompt, "Wait on the first turn")
  local function exchanges()
    local done, result, failure
    require("forge.client").request({ session_id = state.session.id, method = "session.exchange.list", params = {} },
      function(value, error) done, result, failure = true, value, error end)
    wait_until(function() return done end, "exchange list did not arrive")
    eq(failure, nil)
    return result
  end
  local original = exchanges()[1].id
  eq(status_text():find("<C-i> interrupt", 1, true), nil)

  buffer.set(state.composer_buf, { "Ordinary follow-up" })
  controller.queue_submit()
  buffer.set(state.composer_buf, { "Prioritize this steer" })
  controller.steer_submit()
  wait_until(function()
    local status = status_text()
    return #state.pending_steer == 0 and status:find("Steering active turn", 1, true)
      and status:find("<C-i> interrupt", 1, true) and status:find("<C-c> cancel", 1, true)
  end, "acknowledged steering did not offer Interrupt")
  buffer.set(state.composer_buf, { "Then apply this clarification" })
  controller.steer_submit()
  wait_until(function()
    return #state.pending_steer == 0 and status_text():find("Then apply this clarification", 1, true)
      and has_saved_steer(exchanges()[1], "Then apply this clarification")
  end, "the second steer did not reach the status view")
  buffer.set(state.composer_buf, { "Keep my unsent draft" })

  wait_until(function()
    return state.activity and state.activity.foreground_id
  end, "the original foreground did not reach the editor", { errors = diagnostics })
  local original_foreground = state.activity.foreground_id
  local next_turn = mock_provider.hold(state.session.id)
  keymap.invoke("<C-i>", { window = state.composer_win })
  local arrived, failure
  client.request({ session_id = state.session.id, method = "session.active.provider.mock_response",
    params = { operation = "wait", id = next_turn.id } }, function(value, error) arrived, failure = value, error end)
  wait_until(function() return arrived or failure end, "the provider did not receive the replacement", {
    timeout_ms = 1600, errors = diagnostics, context = function() return evidence.path end,
  })
  eq(failure, nil)
  local replacement = arrived.prompt
  eq(replacement:find("Wait on the first turn", 1, true) ~= nil, true)
  local first_at = assert(replacement:find("Prioritize this steer", 1, true))
  local second_at = assert(replacement:find("Then apply this clarification", 1, true))
  eq(first_at < second_at, true)
  eq(select(2, replacement:gsub("<steering_message>", "")), 2)
  eq(buffer.text(state.composer_buf), "Keep my unsent draft")
  -- The provider reaches its barrier before the host necessarily saves its start event.
  local history
  wait_until(function()
    history = exchanges()
    return #history ~= 1 or #history[1].turn == 2
  end, "replacement invocation did not reach history", { context = function() return vim.inspect(history) end })
  eq(#history, 1)
  eq(history[1].id, original)
  eq(history[1].state, "running")
  eq(#history[1].turn, 2)
  local steers = {}
  for _, node in ipairs(history[1].node_list) do
    if node.kind == "exchange_input" then steers[#steers + 1] = node.prompt.text end
  end
  eq(steers, { "Prioritize this steer", "Then apply this clarification" })
  wait_until(function()
    -- Cancel targets the foreground visible to the editor, which can lag persisted history.
    local foreground = state.activity and state.activity.foreground_id
    return foreground and foreground ~= original_foreground
      and not status_text():find("<C-i> interrupt", 1, true)
      and vim.iter(state.queue):any(function(entry) return entry.text == "Ordinary follow-up" end)
  end, "the replacement foreground did not publish with the follow-up queued", { errors = diagnostics })

  keymap.invoke("<C-c>", { window = state.composer_win })
  wait_until(function() return state.input and state.input.suspended end, "Cancel did not pause the queue", { errors = diagnostics })
  eq(host.stop(), true)
  eq(evidence.release(true), nil)
end

-- requires-forge-host
T["cancel_during_steering_restart_prevents_replacement"] = function()
  local mock_provider = dofile("nvim/lua/forge/tests/support/mock_provider.lua")
  local workspace = temp.directory("cancel-steering-restart")
  vim.fn.writefile({ vim.json.encode({ checks = vim.empty_dict() }) }, workspace .. "/.forge.json")
  local client = host.start({ config = true }).client
  local diagnostics = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  vim.fn.chdir(workspace)
  require("forge").setup({ harness = { provider = "mock" } })
  require("forge.views.harness").open()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  wait_until(function() return state.ready and state.presentation and state.presentation.ready end, "session did not open",
    { timeout_ms = 10000, errors = diagnostics })
  local function rpc(method, params)
    local done, result, failure
    client.request({ session_id = state.session.id, method = method, params = params }, function(value, err)
      done, result, failure = true, value, err
    end)
    wait_until(function() return done end, method .. " did not finish")
    eq(failure, nil)
    return result
  end
  local function mock(params) return rpc("session.active.provider.mock_response", params) end
  mock({ operation = "script", script = { steps = {
    { kind = "collection_barrier", id = "collect" },
  }, terminal = "completed" } })
  -- The mock accepts steering only before its first response step.
  local hold = mock_provider.hold(state.session.id)
  buffer.set(state.composer_buf, { "Original request" })
  controller.submit()
  eq(hold:wait().prompt, "Original request")
  buffer.set(state.composer_buf, { "Pending clarification" })
  controller.steer_submit()
  wait_until(function()
    return state.activity and state.activity.foreground_id
      and #state.pending_steer == 0 and controller.can_interrupt_steering(state)
      and has_saved_steer(rpc("session.exchange.list", {})[1], "Pending clarification")
  end, "the original foreground did not publish with acknowledged steering", { errors = diagnostics })
  buffer.set(state.composer_buf, { "My draft" })
  controller.interrupt_turn()
  mock({ operation = "wait", id = "collect" })
  controller.cancel_turn()
  wait_until(function() return state.input.suspended end, "Cancel did not commit before releasing collection")
  mock({ operation = "release", id = "collect" })
  wait_until(function() return state.input.suspended and not state.stop_request_id and state.status.kind == "idle" end,
    "cancel did not settle the handoff")
  local history = rpc("session.exchange.list", {})
  eq(#history, 1)
  eq(history[1].state, "cancelled")
  eq(buffer.text(state.composer_buf), "My draft")
  -- Acknowledged steering belongs to the cancelled exchange, even without consumption.
  wait_until(function() return buffer.find_row(state.transcript_buf, "Pending clarification") end,
    "the cancelled exchange lost the acknowledged steer", { context = function()
      return buffer.text(state.transcript_buf)
    end })
  eq(host.stop(), true)
end

-- requires-forge-host
T["transcript_timeout_recovers_and_ignores_late_response"] = function()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local workspace = temp.directory("transcript-timeout")
  local client = host.start({ config = true }).client
  require("forge").setup({ harness = { provider = "mock" } })
  stub(require("forge.harness.provider_preference"), "load", function() return "mock" end)
  vim.fn.chdir(workspace)
  local state = require("forge.session").harness
  local errors = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  require("forge.views.harness").open()
  MiniTest.finally(function()
    pcall(require("forge.views.harness.workspace").release, state)
    if state.presentation then pcall(state.presentation.close) end
  end)
  wait_until(function() return state.presentation and state.presentation.ready
    and not state.presentation.syncing end, "Harness did not open", { errors = errors })
  local owner = state.presentation
  local timers = deferred.install({ 30000, 1000 })
  local request = client.request
  local held, delayed, hold = nil, nil, true
  mock_client.respond({ ["session.active.document"] = function(spec, callback)
    if spec.params.operation == "sync" and hold then
      hold = false
      held = callback
      request(spec, function(...) delayed = { ... } end)
    else request(spec, callback) end
  end }, { unknown = "record" })
  owner.sync()
  wait_until(function() return delayed ~= nil end, "host did not answer held sync")
  eq(owner.syncing, true)
  MiniTest.expect.no_error(function() timers.fire(30000) end)
  eq(owner.sync_failure ~= nil, true)
  timers.fire(1000)
  wait_until(function() return not owner.syncing and not owner.sync_failure end,
    "transcript did not recover after timeout", { errors = errors })
  local revision = owner.transcript.revision
  held(unpack(delayed))
  eq(owner.transcript.revision, revision)
  -- Restore real control requests while retaining deterministic presentation deadlines.
  stub(client, "request", request)
  buffer.set(state.composer_buf, { "Recovered transcript" })
  require("forge.views.harness.controller").submit()
  wait_until(function() return buffer.text(state.transcript_buf):find("Recovered transcript", 1, true)
    and not require("forge.views.harness.activity").busy(state) end,
    "MockProvider response did not reach recovered transcript", { errors = errors })
  eq(owner.failure, nil)
  errors:assert_none()
end

-- requires-forge-host
T["tabs_left_by_a_stopped_host_reconnect_from_their_own_view"] = function()
  local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
  local workspace = temp.directory("host-reconnect")
  local client = host.start({ config = true }).client
  require("forge").setup({ harness = { provider = "mock" } })
  stub(require("forge.harness.provider_preference"), "load", function() return "mock" end)
  vim.fn.chdir(workspace)
  local session = require("forge.session")
  local controller = require("forge.views.harness.controller")
  local errors = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  MiniTest.finally(function()
    for _, state in pairs(session.harness_by_id) do
      pcall(require("forge.views.harness.workspace").release, state)
      if state.presentation then pcall(state.presentation.close) end
    end
  end)
  local function live(state)
    return state.session and not state.host_error and not state.switching_provider
      and state.presentation and state.presentation.ready and not state.presentation.syncing
  end
  require("forge").open_harness()
  local first = session.harness
  wait_until(function() return live(first) end, "Harness did not open", { errors = errors })
  require("forge").new_harness_session()
  local second = session.harness
  wait_until(function() return second ~= first and live(second) end, "second session did not open", { errors = errors })
  local stopped = false
  client.host_stop(nil, function() stopped = true end)
  wait_until(function() return stopped end, "host did not stop")
  eq({ first.host_error ~= nil, second.host_error ~= nil }, { true, true })

  -- A submit from a view whose host stopped reconnects that view and keeps its draft unsent.
  buffer.set(second.composer_buf, { "draft kept across the reconnect" })
  controller.submit()
  wait_until(function() return live(second) end, "submit did not reconnect its view", { errors = errors })
  eq(buffer.text(second.composer_buf), "draft kept across the reconnect")

  -- `:ForgeHarness` in the other view reconnects it in place, without opening a tab.
  vim.api.nvim_set_current_tabpage(first.timeline_tab)
  local tab_count = #vim.api.nvim_list_tabpages()
  require("forge").open_harness()
  wait_until(function() return live(first) end, ":ForgeHarness did not reconnect its view", { errors = errors })
  eq(#vim.api.nvim_list_tabpages(), tab_count)
  buffer.set(first.composer_buf, { "Reconnected prompt" })
  controller.submit()
  wait_until(function() return buffer.text(first.transcript_buf):find("Reconnected prompt", 1, true)
    and not require("forge.views.harness.activity").busy(first) end,
    "reconnected view did not run a prompt", { errors = errors })
  errors:assert_none()
  eq(host.stop(), true)
end

-- requires-forge-host
T["undo_selection_previews_the_exchange_and_restores_the_timeline"] = function()
  local client = host.start({ config = true }).client
  vim.o.lines = 32
  require("forge").setup({ harness = { provider = "mock" }, picker = { max_height = 5 } })
  dofile("nvim/lua/forge/tests/support/stub.lua")(require("forge.harness.provider_preference"), "load",
    function() return "mock" end)
  vim.fn.chdir(temp.directory("undo-timeline"))
  require("forge").open_harness()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  local picker = require("forge.views.picker")
  local activity = require("forge.views.harness.activity")
  wait_until(function() return state.presentation and state.presentation.ready end, "Harness did not open")

  local first_prompt, latest_prompt = "First rollback prompt", "Latest rollback prompt"
  local response_end = "The end of the older response."
  local scripted, script_failure
  client.request({ session_id = state.session.id, method = "session.active.provider.mock_response", params = {
    operation = "script", script = { steps = { { kind = "message", content = "response",
      text = ("An earlier paragraph.\n\n"):rep(8) .. response_end } }, terminal = "completed" },
  } }, function(_, failure) scripted, script_failure = true, failure end)
  wait_until(function() return scripted end, "Mock response script did not install")
  eq(script_failure, nil)
  for index, prompt in ipairs({ first_prompt, "Second rollback prompt", "Third rollback prompt", latest_prompt }) do
    buffer.set(state.composer_buf, { prompt })
    controller.submit()
    wait_until(function()
      return not activity.busy(state)
        and buffer.find_row(state.transcript_buf, index == 1 and response_end or "Mock response: " .. prompt)
    end, "Mock turn did not finish")
  end
  wait_until(function() return not buffer.find_row(state.transcript_buf, response_end) end,
    "The oldest response should be folded")
  local document = state.presentation.transcript
  local heading = require("forge.buffer").locate(document, buffer.find_row(state.transcript_buf, "Thought") - 1, 0)
  eq(document.block[heading.block].metadata.layout.marker.capture, "ForgeHarnessThought")
  local function marked_rows()
    local namespace = vim.api.nvim_get_namespaces()["forge.harness.exchange_preview"]
    if not namespace then return {} end
    return vim.tbl_map(function(mark) return mark[2] + 1 end,
      vim.api.nvim_buf_get_extmarks(state.transcript_buf, namespace, 0, -1, {}))
  end
  local transcript = state.transcript_win
  local function view()
    return vim.api.nvim_win_call(transcript, vim.fn.winsaveview)
  end
  local function opening()
    return buffer.line(state.transcript_buf, view().lnum)
  end
  wait_until(function() return latest_exchange_settled(state.presentation) end,
    "latest exchange did not settle in the transcript")
  vim.api.nvim_win_set_cursor(transcript, { 1, 0 })
  vim.api.nvim_set_current_win(state.composer_win)
  local origin = view()
  buffer.set(state.composer_buf, { "/undo" })
  controller.submit()
  wait_until(function() return picker.is_open() end, "Undo picker did not open")
  local picker_window = vim.api.nvim_get_current_win()
  local picker_buffer = vim.api.nvim_win_get_buf(picker_window)
  local palette = require("theme.palette")
  local function foreground(group)
    return vim.api.nvim_get_hl(0, { name = group, link = false }).fg
  end
  eq(foreground("ForgeHarnessPrompt"), tonumber(palette.salmon:sub(2), 16))
  eq(foreground("ForgeHarnessReadOnlyPrompt"), tonumber(palette.green:sub(2), 16))
  eq(foreground("ForgeHarnessPickerSelected"), foreground("ForgeHarnessPrompt"))
  eq(foreground("ForgePickerSelected"), tonumber(palette.light_blue:sub(2), 16))
  eq(vim.wo[picker_window].winhighlight:find("ForgePickerSelected:ForgeHarnessPickerSelected", 1, true) ~= nil, true)
  eq(buffer.find_row(picker_buffer, "Time%s+Edits%s+Details", { pattern = true }) ~= nil, true)
  eq(buffer.find_row(picker_buffer, "Choice"), nil)
  vim.cmd.redraw()
  eq(opening():find(latest_prompt, 1, true) ~= nil, true, { fail_reason = "The initial choice should reveal its prompt" })
  local latest_row = buffer.find_row(picker_buffer, latest_prompt)
  local previous_row = buffer.find_row(picker_buffer, "Third rollback prompt")
  eq(latest_row ~= nil and previous_row ~= nil and previous_row < latest_row, true,
    { fail_reason = "The newest exchange should appear below the preceding exchange" })
  eq(buffer.line(picker_buffer, latest_row):match("^%s*%d+s%s") ~= nil, true,
    { fail_reason = "The host should supply the exchange duration" })
  eq(buffer.line(picker_buffer, latest_row):find("complete ·", 1, true), nil,
    { fail_reason = "Exchange details should omit execution status" })
  eq(vim.api.nvim_win_get_cursor(picker_window)[1], latest_row)
  eq(buffer.find_row(picker_buffer, first_prompt), nil)
  local prompt_screen_row = vim.fn.screenpos(transcript, view().lnum, 1).row
  eq(prompt_screen_row > 0 and prompt_screen_row < vim.fn.win_screenpos(picker_window)[1], true,
    { fail_reason = "The selected prompt should be visible above the picker" })
  local newest_transcript_row = view().lnum
  keymap.invoke("<Down>")
  eq(view().lnum, newest_transcript_row, { fail_reason = "Down should stop at the newest exchange" })
  keymap.invoke("<Up>")
  eq(view().lnum < newest_transcript_row, true)
  eq(opening():find("Third rollback prompt", 1, true) ~= nil, true)
  keymap.invoke("<Up>")
  keymap.invoke("<Up>")
  eq(opening():find(first_prompt, 1, true) ~= nil, true, { fail_reason = "Moving the selection should reveal the older prompt" })
  eq(vim.api.nvim_win_get_cursor(picker_window)[1], buffer.find_row(picker_buffer, first_prompt))
  eq(marked_rows(), { view().lnum }, { fail_reason = "Only the selected exchange's opening row should be highlighted" })
  wait_until(function() return buffer.find_row(state.transcript_buf, response_end) end,
    "Selecting the older exchange did not expand its response")
  eq(marked_rows(), { view().lnum })
  eq(vim.api.nvim_get_current_win(), picker_window)
  keymap.invoke("q")
  eq(marked_rows(), {})
  eq(buffer.find_row(state.transcript_buf, response_end) ~= nil, true)
  eq(view(), origin)
  eq(vim.api.nvim_get_current_win(), state.composer_win)

  buffer.set(state.composer_buf, { "/undo" })
  controller.submit()
  wait_until(function() return picker.is_open() end, "Undo picker did not reopen")
  keymap.invoke("<Up>")
  keymap.invoke("<Up>")
  keymap.invoke("<CR>")
  keymap.invoke("<Down>")
  keymap.invoke("<CR>")
  wait_until(function() return not buffer.find_row(state.transcript_buf, latest_prompt) end, "Rollback did not settle")
  eq(buffer.find_row(state.transcript_buf, "Mock response: Second rollback prompt") ~= nil, true,
    { fail_reason = "The selected exchange should stay in the timeline" })
  eq(buffer.find_row(state.transcript_buf, first_prompt) ~= nil, true)
  eq(buffer.find_row(state.transcript_buf, "Third rollback prompt"), nil)
  eq(buffer.line(state.composer_buf, 1), "Third rollback prompt")
end

local function usage_fixture(provider, lines)
  local session = require("forge.session")
  local state = session.new_harness_state()
  require("forge.infra.config").setup({})
  vim.o.columns = 150
  vim.o.lines = lines or 110
  state.transcript_buf, state.transcript_win, state.composer_buf, state.composer_win =
    require("forge.views.harness.layout").open("usage")
  state.session = { id = "usage-session", provider = provider, model = "default" }
  state.activity = { revision = 1, phase = "working", foreground_id = "existing-turn" }
  state.command_set = { order = {}, action_by_id = {} }
  session.select_harness(state)
  vim.api.nvim_set_current_win(state.composer_win)
  MiniTest.finally(function()
    if state.provider_usage_panel then pcall(state.provider_usage_panel.close) end
  end)
  buffer.set(state.composer_buf, { "/usage" })
  require("forge.views.harness.controller").submit()
  local window = vim.api.nvim_get_current_win()
  local host = require("forge.views.picker.layout").host_bounds({ state.transcript_win, state.composer_win })
  eq(vim.api.nvim_win_get_height(window), math.floor(host.height * 0.3) - 2)
  return state, window, vim.api.nvim_get_current_buf()
end

T["usage_draws_quota_and_earned_reset_counts"] = function()
  local now = os.time()
  local expiry = os.time({ year = 2030, month = 1, day = 5, hour = 12 })
  local requests = mock_client.respond({
    ["session.usage.tokens.get"] = vim.json.decode(table.concat(
      vim.fn.readfile("nvim/lua/forge/tests/fixtures/protocol/session-token-spend.json"), "\n")),
    ["session.active.provider.usage.get"] = {
      plan = "ChatGPT Pro",
      source = "queried",
      session_usage = { { amount = "12.4", unit = "credits", estimated = true } },
      groups = { { active = true, windows = {
        { id = "credits", label = "Credits", balance = { remaining = "42.125", unit = "credits" } },
        { label = "5-hour", duration_minutes = 300, remaining_fraction = 0.73, resets_at = now + 7200 },
        { label = "Weekly", duration_minutes = 10080, remaining_fraction = 0.61, resets_at = now + 172800 },
        { label = "Monthly" },
        { label = "Elapsed", remaining_fraction = 0.84, resets_at = now - 60 },
      } } },
      earned_resets = { available_count = 3, expiries = { expiry, vim.NIL, expiry + 3600 } },
    },
  })
  local state, panel_win, panel_buf = usage_fixture("codex")
  eq(require("forge.views.picker").is_open(), true)
  eq(requests[1].spec.session_id, "usage-session")
  eq(#requests, 1)
  eq(buffer.text(state.composer_buf), "")
  eq(#state.pending_submit, 0)
  eq(state.activity.foreground_id, "existing-turn")
  eq(buffer.find_row(panel_buf, "Codex · ChatGPT Pro") ~= nil, true)
  local lines = buffer.lines(panel_buf)
  eq(buffer.find_row(panel_buf, "Account limits") ~= nil, true)
  eq(buffer.find_row(panel_buf, "Session tokens"), nil)
  eq(buffer.find_row(panel_buf, "Provider session"), nil)
  local weekly_row = assert(buffer.find_row(panel_buf, "Weekly"))
  eq(lines[weekly_row]:find("61% left", 1, true) ~= nil, true)
  eq(lines[weekly_row]:find("Resets in", 1, true) ~= nil, true)
  local credits_row = assert(buffer.find_row(panel_buf, "Credits"))
  eq(weekly_row < credits_row, true)
  eq(lines[credits_row]:match("^%s+Credits%s+(.+)$"), "42.125 left")
  local reset_row = assert(buffer.find_row(panel_buf, "Resets in"))
  local reset_column = assert(lines[reset_row]:find("Resets in", 1, true))
  eq(vim.fn.strdisplaywidth(lines[reset_row]:sub(1, reset_column - 1)), #(lines[reset_row + 1]:match("^%s*") or ""))
  local earned_row = assert(buffer.find_row(panel_buf, "Earned resets"))
  eq(lines[earned_row - 1], "")
  eq(lines[earned_row]:match("^%s+Earned resets%s+(.+)$"), "3 available")
  eq(lines[earned_row + 1]:find("2 expire", 1, true), lines[earned_row]:find("3 available", 1, true))
  local monthly = assert(buffer.find_row(panel_buf, "Monthly"))
  eq(vim.trim(lines[monthly]), "Monthly")
  for _, text in ipairs({
    "███████░░░  73% left", "Awaiting refresh", "1 without a reported expiry",
  }) do
    eq(buffer.find_row(panel_buf, text) ~= nil, true)
  end
  eq(buffer.text(panel_buf):lower():find("unavailable", 1, true), nil)
  local winbar = vim.wo[state.transcript_win].winbar
  eq(winbar:find("73%", 1, true), nil)
  eq(winbar:find("resets available", 1, true), nil)
  local namespace = vim.api.nvim_get_namespaces().ForgePicker
  local tabs = assert(buffer.find_row(panel_buf, "[Overview]"))
  for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(panel_buf, namespace, 0, -1, { details = true })) do
    if mark[4].hl_group == "ForgePickerSelected" then eq(mark[2] + 1, tabs) end
    eq(mark[4].line_hl_group == "ForgePickerSelectedLine", false)
  end
  local cursor = vim.api.nvim_win_get_cursor(panel_win)
  vim.cmd.normal("j")
  vim.api.nvim_exec_autocmds("CursorMoved", { buffer = panel_buf })
  eq(vim.api.nvim_win_get_cursor(panel_win), cursor)
  local bindings = { window = panel_win, buffer = panel_buf }
  keymap.invoke("<Right>", bindings)
  wait_until(function() return buffer.find_row(panel_buf, "Subagents") end, "Session totals were not shown")
  eq(buffer.find_row(panel_buf, "[By session]") ~= nil, true)
  eq(buffer.find_row(panel_buf, "Account limits"), nil)
  eq(#requests, 2)
  eq(requests[2].spec.session_id, "usage-session")
  eq(requests[2].spec.method, "session.usage.tokens.get")
  lines = buffer.lines(panel_buf)
  local token_row = assert(buffer.find_row(panel_buf, "Session tokens"))
  eq(vim.split(vim.trim(lines[token_row + 1]), "%s%s+"), { "Total", "84", "12" })
  eq(vim.split(vim.trim(lines[token_row + 2]), "%s%s+"), { "Main agent", "52", "8" })
  eq(vim.split(vim.trim(lines[token_row + 3]), "%s%s+"), { "Subagents", "32", "4" })
  local session_row = assert(buffer.find_row(panel_buf, "12.4 credits used"))
  eq(lines[session_row]:match("^%s+Provider session%s+(.+)$"), "12.4 credits used · Provider estimate")
  keymap.invoke("<Left>", bindings)
  eq(buffer.find_row(panel_buf, "Weekly") ~= nil, true)
  keymap.invoke("<Esc>", bindings)
  eq(vim.api.nvim_win_is_valid(panel_win), false)
  eq(vim.api.nvim_get_current_win(), state.composer_win)
end

T["usage_keeps_claude_limits_and_additional_usage_visible"] = function()
  mock_client.respond({
    ["session.usage.tokens.get"] = function() end,
    ["session.active.provider.usage.get"] = {
      source = "observed",
      session_usage = { { amount = "1.2345", unit = "usd", estimated = true } },
      groups = { { windows = {
        { label = "5-hour", remaining_fraction = 0.60 },
        { label = "Weekly", remaining_fraction = 0.80, resets_at = 1893456000 },
        { label = "Weekly (Sonnet)", remaining_fraction = 0.90 },
        {
          label = "Extra usage", status = "unlimited", resets_at = 1893456000,
          additional_usage = { allowed = true },
        },
      } } },
    },
  })
  local _, panel_win, panel_buf = usage_fixture("claude")
  for _, text in ipairs({
    "Latest provider observation", "Weekly (Sonnet)", "80% left", "Unlimited", "Allowed",
  }) do
    eq(buffer.find_row(panel_buf, text) ~= nil, true, { fail_reason = text })
  end
  local extra = assert(buffer.find_row(panel_buf, "Extra usage"))
  eq(buffer.line(panel_buf, extra):find("Resets in", 1, true) ~= nil, true)
  keymap.invoke("<Right>", { window = panel_win, buffer = panel_buf })
  eq(buffer.find_row(panel_buf, "$1.2345 USD used · Provider estimate") ~= nil, true)
end

T["usage_shows_antigravity_model_group_quotas"] = function()
  mock_client.respond({
    ["session.active.provider.usage.get"] = {
      plan = "Pro",
      source = "queried",
      session_usage = {},
      groups = {
        { label = "Gemini Models", active = true, windows = {
          { label = "Weekly Limit Remaining", remaining_fraction = 0.75 },
          { label = "Five Hour Limit Remaining", remaining_fraction = 0.50, resets_at = 1893456000 },
        } },
        { label = "Other Models", windows = {
          { label = "Five Hour Limit Remaining", remaining_fraction = 0.94 },
        } },
      },
    },
  })
  local _, _, panel_buf = usage_fixture("antigravity")
  eq(buffer.find_row(panel_buf, "Antigravity · Pro") ~= nil, true)
  eq(buffer.find_row(panel_buf, "Gemini Models · Active model") ~= nil, true)
  local weekly = assert(buffer.find_row(panel_buf, "Weekly Limit Remaining"))
  eq(vim.split(vim.trim(buffer.line(panel_buf, weekly)), "%s%s+"), { "Weekly Limit Remaining", "████████░░", "75% left" })
  eq(buffer.find_row(panel_buf, "Resets in") ~= nil, true)
  eq(buffer.find_row(panel_buf, "Other Models") ~= nil, true)
  eq(buffer.text(panel_buf):lower():find("unavailable", 1, true), nil)
end

T["health_compares_saved_model_timings"] = function()
  local requests = mock_client.record()
  local session = require("forge.session")
  local state = session.new_harness_state()
  require("forge.infra.config").setup({})
  state.transcript_buf, state.transcript_win, state.composer_buf, state.composer_win =
    require("forge.views.harness.layout").open("health")
  state.session = { id = "incident", provider = "codex", model = "gpt-6-luna" }
  state.activity = { revision = 1, phase = "working", foreground_id = "existing-turn" }
  state.command_set = { order = {}, action_by_id = {} }
  session.select_harness(state)
  vim.api.nvim_set_current_win(assert(state.composer_win))
  buffer.set(assert(state.composer_buf), { "/health" })
  require("forge.views.harness.controller").steer_submit()
  local request = assert(requests[1])
  eq(request.spec, { method = "session.performance.get", session_id = "incident", params = {} })
  local complete = assert(request.callback)
  complete({
    { provider = "codex", model = "gpt-6-luna", thinking = "medium", service_tier = "fast",
      session = { first_output_ms = 5700, first_tool_ms = 168640 },
      day = { first_output_ms = 1190, first_tool_ms = 3020, final_output_ms = 51650 },
      week = { first_output_ms = 1190, final_output_ms = 51650 },
      month = { final_output_ms = 53750, tps = 69.6 } },
    { provider = "antigravity", model = "gemini-4-neon", thinking = "high",
      session = { first_output_ms = 10 }, day = {}, week = {} },
  })
  local picker = assert(require("forge.views.picker")._state_for_test())
  eq(picker.spec.page_navigation, nil)
  eq(#picker.spec.page_list, 1)
  local page = assert(picker.spec.page_list[1])
  eq(page.column_headers, { "", "Session", "Day", "Wk", "Month" })
  eq(page.option_list[1].section, "gpt-6-luna · Med · Fast")
  eq(page.option_list[2].columns, { "First tool", "2m 48.6s", "3.0s", "—", "—" })
  eq(page.option_list[3].columns, { "Final output", "—", "51.7s", "51.7s", "53.8s" })
  eq(page.option_list[4].columns, { "TPS", "—", "—", "—", "70" })
  eq(page.option_list[5].section, "gemini-4-neon · High")
  eq(buffer.find_row(picker.buf, "gpt-6-luna · Med · Fast") ~= nil, true)
end

T["health_switches_to_native_tps_for_supported_providers"] = function()
  local requests = mock_client.record()
  local win = vim.api.nvim_get_current_win()
  require("forge.views.harness.health_picker").open({ window_list = { win }, control_win = win }, "incident")
  assert(requests[1].callback)({
    { provider = "claude", model = "opus", native_timing_supported = true,
      session = { tps = 80, native_tps = 60 }, day = { tps = 77 }, week = {}, month = {} },
    { provider = "codex", model = "luna", session = { tps = 70 }, day = {}, week = {} },
  })
  local picker = assert(require("forge.views.picker")._state_for_test())
  eq(picker.spec.page_navigation, "tabs")
  local estimated, native = unpack(picker.spec.page_list)
  eq(estimated.title, "Estimated")
  eq(estimated.option_list[4].columns, { "TPS", "80", "77", "—", "—" })
  eq(estimated.option_list[5].section, "luna")
  eq(native.title, "Native")
  eq(#native.option_list, 4)
  eq(native.option_list[4].columns, { "TPS", "60", "—", "—", "—" })
  keymap.invoke("]", { buffer = picker.buf })
  eq(picker.state.page_index, 2)
  eq(buffer.find_row(picker.buf, "luna"), nil)
  keymap.invoke("[", { buffer = picker.buf })
  eq(picker.state.page_index, 1)
  eq(buffer.find_row(picker.buf, "luna") ~= nil, true)
end

T["usage_formats_copilot_credits_in_thousands"] = function()
  mock_client.respond({
    ["session.active.usage.billing.get"] = function() end,
    ["session.usage.tokens.get"] = function() end,
    ["session.active.provider.usage.get"] = {
      source = "queried",
      session_usage = {
        { amount = "36.34147", unit = "ai_credits" },
        { amount = "2", unit = "premium_requests" },
      },
      groups = { { windows = {
        {
          label = "Monthly",
          remaining_fraction = 0.72,
          resets_at = 1893456000,
          balance = { used = "420", allowance = "1500", remaining = "1080", unit = "AI credits" },
          additional_usage = { balance = { used = "0.75", unit = "AI credits" } },
        },
        { label = "Legacy", balance = { used = "5", unit = "premium requests" } },
      } } },
    },
  })
  local _, panel_win, panel_buf = usage_fixture("copilot")
  local lines = buffer.lines(panel_buf)
  for _, text in ipairs({
    "0.42k of 1.50k credits used",
    "1.08k left",
    "5 premium requests used",
  }) do
    local row = buffer.find_row(panel_buf, text)
    eq(row ~= nil, true)
    eq(vim.trim(buffer.lines(panel_buf)[row]), text)
  end
  local additional_row = assert(buffer.find_row(panel_buf, "Additional usage"))
  eq(lines[additional_row]:match("^%s+Additional usage%s+(.+)$"), "<0.01k credits used")
  local monthly = assert(buffer.find_row(panel_buf, "Monthly"))
  eq(lines[monthly]:find("Resets in", 1, true) ~= nil, true)
  eq(buffer.find_row(panel_buf, "Provider session"), nil)
  keymap.invoke("<Right>", { window = panel_win, buffer = panel_buf })
  local session_row = assert(buffer.find_row(panel_buf, "0.04k credits used"))
  lines = buffer.lines(panel_buf)
  eq(lines[session_row]:match("^%s+Provider session%s+(.+)$"), "0.04k credits used")
  eq(vim.trim(lines[session_row + 1]), "2 premium requests used")
end

T["usage_compacts_unlimited_copilot_windows_without_hiding_overage"] = function()
  mock_client.respond({
    ["session.active.usage.billing.get"] = function() end,
    ["session.usage.tokens.get"] = function() end,
    ["session.active.provider.usage.get"] = {
      source = "queried",
      session_usage = {},
      groups = { { windows = {
        {
          label = "Chat", status = "unlimited", resets_at = 1893456000,
          balance = { used = "0", unit = "AI credits" },
          additional_usage = { allowed = false, balance = { used = "0.0", unit = "AI credits" } },
        },
        { label = "Completions", status = "unlimited", resets_at = 1893456000 },
        {
          label = "Monthly", status = "unlimited", resets_at = 1893456000,
          balance = { used = "9.995", unit = "AI credits" },
          additional_usage = { allowed = true, balance = { used = "0.004", unit = "AI credits" } },
        },
      } } },
    },
  })
  local _, _, panel_buf = usage_fixture("copilot")
  local lines = buffer.lines(panel_buf)
  local account_row = assert(buffer.find_row(panel_buf, "Account limits"))
  eq(vim.tbl_map(function(line) return vim.trim(line):gsub("%s%s+", " ") end, {
    lines[account_row + 1], lines[account_row + 2], lines[account_row + 3], lines[account_row + 4],
  }), { "Chat Unlimited", "Completions Unlimited", "Monthly Unlimited · 0.01k credits used",
    "Additional usage <0.01k credits used" })
  eq(buffer.find_row(panel_buf, "Resets in"), nil)
  eq(buffer.find_row(panel_buf, "Allowed"), nil)
end

T["usage_loads_profile_and_token_type_tabs_on_demand"] = function()
  local report = vim.json.decode(table.concat(vim.fn.readfile(
    "nvim/lua/forge/tests/fixtures/protocol/session-usage-breakdown.json"), "\n"))
  local unattributed = vim.deepcopy(report.model.rows[1])
  unattributed.name = "Unattributed"
  unattributed.tokens = { { partial = true }, { partial = true } }
  unattributed.credits = { amount = 0, complete = true }
  table.insert(report.model.rows, 1, unattributed)
  report.overview = report.model
  local requests = mock_client.respond({
    ["session.active.provider.usage.get"] = { source = "queried", session_usage = {}, groups = {} },
    ["session.usage.tokens.get"] = vim.json.decode(table.concat(
      vim.fn.readfile("nvim/lua/forge/tests/fixtures/protocol/session-token-spend.json"), "\n")),
    ["session.usage.breakdown.get"] = function(spec, callback)
      local stored = vim.deepcopy(report[spec.params.view])
      for _, entry in ipairs(vim.list_extend({ stored.total, stored.main, stored.subagents }, stored.rows)) do
        entry.credits = { complete = false }
      end
      stored.token_credits = nil
      callback(stored)
    end,
    ["session.active.usage.billing.get"] = function(spec, callback)
      if spec.params.view == "model" then return end
      local invoice = vim.deepcopy(report[spec.params.view])
      if spec.params.view == "profile" then
        for _, row in ipairs(invoice.rows) do
          if row.name == "explore" then row.tokens[1].count = "999000" end
        end
      end
      callback(invoice)
    end,
  })
  report.token_type.total.tokens[5].partial = true
  local state, win, buf = usage_fixture("copilot")
  local bindings = { window = win, buffer = buf }
  local host = require("forge.views.picker.layout").host_bounds({ state.transcript_win, state.composer_win })
  local height = vim.api.nvim_win_get_height(win)
  eq(height, math.floor(host.height * 0.3) - 2)
  eq(#requests, 1)
  eq(buffer.find_row(buf, "[Overview]") ~= nil, true)
  keymap.invoke("<Right>", bindings)
  wait_until(function() return buffer.find_row(buf, "0.04") end, "Session credits were not shown")
  local session_tokens = assert(buffer.find_row(buf, "Session tokens"))
  eq(vim.split(vim.trim(buffer.line(buf, session_tokens)), "%s%s+"), { "Session tokens", "Input", "Output", "Credits" })
  eq(buffer.find_row(buf, "Tokens and credits in thousands") ~= nil, true)
  eq(buffer.find_row(buf, "Account limits"), nil)
  eq(#requests, 3)
  eq(requests[3].spec.params.view, "overview")
  keymap.invoke("<Right>", bindings)
  wait_until(function() return buffer.find_row(buf, "model-a") ~= nil end, "Model usage was not shown")
  eq(requests[4].spec.method, "session.usage.breakdown.get")
  eq(requests[5].spec.method, "session.active.usage.billing.get")
  requests[5].callback(nil, "provider billing failed")
  eq(buffer.find_row(buf, "model-a") ~= nil, true)
  eq(buffer.find_row(buf, "Unattributed"), nil)
  eq(vim.api.nvim_win_get_height(win), height)
  keymap.invoke("<Right>", bindings)
  wait_until(function() return buffer.find_row(buf, "explore") ~= nil end, "Profile usage was not shown")
  local profile = assert(buffer.find_row(buf, "explore"))
  eq(vim.split(vim.trim(buffer.line(buf, profile)), "%s%s+"),
    { "explore", "0", "0", "0.01", "33.7%" })
  eq(buffer.find_row(buf, "main") ~= nil, true)
  eq(buffer.find_row(buf, "Account limits"), nil)
  keymap.invoke("<Right>", bindings)
  wait_until(function() return buffer.find_row(buf, "Cache hit rate") ~= nil end, "Token detail was not shown")
  eq(buffer.find_row(buf, "50.00%") ~= nil, true)
  local cache_row = assert(buffer.find_row(buf, "Cache hit rate (0 / 1)"))
  eq(buffer.line(buf, cache_row + 1), "")
  eq(buffer.find_row(buf, "Partial"), nil)
  eq(vim.api.nvim_win_get_height(win), height)
  local input = assert(buffer.find_row(buf, "25.0%"))
  eq(vim.split(vim.trim(buffer.line(buf, input)), "%s%s+"), { "Input", "1", "0", "0", "0.01", "25.0%" })
  keymap.invoke("<Left>", bindings)
  eq(buffer.find_row(buf, "explore") ~= nil, true)
  eq(#requests, 9)
end

T["usage_leaves_missing_codex_measurements_blank"] = function()
  local report = vim.json.decode(table.concat(vim.fn.readfile(
    "nvim/lua/forge/tests/fixtures/protocol/session-usage-breakdown.json"), "\n"))
  report.model.rows[1].tokens[2] = { partial = true }
  for _, scope in ipairs({ "total", "main", "subagents" }) do
    report.token_type[scope].cache_writes = { partial = true }
  end
  mock_client.respond({
    ["session.active.provider.usage.get"] = { source = "queried", session_usage = {}, groups = {} },
    ["session.usage.tokens.get"] = function() end,
    ["session.usage.breakdown.get"] = function(spec, callback) callback(report[spec.params.view]) end,
  })
  local _, win, buf = usage_fixture("codex")
  local bindings = { window = win, buffer = buf }
  for _, content in ipairs({ "[By session]", "model-a", "explore", "Cache hit rate" }) do
    keymap.invoke("<Right>", bindings)
    wait_until(function() return buffer.find_row(buf, content) ~= nil end, content .. " was not shown")
    eq(buffer.find_row(buf, "Credits"), nil)
    eq(buffer.find_row(buf, "Share"), nil)
    eq(buffer.text(buf):lower():find("unavailable", 1, true), nil)
    if content == "model-a" then
      local model = assert(buffer.find_row(buf, "model-a"))
      eq(vim.split(vim.trim(buffer.line(buf, model)), "%s%s+"), { "model-a", "0" })
    end
  end
  local cache_writes = assert(buffer.find_row(buf, "Cache writes"))
  eq(vim.trim(buffer.line(buf, cache_writes)), "Cache writes")
  eq(buffer.find_row(buf, "Reasoning") ~= nil, true)
end

T["saved_usage_reads_only_committed_totals_and_breakdown"] = function()
  require("forge.infra.config").setup({})
  vim.o.columns, vim.o.lines = 150, 110
  local reports = vim.json.decode(table.concat(vim.fn.readfile(
    "nvim/lua/forge/tests/fixtures/protocol/session-usage-breakdown.json"), "\n"))
  local requests = mock_client.respond({
    ["session.usage.tokens.get"] = vim.json.decode(table.concat(
      vim.fn.readfile("nvim/lua/forge/tests/fixtures/protocol/session-token-spend.json"), "\n")),
    ["session.usage.breakdown.get"] = function(spec, callback) callback(reports[spec.params.view]) end,
  })
  local window = vim.api.nvim_get_current_win()
  local view = { session = { id = "saved", provider = "copilot" } }
  local host = { window_list = { window }, control_win = window, transcript_win = window }
  local tab = vim.api.nvim_get_current_tabpage()
  local panel = require("forge.views.harness.provider_usage").open_saved(view, host, function()
    return vim.api.nvim_get_current_tabpage() == tab
  end)
  MiniTest.finally(function() pcall(panel.close) end)
  local picker_window, picker_buffer = vim.api.nvim_get_current_win(), vim.api.nvim_get_current_buf()
  eq(buffer.find_row(picker_buffer, "Session tokens") ~= nil, true)
  eq(buffer.find_row(picker_buffer, "Overview"), nil)
  keymap.invoke("<Right>", { window = picker_window, buffer = picker_buffer })
  wait_until(function() return buffer.find_row(picker_buffer, "model-a") ~= nil end,
    "Saved model usage was not shown", { context = function() return buffer.text(picker_buffer) end })
  eq(buffer.find_row(picker_buffer, "Credits"), nil)
  eq(vim.tbl_map(function(request)
    return { request.spec.method, request.spec.session_id }
  end, requests), { { "session.usage.tokens.get", "saved" }, { "session.usage.breakdown.get", "saved" } })
  panel.close()
  eq(view.provider_usage_panel, nil)
end

T["usage_ignores_late_reply_after_session_switch"] = function()
  local requests = mock_client.record()
  local state, panel_win, panel_buf = usage_fixture("codex", 40)
  keymap.invoke("<Right>", { window = panel_win, buffer = panel_buf })
  wait_until(function() return requests[2] end, "The session usage request was not sent")
  local session = require("forge.session")
  local other = session.new_harness_state()
  other.session = { id = "other-session", provider = "copilot" }
  session.select_harness(other)
  eq(vim.api.nvim_win_is_valid(panel_win), false)
  requests[1].callback({
    source = "queried",
    session_usage = {},
    groups = { { windows = { { label = "Weekly", remaining_fraction = 0.87 } } } },
  })
  requests[2].callback({ total = {} })
  eq(vim.api.nvim_win_is_valid(panel_win), false)
end

-- requires-forge-host
T["plan_resume_uses_the_task_resume_command"] = function()
  host.start({ config = true })
  require("forge").setup({ harness = { provider = "mock" } })
  stub(require("forge.harness.provider_preference"), "load", function() return "mock" end)
  vim.fn.chdir(temp.directory("plan-resume"))
  local errors = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  require("forge").open_harness()
  local state = require("forge.session").harness
  local controller = require("forge.views.harness.controller")
  wait_until(function() return state.session and state.presentation and state.presentation.ready end,
    "Harness did not open", { errors = errors })

  buffer.set(state.composer_buf, "/task resume")
  controller.submit()
  wait_until(function() return errors[1] end, "Resuming without a task did not report an error")
  local resume_failure = errors[1].message
  errors:clear()

  buffer.set(state.composer_buf, "/plan resume")
  controller.submit()
  wait_until(function() return errors[1] or require("forge.views.harness.task").current(state) end,
    "The alias neither resumed nor started a task")
  eq(require("forge.views.harness.task").current(state), nil)
  eq(errors:messages(), { resume_failure })
end

return T
