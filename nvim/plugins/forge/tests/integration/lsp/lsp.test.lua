local MiniTest = require("mini.test")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local wait_until = dofile("nvim/plugins/forge/tests/support/wait.lua")
local buffer = dofile("nvim/plugins/forge/tests/support/buffer.lua")
local temp = dofile("nvim/plugins/forge/tests/support/temp.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local mock_client = dofile("nvim/plugins/forge/tests/support/mock_client.lua")

local T = MiniTest.new_set({ hooks = isolation.hooks() })

local function mock_running_server(workspace)
  local server = {
    id = 8921, name = "lsp-fixture", initialized = true, root_dir = workspace,
    config = { name = "lsp-fixture", root_dir = workspace, filetypes = { "rust" } },
    offset_encoding = "utf-8", server_capabilities = {},
    is_stopped = function() return false end,
    supports_method = function() return true end,
    cancel_request = function() end,
  }
  stub(vim.lsp, "get_configs", function() return { server.config } end)
  stub(vim.lsp, "get_clients", function() return { server } end)
  stub(vim.lsp, "get_client_by_id", function(id) return id == server.id and server or nil end)
  return server
end

local function mock_lsp_host(on_response, on_authorize)
  local rpc = require("forge.rpc")
  local host = mock_client.new()
  host:handle(rpc.active.lsp_authorize, function(request)
    local allowed = {}
    for _, path in ipairs(request.spec.params.paths) do
      if on_authorize then on_authorize(path) end
      allowed[path] = true
    end
    request:reply(allowed)
  end)
  host:handle(rpc.active.lsp_respond, function(request)
    on_response(request.spec.params)
    request:reply({})
  end)
  local bridge = require("forge.lsp.bridge")
  MiniTest.finally(function() pcall(bridge.close) end)
  return bridge
end

T["recorded_diagnostic_refresh_queries_the_live_buffer_before_collecting_workspace_reports"] = function()
  local request = mock_client.recording("lsp-diagnostic-refresh.json")
  local workspace = temp.directory("diagnostic-refresh")
  request.workspace.path = workspace
  request.diagnostic_paths = vim.tbl_map(function(path)
    return (path:gsub("^<workspace>", function() return workspace end))
  end, request.diagnostic_paths)
  local path = request.diagnostic_paths[1]
  vim.fn.writefile({ "const VALUE: bool = true;" }, path)
  vim.fn.writefile({ "[package]" }, workspace .. "/Cargo.toml")
  vim.cmd.edit(vim.fn.fnameescape(path))
  local document = vim.api.nvim_get_current_buf()
  vim.bo[document].filetype = "rust"
  buffer.set(document, { "const VALUE: bool = 1;" })

  -- Initialize Neovim's diagnostic capability before replacing the client registry.
  require("vim.lsp.diagnostic")
  local server = mock_running_server(workspace)
  server.server_capabilities.diagnosticProvider = { workspaceDiagnostics = true }
  server.attached_buffers = { [document] = true }
  stub(vim.lsp, "buf_is_attached", function() return true end)
  local native_calls, authorized, response = {}, false, nil
  function server:request(method, params, receive, source_buffer)
    if method == "textDocument/diagnostic" then
      native_calls[#native_calls + 1] = { method, source_buffer, buffer.line(source_buffer, 1), authorized }
      receive(nil, { kind = "full", items = {} })
    else
      native_calls[#native_calls + 1] = { method }
      receive(nil, { items = {} })
    end
    return true, #native_calls
  end
  local bridge = mock_lsp_host(function(result) response = result end, function(target)
    if target == path then authorized = true end
  end)
  bridge.handle("lsp.request", { id = "refresh", workspace = workspace, arguments = request }, "lsp-fixture", 1)
  wait_until(function() return response end, "diagnostic refresh did not answer")
  MiniTest.expect.equality(response.failure, nil)
  MiniTest.expect.equality(native_calls, {
    { "textDocument/diagnostic", document, "const VALUE: bool = 1;", true },
    { "workspace/diagnostic" },
  })
end

T["recorded_lua_symbol_request_reuses_the_only_server_at_the_project_root"] = function()
  local request = mock_client.recording("lsp-lua-selection.json")
  local workspace = temp.directory("lua-selection")
  request.id, request.workspace, request.arguments.workspace.path = "symbols", workspace, workspace
  local selected = mock_running_server(workspace)
  selected.config.filetypes = { "lua" }
  local alternative = vim.tbl_extend("force", selected, {
    id = 8922, name = "alternate-lua-fixture",
    config = { name = "alternate-lua-fixture", filetypes = { "lua" }, root_dir = workspace },
  })
  alternative.root_dir = temp.directory("other-lua-project")
  alternative.config.root_dir = alternative.root_dir
  stub(vim.lsp, "get_configs", function() return { selected.config, alternative.config } end)
  stub(vim.lsp, "get_clients", function() return { selected, alternative } end)
  stub(vim.lsp, "start", function() error("selection restarted an editor client") end)

  local calls, response = {}, nil
  local function reply(server, method, params, receive)
    calls[#calls + 1] = { server.name, method, params.query }
    receive(nil, {})
    return true, #calls
  end
  selected.request, alternative.request = reply, reply
  local bridge = mock_lsp_host(function(result) response = result end)
  bridge.handle("lsp.request", request, "lsp-fixture", 1)
  wait_until(function() return response end, "Lua symbol lookup did not answer")
  MiniTest.expect.equality(response.failure, nil)
  MiniTest.expect.equality(calls, { { selected.name, "workspace/symbol", request.arguments.query } })
end

T["workspace_reports_ambiguous_or_unavailable_servers_without_starting_one"] = function()
  local workspace = require("forge.lsp.workspace")
  local selection = { language = "lua", path = temp.directory("lua-config") }
  local configs = {}
  stub(vim.lsp, "get_configs", function() return configs end)
  stub(vim.lsp, "get_clients", function() return {} end)
  stub(vim.lsp, "start", function() error("unexpected server startup") end)
  local _, missing = workspace.config(selection)
  MiniTest.expect.equality(missing, "unavailable: no enabled LSP configuration for lua")
  configs = { { name = "second", filetypes = { "lua" } }, { name = "first", filetypes = { "lua" } } }
  local _, ambiguous = workspace.config(selection)
  MiniTest.expect.equality(ambiguous, "ambiguous_server: first, second")
end

T["committed_file_rename_keeps_the_open_buffer_attached_at_its_new_path"] = function()
  local workspace = temp.directory("file-rename")
  local old_path, new_path = workspace .. "/item.rs", workspace .. "/renamed.rs"
  vim.fn.writefile({ "[package]" }, workspace .. "/Cargo.toml")
  vim.fn.writefile({ "pub fn item() {}" }, old_path)
  vim.cmd.edit(vim.fn.fnameescape(old_path))
  local document = vim.api.nvim_get_current_buf()
  vim.bo[document].filetype = "rust"

  local server = mock_running_server(workspace)
  local registration = { filters = { { pattern = { glob = "**/*.rs" } } } }
  server.server_capabilities.workspace = { fileOperations = { willRename = registration, didRename = registration } }
  local attached, reattached, calls = true, false, {}
  stub(vim.lsp, "buf_is_attached", function() return attached end)
  stub(vim.lsp, "buf_detach_client", function() attached = false end)
  stub(vim.lsp, "buf_attach_client", function(bufnr, id)
    reattached = not attached and bufnr == document and id == server.id
    attached = reattached
    return attached
  end)
  local large_path = vim.fs.joinpath(workspace, "catalog.rs")
  local large_source = "mod old;\n" .. ("// Größe\n"):rep(60000)
  assert(#large_source > 512 * 1024)
  local large_file = assert(io.open(large_path, "wb"))
  large_file:write(large_source)
  large_file:close()
  function server:request(method, _, receive)
    calls[#calls + 1] = method
    receive(nil, { changes = { [vim.uri_from_fname(large_path)] = { {
      range = { start = { line = 0, character = 4 }, ["end"] = { line = 0, character = 7 } }, newText = "new",
    } } } })
    return true, #calls
  end
  function server:notify(method) calls[#calls + 1] = method end
  local prepared, failure
  local bridge = mock_lsp_host(function(response)
    MiniTest.expect.equality(prepared, nil)
    prepared, failure = response.result, response.failure
  end)
  bridge.handle("lsp.mutation", { id = "rename", workspace = workspace,
    mutation = { kind = "file", old_path = old_path, new_path = new_path,
      workspace = { path = workspace, language = "rust" } },
  }, "lsp-fixture", 1)
  wait_until(function() return prepared or failure end, "file rename did not prepare")
  MiniTest.expect.equality(failure, nil)
  local edit = vim.iter(prepared.operations):find(function(operation) return operation.kind == "text" end)
  MiniTest.expect.equality(edit.before == large_source, true)
  MiniTest.expect.equality(edit.after == (large_source:gsub("^mod old", "mod new")), true)
  MiniTest.expect.equality(vim.bo[document].modifiable, false)
  MiniTest.expect.equality(calls, { "workspace/willRenameFiles" })

  assert(vim.uv.fs_rename(old_path, new_path))
  bridge.handle("lsp.mutation", { id = "rename", mutation = { kind = "release", committed = true } }, "lsp-fixture", 1)
  wait_until(function() return reattached end, "renamed buffer lost its LSP attachment")
  MiniTest.expect.equality(vim.api.nvim_get_current_buf(), document)
  MiniTest.expect.equality(vim.fs.normalize(vim.api.nvim_buf_get_name(document)), new_path)
  MiniTest.expect.equality(vim.bo[document].modifiable, true)
  MiniTest.expect.equality(calls, { "workspace/willRenameFiles", "workspace/didRenameFiles" })
end

return T
