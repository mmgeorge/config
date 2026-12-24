local control_keys = require("forge.shared.keymaps").controls
local M = {}
local client = require("forge.client")
local rpc = require("forge.rpc")
local buffer = require("forge.buffer")

function M.open(options)
  local output = { document = "harness:tool:" .. tostring(vim.uv.hrtime()), closed = false, more = true, pending = false,
    host_generation = client.host_get_generation() }
  local window = options.window
  local origin = vim.api.nvim_win_get_buf(window)
  local function notice(message)
    if options.notice then options.notice(message) else vim.notify(message, vim.log.levels.ERROR, { title = "Forge tool output" }) end
  end
  local function alive()
    return not output.closed and output.host_generation == client.host_get_generation()
      and output.content and vim.api.nvim_buf_is_valid(output.content.buffer)
  end
  local function failed(message)
    output.pending, output.blocked = false, true
    if output.failure ~= message then notice(message) end
    output.failure = message
    if not output.closed and output.content and vim.api.nvim_buf_is_valid(output.content.buffer) then
      vim.b[output.content.buffer].forge_output_error = message
      for _, attached in ipairs(vim.fn.win_findbuf(output.content.buffer)) do
        vim.wo[attached].winbar = "Output unavailable · r retry · E export"
      end
    end
  end
  local function request(params, callback)
    if output.host_generation ~= client.host_get_generation() then
      callback(params.operation == "close" and {} or nil, params.operation ~= "close" and "Harness host generation changed" or nil)
      return
    end
    local receive = require("forge.infra.request_result").new({
      timeout_ms = 30000,
      timeout_message = "Tool output request timed out; press r to refresh before retrying",
      on_result = function(result, failure)
        if output.host_generation ~= client.host_get_generation() then
          if not output.closed then failed("Forge host changed. Reopen tool output to reconnect.") end
          return
        end
        callback(result, failure)
      end,
      failed = function(failure) if alive() then failed("Tool output callback failed: " .. failure) end end,
    })
    local sent, failure = pcall(rpc.active.document, options.session_id, params, receive)
    if not sent then receive(nil, tostring(failure)) end
  end
  function output.close()
    if output.closed then return end
    output.closed = true
    if output.group then vim.api.nvim_del_augroup_by_id(output.group) end
    if output.content then
      for _, attached in ipairs(vim.fn.win_findbuf(output.content.buffer)) do
        if vim.api.nvim_buf_is_valid(origin) then require("forge.views.harness.pane_lock").set_buffer(attached, origin) end
      end
      buffer.close(output.content)
    end
    request({ operation = "close", document = output.document }, function(_, failure)
      if failure then notice(failure) end
    end)
  end
  function output.load_visible_page()
    if not alive() or not output.ready or output.pending or output.blocked or not output.more then return end
    local visible = false
    for _, attached in ipairs(vim.fn.win_findbuf(output.content.buffer)) do
      local last = vim.api.nvim_win_get_cursor(attached)[1] + vim.api.nvim_win_get_height(attached)
      if last + 64 >= vim.api.nvim_buf_line_count(output.content.buffer) then visible = true break end
    end
    if not visible then return end
    output.pending = true
    local previous_rows = vim.api.nvim_buf_line_count(output.content.buffer)
    request({ operation = "tool_demand", document = output.document, revision = output.content.revision }, function(result, failure)
      output.pending = false
      if not alive() then return end
      if failure then failed(failure) return end
      if type(result) ~= "table" then failed("Tool output response is missing") return end
      if type(result.patch) == "table" then
        local applied = buffer.apply_patch(output.content, result.patch)
        if applied.kind ~= "Applied" then failed("Could not update tool output: " .. tostring(applied.kind)) return end
      end
      output.more = result.more == true
      if output.more and vim.api.nvim_buf_line_count(output.content.buffer) <= previous_rows then
        failed("Tool output loading made no progress")
        return
      end
      if output.more then vim.schedule(output.load_visible_page) end
    end)
  end
  function output.retry()
    if not alive() or not output.ready or output.pending then return end
    output.pending = true
    request({ operation = "snapshot", document = output.document }, function(snapshot, failure)
      if not alive() then return end
      output.pending = false
      if failure then failed(failure) return end
      local applied = buffer.apply_snapshot(output.content, snapshot)
      if applied.kind ~= "Applied" then failed("Tool output snapshot could not be adopted") return end
      output.failure, output.blocked, output.more = nil, false, true
      vim.b[output.content.buffer].forge_output_error = nil
      for _, attached in ipairs(vim.fn.win_findbuf(output.content.buffer)) do vim.wo[attached].winbar = "" end
      output.load_visible_page()
    end)
  end
  function output.export(callback)
    if not alive() or not output.ready then return end
    request({ operation = "tool_export", document = output.document }, function(result, failure)
      if not alive() then return end
      if failure then notice(failure) return end
      if callback then callback(result.path)
      else vim.api.nvim_echo({ { "Complete tool output: " .. result.path } }, false, {}) end
    end)
  end
  output.content = buffer.open(output.document, { filetype = "ForgeHarnessTool", notice = notice })
  vim.bo[output.content.buffer].bufhidden = "wipe"
  output.group = vim.api.nvim_create_augroup("ForgeHarnessTool" .. tostring(vim.uv.hrtime()), { clear = true })
  vim.api.nvim_create_autocmd({ "CursorMoved", "WinScrolled", "BufWinEnter" }, {
    group = output.group, buffer = output.content.buffer, callback = output.load_visible_page,
  })
  vim.api.nvim_create_autocmd("BufWipeout", { group = output.group, buffer = output.content.buffer, once = true, callback = output.close })
  vim.keymap.set("n", control_keys.close, output.close, { buffer = output.content.buffer, silent = true, desc = "Close tool output" })
  vim.keymap.set("n", control_keys.export, function() output.export() end, { buffer = output.content.buffer, silent = true, desc = "Export complete tool output" })
  vim.keymap.set("n", control_keys.retry, output.retry, { buffer = output.content.buffer, silent = true, desc = "Retry loading tool output" })
  request({ operation = "tool_open", document = output.document, input = options.input }, function(opened, failure)
    if output.closed then
      if opened then request({ operation = "close", document = output.document }, function(_, close_error) if close_error then notice(close_error) end end) end
      return
    end
    if failure then notice(failure) output.close() return end
    if not options.is_current() or not vim.api.nvim_win_is_valid(window) or vim.api.nvim_win_get_buf(window) ~= origin then output.close() return end
    local applied = buffer.apply_snapshot(output.content, opened.snapshot)
    if applied.kind ~= "Applied" then notice("Tool output could not be adopted: " .. tostring(applied.kind)) output.close() return end
    output.ready, output.more = true, opened.more == true
    vim.api.nvim_buf_set_name(output.content.buffer, require("forge.infra.buffer_uri")("ToolOutput", output.document))
    require("forge.views.harness.pane_lock").set_buffer(window, output.content.buffer)
    output.load_visible_page()
    if options.on_open then options.on_open(output) end
  end)
  return output
end

return M
