local control_keys = require("forge.shared.keymaps").controls
local M = {}
local rpc = require("forge.rpc")
local picker = require("forge.views.picker")
local duration = require("forge.views.harness.duration")
local threshold = require("forge.views.harness.compaction_threshold")
local model_options = require("forge.views.harness.model_options")
local notifications = require("forge.infra.notifications")
local log_buffer_by_path = {}
local log_revision_by_buffer = {}
---@type table<string, ForgeHarnessLogStatus>
local log_status_by_path = {}

--- Category ownership for the existing setting sections, in display order.
local configuration_category_list = {
  { id = "models", title = "Models" },
  { id = "workflow", title = "Workflow" },
  { id = "permissions", title = "Permissions" },
  { id = "tools", title = "Tools" },
  { id = "providers", title = "Providers" },
  { id = "system", title = "System" },
  { id = "worktree", title = "Worktree" },
}

local configuration_field_description = {
  ["branch-prefix"] = "Default prefix for new worktree branches. Repository settings override it. Leave blank for none.",
  ["tui-test"] = "Automatically approve tui-test commands, subject to saved denies.",
  ["ask-override"] = "By default, Ask uses the main model used for planning. Enable Override to choose separate settings.",
  ["ask-model"] = "Model used for Ask requests when Override is enabled.",
  ["ask-thinking"] = "How much reasoning the Ask model uses.",
  ["ask-speed"] = "Service tier for Ask requests.",
  ["commit-provider"] = "Provider for one-shot tasks, independent of this chat.",
  ["commit-model"] = "Used for one-shot tasks such as generating commit messages, PR descriptions, and session names.",
  ["commit-thinking"] = "Reasoning effort for one-shot generation.",
  ["commit-speed"] = "Service tier for one-shot generation.",
  ["background-provider"] = "Provider reserved for persistent background requests, independent of this chat.",
  ["background-model"] = "Used for background requests.",
  ["background-thinking"] = "How much reasoning the background model uses.",
  ["background-speed"] = "Service tier for background-model requests.",
  ["auto-compact"] = "Summarize older session context as the conversation grows.",
  ["compact-threshold"] = "Context size in tokens that triggers automatic session compaction.",
  ["background-compact"] = "Automatically compact context for background requests.",
  ["background-threshold"] = "Context size in tokens that triggers automatic background compaction.",
  ["shell"] = "Shell used to run project checks.",
  ["check-editing"] = "Allow the assistant to edit project checks. Also controlled by /checks edit on/off.",
  ["approval-mode"] = "Tool approval policy: Ask prompts for requests not covered by rules; Deny rejects them; Approve allows them. Explicit deny rules still apply.",
  ["read-access"] = "Directories the assistant may read.",
  ["readable-directories"] = "Edit additional readable directories, one directory per line.",
  ["write-access"] = "Directories the assistant may modify.",
  ["writable-directories"] = "Edit additional writable directories, one directory per line.",
  ["approval_timeout"] = "Time allowed for approval. Enter to edit; Up/Down adjust from 15 seconds to 60 minutes.",
  ["tool_timeout"] = "Deadline for new Forge checks. Native tools use provider limits unless they support this default.",
  ["subagent-tools"] = "Allow the assistant to delegate work to subagents.",
  ["lsp-tools"] = "Allow the assistant to use language-server tools.",
  ["session-tools"] = "Allow the assistant to search and read session history.",
  ["status-thoughts"] = "Show model thoughts in the status display.",
  ["token-usage"] = "Show input, cached input, output, and speed in Thinking and Thought headings.",
  ["context-growth"] = "Show the context size before and after each exchange in Thinking and Thought headings.",
  ["transcript-guides"] = "Show gutter guides beside top-level transcript entries.",
  ["exchange-timestamps"] = "Show when each exchange started above its prompt.",
  ["sticky-prompt"] = "Keep the opening prompt visible when you scroll past it.",
  ["auto-scroll-timeline"] = "Follow live output and reveal completed replies when the timeline is scrolled to the end.",
  ["tree-sitter-diff"] = "Default for new Status views. Match syntax across lines in Full and Semantic bodies. Disable to review formatting line by line.",
  ["diff-extractions"] = "Compare extracted code at its new helper in new Tree-sitter Status views. Expand the call to see the original.",
  ["hide-rename-references"] = "In new Tree-sitter Status views, highlight the declaration without repeating the rename at each reference in the same file.",
  ["diff-delimiters"] = "Highlight delimiter-only changes in new Status views. Turning this off keeps the rows and staging targets.",
  ["logging"] = "Select None, Error, Warn, Info, or Trace. Info records major operations without verbose instrumentation.",
}

--- Partition settings into category pages, keeping only compound values in one row.
---@param row_list table[]
---@param provider_features ForgeProviderFeatureController
---@return ForgePickerPage[]
local function configuration_pages(row_list, provider_features)
  local page_list, page_by_category = {}, {}
  for _, category in ipairs(configuration_category_list) do
    local page = {
      id = category.id, title = category.title, option_list = {},
      field_navigation = true, field_description_height = 2, highlight_selected_text = false,
      wrap_selection = false, toggle_on_confirm = true, field_details_pane = true,
    }
    page_list[#page_list + 1] = page
    page_by_category[category.id] = page
  end
  for _, row in ipairs(row_list) do
    local page = assert(page_by_category[row.category], "Configuration row has no category: " .. tostring(row.category))
    for _, source in ipairs(row.fields) do
      local field = vim.deepcopy(source)
      field.description = assert(field.description or configuration_field_description[field.id], "Configuration field requires a description: " .. field.id)
      if field.id == "readable-directories" or field.id == "writable-directories"
        or field.id == "compact-threshold" or field.id == "background-threshold" then
        local previous = assert(page.option_list[#page.option_list], "Compound setting requires a preceding field")
        previous.fields[#previous.fields + 1] = field
      else
        local label = field.label and field.label ~= "Enabled" and field.label or row.label
        field.label = nil
        page.option_list[#page.option_list + 1] = {
          id = field.id, section = row.section, label = label, fields = { field },
        }
      end
    end
  end
  provider_features.populate(page_by_category.providers)
  return page_list
end

local function cycle(values, value, direction)
  if #values == 0 then return value end
  local position = math.max(1, vim.fn.index(values, value) + 1)
  return values[(position - 1 + (direction or 1)) % #values + 1]
end

---@class ForgeAskModel
---@field model? string
---@field effort? string
---@field service_tier? string

---@param value any
---@return string[]
local function formatted_json(value)
  local encoded = vim.json.encode(value)
  local lines = {}
  local current = {}
  local depth = 0
  local in_string = false
  local escaped = false
  local function emit()
    lines[#lines + 1] = string.rep("  ", depth) .. table.concat(current)
    current = {}
  end
  for index = 1, #encoded do
    local character = encoded:sub(index, index)
    if in_string then
      current[#current + 1] = character
      if escaped then
        escaped = false
      elseif character == "\\" then
        escaped = true
      elseif character == '"' then
        in_string = false
      end
    elseif character == '"' then
      in_string = true
      current[#current + 1] = character
    elseif character == "{" or character == "[" then
      current[#current + 1] = character
      emit()
      depth = depth + 1
    elseif character == "}" or character == "]" then
      if #current > 0 then emit() end
      depth = depth - 1
      current[#current + 1] = character
    elseif character == "," then
      current[#current + 1] = character
      emit()
    elseif character == ":" then
      current[#current + 1] = ": "
    else
      current[#current + 1] = character
    end
  end
  if #current > 0 then emit() end
  return lines
end

---@class ForgeHarnessLogEntry
---@field record? table
---@field failure? string
---@field source? string

---Reassemble contiguous host log chunks without exposing transport envelopes as events.
---@param source string[]
---@return ForgeHarnessLogEntry[]
local function log_entries(source)
  local entries = {}
  ---@type {id: string, count: integer, next: integer, pieces: string[], damaged: boolean}?
  local pending
  local function incomplete(reason)
    if not pending then return end
    entries[#entries + 1] = { failure = "Incomplete retained log record " .. pending.id .. ": " .. reason }
    pending = nil
  end
  for _, line in ipairs(source) do
    local record = require("forge.json").decode_table(line)
    if record and record.trace_chunk ~= nil then
      local part = record.trace_chunk
      if type(part) ~= "table" or type(part.id) ~= "string" or part.id == ""
        or type(part.sequence) ~= "number" or part.sequence < 0 or part.sequence % 1 ~= 0
        or type(part.part_count) ~= "number" or part.part_count < 1 or part.part_count % 1 ~= 0
        or part.sequence >= part.part_count or type(part.payload_hex) ~= "string"
        or #part.payload_hex % 2 ~= 0 or not part.payload_hex:match("^[%x]*$") then
        incomplete("malformed continuation")
        entries[#entries + 1] = { failure = "Incomplete retained log record: malformed chunk" }
      else
        if pending and (pending.id ~= part.id or part.sequence == 0) then incomplete("missing continuation") end
        if not pending then
          pending = { id = part.id, count = part.part_count, next = 0, pieces = {}, damaged = false }
        end
        if part.part_count ~= pending.count or part.sequence ~= pending.next then pending.damaged = true end
        pending.next = part.sequence + 1
        pending.pieces[#pending.pieces + 1] = part.payload_hex:gsub("..", function(byte)
          return string.char(tonumber(byte, 16))
        end)
        if pending.next == pending.count then
          if pending.damaged then incomplete("missing or out-of-order fragments")
          else
            local complete = require("forge.json").decode_table(table.concat(pending.pieces))
            if complete then
              entries[#entries + 1] = { record = complete }
              pending = nil
            else incomplete("invalid reconstructed JSON") end
          end
        end
      end
    elseif line ~= "" then
      incomplete("missing continuation")
      if record then entries[#entries + 1] = { record = record }
      else entries[#entries + 1] = { failure = "Invalid JSONL record", source = line } end
    end
  end
  incomplete("missing continuation")
  return entries
end

---Read every retained segment in chronological order and track rotation in the cache revision.
---@param path string
---@return {path: string, present: boolean}[]?, string?
local function log_segments(path)
  local segments, revision = {}, {}
  for index = 10, 0, -1 do
    local segment = index > 0 and (path .. "." .. index) or path
    local metadata, failure = vim.uv.fs_stat(segment)
    if not metadata and failure and not failure:find("ENOENT", 1, true) then
      notifications.error(failure, "Harness logging")
      return nil
    end
    segments[#segments + 1] = { path = segment, present = metadata ~= nil }
    revision[#revision + 1] = metadata
      and string.format("%d:%d:%d", metadata.size, metadata.mtime.sec, metadata.mtime.nsec) or "missing"
  end
  return segments, table.concat(revision, ":")
end

---@param path string
---@param buffer integer
---@param force? boolean
local function refresh_log(path, buffer, force)
  local segments, revision = log_segments(path)
  if not segments or not force and revision == log_revision_by_buffer[buffer] then return end
  local read_ok, source = pcall(function()
    local source = {}
    for _, segment in ipairs(segments) do
      if segment.present then vim.list_extend(source, vim.fn.readfile(segment.path)) end
    end
    return source
  end)
  if not read_ok then notifications.error(tostring(source), "Harness logging") return end
  local lines = {}
  for index, entry in ipairs(log_entries(source)) do
    local record = entry.record
    if record then
      local timestamp = type(record.timestamp_ms) == "number"
          and os.date("%Y-%m-%d %H:%M:%S", math.floor(record.timestamp_ms / 1000)) or "unknown time"
      local event = type(record.event) == "string" and record.event or "unknown event"
      lines[#lines + 1] = string.format("%s  %s  #%d", timestamp, event, index)
      local payload = record.payload == nil and vim.NIL or record.payload
      for _, payload_line in ipairs(formatted_json(payload)) do lines[#lines + 1] = "  " .. payload_line end
      lines[#lines + 1] = ""
    else
      lines[#lines + 1] = entry.failure .. " #" .. index
      if entry.source then
        lines[#lines + 1] = entry.source
        notifications.error(string.format("Invalid JSONL record #%d in %s", index, path), "Harness logging")
      end
      lines[#lines + 1] = ""
    end
  end
  if #lines == 0 then lines = { "No log events yet" } end
  vim.bo[buffer].readonly = false
  vim.bo[buffer].modifiable = true
  vim.api.nvim_buf_set_lines(buffer, 0, -1, false, lines)
  vim.bo[buffer].modifiable = false
  vim.bo[buffer].readonly = true
  vim.bo[buffer].modified = false
  log_revision_by_buffer[buffer] = revision
end

---@class ForgeHarnessLogStatus
---@field level "none"|"error"|"warn"|"info"|"trace"
---@field path? string
---@field rejected_record_count? integer

---Describe host-reported diagnostic loss beside the log's recording state. The host counts only
---records its writer failed to keep (a full queue or a failed encoding); verbose records that
---yield to another producer are a designed omission and never appear here.
---@param status ForgeHarnessLogStatus
---@return string
local function log_title(status)
  local lost = status.rejected_record_count or 0
  local loss = lost > 0 and (" • %d record%s lost"):format(lost, lost == 1 and "" or "s") or ""
  return "Harness log • " .. status.level .. loss .. " • R refresh • q close"
end

---Adopt host logging status and refresh every visible viewer of that log.
---@param status ForgeHarnessLogStatus
function M.adopt(status)
  require("forge.infra.perf").setup({ harness = { enabled = status.level == "trace",
    info = status.level == "info" or status.level == "trace" } })
  if not status.path then return end
  log_status_by_path[status.path] = vim.deepcopy(status)
  local buffer = log_buffer_by_path[status.path]
  if not buffer or not vim.api.nvim_buf_is_valid(buffer) then return end
  for _, window in ipairs(vim.fn.win_findbuf(buffer)) do vim.wo[window].winbar = log_title(status) end
end

local function request(session_id, method, params, callback)
  method(session_id, params, function(status, failure)
    if failure then notifications.error(failure, "Harness logging") return end
    M.adopt(status)
    if callback then callback(status) end
  end)
end

local function open_log(status, session_id)
  local title = log_title(log_status_by_path[status.path] or status)
  local existing = log_buffer_by_path[status.path]
  if existing and vim.api.nvim_buf_is_valid(existing) then
    local windows = vim.fn.win_findbuf(existing)
    if #windows > 0 then
      vim.api.nvim_set_current_win(windows[1])
      -- `/log open` arrives from the composer in Insert mode, which a window switch keeps.
      vim.cmd("stopinsert")
      vim.wo.winbar = title
      refresh_log(status.path, existing)
      return
    end
  end
  vim.cmd.tabnew()
  -- `/log open` arrives from the composer in Insert mode, which opening a tab keeps.
  vim.cmd("stopinsert")
  local buffer = vim.api.nvim_create_buf(false, true)
  vim.api.nvim_win_set_buf(0, buffer)
  log_buffer_by_path[status.path] = buffer
  vim.bo[buffer].readonly = true
  vim.bo[buffer].modifiable = false
  vim.bo[buffer].swapfile = false
  vim.bo[buffer].filetype = "text"
  vim.keymap.set("n", control_keys.close, "<Cmd>tabclose<CR>", { buffer = buffer, silent = true, desc = "Close settings" })
  vim.wo.winbar = title
  vim.keymap.set("n", control_keys.refresh, function()
    request(session_id, rpc.host_trace_status, {}, function()
      if vim.api.nvim_buf_is_valid(buffer) then refresh_log(status.path, buffer) end
    end)
  end, { buffer = buffer, desc = "Refresh Harness log" })
  vim.api.nvim_create_autocmd({ "FocusGained", "BufEnter", "CursorHold" }, {
    buffer = buffer,
    callback = function() refresh_log(status.path, buffer) end,
  })
  refresh_log(status.path, buffer)
end

local log_level_list = {
  { id = "none", label = "None", detail = "Do not record logs.", value = "none" },
  { id = "error", label = "Error", detail = "Errors only.", value = "error" },
  { id = "warn", label = "Warn", detail = "Warnings and errors.", value = "warn" },
  { id = "info", label = "Info", detail = "Major operations, slow UI diagnostics, warnings, and errors (default).", value = "info" },
  { id = "trace", label = "Trace", detail = "All levels, including verbose instrumentation.", value = "trace" },
}

---@param session_id string
---@param status ForgeHarnessLogStatus
---@param host? table
---@param on_close? fun()
local function select_log_level(session_id, status, host, on_close)
  local selected = 1
  for index, option in ipairs(log_level_list) do
    if option.value == status.level then selected = index break end
  end
  M._log_revision = (M._log_revision or 0) + 1
  local revision, saving = M._log_revision, false
  picker.close(false)
  picker.open({
    owner = "harness-log-level", host = host,
    page_list = { { id = "logging", title = "Logging level", option_list = vim.deepcopy(log_level_list),
      selected_index = selected } },
    on_close = on_close,
    on_confirm = function(context)
      if saving then return false end
      saving = true
      rpc.host_trace_configure(session_id, { level = context.option.value }, function(result, failure)
        if revision ~= M._log_revision or not picker.is_open("harness-log-level") then return end
        saving = false
        if failure then notifications.error(failure, "Harness logging") return end
        M.adopt(result)
        picker.close(false)
        if on_close then on_close() end
      end)
      return false
    end,
  })
end

---@param session_id string
---@param action? string
function M.log(session_id, action)
  if not action or action == "" then
    request(session_id, rpc.host_trace_status, {}, function(status) select_log_level(session_id, status) end)
  elseif action == "open" then
    request(session_id, rpc.host_trace_status, {}, function(status) open_log(status, session_id) end)
  elseif vim.tbl_contains({ "none", "error", "warn", "info", "trace" }, action) then
    request(session_id, rpc.host_trace_configure, { level = action })
  elseif action == "clear" then
    request(session_id, rpc.session.trace_clear, {}, function(status)
      local buffer = log_buffer_by_path[status.path]
      if buffer and vim.api.nvim_buf_is_valid(buffer) then refresh_log(status.path, buffer, true) end
    end)
  else
    notifications.error("Use /log [none|error|warn|info|trace|open|clear]", "Harness logging")
  end
end

---@param state ForgeHarnessPresentationState
---@param host table
function M.open(state, host)
  if not state.session then return end
  require("forge.views.harness.global_settings").open(host, {
    workspace = state.session.workspace or vim.fn.getcwd(), provider = state.session.provider,
    session = state.session, state = state,
  })
end

--- Share provider catalog replies across all sections of the settings view.
---@alias ForgeScopeModelRequest fun(provider: string, callback: fun(catalog?: ForgeBackgroundModelCatalog, failure?: string))
---@param request_models ForgeScopeModelRequest
---@param loading fun(): boolean
---@return ForgeScopeModelRequest
local function scope_model_requests(request_models, loading)
  local requests = {}
  return function(provider, callback)
    if not loading() then request_models(provider, callback) return end
    local entry = requests[provider]
    if entry then
      if entry.waiters then table.insert(entry.waiters, callback)
      else callback(entry.catalog, entry.failure) end
      return
    end
    entry = { waiters = { callback } }
    requests[provider] = entry
    request_models(provider, function(catalog, failure)
      local waiters = entry.waiters
      entry.waiters, entry.catalog, entry.failure = nil, catalog, failure
      for _, waiter in ipairs(waiters) do waiter(catalog, failure) end
    end)
  end
end

---@param state ForgeScopedSettingsState
---@param host table
---@param resume_state? ForgePickerResumeState State captured before a child editor opened.
---@param defaults ForgeScopedSettings
function M.open_scoped(state, host, resume_state, defaults)
  local session_id = nil
  M._revision = (M._revision or 0) + 1
  local owner_revision = M._revision
  request(session_id, rpc.host_trace_status, {}, function(status)
    if M._revision ~= owner_revision or not defaults.current() then return end
    local pending = false
    local loading = true
    local scope_revision = 0
    ---@type table<string, any>
    local active = vim.deepcopy(assert(state.session))
    local category_index = resume_state and resume_state.category_index or 1
    local build_spec
    local commit_config
    local background_config
    local current
    local load_scope
    --- Main and Ask model choices come from the configured session's provider catalog, never from
    --- the Background controller, whose failures concern only the Background rows.
    ---@type {model_list?: ForgeHarnessModel[], failure?: string}
    local main_catalog = {}
    local return_state = resume_state
    local function capture()
      local view = picker.capture_state()
      if view then view.category_index = category_index end
      return view
    end
    --- Re-enter only after the owned child closes and the original session remains current.
    local function reopen()
      if current() and defaults.focused() and not picker.is_open() then M.open_scoped(state, host, return_state, defaults) end
    end
    ---@type ForgeAskModel
    local ask = vim.deepcopy(state.ask_model or {})
    local function model_descriptor(selection)
      return model_options.preselect(main_catalog.model_list, selection.model)
    end
    local access = require("forge.views.harness.access")
    local function configure(params, completed)
      if not current() then if completed then completed(false) end return end
      pending = true
      defaults.configure(params, function(applied)
        if not current() then return end
        pending = false
        active = vim.deepcopy(state.session)
        if completed then completed(applied) end
        if picker.is_open("harness-config") then picker.update(build_spec()) end
      end)
    end
    local function apply_access(policy, completed)
      configure({ access = policy }, completed)
    end
    local function configure_ask(selection, completed)
      configure({ ask_model = selection }, function(applied)
        ask = vim.deepcopy(state.ask_model)
        if completed then completed(applied) end
      end)
    end
    local function toggle(context, direction)
      if pending or loading or not context.option then return end
      local id = context.option.id
      if id == "ask-override" then
        if ask.model then configure_ask(vim.empty_dict()) return end
        local model = model_descriptor(active)
        if not model then notifications.error("The main model is not available in the provider model list", "Ask model") return end
        local speeds = model_options.speeds(model, state.capability or {})
        configure_ask({ model = model.id,
          effort = model_options.thinking(model, active.effort),
          service_tier = vim.tbl_contains(speeds, active.service_tier or "default") and (active.service_tier or "default") or "default" })
        return
      end
      if id == "ask-model" or id == "ask-thinking" or id == "ask-speed" then
        if not ask.model then return end
        local models = main_catalog.model_list or {}
        local model = model_descriptor(ask)
        if not model then return end
        local selection = vim.deepcopy(ask)
        selection.model, selection.effort = model.id, model_options.thinking(model, ask.effort)
        if id == "ask-model" then
          local model_ids = vim.tbl_map(function(candidate) return candidate.id end, models)
          selection.model = cycle(model_ids, model.id, direction)
          model = model_options.find(models, selection.model)
          selection.effort = model_options.thinking(model, model and model.selected_reasoning)
          local speeds = model_options.speeds(model, state.capability or {})
          if not vim.tbl_contains(speeds, selection.service_tier or "default") then selection.service_tier = "default" end
        elseif id == "ask-thinking" then
          selection.effort = cycle(model_options.reasoning_choices(model), selection.effort, direction)
        else
          selection.service_tier = cycle(model_options.speeds(model, state.capability or {}), ask.service_tier or "default", direction)
        end
        configure_ask(selection)
        return
      end
      if id:match("^commit%-") and commit_config and commit_config:change(id, direction or 1) then return end
      if id:match("^background%-") and background_config and background_config:change(id, direction or 1) then return end
      if id == "auto-compact" then
        local policy = vim.deepcopy(active.auto_compaction or { enabled = false, threshold_tokens = 128000 })
        if not (state.capability and state.capability.native_compact) then notifications.error("This provider does not support compaction", "Harness") return end
        policy.enabled = not policy.enabled
        configure({ auto_compaction = policy })
        return
      end
      if id == "approval_timeout" or id == "tool_timeout" then
        configure({ [id] = duration.change(active[id], direction or 1) })
        return
      end
      if id == "sandbox" or id == "read-access" or id == "write-access" or id == "isolation-mode" then
        local policy = access.policy(active)
        if id == "sandbox" then policy.sandbox = not policy.sandbox
        elseif id == "read-access" then policy.read_access = policy.read_access == "workspace" and "full" or "workspace"
        elseif id == "write-access" then
          local values = { "off", "workspace", "full" }
          local position = 1
          for index, value in ipairs(values) do if value == policy.write_access then position = index end end
          policy.write_access = values[(position - 1 + (direction or 1)) % #values + 1]
        else
          local values = vim.tbl_map(function(mode) return mode.id end, ((state.capability or {}).integration or {}).isolation_modes or {})
          if #values == 0 then return end
          local position = 1
          for index, value in ipairs(values) do if value == policy.isolation_mode then position = index end end
          policy.isolation_mode = values[(position - 1 + (direction or 1)) % #values + 1]
        end
        apply_access(policy)
        return
      elseif id == "readable-directories" or id == "writable-directories" then
        return_state = capture()
        picker.close(false)
        access.directories(state, apply_access, reopen,
          id == "readable-directories" and "read" or "write")
        return
      end
      if id == "approval-mode" then
        configure({ approval_mode = cycle({ "ask", "deny", "allow" }, active.approval_mode or "ask", direction or 1) })
        return
      end
      if id == "shell" then
        local values = { "system" }
        if vim.fn.executable("nu") == 1 then values[#values + 1] = "nushell" end
        local position = active.shell == "nushell" and #values or 1
        configure({ shell = values[(position - 1 + (direction or 1)) % #values + 1] })
      elseif id == "tui-test" then
        configure({ tui_test = not active.tui_test })
      elseif id == "check-editing" then
        configure({ check_editing = not active.check_editing })
      elseif id == "subagent-tools" then
        configure({ subagent_tools = active.subagent_tools ~= true })
      elseif id == "lsp-tools" then
        configure({ lsp_tools = active.lsp_tools ~= true })
      elseif id == "session-tools" then
        configure({ session_tools = active.session_tools == false })
      elseif id == "status-thoughts" then
        configure({ status_thoughts = active.status_thoughts ~= true })
      elseif id == "token-usage" then
        configure({ show_token_usage = not active.show_token_usage })
      elseif id == "context-growth" then
        configure({ show_context_growth = not active.show_context_growth })
      elseif id == "transcript-guides" then
        configure({ show_transcript_guides = not active.show_transcript_guides })
      elseif id == "exchange-timestamps" then
        configure({ show_exchange_timestamps = not active.show_exchange_timestamps })
      elseif id == "sticky-prompt" then
        configure({ show_sticky_prompt = not active.show_sticky_prompt })
      elseif id == "auto-scroll-timeline" then
        configure({ auto_scroll_timeline = active.auto_scroll_timeline == false })
      elseif id == "tree-sitter-diff" or id == "diff-delimiters" or id == "diff-extractions" or id == "hide-rename-references" then
        local key = id:gsub("-", "_")
        configure({ [key] = not active[key] })
      elseif id == "logging" then
        local levels = { "none", "error", "warn", "info", "trace" }
        configure({ logging = cycle(levels, active.logging or status.level:lower(), direction or 1) })
      end
    end
    current = function()
      return M._revision == owner_revision and defaults.current()
    end
    local provider_features = require("forge.views.harness.provider_features").new(current, function()
      if not loading and picker.is_open("harness-config") then picker.update(build_spec()) end
    end)
    local capabilities = state.source and require("forge.views.harness.capability_picker").new(state.source,
      function() return current() and picker.is_open("harness-config") end,
      function() if not loading then picker.update(build_spec()) end end)
    local function activate(id)
      return_state = capture()
      if id == "compact-threshold" then
        local policy = active.auto_compaction or { enabled = false, threshold_tokens = 128000 }
        threshold.open({ host = host, value = policy.threshold_tokens, on_close = reopen,
          capacity = active.context_usage and active.context_usage.size,
          on_select = function(value)
            if not current() then return end
            local updated = vim.deepcopy(active.auto_compaction or policy)
            updated.threshold_tokens = value
            configure({ auto_compaction = updated }, reopen)
          end })
        return
      end
      if commit_config and id:match("^commit%-") and commit_config:open(id) then return end
      if background_config and id:match("^background%-") and background_config:open(id) then return end
      if id == "ask-model" then
        picker.close(false)
        require("forge.views.harness.model_picker").open({ host = host, model_list = main_catalog.model_list or {},
          provider = active.provider, selection = ask, is_current = current,
          capability = state.capability, current_speed = ask.service_tier,
          hide_context = true, on_close = reopen,
          on_confirm = function(value)
            picker.close(false)
            configure_ask({ model = value.model, effort = value.effort, service_tier = value.service_tier },
              reopen)
          end })
        return
      end
      toggle({ option = { id = id } }, 1)
    end
    build_spec = function()
      local policy = access.policy(active)
      local supported = access.supports_sandbox(active, state.capability)
      local commit = commit_config and commit_config:fields() or {}
      local background = background_config and background_config:fields() or {}
      local commit_fields = { commit.provider, commit.model, commit.thinking }
      if commit.speed then commit_fields[#commit_fields + 1] = commit.speed end
      local background_fields = { background.provider, background.model, background.thinking }
      if background.speed then background_fields[#background_fields + 1] = background.speed end
      local capability = state.capability or {}
      ---@param id string
      ---@param kind 'choice'|'toggle'|'input'|'action'
      ---@param value string|boolean
      ---@param label string?
      ---@param disabled string?
      ---@param muted boolean?
      ---@return ForgePickerField
      local function field(id, kind, value, label, disabled, muted)
        return { id = id, kind = kind, value = value, label = label,
          disabled_reason = disabled, muted = muted,
          input = id == "branch-prefix" and { kind = "text" }
            or kind == "input" and { kind = "choice", values = duration.choices(), initial = duration.selection(active[id]) } or nil }
      end
      local catalog_disabled = not main_catalog.model_list and (main_catalog.failure or "Loading models")
        or #main_catalog.model_list == 0 and "The provider advertised no concrete models." or nil
      local function selection_fields(prefix, selection, disabled)
        local model = model_descriptor(selection)
        local id = model and model.id or (main_catalog.model_list and "default" or selection.model)
        local fields = {
          field(prefix .. "-model", "choice", model_options.label(main_catalog.model_list, id), nil,
            disabled or not capability.model_selection and "Model selection is unavailable for this provider" or nil),
        }
        local effort = model and model_options.thinking(model, selection.effort or model.selected_reasoning)
        if capability.effort_selection and effort and #model_options.reasoning_choices(model) > 0 then
          fields[#fields + 1] = field(prefix .. "-thinking", "choice", effort, "Thinking", disabled)
        end
        return fields
      end
      local ask_disabled = not ask.model and "Enable Override to change Ask settings." or catalog_disabled
      local ask_selection = ask.model and ask or active
      local ask_fields = selection_fields("ask", ask_selection, ask_disabled)
      ask_fields[#ask_fields + 1] = field("ask-speed", "choice", ask_selection.service_tier or "default", "Speed", ask_disabled)
      local main = {}
      local compaction = active.auto_compaction or { enabled = false, threshold_tokens = 128000 }
      main[#main + 1] = field("auto-compact", "toggle", compaction.enabled, "Compact",
        not capability.native_compact and "Compaction is unavailable for this provider" or nil)
      main[#main + 1] = field("compact-threshold", "choice", threshold.label(compaction.threshold_tokens), "Threshold", nil, not compaction.enabled)
      vim.list_extend(background_fields, { background.compact, background.threshold })
      local sandbox_description = access.sandbox_description(policy, supported)
      local sandbox = {
        field("sandbox", "toggle", policy.sandbox, "Enabled",
          nil, not supported),
      }
      sandbox[1].description = sandbox_description
      if vim.fn.has("win32") == 1 and #((capability.integration or {}).isolation_modes or {}) > 0 then
        local windows_description = access.isolation_mode_description(policy, supported, capability)
        sandbox[#sandbox + 1] = field("isolation-mode", "choice", policy.isolation_mode or "default", "Isolation mode",
          nil, not supported or not policy.sandbox)
        sandbox[#sandbox].description = windows_description
      end
      ---@param category string
      ---@param id string
      ---@param section string
      ---@param label string
      ---@param fields ForgePickerField[]
      ---@return table
      local function row(category, id, section, label, fields)
        return { category = category, id = id, section = section, label = label, fields = fields }
      end
      local category_pages = configuration_pages({
            row("worktree", "branch-prefix", "New worktrees", "Branch prefix", {
              field("branch-prefix", "input", active.branch_prefix or "", nil),
            }),
            row("workflow", "auto-compact", "Compaction", "Automatic compaction", main),
            row("models", "ask-override", "Ask model", "Override", {
              field("ask-override", "toggle", ask.model ~= nil, "Enabled",
                not ask.model and (not capability.model_selection and "Model selection is unavailable for this provider" or catalog_disabled) or nil),
            }),
            row("models", "ask-model", "Ask model", "Model", ask_fields),
            row("models", "commit-model", "Utility model", "Model", commit_fields),
            row("models", "background-model", "Background model", "Model", background_fields),
            row("workflow", "check-execution", "Checks", "Execution", {
              field("shell", "choice", active.shell == "nushell" and "Nushell" or "System", "Shell"),
            }),
            row("permissions", "read-access", "Access", "Read", {
              field("read-access", "choice", policy.read_access, nil),
              field("readable-directories", "action", tostring(#policy.readable_directory) .. "…", "Extra directories"),
            }),
            row("permissions", "write-access", "Access", "Write", {
              field("write-access", "choice", policy.write_access, nil),
              field("writable-directories", "action", tostring(#policy.writable_directory) .. "…", "Extra directories"),
            }),
            row("permissions", "tool-mode", "Tools", "Mode", {
              field("approval-mode", "choice", ({ ask = "Ask", deny = "Deny", allow = "Approve" })[active.approval_mode] or "Ask", nil),
            }),
            row("permissions", "tui-test", "Tools", "tui-test", {
              field("tui-test", "toggle", active.tui_test == true, nil),
            }),
            row("permissions", "approval-timeout", "Tools", "Approval timeout", {
              field("approval_timeout", "input", duration.render(active.approval_timeout), nil),
            }),
            row("permissions", "tool-timeout", "Tools", "Execution timeout", {
              field("tool_timeout", "input", duration.render(active.tool_timeout), nil),
            }),
            row("permissions", "check-editing", "Checks", "Allow editing", {
              field("check-editing", "toggle", active.check_editing == true, nil),
            }),
            row("permissions", "sandbox", "Sandbox", "Sandbox", sandbox),
            row("tools", "subagent-tools", "Tools", "Subagents", (capability.integration or {}).native_delegation and {
              field("subagent-tools", "toggle", active.subagent_tools == true, "Enabled"),
            } or {}),
            row("tools", "lsp-tools", "Tools", "LSP", {
              field("lsp-tools", "toggle", active.lsp_tools == true, "Enabled"),
            }),
            row("tools", "session-tools", "Tools", "Session history", {
              field("session-tools", "toggle", active.session_tools == true, "Enabled"),
            }),
            row("system", "status-thoughts", "Display", "Thoughts", {
              field("status-thoughts", "toggle", active.status_thoughts == true, "Enabled"),
            }),
            row("system", "token-usage", "Display", "Token usage", {
              field("token-usage", "toggle", active.show_token_usage ~= false, "Enabled"),
            }),
            row("system", "context-growth", "Display", "Context growth", {
              field("context-growth", "toggle", active.show_context_growth == true, "Enabled"),
            }),
            row("system", "transcript-guides", "Display", "Transcript guides", {
              field("transcript-guides", "toggle", active.show_transcript_guides ~= false, "Enabled"),
            }),
            row("system", "exchange-timestamps", "Display", "Exchange timestamps", {
              field("exchange-timestamps", "toggle", active.show_exchange_timestamps ~= false, "Enabled"),
            }),
            row("system", "sticky-prompt", "Display", "Sticky prompt", {
              field("sticky-prompt", "toggle", active.show_sticky_prompt ~= false, "Enabled"),
            }),
            row("system", "auto-scroll-timeline", "Display", "Auto-scroll at timeline end", {
              field("auto-scroll-timeline", "toggle", active.auto_scroll_timeline ~= false, "Enabled"),
            }),
            row("system", "tree-sitter-diff", "Display", "Tree-sitter diff", {
              field("tree-sitter-diff", "toggle", active.tree_sitter_diff, "Enabled"),
            }),
            row("system", "diff-delimiters", "Display", "Highlight diff delimiters", {
              field("diff-delimiters", "toggle", active.diff_delimiters, "Enabled"),
            }),
            row("system", "diff-extractions", "Display", "Detect extractions", {
              field("diff-extractions", "toggle", active.diff_extractions, "Enabled"),
            }),
            row("system", "hide-rename-references", "Display", "Hide rename references", {
              field("hide-rename-references", "toggle", active.hide_rename_references, "Enabled"),
            }),
            row("system", "logging", "Debug", "Logging", {
              field("logging", "choice", active.logging or status.level, "Level"),
            }),
      }, provider_features)
      local category_titles = vim.tbl_map(function(category) return category.title end, configuration_category_list)
      local page_list = {}
      if capabilities then
        category_pages[#category_pages + 1] = capabilities.page()
        category_titles[#category_titles + 1] = "Capabilities"
      end
      local function change_category(direction)
        category_index = (category_index - 1 + direction) % #category_titles + 1
        if capabilities then capabilities.on_change({ page = category_pages[category_index] }) end
        picker.update(build_spec())
      end
      local function model_provider(id)
        if vim.startswith(id, "commit-") then return commit_config and commit_config:provider() end
        if vim.startswith(id, "background-") then return background_config and background_config:provider() end
      end
      local category = category_pages[category_index]
      for _, option in ipairs(category.field_navigation and category.option_list or {}) do
        for _, field in ipairs(option.fields) do
          local value = defaults.annotation(field, model_provider(field.id))
          if category.id == "providers" and type(value) == "boolean" then field.value = value end
        end
      end
      for index, scope in ipairs(defaults.scope_list) do
        page_list[index] = vim.tbl_extend("force", category, {
          id = scope, title = defaults.scope_label[scope], subtitle = "",
          category_title = category_titles[category_index],
          category_list = category_titles, category_index = category_index,
          action_list = {
            { command = "unset_setting", callback = function(context)
              if pending or loading or not context.field or context.field.read_only then return end
              pending = true
              local started = defaults.unset(context.field.id, model_provider(context.field.id), function()
                pending = false
                if not current() then return end
                if picker.is_open("harness-config") then load_scope() end
              end)
              if not started then pending = false end
            end },
          },
        })
      end
      local function selected_scope(context)
        if capabilities then capabilities.on_change({ page = category }) end
        if context.page.id == defaults.scope() then return end
        local scope = context.page.id
        defaults.select_scope(scope)
        scope_revision = scope_revision + 1
        local revision = scope_revision
        loading = true
        vim.schedule(function()
          if not current() or scope_revision ~= revision or not picker.is_open("harness-config") then return end
          load_scope()
        end)
      end
      return {
        owner = "harness-config", title = "Settings", host = host,
        size_ratio = 0.8, max_height = 30, width_ratio = 1, placement = "bottom",
        page_navigation = "tabs", wrap_pages = true, resume_state = resume_state,
        initial_page = vim.fn.index(defaults.scope_list, defaults.scope()) + 1,
        page_list = page_list, on_change = selected_scope,
        move_category = change_category,
        keymaps = { close = control_keys.close },
        on_field_submit = function(context, value, complete)
          if not current() then complete("This session is no longer active.") return end
          if pending or loading then complete("Settings are being updated. Try again.") return end
          local id = context.field.id
          if id == "branch-prefix" then
            local prefix = tostring(value)
            if prefix:find("[%c%s]") then complete("Branch prefixes cannot contain whitespace.") return end
            configure({ branch_prefix = prefix }, function(applied)
              complete(not applied and "Could not save branch prefix." or nil)
            end)
            return
          end
          local setting
          if id == "approval_timeout" or id == "tool_timeout" then
            setting = duration.parse(value)
          else
            complete("This setting does not accept text input.")
            return
          end
          configure({ [id] = setting }, function(applied)
            complete(not applied and "Could not save the setting. Press Enter to retry." or nil)
          end)
        end,
        on_field_action = function(context, action, direction)
          if not current() or pending or loading then return end
          local id = context.field.id
          if category.id == "providers" then
            pending = true
            defaults.feature(id, not context.field.value, function()
              pending = false
              if current() and picker.is_open("harness-config") then picker.update(build_spec()) end
            end)
          elseif action == "activate" then activate(id)
          elseif id == "compact-threshold" then
            local policy = vim.deepcopy(active.auto_compaction or { enabled = false, threshold_tokens = 128000 })
            policy.threshold_tokens = threshold.change(policy.threshold_tokens, direction,
              active.context_usage and active.context_usage.size)
            configure({ auto_compaction = policy })
          else toggle({ option = { id = id } }, direction) end
        end,
      }
    end
    load_scope = function(initial)
      scope_revision = scope_revision + 1
      local revision, scope = scope_revision, defaults.scope()
      local function scope_current()
        return current() and revision == scope_revision and scope == defaults.scope()
      end
      loading = true
      local models = scope_model_requests(defaults.models, function() return loading end)
      local options = {
        host = host, models = models, current = scope_current, reopen = reopen,
        target = function() return { scope = scope, workspace = defaults.workspace } end,
        persisted = function(callback) defaults.refresh(function() callback() end) end,
        changed = function()
          if not loading and picker.is_open("harness-config") then picker.update(build_spec()) end
        end,
      }
      local generation = require("forge.views.harness.background_configuration")
      local background = generation.new(options)
      local utility = generation.new(vim.tbl_extend("force", options, { purpose = "commit" }))
      local main_models, main_failure, capability
      local remaining = 3
      local function complete()
        remaining = remaining - 1
        if remaining ~= 0 or not scope_current() then return end
        if initial and not defaults.focused() or not initial and not picker.is_open("harness-config") then return end
        loading = false
        active, ask = vim.deepcopy(state.session), vim.deepcopy(state.ask_model)
        main_catalog.model_list, main_catalog.failure = main_models, main_failure
        if capability then state.capability = capability end
        background_config, commit_config = background, utility
        if initial then
          picker.open(build_spec())
          provider_features.load()
        else
          picker.update(build_spec())
        end
      end
      models(state.session.provider, function(catalog, failure)
        if not scope_current() then return end
        main_models = catalog and not failure and model_options.choices(catalog.models) or nil
        main_failure = failure
        if failure then notifications.error(failure, "Harness models")
        elseif catalog then capability = catalog.capability end
        complete()
      end)
      background:load(complete)
      utility:load(complete)
    end
    load_scope(true)
  end)
end

return M
