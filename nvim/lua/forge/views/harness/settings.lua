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
}

local configuration_field_description = {
  ["tui-test"] = "Automatically approve tui-test commands, subject to saved denies.",
  ["main-provider"] = "Provider for this chat. Switching starts a new chat or resumes one from that provider.",
  ["main-model"] = "Used for chat, planning, and execution.",
  ["jumplist"] = "Edit the model, thinking level, and speed the effort keys visit at each step.",
  ["main-thinking"] = "How much reasoning the main model uses.",
  ["main-speed"] = "Service tier for main-model requests.",
  ["main-context"] = "Provider context window for the main model, separate from the automatic compaction threshold.",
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
  ["tool_timeout"] = "Deadline for each tool call and shell command. Expiry stops execution with an error. Enter to edit.",
  ["subagent-tools"] = "Allow the assistant to delegate work to subagents.",
  ["subagent_limit"] = "Maximum concurrent subagents in a session. Adjusts by one, with a minimum of one.",
  ["lsp-tools"] = "Allow the assistant to use language-server tools.",
  ["session-tools"] = "Allow the assistant to search and read session history.",
  ["status-thoughts"] = "Show model thoughts in the status display.",
  ["token-usage"] = "Show input, cached input, output, and speed in Thinking and Thought headings.",
  ["context-growth"] = "Show the context size before and after each exchange in Thinking and Thought headings.",
  ["transcript-guides"] = "Show gutter guides beside top-level transcript entries.",
  ["exchange-timestamps"] = "Show when each exchange started above its prompt.",
  ["sticky-prompt"] = "Keep the opening prompt visible when you scroll past it.",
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
      if field.join_previous then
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
  vim.keymap.set("n", "q", "<Cmd>tabclose<CR>", { buffer = buffer, silent = true })
  vim.wo.winbar = title
  vim.keymap.set("n", "R", function()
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
---@param resume_state? ForgePickerResumeState State captured before a child editor opened.
---@param defaults? {current: fun(): boolean, configure: fun(params: table, completed: fun(applied: boolean)), models: fun(callback: fun(models: table[])), select_provider: fun(host: table)} Saved-defaults operations without a session.
function M.open(state, host, resume_state, defaults)
  if not state.session then return end
  local session_id = state.session.id
  M._revision = (M._revision or 0) + 1
  local owner_revision = M._revision
  request(session_id, rpc.host_trace_status, {}, function(status)
    if M._revision ~= owner_revision or not state.session or state.session.id ~= session_id then return end
    local pending = false
    ---@type table<string, any>
    local active = vim.deepcopy(assert(state.session))
    active.access = state.access_preference or active.access
    active.status_thoughts = state.status_thoughts == true
    active.show_token_usage = state.show_token_usage ~= false
    active.show_context_growth = state.show_context_growth == true
    active.show_transcript_guides = state.show_transcript_guides ~= false
    active.show_exchange_timestamps = state.show_exchange_timestamps ~= false
    active.show_sticky_prompt = state.show_sticky_prompt ~= false
    local configuration_revision = 0
    local cli = active.provider_label or active.provider
    local build_spec
    local commit_config
    local background_config
    local current
    --- Main and Ask model choices come from the configured session's provider catalog, never from
    --- the Background controller, whose failures concern only the Background rows.
    ---@type {model_list?: ForgeHarnessModel[], failure?: string}
    local main_catalog = {}
    local return_state = resume_state
    --- Re-enter only after the owned child closes and the original session remains current.
    local function reopen()
      if current() and not picker.is_open() then M.open(state, host, return_state, defaults) end
    end
    ---@type ForgeAskModel
    local ask = vim.deepcopy(state.ask_model or {})
    local access = require("forge.views.harness.access")
    local function configure(params, completed)
      if not current() then if completed then completed(false) end return end
      if defaults then
        pending = true
        defaults.configure(params, function(applied)
          if not current() then return end
          pending = false
          active = vim.deepcopy(state.session)
          if completed then completed(applied) end
          if picker.is_open("harness-config") then picker.update(build_spec()) end
        end)
        return
      end
      configuration_revision = configuration_revision + 1
      local revision = configuration_revision
      active = vim.tbl_extend("force", active, params)
      local session = require("forge.session")
      local previous = session.harness
      session.activate_harness(state)
      require("forge.views.harness.controller").configure(params, function(applied)
        if not current() or revision ~= configuration_revision then
          if completed then completed(false) end
          return
        end
        active = vim.deepcopy(assert(state.session))
        if applied and params.access then state.access_preference = vim.deepcopy(params.access) end
        active.access = state.access_preference or active.access
        active.status_thoughts = state.status_thoughts == true
        active.show_token_usage = state.show_token_usage ~= false
        active.show_context_growth = state.show_context_growth == true
        active.show_transcript_guides = state.show_transcript_guides ~= false
        active.show_exchange_timestamps = state.show_exchange_timestamps ~= false
        active.show_sticky_prompt = state.show_sticky_prompt ~= false
        -- The response can precede the session publication, so state.session may still hold an
        -- older value. An applied configuration committed exactly the requested fields; access
        -- alone is resolved against provider capability and is shown as the saved preference.
        if applied then
          for key, value in pairs(params) do
            if key ~= "access" then active[key] = vim.deepcopy(value) end
          end
        end
        if completed then completed(applied) end
        if current() and picker.is_open("harness-config") then picker.update(build_spec()) end
      end)
      session.activate_harness(previous)
      if current() and picker.is_open("harness-config") then picker.update(build_spec()) end
    end
    local function apply_access(policy, completed)
      configure({ access = policy }, completed)
    end
    local function set_approval_mode(mode)
      if defaults then configure({ approval_mode = mode }) return end
      local previous_mode = active.approval_mode or "ask"
      active.approval_mode, pending = mode, true
      local session = require("forge.session")
      local previous = session.harness
      session.activate_harness(state)
      require("forge.views.harness.controller").task_transition({
        action = "permission", change = { kind = "set_approval", mode = mode },
      }, nil, function(applied)
        if not current() then return end
        pending = false
        active.approval_mode = applied and mode or previous_mode
        if picker.is_open("harness-config") then picker.update(build_spec()) end
      end)
      session.activate_harness(previous)
      if current() and picker.is_open("harness-config") then picker.update(build_spec()) end
    end
    local function configure_ask(selection, completed)
      if defaults then
        configure({ ask_model = selection }, function(applied)
          ask = vim.deepcopy(state.ask_model)
          if completed then completed(applied) end
        end)
        return
      end
      pending = true
      require("forge.views.harness.ask_model").configure(state, selection, function(failure)
        if not current() then return end
        pending = false
        if failure then notifications.error(failure, "Ask model")
        else
          ask = vim.deepcopy(state.ask_model)
        end
        if completed then completed(failure == nil) end
        if current() and picker.is_open("harness-config") then picker.update(build_spec()) end
      end)
    end
    local function toggle(context, direction)
      if pending or not context.option then return end
      local id = context.option.id
      if id == "ask-override" then
        if ask.model then configure_ask(vim.empty_dict()) return end
        local models = main_catalog.model_list or {}
        local model = require("forge.views.harness.model_options").find(models, active.resolved_model or active.model)
        if not model then notifications.error("The main model is not available in the provider model list", "Ask model") return end
        local speeds = require("forge.views.harness.model_options").speeds(model, state.capability or {})
        configure_ask({ model = model.id,
          effort = vim.tbl_contains(model.reasoning or {}, active.effort) and active.effort or model.default_reasoning,
          service_tier = vim.tbl_contains(speeds, active.service_tier or "default") and (active.service_tier or "default") or "default" })
        return
      end
      if id == "ask-model" or id == "ask-thinking" or id == "ask-speed" then
        if not ask.model then return end
        local models = main_catalog.model_list or {}
        local model_options = require("forge.views.harness.model_options")
        local model = model_options.find(models, ask.model)
        local selection = vim.deepcopy(ask)
        if id == "ask-model" then
          local model_ids = vim.tbl_map(function(candidate) return candidate.id end, models)
          selection.model = cycle(model_ids, ask.model, direction)
          model = model_options.find(models, selection.model)
          selection.effort = model and (model.default_reasoning or (model.reasoning or {})[1]) or nil
          local speeds = model_options.speeds(model, state.capability or {})
          if not vim.tbl_contains(speeds, selection.service_tier or "default") then selection.service_tier = "default" end
        elseif id == "ask-thinking" then
          selection.effort = cycle(model and model.reasoning or {}, ask.effort, direction)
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
        return_state = picker.capture_state()
        picker.close(false)
        access.directories(state, apply_access, reopen,
          id == "readable-directories" and "read" or "write")
        return
      end
      if id == "approval-mode" then
        set_approval_mode(cycle({ "ask", "deny", "allow" }, active.approval_mode or "ask", direction or 1))
        return
      end
      if id == "shell" then
        local values = { "system" }
        if vim.fn.executable("nu") == 1 then values[#values + 1] = "nushell" end
        local position = active.shell == "nushell" and #values or 1
        configure({ shell = values[(position - 1 + (direction or 1)) % #values + 1] })
      elseif id == "tui-test" then
        if state.tui_test_pending then return end
        pending = true
        require("forge.views.harness.controller").toggle_tui_test(state, function()
          pending = false
          if current() and picker.is_open("harness-config") then picker.update(build_spec()) end
        end)
      elseif id == "check-editing" then
        if defaults then configure({ check_editing = not state.check_editing }) return end
        pending = true
        rpc.active.check_editing_set(session_id, { enabled = not state.check_editing }, function(result, failure)
          if not current() then return end
          pending = false
          if failure then notifications.error(failure, "Harness checks")
          else
            state.check_editing = result.check_editing == true
            if require("forge.session").harness == state then
              require("forge.views.harness.controller").refresh_winbar()
            end
          end
          if picker.is_open("harness-config") then picker.update(build_spec()) end
        end)
      elseif id == "subagent-tools" then
        configure({ subagent_tools = (active.subagent_tools == nil and state.subagent_tools or active.subagent_tools) ~= true })
      elseif id == "lsp-tools" then
        configure({ lsp_tools = (active.lsp_tools == nil and state.lsp_tools or active.lsp_tools) ~= true })
      elseif id == "session-tools" then
        configure({ session_tools = not (active.session_tools ~= false and (active.session_tools ~= nil or state.session_tools ~= false)) })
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
      elseif id == "tree-sitter-diff" then
        local preferences = require("forge.shared.diff_preferences")
        if preferences.set_structural(not preferences.structural()) then picker.update(build_spec()) end
      elseif id == "diff-delimiters" then
        local preferences = require("forge.shared.diff_preferences")
        if preferences.set_delimiters(not preferences.delimiters()) then picker.update(build_spec()) end
      elseif id == "diff-extractions" then
        local preferences = require("forge.shared.diff_preferences")
        if preferences.set_extractions(not preferences.extractions()) then picker.update(build_spec()) end
      elseif id == "hide-rename-references" then
        local preferences = require("forge.shared.diff_preferences")
        if preferences.set_hide_rename_references(not preferences.hide_rename_references()) then picker.update(build_spec()) end
      elseif id == "logging" then
        return_state = picker.capture_state()
        select_log_level(session_id, status, host, reopen)
      end
    end
    current = function()
      return M._revision == owner_revision and not state.switching_provider
        and state.session ~= nil and state.session.id == session_id
        and (not defaults or defaults.current())
    end
    local provider_features = require("forge.views.harness.provider_features").new(current, function()
      if picker.is_open("harness-config") then picker.update(build_spec()) end
    end)
    local function model_descriptor()
      local model = active.model == "default" and active.resolved_model or active.model
      return model_options.find(main_catalog.model_list, model)
    end
    local function change_main(id, direction)
      if id == "main-model" then
        local models = main_catalog.model_list or {}
        local values = vim.tbl_map(function(model) return model.id end, models)
        local selected = cycle(values, active.model, direction)
        for _, model in ipairs(models) do
          if model.id == selected then
            local speeds = model_options.speeds(model, state.capability or {})
            configure({ model = selected, effort = model.default_reasoning or (model.reasoning or {})[1] or "default",
              context_window = model_options.context_id(model) or vim.NIL,
              service_tier = vim.tbl_contains(speeds, active.service_tier or "default") and active.service_tier or "default" })
            return
          end
        end
      elseif id == "main-thinking" then
        local choices = require("forge.views.harness.model_options").reasoning_choices(model_descriptor())
        configure({ effort = cycle(choices, active.effort, direction) })
      elseif id == "main-context" then
        local model = model_descriptor()
        local choices = model_options.context_ids(model)
        if #choices < 2 then return end
        local selected = model_options.context_id(model, active.context_window)
        configure({ context_window = model_options.cycle(choices, selected, direction) })
      elseif id == "main-speed" then
        local values = require("forge.views.harness.model_options").speeds(model_descriptor(), state.capability or {})
        configure({ service_tier = cycle(values, active.service_tier or "default", direction) })
      end
    end
    local function activate(id)
      return_state = picker.capture_state()
      if id == "jumplist" then
        picker.close(false)
        require("forge.views.harness.model_jumplist").open({
          host = host, provider = active.provider, model_list = main_catalog.model_list or {},
          capability = state.capability, current_speed = active.service_tier,
          current_context = active.context_window,
          current_model = active.resolved_model or active.model, is_current = current, on_close = reopen,
          on_select = function(entry)
            local model = model_options.find(main_catalog.model_list, entry.model)
            configure({
              model = entry.model,
              effort = entry.effort,
              service_tier = entry.service_tier,
              context_window = entry.context_window or model_options.context_id(model, active.context_window) or vim.NIL,
            }, reopen)
          end,
        })
        return
      end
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
        local models = vim.deepcopy(main_catalog.model_list or {})
        for _, model in ipairs(models) do
          if model.id == ask.model then model.selected_reasoning = ask.effort end
        end
        picker.close(false)
        require("forge.views.harness.model_picker").open({ host = host, model_list = models,
          provider = active.provider, current_model = ask.model or active.model, is_current = current,
          capability = state.capability, current_speed = ask.service_tier,
          hide_context = true, on_close = reopen,
          on_confirm = function(value)
            picker.close(false)
            configure_ask({ model = value.model, effort = value.effort, service_tier = value.service_tier },
              reopen)
          end })
        return
      end
      if id == "main-model" then
        local models = vim.deepcopy(main_catalog.model_list or {})
        for _, model in ipairs(models) do
          if model.id == active.model or active.model == "default" and model.is_default then
            model.selected_reasoning = active.effort
            model.selected_context_window = model_options.context_id(model, active.context_window)
          end
        end
        picker.close(false)
        require("forge.views.harness.model_picker").open({ host = host, model_list = models,
          provider = active.provider, current_model = active.model, is_current = current,
          capability = state.capability, current_speed = active.service_tier,
          on_close = reopen,
          on_confirm = function(value)
            picker.close(false)
            configure(value, reopen)
          end })
      elseif id == "main-provider" then
        if defaults then defaults.select_provider(host)
        else require("forge.views.harness.controller").select_provider() end
      elseif id:match("^main%-") then
        change_main(id, 1)
      else
        toggle({ option = { id = id } }, 1)
      end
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
          description = defaults and id == "main-provider" and "Default provider for new chats. Existing chats keep their provider." or nil,
          disabled_reason = disabled, muted = muted,
          input = kind == "input" and { kind = "choice", values = duration.choices(), initial = duration.selection(active[id]) } or nil }
      end
      local catalog_disabled = not main_catalog.model_list and (main_catalog.failure or "Loading models")
        or #main_catalog.model_list == 0 and "The provider advertised no models." or nil
      local function thinking_disabled(model)
        if catalog_disabled then return catalog_disabled end
        if not capability.effort_selection then return "Reasoning effort selection is unavailable for this provider" end
        if not model or #(model.reasoning or {}) == 0 then return "This model advertises no reasoning choices." end
      end
      local ask_disabled = not ask.model and "Enable Override to change Ask settings." or catalog_disabled
      local model_id = active.model == "default" and active.resolved_model or active.model
      local main = {
        field("main-provider", "action", cli or "Unknown", "Provider"),
        field("main-model", "choice", model_id and model_options.label(main_catalog.model_list, model_id) or "Default", nil,
          not capability.model_selection and "Model selection is unavailable for this provider" or catalog_disabled),
        field("main-thinking", "choice", active.effort or "Default", "Thinking",
          thinking_disabled(model_descriptor())),
      }
      local main_model = model_descriptor()
      local speeds = model_options.speeds(main_model, capability)
      main[#main + 1] = field("main-speed", "choice", active.service_tier or "default", "Speed",
        catalog_disabled or (#speeds == 1 and (active.service_tier or "default") == "default"
          and "This model only supports default speed" or nil))
      if main_model then
        local choices = model_options.context_ids(main_model)
        local context_id = model_options.context_id(main_model, active.context_window)
        local label = model_options.context_label(main_model, context_id)
        if #choices > 1 or label and label ~= context_id then
          if #choices > 1 then
            for _, choice in ipairs(choices) do
              if choice ~= context_id and model_options.context_label(main_model, choice) == label then
                label = ("%s (%s)"):format(label, context_id)
                break
              end
            end
          end
          main[#main + 1] = field("main-context", "choice", label, "Context window",
            #choices < 2 and "This model has a fixed context window." or nil)
        end
      end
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
      return {
        owner = "harness-config", title = defaults and "Global defaults" or "Settings", host = host,
        size_ratio = 0.8, max_height = 30, width_ratio = 1, placement = "bottom",
        page_navigation = "tabs", wrap_pages = true, resume_state = resume_state,
        keymaps = {
          previous_field = "<C-Left>", next_field = "<C-Right>",
        },
        page_list = configuration_pages({
            row("models", "main-model", "Main model", "Model", main),
            row("models", "jumplist", "Main model", "Jumplist", {
              field("jumplist", "action", "Edit…", nil, not capability.model_selection and "Model selection is unavailable" or catalog_disabled),
            }),
            row("models", "ask-override", "Ask model", "Override", {
              field("ask-override", "toggle", ask.model ~= nil, "Enabled",
                not ask.model and (not capability.model_selection and "Model selection is unavailable for this provider" or catalog_disabled) or nil),
            }),
            row("models", "ask-model", "Ask model", "Model", {
              field("ask-model", "choice", (ask.model or active.resolved_model or active.model)
                 and model_options.label(main_catalog.model_list,
                  ask.model or active.resolved_model or active.model) or "Default", nil,
                ask_disabled or not capability.model_selection and "Model selection is unavailable for this provider" or nil),
              field("ask-thinking", "choice", ask.model and (ask.effort or "Default") or (active.effort or "Default"), "Thinking",
                ask_disabled or thinking_disabled(model_options.find(main_catalog.model_list, ask.model))),
              field("ask-speed", "choice", ask.model and (ask.service_tier or "default") or (active.service_tier or "default"), "Speed",
                ask_disabled),
            }),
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
            row("permissions", "tui-test", "Tools", "tui-test", defaults and {} or {
              field("tui-test", "toggle", state.tui_test == true, nil),
            }),
            row("permissions", "approval-timeout", "Tools", "Approval timeout", {
              field("approval_timeout", "input", duration.render(active.approval_timeout), nil),
            }),
            row("permissions", "tool-timeout", "Tools", "Tool / shell timeout", {
              field("tool_timeout", "input", duration.render(active.tool_timeout), nil),
            }),
            row("permissions", "check-editing", "Checks", "Allow editing", {
              field("check-editing", "toggle", state.check_editing == true, nil),
            }),
            row("permissions", "sandbox", "Sandbox", "Sandbox", sandbox),
            row("tools", "subagent-tools", "Tools", "Subagents", {
              field("subagent-tools", "toggle", (active.subagent_tools == nil and state.subagent_tools or active.subagent_tools) == true, "Enabled"),
            }),
            row("tools", "subagent-limit", "Tools", "Subagent limit", {
              field("subagent_limit", "choice", tostring(active.subagent_limit or state.subagent_limit or 8)),
            }),
            row("tools", "lsp-tools", "Tools", "LSP", {
              field("lsp-tools", "toggle", (active.lsp_tools == nil and state.lsp_tools or active.lsp_tools) == true, "Enabled"),
            }),
            row("tools", "session-tools", "Tools", "Session history", {
              field("session-tools", "toggle", active.session_tools ~= false and (active.session_tools ~= nil or state.session_tools ~= false), "Enabled"),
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
            row("system", "tree-sitter-diff", "Display", "Tree-sitter diff", {
              field("tree-sitter-diff", "toggle", require("forge.shared.diff_preferences").structural(), "Enabled"),
            }),
            row("system", "diff-delimiters", "Display", "Highlight diff delimiters", {
              field("diff-delimiters", "toggle", require("forge.shared.diff_preferences").delimiters(), "Enabled"),
            }),
            row("system", "diff-extractions", "Display", "Detect extractions", {
              field("diff-extractions", "toggle", require("forge.shared.diff_preferences").extractions(), "Enabled"),
            }),
            row("system", "hide-rename-references", "Display", "Hide rename references", {
              field("hide-rename-references", "toggle", require("forge.shared.diff_preferences").hide_rename_references(), "Enabled"),
            }),
            row("system", "logging", "Debug", "Logging", {
              field("logging", "action", status.level, "Level"),
            }),
        }, provider_features),
        on_field_submit = function(context, value, complete)
          if not current() then complete("This session is no longer active.") return end
          if pending then complete("Another setting is being saved. Try again.") return end
          local id = context.field.id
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
          if not current() or pending then return end
          local id = context.field.id
          if context.page and context.page.id == "providers" then provider_features.toggle(id)
          elseif id == "subagent_limit" then
            local limit = active.subagent_limit or state.subagent_limit or 8
            local next_limit = math.max(1, limit + direction)
            if action == "change" and next_limit ~= limit then
              configure({ subagent_limit = next_limit })
            end
          elseif action == "activate" then activate(id)
          elseif id == "compact-threshold" then
            local policy = vim.deepcopy(active.auto_compaction or { enabled = false, threshold_tokens = 128000 })
            policy.threshold_tokens = threshold.change(policy.threshold_tokens, direction,
              active.context_usage and active.context_usage.size)
            configure({ auto_compaction = policy })
          elseif id:match("^main%-") then change_main(id, direction)
          else toggle({ option = { id = id } }, direction) end
        end,
      }
    end
    do
      local function receive_models(model_list, failure)
        if not current() then return end
        main_catalog.model_list, main_catalog.failure = model_list, failure
        if failure then notifications.error(failure, "Harness models") end
        if picker.is_open("harness-config") then picker.update(build_spec()) end
      end
      if defaults then defaults.models(receive_models)
      else
        local session = require("forge.session")
        local previous = session.harness
        session.activate_harness(state)
        require("forge.views.harness.provider_catalog").models(false, receive_models)
        session.activate_harness(previous)
      end
    end
    background_config = require("forge.views.harness.background_configuration").new({
      session_id = session_id, host = host,
      current = current,
      changed = function() if background_config and picker.is_open("harness-config") then picker.update(build_spec()) end end,
      reopen = reopen,
    })
    commit_config = require("forge.views.harness.background_configuration").new({
      purpose = "commit", session_id = session_id, host = host, current = current,
      changed = function() if commit_config and picker.is_open("harness-config") then picker.update(build_spec()) end end,
      reopen = reopen,
    })
    picker.open(build_spec())
    provider_features.load()
  end)
end

return M
