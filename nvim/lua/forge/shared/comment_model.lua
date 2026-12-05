local M = {}
local ask_model = require("forge.views.harness.ask_model")
local catalog = require("forge.views.harness.provider_catalog")
local command_set = require("forge.shared.view_command_set")
local display_text = require("forge.render.display_text")
local keymaps = require("forge.shared.keymaps")
local model_options = require("forge.views.harness.model_options")
local model_picker = require("forge.views.harness.model_picker")
local model_status = require("forge.render.harness.model_status")
local notifications = require("forge.infra.notifications")
local picker = require("forge.views.picker")

---@class ForgeCommentStatusSegment
---@field text string
---@field group string|string[]

---@class ForgeCommentModelOptions
---@field buffer integer
---@field window integer
---@field parent integer
---@field title string
---@field harness? ForgeHarnessPresentationState
---@field session_model? boolean

---@class ForgeCommentModelCommands
---@field slash table<string, fun()>
---@field when_configured fun(action: fun())
---@field refresh_header fun()

---@param title string
---@param width integer
---@param status? ForgeCommentStatusSegment[]
---@return {[1]: string, [2]: string|string[]}[]
local function border_title(title, width, status)
  local title_width = math.max(1, width - 3)
  if vim.fn.strdisplaywidth(title) > title_width then
    title = display_text.take_prefix(title, title_width - 1).prefix .. "…"
  end
  local chunks = { { "─", "FloatBorder" }, { " " .. title .. " ", "ForgeStatusLabel" } }
  local available = width - vim.fn.strdisplaywidth(title) - 7
  if not status or available < 2 then return chunks end
  local status_width = 0
  for _, segment in ipairs(status) do status_width = status_width + vim.fn.strdisplaywidth(segment.text) end
  local right_width = math.min(status_width, available)
  local clipped = right_width < status_width
  local remaining = right_width - (clipped and 1 or 0)
  local right = {}
  local used = 0
  for _, segment in ipairs(status) do
    local cells = vim.fn.strdisplaywidth(segment.text)
    local text = cells <= remaining and segment.text or display_text.take_prefix(segment.text, remaining).prefix
    if text == "" then break end
    right[#right + 1] = { text, segment.group }
    cells = vim.fn.strdisplaywidth(text)
    remaining, used = remaining - cells, used + cells
    if text ~= segment.text then break end
  end
  if clipped then
    right[#right + 1] = { "…", "ForgeStatusLabel" }
    used = used + 1
  end
  chunks[#chunks + 1] = { ("─"):rep(available - used + 1) .. " ", "FloatBorder" }
  vim.list_extend(chunks, right)
  chunks[#chunks + 1] = { " ─", "FloatBorder" }
  return chunks
end

---@class ForgeCommentAnswerActivity
---@field elapsed_ms integer Accumulated active execution time.
---@field running_since_ms? integer Start of the current active interval, in epoch milliseconds.
---@field successful_tools integer
---@field total_tools integer

---@class ForgeCommentAnswerProgress
---@field model? string
---@field effort? string
---@field model_label? string
---@field service_tier? string
---@field activity? ForgeCommentAnswerActivity
---@field thought? ForgeMarkdownPreviewBlock

---@param activity ForgeCommentAnswerActivity
---@return integer
local function elapsed_ms(activity)
  if type(activity.running_since_ms) ~= "number" then return activity.elapsed_ms end
  local seconds, microseconds = vim.uv.gettimeofday()
  local now = seconds * 1000 + math.floor(microseconds / 1000)
  return activity.elapsed_ms + math.max(0, now - activity.running_since_ms)
end

---Redraw at the next whole second while the exchange clock is running. Pass nil to release it.
---@param redraw fun(): boolean? False when the answer no longer owns a card.
---@return fun(progress: ForgeCommentAnswerProgress?)
function M.track_clock(redraw)
  local timer
  local function stop()
    if not timer then return end
    timer:stop()
    timer:close()
    timer = nil
  end
  return function(progress)
    local activity = progress and progress.activity
    if type(activity) ~= "table" or type(activity.running_since_ms) ~= "number" then stop() return end
    if timer then return end
    local clock = assert(vim.uv.new_timer())
    timer = clock
    clock:start(1000 - elapsed_ms(activity) % 1000, 1000, vim.schedule_wrap(function()
      if timer == clock and redraw() == false then stop() end
    end))
  end
end

---@param block ForgeMarkdownPreviewBlock
---@return ForgeCommentStatusSegment[]
local function thought_segments(block)
  local text = block.text[1] or ""
  local spans, boundary = {}, { 0, #text }
  for index, decoration in ipairs(block.metadata.decoration or {}) do
    local first, last = decoration.range.start, decoration.range["end"]
    if first.row == 0 and first.column < #text then
      local finish = last.row == 0 and math.min(last.column, #text) or #text
      spans[#spans + 1] = { first = first.column, finish = finish, decoration = decoration, order = index }
      boundary[#boundary + 1] = first.column
      boundary[#boundary + 1] = finish
    end
  end
  table.sort(boundary)
  table.sort(spans, function(a, b)
    if a.decoration.priority ~= b.decoration.priority then return a.decoration.priority < b.decoration.priority end
    return a.order < b.order
  end)
  local segments = {}
  for index = 2, #boundary do
    local first, finish = boundary[index - 1], boundary[index]
    if first < finish then
      local groups = {}
      for _, span in ipairs(spans) do
        if span.first <= first and finish <= span.finish then
          groups[#groups + 1] = span.decoration.capture
        end
      end
      local group = #groups > 1 and groups or groups[1] or "ForgeHarnessCommentary"
      segments[#segments + 1] = { text = text:sub(first + 1, finish), group = group }
    end
  end
  return segments
end

---Render the model and live activity in a question card or composer.
---@param state ForgeHarnessPresentationState?
---@param progress ForgeCommentAnswerProgress?
---@return ForgeCommentStatusSegment[]
function M.status(state, progress)
  local active = state and state.session
  local models = active and state.model_provider == active.provider and state.model_list or nil
  if not progress then
    if not active then return { { text = "Resolving model…", group = "ForgeStatusHint" } } end
    progress = ask_model.selection(state, models)
  end
  local model = model_options.find(models, progress.model)
  local id = model and model.id or progress.model
  local saved_label = type(progress.model_label) == "string" and progress.model_label
    or active and active.model == id and type(active.model_label) == "string" and active.model_label or nil
  local label = model_options.label(models, id, saved_label)
  local effort = model_options.thinking(model, progress.effort ~= "" and progress.effort or nil)
  local status = model_status.segments(label .. " " .. effort, progress.service_tier)
  local function append(text, group)
    if text == "" then return end
    status[#status + 1] = keymaps.winbar_separator
    status[#status + 1] = { text = text, group = group }
  end
  local activity = progress.activity
  if type(activity) == "table" then
    append(("%ds"):format(math.floor(elapsed_ms(activity) / 1000)), "ForgeStatusLabel")
    if activity.total_tools > 0 then
      append(("%d/%d tools"):format(activity.successful_tools, activity.total_tools), "ForgeStatusLabel")
    end
  end
  if type(progress.thought) == "table" then
    local thought = thought_segments(progress.thought)
    if #thought > 0 then
      status[#status + 1] = keymaps.winbar_separator
      vim.list_extend(status, thought)
    end
  end
  return status
end

---@param options ForgeCommentModelOptions
---@return ForgeCommentModelCommands
function M.attach(options)
  local state = options.harness
  local session = state and state.session
  local id, provider = session and session.id, session and session.provider
  local buffer, window = options.buffer, options.window
  local commands = command_set.new()
  local pending, after_configured
  local resolving = 0
  local header

  local function current()
    return vim.api.nvim_win_is_valid(window) and vim.api.nvim_win_get_buf(window) == buffer
      and state and state.session and state.session.id == id and state.session.provider == provider
  end

  local function selection(models)
    if options.session_model then
      local active = state.session
      return { model = active.resolved_model or active.model, effort = active.effort, service_tier = active.service_tier }
    end
    return pending or ask_model.selection(state, models)
  end

  local function render()
    if not vim.api.nvim_win_is_valid(window) then return end
    local models = current() and state.model_provider == provider and state.model_list or nil
    local status = current() and M.status(state, selection(models)) or nil
    local chunks = border_title(options.title, vim.api.nvim_win_get_width(window), status)
    if vim.deep_equal(header, chunks) then return end
    vim.api.nvim_win_set_config(window, { title = chunks, title_pos = "left" })
    header = chunks
  end

  local function settle(failure)
    if not current() then return end
    if failure then
      after_configured = nil
      notifications.error(failure, "Ask model")
    end
    if pending or resolving > 0 then return end
    local action = after_configured
    after_configured = nil
    if action then action() end
  end

  -- Keep rapid key presses ordered, and wait for the host before sending an answer with the new selection.
  local function configure(requested)
    ask_model.configure(state, requested, function(failure)
      if pending ~= requested and state.session and state.session.id == id and state.session.provider == provider then
        configure(pending)
        return
      end
      pending = nil
      render()
      settle(failure)
    end)
  end

  local function select_values(values)
    local writing = pending ~= nil
    pending = values
    render()
    if not writing then configure(values) end
  end

  local function with_models(action)
    if not current() then return end
    resolving = resolving + 1
    catalog.models(false, function(models, failure)
      if current() and not failure then action(models) end
      resolving = resolving - 1
      settle(failure)
    end, state)
  end

  local function change_effort(direction)
    with_models(function(models)
      local selected = selection(models)
      local model = model_options.find(models, selected.model)
      local effort = model_options.step_thinking(model, selected.effort, direction)
      if not effort or effort == model_options.thinking(model, selected.effort) then return end
      select_values({ model = model.id, effort = effort, service_tier = selected.service_tier })
    end)
  end

  local function toggle_speed(tier)
    with_models(function(models)
      local selected = selection(models)
      local model = model_options.find(models, selected.model)
      if not model or not vim.tbl_contains(model_options.speeds(model, state.capability), tier) then
        notifications.warn("The Ask model does not support " .. tier .. " mode", "Ask model")
        return
      end
      select_values({ model = model.id, effort = selected.effort,
        service_tier = selected.service_tier == tier and "default" or tier })
    end)
  end

  local function select_model()
    if not current() then return end
    if state.capability.model_selection ~= true then
      notifications.warn("The current provider does not support model selection", "Ask model")
      return
    end
    local host = { window_list = { options.parent }, control_win = window }
    local loading = "plan-comment-model-" .. buffer
    picker.open({ owner = loading, host = host, page_list = { {
      id = "model-loading", title = "Select Model", option_list = {}, empty_text = "Loading models...",
    } }, on_confirm = function() return false end })
    local function failed(failure)
      if not picker.is_open(loading) then return end
      picker.close()
      if current() then notifications.error(failure, "Ask model") end
    end
    catalog.models(false, function(models, failure)
      if not current() or not picker.is_open(loading) then return end
      if failure then failed(failure) return end
      local selected = selection(models)
      local model = model_options.find(models, selected.model)
      if model then model.selected_reasoning = model_options.thinking(model, selected.effort) end
      model_picker.open({ host = host, model_list = models, provider = provider, current_model = selected.model,
        capability = state.capability, current_speed = selected.service_tier,
        hide_context = true, is_current = current, on_confirm = function(value)
          select_values({ model = value.model, effort = value.effort, service_tier = value.service_tier })
        end })
    end, state)
  end

  local slash = {}
  if provider and not options.session_model then
    command_set.register(commands, "model", select_model)
    command_set.register(commands, "effort_down", function() change_effort(-1) end)
    command_set.register(commands, "effort_up", function() change_effort(1) end)
    keymaps.setup_view_keymaps(buffer, "harness", commands)
    slash = { ["/model"] = select_model, ["/fast"] = function() toggle_speed("fast") end,
      ["/ultrafast"] = function() toggle_speed("ultrafast") end }
    vim.api.nvim_create_autocmd("BufEnter", { buffer = buffer, callback = render })
    if state.capability.model_selection then
      catalog.models(false, function() if current() then render() end end, state)
    end
  end
  render()
  return { slash = slash, refresh_header = render, when_configured = function(action)
    if pending or resolving > 0 then after_configured = action else action() end
  end }
end

return M
