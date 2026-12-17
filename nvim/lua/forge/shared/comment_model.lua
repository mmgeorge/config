local M = {}
local ask_model = require("forge.views.harness.ask_model")
local display_text = require("forge.render.display_text")
local keymaps = require("forge.shared.keymaps")
local model_options = require("forge.views.harness.model_options")
local model_status = require("forge.render.harness.model_status")
local prompt = require("forge.shared.prompt")

---@class ForgeCommentStatusSegment
---@field text string
---@field group string|string[]

---@class ForgeCommentModelOptions
---@field buffer integer
---@field window integer
---@field parent integer
---@field title string
---@field harness? ForgeHarnessPresentationState
---@field kind "main"|"ask"
---@field discussion? ForgeInlineThread
---@field is_current? fun(): boolean
---@field resize? fun()

---@class ForgeCommentModelCommands
---@field editor ForgePrompt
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
---@param catalog? table[]
---@return ForgeCommentStatusSegment[]
function M.status(state, progress, catalog)
  local active = state and state.session
  local models = catalog or active and state.model_provider == active.provider and state.model_list or nil
  if not progress then
    if not active then return { { text = "Resolving model…", group = "ForgeStatusHint" } } end
    progress = ask_model.selection(state, models)
  end
  if not progress.model then return { { text = "Resolving model…", group = "ForgeStatusHint" } } end
  local model = model_options.find(models, progress.model)
  local id = model and model.id or progress.model
  local saved_label = type(progress.model_label) == "string" and progress.model_label
    or active and active.model == id and type(active.model_label) == "string" and active.model_label or nil
  local description = model_status.describe(models, id, progress.effort ~= "" and progress.effort or nil, saved_label)
  local status = model_status.segments(description, progress.service_tier)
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
  local buffer, window = options.buffer, options.window
  local editor, header
  local function render()
    if not vim.api.nvim_win_is_valid(window) then return end
    local catalog = editor.model_catalog
    local status
    if (options.discussion or editor.provider) and prompt.current(editor) then
      local selected = prompt.selection(editor)
      if options.discussion or options.kind == "main" then
        local link = options.discussion and options.discussion.link
        local active = link and link.model and link or state and state.session or catalog and catalog.initial_model or selected
        local models = catalog and catalog.models or state and state.model_provider == active.provider and state.model_list
        if models or model_options.concrete(selected.model) then
          status = model_status.segments(model_status.selection(active, selected, models))
        end
      else
        status = M.status(state, selected, catalog and catalog.models)
      end
    end
    local chunks = border_title(options.title, vim.api.nvim_win_get_width(window), status)
    if vim.deep_equal(header, chunks) then return end
    vim.api.nvim_win_set_config(window, { title = chunks, title_pos = "left" })
    header = chunks
  end
  if options.discussion then
    local session = state and state.session
    local link = options.discussion.link
    local settings = link.model and link or session
    editor = prompt.attach(buffer, { kind = "discussion", window = window, parent = options.parent,
      standalone = not options.discussion.opened and not link.origin_session_id,
      resolved_model = settings and settings.resolved_model,
      provider = link.provider or session and session.provider,
      workspace = link.workspace or session and session.workspace or options.discussion.source.scope.workspace,
      selection = settings and { model = settings.model, effort = settings.effort, service_tier = settings.service_tier,
        context_window = settings.context_window },
      is_current = options.is_current, resize = options.resize, on_settings_changed = render })
    if not session and (not link.origin_session_id or link.provider) then
      local current = prompt.capture_owner(editor)
      prompt.models(editor, function(_, failure)
        if not current() then return end
        if failure then require("forge.infra.notifications").error(failure, "Discussion model") end
        render()
      end)
    end
  else
    editor = prompt.attach(buffer, { kind = options.kind, session = state, window = window, parent = options.parent,
      is_current = options.is_current, resize = options.resize, on_settings_changed = render })
  end
  vim.api.nvim_create_autocmd("BufEnter", { buffer = buffer, callback = render })
  render()
  return { editor = editor, refresh_header = render }
end

return M
