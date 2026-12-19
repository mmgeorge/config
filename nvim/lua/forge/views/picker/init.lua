local Picker = {}

local command_set = require("forge.shared.view_command_set")
local command_specs = require("forge.shared.command_specs")
local config = require("forge.infra.config")
local input = require("forge.views.picker.input")
local keymaps = require("forge.shared.keymaps")
local layout = require("forge.views.picker.layout")
local notifications = require("forge.infra.notifications")
local popup_window = require("forge.infra.popup_window")
local render = require("forge.views.picker.render")
local search_input = require("forge.views.picker.search_input")
local picker_state = require("forge.views.picker.state")
local picker_window = require("forge.views.picker.window")
local page_navigation = require("forge.views.picker.page_navigation")
local field_input = require("forge.views.picker.field_input")
local prompt = require("forge.shared.prompt")
local attachment = require("forge.views.harness.attachment")

local active = nil
local install_action_keymaps
local render_view

-- A picker that takes focus by itself, such as a permission review or a question, can open while
-- the user is typing, and the next letters or Enter would then pick a decision the user never saw.
-- Its owner holds it while the editor is in a typing mode; such a picker also sets
-- `input_settle_ms`, and every open of it settles: it discards every typed key except its close and
-- interrupt keys until the keyboard has been quiet for the interval, each discarded key restarting
-- it. The keyboard observer discards keys after mappings resolve, so neither a picker mapping nor a
-- global one runs. Only the release timer ends the settling, and it redraws the title in the same
-- step, so the "waiting" notice is shown exactly while keys are discarded. A guarded picker that
-- closes for any reason but the user's own decision or close, as on expiry or a host resolution,
-- discards keys for the same interval, so keys aimed at it do not land in the window beneath.
Picker.focus_taking_settle_ms = 350
local settle_namespace = vim.api.nvim_create_namespace("ForgePickerInputSettle")
---@type {instance?: table, until_ms: number, interval_ms: number, pass_keys: table<string, boolean>, release_pending?: boolean}?
local input_settle = nil

local function settle_pass_keys(instance)
  local pass_keys = { [vim.keycode("<C-c>")] = true }
  for _, key in ipairs(keymaps.view_keys_for("picker", "close", instance.spec.keymaps)) do
    pass_keys[vim.keycode(key)] = true
  end
  for _, action in ipairs(instance.spec.action_list or {}) do
    if action.interrupt and action.key then pass_keys[vim.keycode(action.key)] = true end
  end
  return pass_keys
end

local function end_settling(guard)
  if input_settle ~= guard then return end
  input_settle = nil
  local instance = guard.instance
  if not instance then return end
  instance.settling = false
  if instance == active then render_view(instance) end
end

---Release the guard once the keyboard has been quiet for its interval. The check runs on a fixed
---interval timer, which never runs under the keyboard observer's textlock.
---@param guard table
local function schedule_settle_end(guard)
  if guard.release_pending then return end
  guard.release_pending = true
  vim.defer_fn(function()
    guard.release_pending = false
    if input_settle ~= guard then return end
    if vim.uv.now() >= guard.until_ms then end_settling(guard) else schedule_settle_end(guard) end
  end, guard.interval_ms)
end

---@param instance? table Picker that settles, or nil after a guarded picker closed by itself.
---@param until_ms number Loop time at which the keyboard counts as quiet.
---@param interval_ms number
---@param pass_keys table<string, boolean>
local function begin_settling(instance, until_ms, interval_ms, pass_keys)
  local guard = { instance = instance, until_ms = until_ms, interval_ms = interval_ms, pass_keys = pass_keys }
  input_settle = guard
  if instance then instance.settling = true end
  schedule_settle_end(guard)
end

local editing_special_key = { [vim.keycode("<Del>")] = true, [vim.keycode("<Insert>")] = true }

---Report whether a key typed in a picker's list resolves to something the picker allows: one of
---the list buffer's own mappings, the command line, or a special key such as a mouse click. A
---built-in Normal-mode command, or a global mapping such as `Y` mapped to `P`, would edit the
---unmodifiable list and raise E21, so the picker takes it without effect.
---@param typed string Raw key sequence after mapping resolution.
---@return boolean
local function picker_accepts(typed)
  if typed == ":" or vim.fn.maparg(typed, "n", false, true).buffer == 1 then return true end
  return typed:byte(1) == 0x80 and not editing_special_key[typed]
end

---True while the keys a discarded mapping produced are still arriving. A mapping's right-hand
---side after its first key reaches the observer with no typed keys, so it is discarded with the
---key that started it; the next typed key, or the next main-loop turn, ends the run.
local discarding_mapping = false

vim.on_key(function(_, typed)
  if not typed or typed == "" then
    if discarding_mapping then return "" end
    return
  end
  discarding_mapping = false
  local guard = input_settle
  if guard and not guard.pass_keys[typed] then
    -- The loop clock is cached while a batch of keys is processed, and a stale time would end the
    -- interval early while keys still arrive.
    vim.uv.update_time()
    guard.until_ms = vim.uv.now() + guard.interval_ms
    schedule_settle_end(guard)
    return ""
  end
  local instance = active
  if instance and vim.api.nvim_get_current_buf() == instance.buf and vim.api.nvim_get_mode().mode == "n"
    and not picker_accepts(typed) then
    discarding_mapping = true
    vim.schedule(function() discarding_mapping = false end)
    return ""
  end
end, settle_namespace)

local function valid_window(win)
  return win and vim.api.nvim_win_is_valid(win)
end

local function picker_keys(instance, command)
  return keymaps.view_keys_for("picker", command, instance.spec.keymaps)
end

local function close_field_editor(instance)
  local editor = instance.field_editor
  if not editor then return end
  instance.field_editor = nil
  field_input.close(editor)
end

local function fixed_dimension(size, ratio)
  assert(type(ratio) == "number" and ratio > 0 and ratio <= 1,
    "picker size ratio must be greater than zero and at most one")
  return math.max(1, math.min(size - 2, math.floor(size * ratio) - 2))
end

local function window_width(spec, host_width)
  if spec.width_ratio then return fixed_dimension(host_width, spec.width_ratio) end
  return spec.size_ratio and fixed_dimension(host_width, spec.size_ratio) or math.max(30, host_width - 2)
end

---@param spec { size_ratio?: number, height_ratio?: number, max_height?: integer, fit_content?: boolean }
---@param content_height integer
---@param host_height integer
---@return integer
local function window_height(spec, content_height, host_height)
  local available = math.max(1, host_height - 2)
  local minimum = math.min(12, available)
  if spec.size_ratio then
    local height = fixed_dimension(host_height, spec.size_ratio)
    if spec.max_height then return math.min(height, spec.max_height - 2) end
    return math.max(minimum, height)
  end
  if spec.height_ratio ~= nil then
    assert(type(spec.height_ratio) == "number" and spec.height_ratio > 0 and spec.height_ratio <= 1,
      "picker height ratio must be greater than zero and at most one")
    available = math.min(available, math.max(4, math.floor(host_height * spec.height_ratio)))
  end
  return math.max(minimum,
    math.min(content_height, spec.fit_content and available or config.options.picker.max_height, available))
end

local clip_title = page_navigation.clip

local function title_chunks(instance, width)
  local page = picker_state.page(instance.state, instance.spec)
  local pages = instance.spec.page_list
  local tabs = instance.spec.page_navigation == "tabs" and #pages > 1
  local page_counter = instance.spec.show_page_counter and ("%d/%d"):format(instance.state.page_index, #pages)
  local title_width = width
  if page_counter then
    local counter_width = vim.fn.strdisplaywidth(page_counter)
    if width <= counter_width + 5 then return { { page_counter, "ForgePickerHint" } } end
    title_width = width - counter_width - 3
  end
  local chunks
  if tabs then
    local name = instance.spec.title or page.header_title or "Select"
    chunks = page_navigation.title(name, pages, instance.state.page_index, title_width)
  else
    local title = page.header_title or (instance.spec.page_navigation and instance.spec.title)
      or page.title or instance.spec.title or "Select"
    title = title .. (page.header_title_suffix or "")
    if page_counter then title = clip_title(title, title_width - 3, page.header_title_suffix) end
    chunks = { { "  " .. title .. " ", "ForgePickerSection" } }
    if not page_counter and #pages > 1 then
      chunks[#chunks + 1] = { (" %d/%d "):format(instance.state.page_index, #pages), "ForgePickerHint" }
    end
  end
  local right = page.header_right or instance.spec.header_right
  local deadline = instance.spec.deadline
  if type(deadline) == "table" and type(deadline.expires_at_ms) == "number" then
    if instance.deadline_ms ~= deadline.expires_at_ms then
      instance.deadline_ms = deadline.expires_at_ms
      instance.deadline_origin = vim.uv.hrtime()
      local seconds, microseconds = vim.uv.gettimeofday()
      instance.deadline_remaining = math.max(0, deadline.expires_at_ms - seconds * 1000 - microseconds / 1000)
    end
    local seconds = math.max(0, math.ceil((instance.deadline_remaining - (vim.uv.hrtime() - instance.deadline_origin) / 1000000) / 1000))
    if seconds >= 3600 then
      right = ("%d:%02d:%02d"):format(math.floor(seconds / 3600), math.floor(seconds / 60) % 60, seconds % 60)
    else
      right = ("%02d:%02d"):format(math.floor(seconds / 60), seconds % 60)
    end
  end
  local item
  if page.show_item_counter then
    local count = #page.option_list
    local index = count > 0 and picker_state.selected_index(instance.state, instance.spec) or 0
    item = ("%d of %d"):format(index, count)
  elseif instance.frame and instance.frame.option_overflow then
    local overflow = instance.frame.option_overflow
    item = ("Rows %d–%d of %d"):format(overflow.first, overflow.last, overflow.count)
  end
  if item then right = right and right ~= "" and right .. " · " .. item or item end
  if instance.settling then
    right = "Waiting for typing to stop" .. (right and right ~= "" and " · " .. right or "")
  end
  if page_counter or right and right ~= "" then
    local left_width = 0
    for _, chunk in ipairs(chunks) do left_width = left_width + vim.fn.strdisplaywidth(chunk[1]) end
    local available = math.max(0, width - left_width - 3)
    if available > 0 then
      if page_counter then
        local extra = available - vim.fn.strdisplaywidth(page_counter .. " · ")
        right = right and extra > 0 and clip_title(right, extra) .. " · " .. page_counter or page_counter
      else
        right = clip_title(right, available)
      end
      chunks[#chunks + 1] = { string.rep("─", math.max(1, width - left_width - vim.fn.strdisplaywidth(right) - 2)), "FloatBorder" }
      local header = instance.spec.header_right
      if header and instance.spec.header_right_hl and vim.startswith(right, header) then
        chunks[#chunks + 1] = { " " .. header, instance.spec.header_right_hl }
        chunks[#chunks + 1] = { right:sub(#header + 1) .. " ", "ForgePickerHint" }
      else
        chunks[#chunks + 1] = { " " .. right .. " ", "ForgePickerHint" }
      end
    end
  end
  return chunks
end

local function update_deadline_timer(instance)
  if type(instance.spec.deadline) ~= "table" then
    if instance.timer then instance.timer:stop() instance.timer:close() instance.timer = nil end
    instance.deadline_ms = nil
    return
  end
  if instance.timer then return end
  instance.timer = vim.uv.new_timer()
  vim.uv.update_time()
  instance.timer:start(1000, 1000, vim.schedule_wrap(function()
    if active == instance and valid_window(instance.win) then
      local width = vim.api.nvim_win_get_width(instance.win)
      vim.api.nvim_win_set_config(instance.win, { title = title_chunks(instance, width), title_pos = "left" })
      require("forge.infra.command_line_redraw").request()
    end
  end))
end

local function action_list(instance, input_only)
  local actions = vim.list_extend(vim.deepcopy(instance.spec.action_list or {}),
    vim.deepcopy(picker_state.page(instance.state, instance.spec).action_list or {}))
  vim.list_extend(actions, vim.deepcopy(instance.spec.host.action_list or {}))
  return input_only and vim.tbl_filter(function(action) return action.input == true end, actions) or actions
end

local function input_hints(instance)
  local hint_list = {}
  local input_actions = action_list(instance, true)
  local overridden = {}
  for _, action in ipairs(input_actions) do
    for _, key in ipairs(action.command and picker_keys(instance, action.command) or { action.key }) do
      overridden[key] = true
    end
  end
  for _, command in ipairs({
    { id = "submit_input", label = "submit" },
    { id = "return_to_options", label = "options" },
    { id = "feedback", label = "options" },
    { id = "clear_input", label = "clear" },
  }) do
    local key = picker_keys(instance, command.id)[1]
    if key and not overridden[key] and (command.id ~= "return_to_options" or picker_state.page(instance.state, instance.spec).question_input) then
      hint_list[#hint_list + 1] = { text = key .. " " .. command.label }
    end
  end
  for _, action in ipairs(input_actions) do
    local key = action.command and picker_keys(instance, action.command)[1] or action.key
    if key then hint_list[#hint_list + 1] = { text = key .. " " .. (action.label or action.desc or action.id or "action") } end
  end
  return hint_list
end

function Picker._border_footer(instance, page, width)
  local hints = {}
  local function add(key, label, pinned)
    if key then hints[#hints + 1] = { text = key .. " " .. label, pinned = pinned } end
  end
  if instance.input_visible and not instance.options_focused then
    hints = input_hints(instance)
  else
    local specs = command_specs.view_spec_by_id.picker
    if instance.spec.show_close_hint then add(picker_keys(instance, "close")[1], specs.close.label) end
    local actions = action_list(instance, false)
    local function add_actions(after_help)
      for _, action in ipairs(actions) do
        if action.show_hint and (action.show_hint == "after_help") == after_help then
          local command = action.command and specs[action.command]
          local key = action.command and picker_keys(instance, action.command)[1] or action.key
          add(key, action.label or (command and command.label) or action.desc or action.id or "action", action.pin_hint)
        end
      end
    end
    add_actions(false)
    add(picker_keys(instance, "help")[1], specs.help.label, true)
    if page.search and page.search.show_hint then add(picker_keys(instance, "search")[1], specs.search.label) end
    add_actions(true)
  end

  -- Reserve space for help before deciding which contextual hints fit.
  local included, segments = {}, {}
  local available = width - 2
  local count = 0
  for _, pinned in ipairs({ true, false }) do
    for index, hint in ipairs(hints) do
      local size = vim.fn.strdisplaywidth(hint.text) + (count > 0 and 2 or 0)
      if (hint.pinned == true) == pinned and size <= available then
        included[index], available, count = true, available - size, count + 1
      end
    end
  end
  for index, hint in ipairs(hints) do
    if included[index] then segments[#segments + 1] = hint.text end
  end
  return #segments > 0 and table.concat(segments, "  ") or nil
end

local function clear_modal_keymaps(instance)
  for _, mapping in ipairs(instance.mapping_list) do
    if vim.api.nvim_buf_is_valid(mapping.buf) then
      pcall(vim.keymap.del, "n", mapping.key, { buffer = mapping.buf })
      if mapping.previous and next(mapping.previous) then
        vim.api.nvim_buf_call(mapping.buf, function() vim.fn.mapset("n", false, mapping.previous) end)
      end
    end
  end
  instance.mapping_list = {}
end

local function preserve_mapping(instance, buf, key)
  if vim.iter(instance.mapping_list):any(function(mapping) return mapping.key == key end) then return end
  local previous = vim.api.nvim_buf_call(buf, function()
    return vim.fn.maparg(key, "n", false, true)
  end)
  instance.mapping_list[#instance.mapping_list + 1] = {
    buf = buf,
    key = key,
    previous = previous,
  }
end

local function save_input_draft(instance, page, draft)
  instance.state.draft_by_page[page.id] = draft
  if instance.spec.save_input_draft then
    local option = picker_state.selected_option(instance.state, instance.spec)
    instance.spec.save_input_draft(page.id, instance.input_kind or "feedback", draft, option)
  end
end

local function capture_input(instance)
  if not instance.input_buf then return nil end
  local editor = prompt.get(instance.input_buf)
  if editor and prompt.current(editor) then return attachment.capture(instance.input_buf) end
  if not editor then return input.text(instance.input_buf) end
end

local function close_input(instance)
  if instance.input_buf and vim.api.nvim_buf_is_valid(instance.input_buf) then
    local draft = capture_input(instance)
    if draft ~= nil then save_input_draft(instance, picker_state.page(instance.state, instance.spec), draft) end
  end
  popup_window.close(instance.input_win, false)
  instance.input_buf = nil
  instance.input_win = nil
  instance.input_kind = nil
  instance.options_focused = nil
  instance.input_visible = false
end

local function close_search(instance)
  popup_window.close(instance.search_win, false)
  instance.search_buf = nil
  instance.search_win = nil
end

---@class ForgePickerSelectionContext
---@field page table
---@field option? table
---@field field? ForgePickerField
---@field query string
---@field preview_height integer Visible host rows above the picker.
---@field visible_first integer First visible index in the filtered options.
---@field visible_last integer Last visible index, zero for an empty page.

---@param instance table
---@return ForgePickerSelectionContext
local function selection_context(instance)
  local bounds = layout.host_bounds(instance.spec.host.window_list)
  local picker_top = vim.api.nvim_win_get_config(instance.win).row
  local page = picker_state.page(instance.state, instance.spec)
  local overflow = instance.frame and instance.frame.option_overflow
  return {
    page = page,
    visible_first = overflow and overflow.first or 1,
    visible_last = overflow and overflow.last or #page.option_list,
    option = picker_state.selected_option(instance.state, instance.spec),
    field = picker_state.selected_field(instance.state, instance.spec),
    query = picker_state.query(instance.state, instance.spec),
    preview_height = math.max(1, math.floor(picker_top) - bounds.top),
  }
end

---@param instance table
---@param force? boolean
local function notify_selection(instance, force)
  if not instance.spec.on_change then return end
  local context = selection_context(instance)
  local identity = context.page.id .. ":" .. (context.option and tostring(context.option.id or context.option.value or context.option.label) or "")
    .. (context.field and (":" .. context.field.id) or "")
  if not force and instance.notified_identity == identity
    and instance.notified_preview_height == context.preview_height then return end
  instance.notified_identity = identity
  instance.notified_preview_height = context.preview_height
  instance.spec.on_change(context, Picker)
end

--- Resolve category keys without shadowing row, field, or close commands.
function Picker._navigation_keys(instance)
  local reserved = {}
  local result = vim.tbl_extend("force", {}, instance.spec.keymaps or {}, { page_previous = {}, page_next = {} })
  local page = picker_state.page(instance.state, instance.spec)
  local command_list = { "previous", "next", "select", "scroll_previous", "scroll_next", "focus_input", "close", "help" }
  if page.search then command_list[#command_list + 1] = "search" end
  if page.allow_input and not page.read_only and not page.field_navigation then
    command_list[#command_list + 1] = "feedback"
  end
  if page.question_input then
    command_list[#command_list + 1] = "comment_answer"
    if page.question_input.allow_ask then command_list[#command_list + 1] = "ask_option" end
  end
  if page.field_navigation then
    vim.list_extend(command_list, { "next_field", "previous_field", "previous_value", "next_value", "toggle_field" })
  end
  for _, command in ipairs(command_list) do
    for _, key in ipairs(picker_keys(instance, command)) do
      reserved[vim.api.nvim_replace_termcodes(key, true, true, true)] = true
    end
  end
  for _, command in ipairs({ "page_previous", "page_next" }) do
    for _, key in ipairs(picker_keys(instance, command)) do
      local encoded = vim.api.nvim_replace_termcodes(key, true, true, true)
      if not reserved[encoded] then
        result[command][#result[command] + 1] = key
        reserved[encoded] = true
      end
    end
  end
  return result
end

--- Show the effective Normal-mode bindings, including aliases and caller actions.
local function show_help(instance)
  if valid_window(instance.help_win) then
    vim.api.nvim_set_current_win(instance.help_win)
    return
  end
  local page = picker_state.page(instance.state, instance.spec)
  local bindings, by_description = {}, {}
  local hidden_description = {}
  for _, action in ipairs(action_list(instance, false)) do
    if action.show_help == false then hidden_description[action.desc or action.label or action.id] = true end
  end
  local confirm_keys = picker_keys(instance, "select")
  for _, mapping in ipairs(vim.api.nvim_buf_get_keymap(instance.buf, "n")) do
    local description = mapping.desc
    if page.toggle_on_confirm and vim.tbl_contains(confirm_keys, mapping.lhs) then
      description = "Toggle, edit, or open the selected setting"
    end
    if page.confirm_description and vim.tbl_contains(confirm_keys, mapping.lhs) then
      description = page.confirm_description
    end
    if description and description ~= "" and not hidden_description[description] then
      local binding = by_description[description]
      if not binding then
        binding = { keys = {}, spec = { desc = description } }
        by_description[description] = binding
        bindings[#bindings + 1] = binding
      end
      binding.keys[#binding.keys + 1] = mapping.lhs == " " and "<Space>" or mapping.lhs
    end
  end
  table.sort(bindings, function(first, second) return first.spec.desc < second.spec.desc end)
  for _, binding in ipairs(bindings) do table.sort(binding.keys) end
  instance.help_win = keymaps.show_bindings_help(bindings, (instance.spec.title or page.title or "Picker") .. " help",
    { zindex = 100, wrap = true })
end

render_view = function(instance)
  if not (valid_window(instance.win) and vim.api.nvim_buf_is_valid(instance.buf)) then return end
  local page = picker_state.page(instance.state, instance.spec)
  local bounds = layout.host_bounds(instance.spec.host.window_list)
  local width = window_width(instance.spec, bounds.width)
  local selected = picker_state.selected_index(instance.state, instance.spec)
  if instance.field_editor then
    local option = picker_state.selected_option(instance.state, instance.spec)
    if instance.field_editor.page_id ~= page.id or not option or option.id ~= instance.field_editor.option_id then
      close_field_editor(instance)
    end
  end
  local input_visible = instance.input_visible == true
  local border_footer = Picker._border_footer(instance, page, width)
  local frame = layout.build(page, selected, width, {
    available_height = page.inspect_only and window_height(instance.spec, bounds.height, bounds.height) or nil,
    input_visible = input_visible,
    search_visible = (not page.search or not page.search.start_in_normal
      or instance.search_visible or valid_window(instance.search_win)) == true,
    field_by_option = instance.state.field_by_page[page.id] or {},
    field_message = instance.field_editor and (instance.field_editor.error
      or instance.field_editor.pending and "Saving setting…") or nil,
  })
  frame.chosen_index_set = {}
  frame.option_highlight_by_index = {}
  local selected_set = instance.state.selected_set_by_page[page.id] or {}
  for index, option in ipairs(page.option_list) do
    local option_id = tostring(option.id or option.value or index)
    if selected_set[option_id] then frame.chosen_index_set[index] = true end
    if option.highlight_group then
      frame.option_highlight_by_index[index] = {
        group = option.highlight_group,
        text = option.highlight_text or option.label,
      }
    end
  end
  frame.input_height = page.input_height or config.options.picker.input_height
  local height = window_height(instance.spec, #frame.lines, bounds.height)
  local previous = instance.frame and instance.frame.page_id == page.id and instance.frame or nil
  local option_offset = previous and previous.selected_index == selected
    and (instance.option_offset or previous.option_offset) or 0
  frame = layout.viewport(frame, height, previous and previous.viewport_top,
    instance.content_offset or (previous and previous.content_offset),
    option_offset, instance.spec.size_ratio ~= nil or #frame.lines < height)
  frame.page_id = page.id
  frame.asking = instance.input_kind == "ask"
  instance.content_offset = nil
  instance.option_offset = nil
  instance.frame = frame
  picker_window.resize(instance.win, instance.spec.host, width, height, title_chunks(instance, width), border_footer,
    instance.spec.placement or (instance.spec.size_ratio and "center" or nil))
  if instance.stop_animation then instance.stop_animation() end
  instance.stop_animation = render.apply(instance.buf, frame)
  if instance.field_editor and not field_input.resize(instance.field_editor, instance.win, frame) then
    close_field_editor(instance)
  end
  if valid_window(instance.search_win) then search_input.resize(instance.search_win, instance.win, frame) end
  if valid_window(instance.input_win) then input.resize(instance.input_win, instance.win, frame) end
  popup_window.set_cursor_hidden(instance.win, true)
  popup_window.set_focusable(instance.win, true)
  local selected_range = frame.option_range[selected]
  if selected_range then
    vim.api.nvim_win_set_cursor(instance.win, { selected_range.first, 0 })
    vim.api.nvim_win_call(instance.win, function() vim.fn.winrestview({ topline = 1 }) end)
  else
    vim.api.nvim_win_set_cursor(instance.win, { 1, 0 })
    vim.api.nvim_win_call(instance.win, function()
      vim.fn.winrestview({ topline = 1, lnum = 1, col = 0, curswant = 0 })
    end)
  end
  local width_changed = instance.preview_width ~= bounds.width
  instance.preview_width = bounds.width
  notify_selection(instance, width_changed)
end

---Repaint changed option text without replacing the picker or reissuing its selection.
---@param owner string
function Picker.redraw(owner)
  if not active or not Picker.is_open(owner) then return end
  active.redraw_pending = vim.api.nvim_win_get_tabpage(active.win) ~= vim.api.nvim_get_current_tabpage()
  if not active.redraw_pending then render_view(active) end
end

---@param pages integer
function Picker.scroll_content(pages)
  if not active then return end
  if active.frame.scroll_range then
    active.content_offset = active.frame.content_offset + pages * active.frame.content_page_size
  elseif active.frame.option_scroll_max > 0 then
    active.option_offset = active.frame.option_offset + pages * active.frame.option_page_size
  else
    return
  end
  render_view(active)
end

local function finish(instance, result)
  if instance ~= active then return end
  local callback = instance.spec.on_confirm
  local should_close = nil
  if callback then should_close = callback(result, Picker) end
  if should_close ~= false and instance == active then
    -- The confirmation is the user's decision, so the keys after it are theirs as well.
    instance.decided = true
    Picker.close(false)
  end
end

local function submit_input(instance)
  local page = picker_state.page(instance.state, instance.spec)
  local option = picker_state.selected_option(instance.state, instance.spec)
  if not option then return end
  local kind = instance.input_kind
  if page.question_input and kind ~= "ask" then kind = option.input_kind or "feedback" end
  local function submit(draft)
    if active ~= instance or picker_state.page(instance.state, instance.spec).id ~= page.id
      or picker_state.selected_option(instance.state, instance.spec) ~= option then return end
    local text = type(draft) == "table" and draft.text or draft
    local authored = type(draft) == "table" and draft or nil
    if (kind == "other" or kind == "ask") and vim.trim(text) == "" and not (authored and #authored.attachments > 0) then
      notifications.warn("Enter a value before submitting this option.", "Picker")
      return
    end
    save_input_draft(instance, page, draft)
    finish(instance, { page = page, option = option, text = text, draft = authored, input_kind = kind })
  end
  local editor = prompt.get(instance.input_buf)
  if not editor then submit(input.text(instance.input_buf)) return end
  if vim.api.nvim_get_current_buf() == editor.buffer and prompt.dispatch_command(editor) then return end
  -- The last answer closes the picker. Queued keys after submit belong to the composer.
  if page.question_input then prompt.submit_current(editor, submit) return end
  prompt.submit(editor, submit)
end

local function set_picker_cursor_hidden(instance, hidden)
  local visible_guicursor = instance.guicursor ~= "" and instance.guicursor or "a:block-Cursor"
  vim.o.guicursor = hidden and "n:block-ForgeHiddenCursor" or visible_guicursor
end

local function focus_picker(instance)
  if not valid_window(instance.win) then return end
  vim.cmd("stopinsert")
  set_picker_cursor_hidden(instance, true)
  vim.api.nvim_set_current_win(instance.win)
end

local function after_input_mapping(instance, callback)
  if vim.api.nvim_get_mode().mode:sub(1, 1) ~= "i" then
    callback()
    return
  end
  vim.schedule(function()
    if active == instance then callback() end
  end)
end

local function enter_insert_mode(instance, target_win)
  vim.cmd("startinsert")
  vim.defer_fn(function()
    if active == instance and valid_window(target_win) and vim.api.nvim_get_current_win() == target_win then
      vim.cmd("startinsert")
    end
  end, 10)
end

local function focus_input(instance, enter_insert)
  if not valid_window(instance.input_win) then return end
  vim.cmd("stopinsert")
  set_picker_cursor_hidden(instance, false)
  vim.api.nvim_set_current_win(instance.input_win)
  if enter_insert then enter_insert_mode(instance, instance.input_win) end
end

local function clear_input(instance)
  if instance.input_buf and vim.api.nvim_buf_is_valid(instance.input_buf) then
    vim.api.nvim_buf_set_lines(instance.input_buf, 0, -1, false, { "" })
  end
  close_input(instance)
  render_view(instance)
  focus_picker(instance)
end

local function open_input(instance, kind)
  local page = picker_state.page(instance.state, instance.spec)
  if not page.allow_input then return end
  local option = picker_state.selected_option(instance.state, instance.spec)
  if page.question_input and not option then return end
  instance.options_focused = false
  if valid_window(instance.input_win) then
    instance.input_kind = kind
    render_view(instance)
    input.set_asking(instance.input_win, kind == "ask")
    focus_input(instance, true)
    return
  end
  instance.input_kind = kind
  instance.input_visible = true
  render_view(instance)
  local draft
  if instance.spec.read_input_draft then draft = instance.spec.read_input_draft(page.id, kind or "feedback")
  elseif page.question_input then
    draft = instance.state.draft_by_page[page.id] or (option and (kind == "ask" and option.ask_draft or option.answer_draft))
  else draft = instance.state.draft_by_page[page.id] end
  local target = page.prompt_target
  instance.input_buf, instance.input_win = input.open(instance.win, instance.frame,
    type(draft) == "table" and draft.text or draft or "", instance.origin)
  if target then
    target.window, target.parent = instance.input_win, instance.win
    prompt.attach(instance.input_buf, target)
    if type(draft) == "table" then attachment.restore(instance.input_buf, draft.attachments, draft.placement) end
  end
  local function return_to_options()
    if page.question_input and input.text(instance.input_buf) == "" then close_input(instance) end
    focus_picker(instance)
    if page.question_input then
      instance.options_focused = true
      render_view(instance)
    end
  end
  if page.question_input then
    for _, key in ipairs(picker_keys(instance, "return_to_options")) do
      vim.keymap.set("n", key, return_to_options,
        { buffer = instance.input_buf, silent = true, nowait = true, desc = "Return to options" })
    end
    for _, command in ipairs({ "comment_answer", "ask_option" }) do
      if command ~= "ask_option" or page.question_input.allow_ask then
        for _, key in ipairs(picker_keys(instance, command)) do
          vim.keymap.set("n", key, function()
            open_input(instance, command == "ask_option" and "ask" or "feedback")
          end, { buffer = instance.input_buf, silent = true, nowait = true, desc = command == "ask_option" and "Ask about option" or "Answer with instructions" })
        end
      end
    end
  end
  for _, key in ipairs(picker_keys(instance, "submit_input")) do
    vim.keymap.set({ "n", "i" }, key, function() submit_input(instance) end, {
      buffer = instance.input_buf,
      silent = true,
      nowait = true,
      desc = "Submit picker input",
    })
  end
  for _, key in ipairs(picker_keys(instance, "focus_input")) do
    vim.keymap.set("n", key, return_to_options, {
      buffer = instance.input_buf,
      silent = true,
      nowait = true,
      desc = "Return to picker options",
    })
  end
  for _, key in ipairs(picker_keys(instance, "feedback")) do
    vim.keymap.set({ "n", "i" }, key, function()
      after_input_mapping(instance, return_to_options)
    end, {
      buffer = instance.input_buf,
      silent = true,
      nowait = true,
      desc = "Return to picker options",
    })
  end
  for _, key in ipairs(picker_keys(instance, "clear_input")) do
    vim.keymap.set({ "n", "i" }, key, function()
      after_input_mapping(instance, function() clear_input(instance) end)
    end, {
      buffer = instance.input_buf,
      silent = true,
      nowait = true,
      desc = "Clear and close picker input",
    })
  end
  install_action_keymaps(instance, instance.input_buf, false, true)
  focus_input(instance, true)
end

local function start_field_edit(instance, context)
  if instance.field_editor then field_input.focus(instance.field_editor) return end
  local function cancel()
    if instance ~= active or not instance.field_editor or instance.field_editor.pending then return end
    close_field_editor(instance)
    render_view(instance)
    focus_picker(instance)
  end
  local function submit()
    local editor = instance.field_editor
    if instance ~= active or not editor or editor.pending then return end
    local selected = selection_context(instance)
    if not selected.field or selected.field.id ~= editor.field_id or selected.page.id ~= editor.page_id
      or selected.option.id ~= editor.option_id then cancel() return end
    local parsed = field_input.parse(editor, selected.field)
    editor.error = parsed.error or selected.field.disabled_reason
    if editor.error then render_view(instance) field_input.focus(editor) return end
    editor.pending = true
    vim.cmd("stopinsert")
    vim.bo[editor.buffer].modifiable = false
    render_view(instance)
    local settled = false
    local function complete(failure)
      if settled or instance ~= active or instance.field_editor ~= editor then return end
      settled = true
      if failure then
        editor.pending, editor.error = false, failure
        vim.bo[editor.buffer].modifiable = not editor.choice
        render_view(instance)
        field_input.focus(editor)
      else
        close_field_editor(instance)
        render_view(instance)
        focus_picker(instance)
      end
    end
    local success, failure = pcall(instance.spec.on_field_submit, selected, parsed.value, complete)
    if not success then complete(tostring(failure)) end
  end
  instance.field_editor = field_input.open(instance.win, instance.frame, context, { submit = submit, cancel = cancel })
end

local function field_action(instance, action, direction)
  local context = selection_context(instance)
  local field, option = context.field, context.option
  if not field or not option then return false end
  if field.read_only then return true end
  if action == "toggle" and field.kind ~= "toggle" then return true end
  if action == "change" and field.kind ~= "choice" and field.kind ~= "input" then return true end
  if action == "activate" and field.kind == "toggle" then
    if not context.page.toggle_on_confirm then return true end
    action = "toggle"
  end
  local failure = field.disabled_reason or option.disabled_reason
  if failure then notifications.warn(failure, "Picker") return true end
  if action == "activate" and field.kind == "input" and instance.spec.on_field_submit then
    start_field_edit(instance, context)
    return true
  end
  if instance.spec.on_field_action then instance.spec.on_field_action(context, action, direction or 1) end
  return true
end

local function confirm(instance, with_feedback)
  if field_action(instance, "activate") then return end
  local page = picker_state.page(instance.state, instance.spec)
  local option = picker_state.selected_option(instance.state, instance.spec)
  if not option then return end
  if option.disabled_reason then
    notifications.warn(option.disabled_reason, "Picker")
    return
  end
  if page.selection_mode == "multiple" and option.action ~= "submit" then
    picker_state.toggle_selected(instance.state, instance.spec)
    render_view(instance)
  elseif instance.input_kind and not with_feedback and (page.question_input or page.prompt_target) then
    if valid_window(instance.input_win) then submit_input(instance)
    else open_input(instance, instance.input_kind) end
  elseif option.input_kind then
    open_input(instance, option.input_kind)
  elseif with_feedback then
    open_input(instance, "feedback")
  else
    -- Ask and Other drafts keep their own submit action when a regular option is chosen.
    local feedback = instance.input_kind == "feedback" and valid_window(instance.input_win)
      and input.text(instance.input_buf) or ""
    finish(instance, {
      page = page,
      option = option,
      selected_option_list = picker_state.selected_option_list(instance.state, instance.spec),
      text = feedback ~= "" and feedback or nil,
      input_kind = feedback ~= "" and instance.input_kind or nil,
    })
  end
end

local install_keymaps
local open_search

local function move_page(instance, delta)
  local search_focused = valid_window(instance.search_win) and vim.api.nvim_get_current_win() == instance.search_win
  if valid_window(instance.search_win) then
    local query = search_input.text(instance.search_buf)
    if query ~= picker_state.query(instance.state, instance.spec) then
      picker_state.set_query(instance.state, instance.spec, query)
    end
  end
  close_input(instance)
  close_search(instance)
  clear_modal_keymaps(instance)
  picker_state.move_page(instance.state, instance.spec, delta)
  instance.search_visible = false
  render_view(instance)
  install_keymaps(instance)
  local page = picker_state.page(instance.state, instance.spec)
  if page.search and (not page.search.start_in_normal or search_focused) then
    instance.search_visible = true
    render_view(instance)
    open_search(instance, search_focused or not page.search.start_in_normal)
  else
    focus_picker(instance)
  end
end

local function move_selection(instance, delta)
  if picker_state.page(instance.state, instance.spec).read_only then return end
  picker_state.move(instance.state, instance.spec, delta)
  render_view(instance)
end

---Move the active picker's selection using its current filtered rows.
---@param delta integer
function Picker.move_selection(delta)
  if active then move_selection(active, delta) end
end

---@param instance table
---@param action table
local function run_action(instance, action)
  if action.callback then action.callback(selection_context(instance), Picker) end
end

---@param instance table
---@param buf integer
---@param preserve boolean
local function install_option_keymaps(instance, buf, preserve)
  local key_set = {}
  for _, page in ipairs(instance.spec.page_list) do
    for _, option in ipairs(page.option_list) do if option.key then key_set[option.key] = true end end
    for _, key in ipairs((page.search and page.search.choice_keys) or {}) do key_set[key] = true end
  end
  for key in pairs(key_set) do
    if not (instance.page_key_set and instance.page_key_set[vim.api.nvim_replace_termcodes(key, true, true, true)]) then
      if preserve then preserve_mapping(instance, buf, key) end
      vim.keymap.set("n", key, function()
        local page = picker_state.page(instance.state, instance.spec)
        for option_index, option in ipairs(page.option_list) do
          if option.key == key then
            instance.state.selected_index_by_page[page.id] = option_index
            render_view(instance)
            if option.confirm_on_key then confirm(instance, false) end
            return
          end
        end
      end, {
        buffer = buf,
        silent = true,
        nowait = true,
        desc = "Select picker option",
      })
    end
  end
end

---@class ForgePickerAction
---@field id? string
---@field key? string
---@field command? string Configured picker command used instead of a literal key.
---@field modes? string|string[]
---@field desc? string
---@field input? boolean Apply this action inside the freeform editor, overriding matching input bindings.
---@field label? string Short label used in picker footers.
---@field show_hint? boolean|"after_help" Include the effective binding and label before help by default, or after help.
---@field pin_hint? boolean Reserve footer space before optional hints.
---@field show_help? boolean Include this action in expanded picker help. Defaults to true.
---@field interrupt? boolean Interrupts the work that opened the picker; its key passes the input-settle guard.
---@field callback? fun(context: ForgePickerSelectionContext, picker: table) Omit to show a hint for an existing command.

---@param instance table
---@param buf integer
---@param preserve boolean
---@param input_only? boolean
install_action_keymaps = function(instance, buf, preserve, input_only)
  for _, action in ipairs(action_list(instance, input_only)) do
    local command = action.command and command_specs.view_spec_by_id.picker[action.command]
    local keys = action.callback and (action.command and picker_keys(instance, action.command) or { action.key }) or {}
    for _, key in ipairs(keys) do
      if input_only or not (instance.page_key_set and instance.page_key_set[vim.api.nvim_replace_termcodes(key, true, true, true)]) then
        if preserve then preserve_mapping(instance, buf, key) end
        vim.keymap.set(action.modes or (command and command.modes) or "n", key, function()
          if input_only then after_input_mapping(instance, function() run_action(instance, action) end)
          else run_action(instance, action) end
        end, {
          buffer = buf,
          silent = true,
          nowait = true,
          desc = action.desc or (command and command.desc) or action.id or "Picker action",
        })
      end
    end
  end
end

install_keymaps = function(instance)
  local set = command_set.new()
  local page = picker_state.page(instance.state, instance.spec)
  command_set.register(set, "help", function() show_help(instance) end)
  if page.search then
    command_set.register(set, "search", function()
      if not valid_window(instance.search_win) then
        instance.search_visible = true
        render_view(instance)
        open_search(instance, true)
        return
      end
      vim.api.nvim_set_current_win(instance.search_win)
      enter_insert_mode(instance, instance.search_win)
    end)
  end
  if not page.read_only then
    command_set.register(set, "previous", function() move_selection(instance, -1) end)
    command_set.register(set, "next", function() move_selection(instance, 1) end)
  end
  if not page.read_only and not page.inspect_only then
    command_set.register(set, "select", function() confirm(instance, false) end)
    command_set.register(set, "feedback", function() confirm(instance, true) end)
  end
  local question_input = page.question_input
  if question_input then
    command_set.register(set, "comment_answer", function() confirm(instance, true) end)
    if question_input.allow_ask then
      command_set.register(set, "ask_option", function()
        if picker_state.selected_option(instance.state, instance.spec) then open_input(instance, "ask") end
      end)
    end
  end
  if #instance.spec.page_list > 1 then
    command_set.register(set, "page_previous", function() move_page(instance, -1) end)
    command_set.register(set, "page_next", function() move_page(instance, 1) end)
  end
  command_set.register(set, "scroll_previous", function() Picker.scroll_content(-1) end)
  command_set.register(set, "scroll_next", function() Picker.scroll_content(1) end)
  if not page.read_only and not page.inspect_only then
    command_set.register(set, "focus_input", function() focus_input(instance) end)
  end
  command_set.register(set, "close", function() Picker.close(true, "user") end)
  if page.field_navigation then
    for _, entry in ipairs({ { "next_field", 1 }, { "previous_field", -1 } }) do
      command_set.register(set, entry[1], function()
        picker_state.move_field(instance.state, instance.spec, entry[2])
        render_view(instance)
      end)
    end
    command_set.register(set, "previous_value", function() field_action(instance, "change", -1) end)
    command_set.register(set, "next_value", function() field_action(instance, "change", 1) end)
    command_set.register(set, "toggle_field", function() field_action(instance, "toggle") end)
  end
  local navigation_keys = #instance.spec.page_list > 1 and Picker._navigation_keys(instance) or instance.spec.keymaps
  for _, command_id in ipairs(set.order) do
    for _, key in ipairs(keymaps.view_keys_for("picker", command_id, navigation_keys)) do
      preserve_mapping(instance, instance.buf, key)
    end
  end
  keymaps.setup_view_keymaps(instance.buf, "picker", set, { keymaps = navigation_keys })
  instance.page_key_set = {}
  for _, key in ipairs(picker_keys(instance, "help")) do
    instance.page_key_set[vim.api.nvim_replace_termcodes(key, true, true, true)] = true
  end
  if #instance.spec.page_list > 1 then
    for _, command in ipairs({ "page_previous", "page_next" }) do
      local keys = keymaps.view_keys_for("picker", command, navigation_keys)
      for _, key in ipairs(keys) do
        instance.page_key_set[vim.api.nvim_replace_termcodes(key, true, true, true)] = true
      end
    end
  end
  if not page.read_only then
    install_option_keymaps(instance, instance.buf, true)
  end
  install_action_keymaps(instance, instance.buf, true)
end

---@param instance table
local function install_search_keymaps(instance)
  local buf = instance.search_buf
  for _, key in ipairs(picker_keys(instance, "previous")) do
    vim.keymap.set("n", key, function() move_selection(instance, -1) end,
      { buffer = buf, silent = true, nowait = true, desc = "Select previous picker option" })
    if key == "<Up>" then
      vim.keymap.set("i", key, function() move_selection(instance, -1) end,
        { buffer = buf, silent = true, nowait = true, desc = "Select previous picker option" })
    end
  end
  for _, key in ipairs(picker_keys(instance, "next")) do
    vim.keymap.set("n", key, function() move_selection(instance, 1) end,
      { buffer = buf, silent = true, nowait = true, desc = "Select next picker option" })
    if key == "<Down>" then
      vim.keymap.set("i", key, function() move_selection(instance, 1) end,
        { buffer = buf, silent = true, nowait = true, desc = "Select next picker option" })
    end
  end
  for _, key in ipairs(picker_keys(instance, "select")) do
    vim.keymap.set({ "n", "i" }, key, function() confirm(instance, false) end,
      { buffer = buf, silent = true, nowait = true, desc = "Confirm picker option" })
  end
  for _, key in ipairs(picker_keys(instance, "close")) do
    vim.keymap.set("n", key, function() Picker.close(true, "user") end,
      { buffer = buf, silent = true, nowait = true, desc = "Close picker" })
  end
  install_option_keymaps(instance, buf, false)
  install_action_keymaps(instance, buf, false)
  if instance.spec.page_navigation == "tabs" and #instance.spec.page_list > 1 then
    local navigation_keys = Picker._navigation_keys(instance)
    for _, entry in ipairs({ { "page_previous", -1 }, { "page_next", 1 } }) do
      local command, direction = entry[1], entry[2]
      for _, key in ipairs(navigation_keys[command]) do
        local encoded = vim.keycode(key)
        if encoded == vim.keycode("<Tab>") or encoded == vim.keycode("<S-Tab>") then
          vim.keymap.set({ "n", "i" }, key, function() move_page(instance, direction) end,
            { buffer = buf, silent = true, nowait = true, desc = command_specs.view_spec_by_id.picker[command].desc })
        end
      end
    end
  end
end

---@param instance table
open_search = function(instance, focus)
  local page = picker_state.page(instance.state, instance.spec)
  if not page.search then return end
  instance.search_buf, instance.search_win = search_input.open(
    instance.win,
    instance.frame,
    picker_state.query(instance.state, instance.spec),
    instance.origin,
    function(query)
      if instance ~= active then return end
      picker_state.set_query(instance.state, instance.spec, query)
      instance.notified_identity = nil
      render_view(instance)
    end
  )
  if page.search.start_in_normal then
    local search_buf = instance.search_buf
    vim.api.nvim_create_autocmd("InsertLeave", {
      buffer = search_buf,
      callback = function()
        vim.schedule(function()
          if active ~= instance or instance.search_buf ~= search_buf then return end
          if search_input.text(search_buf) ~= "" then return end
          focus_picker(instance)
          close_search(instance)
          instance.search_visible = false
          render_view(instance)
        end)
      end,
      desc = "Hide empty picker search after leaving insert mode",
    })
  end
  install_search_keymaps(instance)
  if focus ~= false then
    set_picker_cursor_hidden(instance, false)
    vim.api.nvim_set_current_win(instance.search_win)
    enter_insert_mode(instance, instance.search_win)
  else
    focus_picker(instance)
  end
end

---@type ForgePopupOrigin? Where a picker opened by `Picker.present_from` returns when it closes.
local presentation_origin = nil
local presentation_prompt

---Use the live picker editor when the prompt belongs to this picker.
---@param buffer integer
---@param present fun()
function Picker.present_from_prompt(buffer, present)
  local origin = {
    win = vim.fn.bufwinid(buffer),
    mode = vim.api.nvim_get_current_buf() == buffer and vim.fn.mode(1) or "n",
  }
  local previous = presentation_prompt
  presentation_prompt = buffer
  local presented, failure = pcall(Picker.present_from, origin, present)
  presentation_prompt = previous
  if not presented then error(failure, 0) end
end

local function hide_picker(instance, hidden)
  for _, window in pairs({ instance.win, instance.input_win, instance.search_win, instance.help_win }) do
    if valid_window(window) then vim.api.nvim_win_set_config(window, { hide = hidden }) end
  end
end

local function suspend_prompt_picker(instance)
  if not (presentation_prompt and presentation_prompt == instance.input_buf and valid_window(instance.input_win)) then return end
  local editor = prompt.get(presentation_prompt)
  if not editor or not prompt.current(editor) then return end
  local parent = {
    instance = instance,
    current = prompt.capture_owner(editor),
    origin = presentation_origin,
  }
  active = nil
  if input_settle and input_settle.instance == instance then
    input_settle = nil
    instance.settling = false
  end
  clear_modal_keymaps(instance)
  set_picker_cursor_hidden(instance, false)
  vim.cmd("stopinsert")
  if valid_window(instance.origin.win) then vim.api.nvim_set_current_win(instance.origin.win) end
  hide_picker(instance, true)
  return parent
end

---Run `present`, and make a picker it opens return to `origin` when it closes, instead of to the
---window and mode at its open. A popup that waited while the user typed opens only after they
---left that mode, so the place it opens from is not the place it interrupted.
---@param origin ForgePopupOrigin
---@param present fun()
function Picker.present_from(origin, present)
  local previous = presentation_origin
  presentation_origin = origin
  local presented, failure = pcall(present)
  presentation_origin = previous
  if not presented then error(failure, 0) end
end

---@param spec ForgePickerSpec
function Picker.open(spec)
  -- A picker that replaces another, such as the next step of a chain opened from a confirm
  -- callback, returns to where the chain began. The replaced picker's own restoration has only
  -- scheduled its Insert mode by now, so a fresh capture would record Normal mode.
  local previous = active
  local parent = previous and (suspend_prompt_picker(previous) or previous.parent)
  local replaced_origin = previous and previous.origin
  if active then active.replaced = true end
  Picker.close(true)
  spec.host = spec.host or {}
  spec.host.window_list = spec.host.window_list or { spec.host.control_win or vim.api.nvim_get_current_win() }
  local origin = popup_window.capture_origin()
  if replaced_origin and vim.api.nvim_win_is_valid(replaced_origin.win) then origin = replaced_origin
  elseif presentation_origin and vim.api.nvim_win_is_valid(presentation_origin.win) then origin = presentation_origin end
  local control_win = spec.host.control_win or origin.win
  assert(vim.api.nvim_win_is_valid(control_win), "picker control window must be valid")
  local state = picker_state.new(spec)
  local bounds = layout.host_bounds(spec.host.window_list)
  local width = window_width(spec, bounds.width)
  local initial_page = picker_state.page(state, spec)
  local initial_frame = layout.build(initial_page, picker_state.selected_index(state, spec), width,
    { search_visible = not initial_page.search or not initial_page.search.start_in_normal })
  local height = window_height(spec, #initial_frame.lines, bounds.height)
  local instance = {
    spec = spec,
    state = state,
    origin = origin,
    guicursor = vim.o.guicursor,
    mapping_list = {},
    input_visible = false,
    parent = parent,
  }
  instance.buf, instance.win = picker_window.open(spec.host, width, height, title_chunks(instance, width), origin,
    spec.placement or (spec.size_ratio and "center" or nil))
  vim.b[instance.buf].miniclue_disable = true
  active = instance
  if spec.input_settle_ms then
    vim.uv.update_time()
    begin_settling(instance, vim.uv.now() + spec.input_settle_ms, spec.input_settle_ms, settle_pass_keys(instance))
  end
  update_deadline_timer(instance)
  render_view(instance)
  install_keymaps(instance)
  local resize_group = vim.api.nvim_create_augroup("ForgePickerLayout" .. instance.buf, { clear = true })
  instance.resize_group = resize_group
  vim.api.nvim_create_autocmd({ "VimResized", "WinResized" }, {
    group = resize_group,
    callback = function()
      if active == instance then vim.schedule(function() if active == instance then render_view(instance) end end) end
    end,
    desc = "Keep the picker anchored to its host surface",
  })
  vim.api.nvim_create_autocmd("CursorMoved", {
    group = resize_group,
    buffer = instance.buf,
    callback = function()
      if active == instance and vim.api.nvim_get_current_win() == instance.win
        and instance.spec.page_list[instance.state.page_index].read_only then
        local cursor = vim.api.nvim_win_get_cursor(instance.win)
        if cursor[1] ~= 1 or cursor[2] ~= 0 then vim.api.nvim_win_set_cursor(instance.win, { 1, 0 }) end
      end
    end,
    desc = "Keep the cursor out of read-only picker rows",
  })
  -- The picker floats in its host's tab while the user may work in another. Its hidden cursor must
  -- not follow the user there, and Insert mode, which is global, must not follow the user back:
  -- the picker's keys would then edit its unmodifiable list instead of choosing.
  vim.api.nvim_create_autocmd("TabLeave", {
    group = resize_group,
    callback = function()
      if active == instance and valid_window(instance.win)
        and vim.api.nvim_win_get_tabpage(instance.win) == vim.api.nvim_get_current_tabpage() then
        set_picker_cursor_hidden(instance, false)
      end
    end,
    desc = "Show the cursor in the tab the user enters",
  })
  vim.api.nvim_create_autocmd("TabEnter", {
    group = resize_group,
    callback = function()
      if active ~= instance or not valid_window(instance.win)
        or vim.api.nvim_win_get_tabpage(instance.win) ~= vim.api.nvim_get_current_tabpage() then return end
      if instance.redraw_pending then Picker.redraw(instance.spec.owner) end
      if vim.api.nvim_get_current_win() == instance.win then focus_picker(instance) end
    end,
    desc = "Give the picker its keys again when its tab is entered",
  })
  focus_picker(instance)
  if picker_state.page(instance.state, instance.spec).search then
    if not picker_state.page(instance.state, instance.spec).search.start_in_normal then
      open_search(instance, true)
    end
  elseif spec.initial_input_kind then
    open_input(instance, spec.initial_input_kind)
  end
  return instance.buf, instance.win
end

---@param spec ForgePickerSpec
function Picker.update(spec)
  if not active then return end
  local search_focused = valid_window(active.search_win) and vim.api.nvim_get_current_win() == active.search_win
  local help_focused = valid_window(active.help_win) and vim.api.nvim_get_current_win() == active.help_win
  local editor_focused = active.field_editor and valid_window(active.field_editor.window)
    and vim.api.nvim_get_current_win() == active.field_editor.window
  if active.field_editor and spec.owner ~= active.spec.owner then close_field_editor(active) end
  local previous_page_id = picker_state.page(active.state, active.spec).id
  local snapshot = assert(Picker.capture_state(), "active picker must provide navigation state")
  local next_state = picker_state.new(spec)
  picker_state.restore(next_state, spec, snapshot)
  local next_page = picker_state.page(next_state, spec)
  local next_option = picker_state.selected_option(next_state, spec)
  local next_option_id = next_option and (next_option.id or next_option.value)
  local editor = active.input_buf and prompt.get(active.input_buf)
  local retired_prompt = editor and not prompt.current(editor)
  local retained_input = spec.preserve_input and valid_window(active.input_win)
    and not retired_prompt
    and spec.owner == active.spec.owner and next_page.id == previous_page_id and next_page.allow_input
    and next_option_id ~= nil and tostring(next_option_id) == snapshot.selected_option_id_by_page[previous_page_id]
  if not retained_input then
    close_input(active)
    if retired_prompt then next_state.draft_by_page[previous_page_id] = nil end
  end
  clear_modal_keymaps(active)
  active.spec = spec
  update_deadline_timer(active)
  active.state = next_state
  if picker_state.page(next_state, spec).id ~= previous_page_id then close_search(active) end
  active.notified_identity = nil
  render_view(active)
  install_keymaps(active)
  if picker_state.page(active.state, active.spec).search then
    if valid_window(active.search_win) then
      install_search_keymaps(active)
      if not picker_state.page(active.state, active.spec).search.start_in_normal or search_focused then
        vim.api.nvim_set_current_win(active.search_win)
      else
        focus_picker(active)
      end
    else
      if not picker_state.page(active.state, active.spec).search.start_in_normal then
        open_search(active, true)
      end
    end
  else
    close_search(active)
    if not retained_input then
      focus_picker(active)
      if spec.initial_input_kind then open_input(active, spec.initial_input_kind) end
    end
  end
  if help_focused and valid_window(active.help_win) then vim.api.nvim_set_current_win(active.help_win) end
  if editor_focused and active.field_editor then field_input.focus(active.field_editor) end
end

---Callbacks waiting for a moment when no picker is open, in registration order.
---@type fun()[]
local idle_waiter_list = {}

---Run `callback` once no picker is open: now when none is, otherwise after the open picker closes
---without another replacing it. A caller whose popup another picker displaced uses this to show
---the popup again instead of fighting the newer picker for the screen.
---@param callback fun()
function Picker.when_idle(callback)
  if not active then callback() return end
  idle_waiter_list[#idle_waiter_list + 1] = callback
end

---Close the open picker.
---
---`on_close(resume, reason)` hears `"user"` only when the user's own key closed the picker; every
---other close, including replacement by `Picker.open`, reports `"programmatic"`, so an owner can
---tell a dismissal from a displacement.
---An owner that closes a guarded picker after the user's decision, such as once the host accepted
---it, passes `"user"` as well; any other close discards the keys typed in the next interval.
---@param notify? boolean
---@param reason? "user"|"programmatic"
---@param origin_mode? string Mode to restore when returning to the picker's origin.
function Picker.close(notify, reason, origin_mode)
  local instance = active
  if not instance then return end
  if origin_mode then instance.origin.mode = origin_mode end
  local resume = Picker.capture_state()
  if instance.stop_animation then instance.stop_animation() end
  if instance.timer then instance.timer:stop() instance.timer:close() instance.timer = nil end
  if input_settle and input_settle.instance == instance then
    input_settle = nil
    instance.settling = false
  end
  local interval_ms = instance.spec.input_settle_ms
  if interval_ms and reason ~= "user" and not instance.decided and not instance.replaced then
    vim.uv.update_time()
    begin_settling(nil, vim.uv.now() + interval_ms, interval_ms, settle_pass_keys(instance))
  end
  set_picker_cursor_hidden(instance, false)
  active = nil
  vim.api.nvim_del_augroup_by_id(instance.resize_group)
  clear_modal_keymaps(instance)
  close_field_editor(instance)
  popup_window.close(instance.help_win, false)
  close_input(instance)
  close_search(instance)
  popup_window.close(instance.win, not (instance.parent and not instance.replaced))
  if instance.spec.on_dispose then instance.spec.on_dispose() end
  if notify ~= false and instance.spec.on_close then instance.spec.on_close(resume, reason or "programmatic") end
  local parent = instance.parent
  if parent and not instance.replaced and not active then
    active = parent.instance
    if parent.current() and valid_window(active.win) and valid_window(parent.origin.win) then
      hide_picker(active, false)
      render_view(active)
      install_keymaps(active)
      popup_window.restore_origin(parent.origin)
    else
      Picker.close(true, "programmatic")
    end
  elseif parent and not instance.replaced and active and not active.parent then
    active.parent = parent
  end
  if not active and #idle_waiter_list > 0 then
    local waiter_list = idle_waiter_list
    idle_waiter_list = {}
    -- A picker opened synchronously after this close, such as by `Picker.open`, becomes active
    -- before the scheduled waiters run, and they wait again for it.
    vim.schedule(function()
      for _, waiter in ipairs(waiter_list) do Picker.when_idle(waiter) end
    end)
  end
end

---@param owner? string
function Picker.is_open(owner)
  return active ~= nil and valid_window(active.win) and (not owner or active.spec.owner == owner)
end

--- Get detached navigation state for a caller that is about to leave this picker.
---@return ForgePickerResumeState?
function Picker.capture_state()
  if not active then return nil end
  local snapshot = picker_state.capture(active.state, active.spec)
  local page = picker_state.page(active.state, active.spec)
  if valid_window(active.input_win) then
    local draft = capture_input(active)
    snapshot.draft_by_page[page.id] = draft
    if draft ~= nil then save_input_draft(active, page, draft) end
  end
  if valid_window(active.search_win) then snapshot.query_by_page[page.id] = search_input.text(active.search_buf) end
  return snapshot
end

function Picker._state_for_test()
  return active
end

return Picker
