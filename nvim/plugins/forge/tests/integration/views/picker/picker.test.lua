local MiniTest = require("mini.test")
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local wait_until = dofile("nvim/plugins/forge/tests/support/wait.lua")
local buffer = dofile("nvim/plugins/forge/tests/support/buffer.lua")
local keymap = dofile("nvim/plugins/forge/tests/support/keymap.lua")
local mock_client = dofile("nvim/plugins/forge/tests/support/mock_client.lua")
local notify = dofile("nvim/plugins/forge/tests/support/notify.lua")
local stub = dofile("nvim/plugins/forge/tests/support/stub.lua")
local temp = dofile("nvim/plugins/forge/tests/support/temp.lua")
local github_image = dofile("nvim/plugins/forge/tests/support/github_image.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks({
  pre_case = function()
    -- Keep local configuration outside the view fixture.
    local rpc = require("forge.rpc")
    rpc.harper_settings = function(_, reply) reply({}) end
    rpc.repository_preferences = function(_, reply) reply({}) end
  end,
}) })

T["model_jumplist"] = function()
  local rpc = require("forge.rpc")
  local picker = require("forge.views.picker")
  local state = require("forge.views.picker.state")
  local entries = {}
  local chosen
  local mock = mock_client.new()
  mock:respond(rpc.provider_model_pin_list, {})
  mock:handle(rpc.provider_model_jumplist_get, function(request)
    request:reply(vim.deepcopy(entries))
  end)
  mock:handle(rpc.provider_model_jumplist_set, function(request)
    eq(request.spec.params.expected, entries)
    entries = request.spec.params.entries
    request:reply(vim.deepcopy(entries))
  end)
  MiniTest.finally(function() pcall(picker.close, false) end)
  require("forge.views.harness.model_jumplist").open({
    host = { window_list = { vim.api.nvim_get_current_win() }, control_win = vim.api.nvim_get_current_win() },
    provider = "mock", current_model = "sol", capability = { fast_mode = true }, model_list = {
      { id = "sol", reasoning = { "low", "medium", "high", "xhigh" }, default_reasoning = "medium",
        service_tiers = { "fast", "ultrafast" }, default_context_window = "small",
        context_window = { { id = "small", token_limit = 128000 }, { id = "large", token_limit = 256000 } } },
    },
    is_current = function() return true end, on_close = function() end,
    on_select = function(entry) chosen = entry end,
  }, require("forge.views.harness.model_picker").open)
  local function press(key)
    keymap.invoke(key, { buffer = picker._state_for_test().buf })
  end
  local function selected()
    local instance = picker._state_for_test()
    return state.selected_option(instance.state, instance.spec)
  end
  eq(selected().label, "+ Add first entry")
  press("<CR>")
  eq(selected().id, "sol")
  press("<CR>")
  press("B")
  press("<Left>")
  press("<CR>")
  local function columns()
    return vim.tbl_map(vim.trim, selected().columns)
  end
  eq(columns(), { "sol", "← low →", "default", "128K" })
  press("A")
  press("<Right>")
  press("<Tab>")
  press("<Tab>")
  press("<Left>")
  press("<CR>")
  eq(entries, {
    { model = "sol", effort = "low", service_tier = "default", context_window = "small" },
    { model = "sol", effort = "high", service_tier = "fast", context_window = "small" },
    { model = "sol", effort = "medium", service_tier = "default", context_window = "small" },
  })
  eq(picker._state_for_test().spec.page_list[1].column_headers, { "Model", "Thinking", "Speed", "Context" })
  eq(columns(), { "sol", "← high →", "fast", "128K" })
  press("<Right>")
  eq(entries[2].effort, "xhigh")
  press("<Tab>")
  eq(columns(), { "sol", "xhigh", "← fast →", "128K" })
  press("<Left>")
  eq(columns(), { "sol", "xhigh", "← default →", "128K" })
  press("<Right>")
  press("<Tab>")
  eq(columns(), { "sol", "xhigh", "fast", "← 128K →" })
  press("<Right>")
  eq(columns(), { "sol", "xhigh", "fast", "← 256K →" })
  press("<S-Tab>")
  press("<S-Tab>")
  press("<Left>")
  eq(entries[2], { model = "sol", effort = "high", service_tier = "fast", context_window = "large" })
  press("A")
  press("<Esc>")
  eq(columns(), { "sol", "← high →", "fast", "256K" })
  press("J")
  eq(columns(), { "sol", "← medium →", "default", "128K" })
  press("J")
  press("J")
  eq(selected().label, "+ Add first entry")
  eq(entries, {})
  press("<CR>")
  press("<CR>")
  press("<CR>")
  eq(chosen, entries[1])
  eq(picker.is_open(), false)
end

local function setup_picker()
  require("forge").setup({ harness = { provider = "mock" } })
  local picker = require("forge.views.picker")
  MiniTest.finally(function() pcall(picker.close, false) end)
  return picker
end

T["viewport_preserves_highlight_spans_and_clears_previous_selection"] = function()
  require("forge.infra.highlights").setup()
  local layout = require("forge.views.picker.layout")
  local styled_rows = {}
  for index = 1, 20 do
    styled_rows[index] = { label = "method " .. index, columns = { "foo.rs", "Client::send" },
      column_segments = { { { "foo.rs", "ForgeFileName" } },
        { { "Client", "@type" }, { "::" }, { "send", "@function" } } } }
  end
  local styled_page = { column_headers = { "Location", "Caller" }, option_list = styled_rows,
    highlight_selected_line = true, highlight_selected_text = false }
  local styled_frame = layout.build(styled_page, 20, 100)
  eq(styled_frame.lines[1], "")
  eq(styled_frame.lines[2]:find("Location", 1, true), 3, { fail_reason = "unkeyed columns must align with the title inset" })
  eq(styled_frame.lines[3]:find("foo.rs", 1, true), 3, { fail_reason = "unkeyed values must align with their headings" })
  eq(#styled_frame.lines, styled_frame.body_end + 1, { fail_reason = "The footer gap should sit outside the results" })
  eq(styled_frame.lines[#styled_frame.lines], "")
  styled_frame = layout.viewport(styled_frame, 8)
  local styled_buf = buffer.scratch()
  require("forge.views.picker.render").apply(styled_buf, styled_frame)
  local styled_mark = {}
  local selected_line_count = 0
  for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(styled_buf, -1, 0, -1, { details = true })) do
    local capture = mark[4].hl_group
    if mark[4].line_hl_group then
      selected_line_count = selected_line_count + 1
      eq(mark[4].line_hl_group, "ForgePickerSelectedLine")
      eq(mark[2], styled_frame.primary_range[20].first - 1,
        { fail_reason = "selection background must follow the visible selected row" })
      eq(mark[3], 0, { fail_reason = "selection must include the leading gutter" })
      eq(mark[4].end_row, nil, { fail_reason = "line background must not extend into the next row" })
    end
    assert(capture ~= "ForgePickerKey", "unkeyed rows must not highlight a synthetic hotkey")
    assert(capture ~= "ForgePickerSelected", "background selection must not recolor the selected text")
    if capture and mark[2] == styled_frame.primary_range[20].first - 1 then
      styled_mark[capture] = styled_frame.lines[mark[2] + 1]:sub(mark[3] + 1, mark[4].end_col)
    end
  end
  eq(styled_mark.ForgeFileName, "foo.rs", { fail_reason = "filename style must survive scrolling on selected rows" })
  eq(selected_line_count, 1, { fail_reason = "only the selected row may receive a full-line background" })
  assert(vim.api.nvim_get_hl(0, { name = "ForgePickerSelectedLine", link = false }).bg ~= nil,
    "selected line highlight must supply a background")
  eq(styled_mark["@type"], "Client", { fail_reason = "caller type style must survive viewport remapping" })
  eq(styled_mark["@function"], "send", { fail_reason = "caller method style must cover only its identifier" })
  styled_page.highlight_selected_line, styled_page.highlight_selected_text = nil, nil
  local default_frame = layout.viewport(layout.build(styled_page, 19, 100), 8)
  require("forge.views.picker.render").apply(styled_buf, default_frame)
  local selected_text_count = 0
  for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(styled_buf, -1, 0, -1, { details = true })) do
    eq(mark[4].line_hl_group, nil, { fail_reason = "default selection must clear any prior line background" })
    if mark[4].hl_group == "ForgePickerSelected" then
      selected_text_count = selected_text_count + 1
      eq(mark[2], default_frame.primary_range[19].first - 1, { fail_reason = "default text highlight must follow selection" })
    end
  end
  eq(selected_text_count, 1, { fail_reason = "text selection must remain enabled by default" })
  vim.api.nvim_buf_delete(styled_buf, { force = true })
end

T["flexible_column_recovers_source_text_after_resize"] = function()
  local layout = require("forge.views.picker.layout")
  local text_page = { column_headers = { "Location", "Caller", "Text" }, flexible_column = 3,
    option_list = { { label = "code", columns = { "src/arena.rs:30", "RoundPlugin::new", "pub fn new(config: ArenaConfig) -> Self {" },
      column_spans = { [3] = { { first = 0, last = 3, group = "@keyword", priority = 100 },
        { first = 0, last = 3, group = "@keyword.modifier", priority = 120 },
        { first = 11, last = 29, group = "@type", priority = 100 } } } } } }
  local text_frame = layout.build(text_page, 1, 58)
  assert(text_frame.lines[3]:find("src/arena.rs:30", 1, true) ~= nil and text_frame.lines[3]:find("RoundPlugin::new", 1, true) ~= nil,
    "long code must clip before its location and caller")
  assert(text_frame.lines[3]:find("…", 1, true) ~= nil, "long text did not clip its end")
  local text_buf = buffer.scratch()
  require("forge.views.picker.render").apply(text_buf, text_frame)
  local priority_by_capture = {}
  for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(text_buf, -1, 0, -1, { details = true })) do
    if mark[4].hl_group and mark[4].hl_group:find("@keyword", 1, true) then priority_by_capture[mark[4].hl_group] = mark[4].priority end
  end
  assert(priority_by_capture["@keyword.modifier"] > priority_by_capture["@keyword"],
    "overlapping text captures lost their query priorities")
  local widened = layout.build(text_page, 1, 140)
  assert(widened.lines[3]:find(text_page.option_list[1].columns[3], 1, true) ~= nil,
    "resizing did not restore the full source line")
  vim.api.nvim_buf_delete(text_buf, { force = true })
end

T["short pickers use at least twelve rows when space allows"] = function()
  local picker = setup_picker()
  vim.o.lines = 40
  local spec = { page_list = { { id = "short", option_list = { { label = "Only choice" } } } } }
  for _, options in ipairs({ {}, { size_ratio = 0.2 } }) do
    local _, window = picker.open(vim.tbl_extend("force", spec, options))
    eq(vim.api.nvim_win_get_height(window), 12)
    picker.close(false)
  end
end

T["host_resize_preserves_selected_result"] = function()
  local picker = setup_picker()
  local rows = {}
  for index = 1, 40 do rows[index] = { label = "Session " .. index, detail = "fixture_alpha" } end
  local origin_win = vim.api.nvim_get_current_win()
  picker.open({ height_ratio = 0.3, host = { control_win = origin_win, window_list = { origin_win } },
    page_list = { { id = "height-limit", option_list = rows } } })
  local bounded_picker = picker._state_for_test()
  eq(vim.api.nvim_win_get_height(bounded_picker.win), 12)
  for index = 1, 39 do keymap.invoke("<Down>") end
  assert(bounded_picker.frame.option_range[40] ~= nil,
    "height-limited picker must scroll to the final result")
  vim.api.nvim_set_current_win(origin_win)
  vim.cmd("aboveleft split")
  local resize_window = vim.api.nvim_get_current_win()
  vim.api.nvim_win_set_height(origin_win, 7)
  vim.api.nvim_exec_autocmds("WinResized", {})
  wait_until(function()
    local expected = vim.api.nvim_win_get_height(origin_win) - 2
    return vim.api.nvim_win_get_height(bounded_picker.win) == expected
  end, "resizing the host must recompute the fractional height")
  assert(bounded_picker.frame.option_range[40] ~= nil,
    "resizing must retain the selected result in the viewport")
  picker.close(false)
  vim.api.nvim_win_close(resize_window, true)
  vim.api.nvim_set_current_win(origin_win)
end

local function composer_host()
  local origin_win = vim.api.nvim_get_current_win()
  vim.cmd("belowright 3split")
  local composer_win = vim.api.nvim_get_current_win()
  return { window_list = { origin_win, composer_win }, control_win = composer_win }
end

local function open_feedback()
  local picker = setup_picker()
  local host = composer_host()
  vim.o.guicursor = ""
  local feedback = { host = host }
  picker.open({
    host = host,
    page_list = {
      {
        id = "choice",
        title = "Select model",
        subtitle = "Choose one model.",
        option_list = {
          { key = "n", label = "Sol", detail = "Fast coding model", value = "sol" },
          { key = "e", label = "Terra", detail = "Balanced coding model", value = "terra" },
        },
        allow_input = true,
        input_height = 3,
      },
      {
        id = "second",
        title = "Second page",
        option_list = { { key = "n", label = "Continue", value = "continue" } },
      },
    },
    on_confirm = function(result)
      feedback.result = result
    end,
  })
  return picker._state_for_test(), feedback
end

T["feedback_keeps_the_minimum_height_and_bottom_anchor"] = function()
  local active, feedback = open_feedback()
  local layout = require("forge.views.picker.layout")
  eq(vim.api.nvim_get_current_win(), active.win, { fail_reason = "presentation picker should own modal focus" })
  eq(vim.o.guicursor, "n:block-ForgeHiddenCursor",
    { fail_reason = "opening the picker should globally hide its focused cursor" })
  eq(vim.api.nvim_win_get_config(active.win).focusable, true, { fail_reason = "presentation picker should accept focus" })
  local bounds = layout.host_bounds(feedback.host.window_list)
  local popup_config = vim.api.nvim_win_get_config(active.win)
  eq(vim.tbl_map(function(cell) return type(cell) == "table" and cell[1] or cell end, popup_config.border),
    { "─", "─", "─", " ", " ", " ", " ", " " })
  eq(popup_config.col, bounds.left, { fail_reason = "picker should align with the host left edge" })
  eq(popup_config.row + popup_config.height + 1, bounds.bottom, { fail_reason = "the border should cover the status line" })
  local parent_row = popup_config.row
  local compact_height = popup_config.height
  keymap.invoke("<Tab>")
  assert(vim.api.nvim_win_is_valid(active.input_win), "Tab should open attached feedback input")
  local expanded_config = vim.api.nvim_win_get_config(active.win)
  eq(compact_height, 12)
  eq(expanded_config.height, compact_height)
  eq(expanded_config.row + expanded_config.height, parent_row + compact_height,
    { fail_reason = "feedback expansion should preserve the picker's bottom edge" })
end

T["feedback_uses_prompt_gutter_and_border_help"] = function()
  local active = open_feedback()
  keymap.invoke("<Tab>")
  local input_border = vim.api.nvim_win_get_config(active.input_win).border
  assert(input_border == "none" or vim.iter(input_border):all(function(border) return border == "" end),
    "attached feedback input should not draw a nested outline")
  eq(vim.wo[active.input_win].winbar, "", { fail_reason = "borderless feedback input should not display a title" })
  eq(vim.wo[active.input_win].foldcolumn, "2",
    { fail_reason = "attached feedback input should reserve the shared prompt gutter" })
  local input_prompt_gutter = vim.api.nvim_eval_statusline(vim.wo[active.input_win].statuscolumn, {
    winid = active.input_win,
    use_statuscol_lnum = 1,
  })
  eq(input_prompt_gutter.str, "❯ ", { fail_reason = "feedback input should render its prompt in the gutter" })
  eq(#vim.api.nvim_buf_get_extmarks(active.input_buf, -1, 0, -1, { details = true }), 0,
    { fail_reason = "feedback input should not shift buffer text with inline virtual text" })
  local input_footer = vim.api.nvim_win_get_config(active.win).footer[1][1]
  assert(input_footer:find("<Tab> options", 1, true) ~= nil,
    "open input help should expose Tab option focus")
  assert(input_footer:find("<C-c> clear", 1, true) ~= nil,
    "open input help should expose Ctrl-c clearing")
  eq(vim.api.nvim_get_current_win(), active.input_win,
    { fail_reason = "opening attached input should transfer focus into its editor" })
end

T["feedback_survives_option_changes"] = function()
  local active, feedback = open_feedback()
  local picker_input = require("forge.views.picker.input")
  keymap.invoke("e")
  eq(active.state.selected_index_by_page.choice, 2, { fail_reason = "jump keys should select without confirming" })
  eq(feedback.result, nil, { fail_reason = "jump keys should not submit" })
  keymap.invoke("<Tab>")
  buffer.set(active.input_buf, { "Use this for refactors", "and reviews" })
  local retained_input_win = active.input_win
  keymap.invoke("<Tab>", { mode = "i" })
  eq(vim.api.nvim_get_current_win(), active.win, { fail_reason = "Tab should return focus to the picker" })
  eq(vim.o.guicursor, "n:block-ForgeHiddenCursor",
    { fail_reason = "Tab should globally hide the cursor while picker controls own focus" })
  assert(vim.api.nvim_win_is_valid(retained_input_win), "Tab should keep attached input open")
  keymap.invoke("n")
  eq(active.state.selected_index_by_page.choice, 1,
    { fail_reason = "option navigation should remain available while attached input stays open" })
  eq(picker_input.text(active.input_buf), "Use this for refactors\nand reviews",
    { fail_reason = "changing options should retain feedback for the newly selected option" })
  keymap.invoke("e")
  keymap.invoke("<Tab>")
  eq(vim.api.nvim_get_current_win(), active.input_win,
    { fail_reason = "Tab on picker controls should refocus the existing input" })
  eq(vim.o.guicursor, "a:block-Cursor",
    { fail_reason = "refocusing attached input should restore an explicit visible cursor" })
end

T["feedback_survives_page_changes_and_submits_with_selected_option"] = function()
  local active, feedback = open_feedback()
  keymap.invoke("e")
  keymap.invoke("<Tab>")
  buffer.set(active.input_buf, { "Use this for refactors", "and reviews" })
  keymap.invoke("<Tab>", { mode = "i" })
  keymap.invoke("<Right>")
  eq(vim.api.nvim_win_get_config(active.win).height, 12,
    { fail_reason = "the destination page should keep the minimum picker height" })
  eq(active.frame.input_start, nil, { fail_reason = "leaving feedback should release attached editor rows" })
  eq(active.state.page_index, 2, { fail_reason = "Right should move to the next page" })
  keymap.invoke("<Left>")
  keymap.invoke("<Tab>")
  eq(buffer.line(active.input_buf, 2), "and reviews",
    { fail_reason = "page navigation should preserve multiline drafts" })
  keymap.invoke("go")
  keymap.invoke("go")
  eq(vim.api.nvim_get_current_win(), active.input_win, { fail_reason = "go should return to attached input" })
  eq(vim.api.nvim_get_mode().mode:sub(1, 1), "n",
    { fail_reason = "returning to attached input with go should preserve Normal mode" })
  keymap.invoke("<C-s>", { mode = "i" })
  eq(feedback.result.option.value, "terra", { fail_reason = "input submission should preserve the selected option" })
  eq(feedback.result.text, "Use this for refactors\nand reviews",
    { fail_reason = "input submission should attach retained feedback to the selected option" })
  assert(not require("forge.views.picker").is_open(), "successful selection should close the picker")
end

T["clearing_feedback_restores_focus_without_closing_picker"] = function()
  local picker = setup_picker()
  local host = composer_host()
  local composer_win = host.control_win
  vim.wo[composer_win].winhighlight = "Normal:Normal"
  local composer_winhighlight = vim.wo[composer_win].winhighlight
  vim.o.guicursor = ""
  local restored_guicursor = "a:block-Cursor"
  picker.open({
    host = host,
    page_list = { {
      id = "clear",
      title = "Clear feedback",
      option_list = { { key = "n", label = "Choice", value = "choice" } },
      allow_input = true,
      input_height = 3,
    } },
  })
  keymap.invoke("<Tab>")
  local clear_instance = picker._state_for_test()
  local cleared_input_buf = clear_instance.input_buf
  local expanded_clear_height = vim.api.nvim_win_get_config(clear_instance.win).height
  buffer.set(cleared_input_buf, { "discard this feedback" })
  keymap.invoke("<C-c>", { mode = "i" })
  eq(clear_instance.input_buf, nil, { fail_reason = "Ctrl-c should release picker input state" })
  assert(not vim.api.nvim_buf_is_valid(cleared_input_buf), "Ctrl-c should destroy the picker input buffer")
  eq(clear_instance.state.draft_by_page.clear, "", { fail_reason = "Ctrl-c should clear the page feedback draft" })
  eq(vim.api.nvim_get_current_win(), clear_instance.win, { fail_reason = "Ctrl-c should restore picker focus" })
  eq(vim.api.nvim_win_get_config(clear_instance.win).height, expanded_clear_height,
    { fail_reason = "closing short feedback should keep the minimum picker height" })
  assert(picker.is_open(), "Ctrl-c should keep the picker itself open")
  eq(vim.o.guicursor, "n:block-ForgeHiddenCursor",
    { fail_reason = "Ctrl-c should hide the cursor after returning to picker controls" })
  picker.close(false)
  eq(vim.wo[composer_win].winhighlight, composer_winhighlight,
    { fail_reason = "closing the picker should restore control highlights" })
  eq(vim.o.guicursor, restored_guicursor, { fail_reason = "closing the picker should restore a visible cursor" })
end

T["quit_without_confirming"] = function()
  local picker = setup_picker()
  local host = composer_host()
  local closed = false
  picker.open({
    host = host,
    page_list = { { id = "close", title = "Close", option_list = { { key = "n", label = "One" } } } },
    on_close = function() closed = true end,
  })
  keymap.invoke("q")
  assert(closed, "q should close without resolving")
  assert(not picker.is_open(), "q should remove the picker")
end

T["multiple_selection_submits_only_on_confirmation"] = function()
  local picker = setup_picker()
  local host = composer_host()
  local multiple_result = nil
  picker.open({
    host = host,
    page_list = { {
      id = "multiple",
      title = "Select checks",
      selection_mode = "multiple",
      option_list = {
        { key = "n", id = "format", label = "Format" },
        { key = "e", id = "test", label = "Test" },
        { key = "b", id = "blocked", label = "Blocked", disabled_reason = "A native policy prevents selection" },
        { key = "y", action = "submit", label = "Apply selections" },
      },
    } },
    on_confirm = function(result) multiple_result = result.selected_option_list end,
  })
  keymap.invoke("<CR>")
  keymap.invoke("e")
  keymap.invoke("<CR>")
  keymap.invoke("b")
  keymap.invoke("<CR>")
  keymap.invoke("y")
  eq(multiple_result, nil, { fail_reason = "multiple-choice jump keys should not submit" })
  keymap.invoke("<CR>")
  eq(#multiple_result, 2, { fail_reason = "multiple-choice submission should return every selected option" })
end

T["silent_close_disposes_once"] = function()
  local picker = setup_picker()
  local disposed = 0
  picker.open({
    page_list = { { id = "dispose", option_list = {} } },
    on_dispose = function() disposed = disposed + 1 end,
  })
  picker.close(false)
  picker.close(false)
  eq(disposed, 1, { fail_reason = "silent close must release owned subscriptions exactly once" })
end

T["replacement_notifies_previous_owner"] = function()
  local picker = setup_picker()
  local host = composer_host()
  local replaced_closed = false
  picker.open({
    owner = "first",
    host = host,
    page_list = { { id = "first", option_list = { { label = "First" } } } },
    on_close = function() replaced_closed = true end,
  })
  picker.open({
    owner = "second",
    host = host,
    page_list = { { id = "second", option_list = { { label = "Second" } } } },
  })
  assert(replaced_closed, "replacing a picker should notify the previous workflow")
  assert(picker.is_open("second"), "picker ownership should distinguish the active workflow")
  assert(not picker.is_open("first"), "inactive workflow ownership should not leak")
  picker.close(false)
end

T["counter_tracks_overflow_and_updated_totals"] = function()
  local picker = setup_picker()
  local host = composer_host()
  local picker_state = require("forge.views.picker.state")
  local long_options = {}
  for index = 1, 50 do long_options[index] = { label = "Option " .. index } end
  local overflow_spec = {
    owner = "overflow",
    host = host,
    page_list = { { id = "overflow", option_list = long_options, show_item_counter = true } },
  }
  picker.open(overflow_spec)
  local active = picker._state_for_test()
  local function title() return vim.inspect(vim.api.nvim_win_get_config(active.win).title) end
  local function border_footer() return vim.api.nvim_win_get_config(active.win).footer end
  eq(border_footer(), nil)
  eq(buffer.find_row(active.buf, "? help"), nil,
    { fail_reason = "overflowing picker duplicated its footer in scrollable content" })
  eq(buffer.line(active.buf, vim.api.nvim_win_get_height(active.win)), "",
    { fail_reason = "A blank row should separate the options from the border footer" })
  assert(title():find("1 of 50", 1, true), "overflowing picker did not show its first selected item")
  keymap.invoke("<Up>")
  eq(picker_state.selected_index(active.state, active.spec), 50)
  assert(title():find("50 of 50", 1, true),
    "counter did not follow selection outside the initial viewport")
  eq(border_footer(), nil)
  overflow_spec.page_list[1].option_list = { { label = "Only option" } }
  picker.update(overflow_spec)
  active = picker._state_for_test()
  eq(border_footer(), nil)
  eq(buffer.find_row(active.buf, "? help"), nil,
    { fail_reason = "short picker duplicated its border footer in the buffer" })
  eq(buffer.line(active.buf, vim.api.nvim_win_get_height(active.win)), "",
    { fail_reason = "A blank row should separate the options from the border footer" })
  assert(title():find("1 of 1", 1, true), "counter retained the old total")
  overflow_spec.page_list[1].option_list = {}
  picker.update(overflow_spec)
  assert(title():find("0 of 0", 1, true), "empty counter must not invent a selection")
  overflow_spec.page_list[1].show_item_counter = nil
  picker.update(overflow_spec)
  assert(not title():find("of 0", 1, true), "item counter must remain opt-in")
  picker.close(false)
end

T["explicit_page_overrides_retained_page"] = function()
  local picker = setup_picker()
  local host = composer_host()
  local picker_state = require("forge.views.picker.state")
  local page_spec = {
    host = host,
    page_list = {
      { id = "first", option_list = { { label = "First decision" } } },
      { id = "second", option_list = { { label = "Second decision" } } },
    },
  }
  picker.open(page_spec)
  keymap.invoke("]")
  picker.update(page_spec)
  local active = picker._state_for_test()
  eq(picker_state.page(active.state, active.spec).id, "second", { fail_reason = "refresh must retain the selected page" })
  page_spec.initial_page = 1
  picker.update(page_spec)
  active = picker._state_for_test()
  eq(picker_state.page(active.state, active.spec).id, "first", { fail_reason = "explicit decision navigation must override page retention" })
  page_spec.initial_page = 2
  picker.update(page_spec)
  active = picker._state_for_test()
  eq(picker_state.page(active.state, active.spec).id, "second", { fail_reason = "multi-page forms must advance after a decision" })
  picker.close(false)
end

T["model_reasoning_obeys_updated_keymaps"] = function()
  local picker = setup_picker()
  local host = composer_host()
  local mock = mock_client.new()
  mock:respond(require("forge.rpc").provider_model_pin_list, {})
  require("forge.views.harness.model_picker").open({
    provider = "fixture",
    host = host,
    model_list = { { id = "example", reasoning = { "medium", "high" },
      context_window = { { id = "small", token_limit = 100000 } }, description = "Example model" } },
    current_model = "example",
    on_confirm = function() end,
  })
  local active = picker._state_for_test()
  eq(active.spec.page_list[1].column_headers,
    { "Model", "Reasoning", "Context", "Description" })
  eq(active.spec.page_list[1].subtitle, nil, { fail_reason = "model picker should omit the instructional subtitle" })
  eq(#active.spec.page_list[1].option_list[1].columns, 4,
    { fail_reason = "model values should align with the visible headers" })
  local original_reasoning = active.spec.page_list[1].option_list[1].value.picker_reasoning
  keymap.invoke("h")
  assert(active.spec.page_list[1].option_list[1].value.picker_reasoning ~= original_reasoning)
  keymap.invoke("r")
  eq(active.spec.page_list[1].option_list[1].value.picker_reasoning, original_reasoning)
  keymap.invoke("<Right>")
  assert(active.spec.page_list[1].option_list[1].value.picker_reasoning ~= original_reasoning)
  keymap.invoke("<Left>")
  eq(active.spec.page_list[1].option_list[1].value.picker_reasoning, original_reasoning)
  local picker_keymaps = require("forge.infra.config").options.keymaps.picker
  local previous_value, next_value = picker_keymaps.previous_value, picker_keymaps.next_value
  picker_keymaps.previous_value, picker_keymaps.next_value = { "b" }, false
  picker.update(active.spec)
  keymap.invoke("b")
  assert(active.spec.page_list[1].option_list[1].value.picker_reasoning ~= original_reasoning,
    "picker value bindings ignored the shared configuration")
  eq(vim.fn.maparg("r", "n", false, true).callback, nil, { fail_reason = "update retained the old previous-value alias" })
  eq(vim.fn.maparg("h", "n", false, true).callback, nil, { fail_reason = "disabled next-value retained its alias" })
  picker_keymaps.previous_value, picker_keymaps.next_value = previous_value, next_value
  picker.close(false)
end

local function open_search()
  local picker = setup_picker()
  local host = composer_host()
  local actions = {}
  local search_options = {}
  for option_index = 1, 10 do
    search_options[#search_options + 1] = {
      id = "session-" .. option_index,
      label = option_index == 7 and "Gamma migration" or ("Session " .. option_index),
      value = option_index,
    }
  end
  picker.open({
    owner = "search",
    host = host,
    page_list = { {
      id = "search",
      title = "Harness sessions",
      subtitle = "Search sessions.",
      option_list = search_options,
      show_item_counter = true,
      search = { choice_keys = { "n", "e", "a", "i", "l", "u", "o", "y" } },
    } },
    action_list = {
      {
        key = "<C-j>",
        modes = { "n", "i" },
        callback = function(context) actions.deleted = context.option.value end,
      },
      {
        key = "<C-o>",
        modes = { "n", "i" },
        callback = function() actions.scope_toggled = true end,
      },
    },
    on_change = function(context) actions.previewed = context.option and context.option.value end,
  })
  return picker._state_for_test(), actions
end

T["search_actions_follow_filtered_selection"] = function()
  local active, actions = open_search()
  local picker_state = require("forge.views.picker.state")
  eq(vim.api.nvim_get_current_win(), active.search_win, { fail_reason = "search picker should focus its input" })
  eq(active.state.query_by_page.search, "", { fail_reason = "search should begin empty" })
  eq(picker_state.page(active.state, active.spec).option_list[8].key, "y",
    { fail_reason = "the first eight search results should receive jump keys" })
  eq(picker_state.page(active.state, active.spec).option_list[9].key, nil,
    { fail_reason = "search results after eight should not receive jump keys" })
  buffer.set(active.search_buf, { "gma" })
  vim.api.nvim_exec_autocmds("TextChangedI", { buffer = active.search_buf })
  eq(#picker_state.page(active.state, active.spec).option_list, 1, { fail_reason = "fuzzy search should filter by session name" })
  assert(vim.inspect(vim.api.nvim_win_get_config(active.win).title):find("1 of 1", 1, true),
    "counter must use the filtered result count")
  eq(picker_state.selected_option(active.state, active.spec).label, "Gamma migration",
    { fail_reason = "fuzzy search should retain the matching session" })
  keymap.invoke("<C-j>", { mode = "i" })
  eq(actions.deleted, 7, { fail_reason = "Ctrl-j should act on the filtered selection" })
  keymap.invoke("<C-o>", { mode = "i" })
  assert(actions.scope_toggled, "Ctrl-o should toggle picker scope from Insert mode")
end

T["search_jump_updates_preview_and_empty_results_clear_viewport"] = function()
  local active, actions = open_search()
  local picker_state = require("forge.views.picker.state")
  buffer.set(active.search_buf, { "gma" })
  vim.api.nvim_exec_autocmds("TextChangedI", { buffer = active.search_buf })
  vim.cmd("stopinsert")
  buffer.set(active.search_buf, { "" })
  vim.api.nvim_exec_autocmds("TextChanged", { buffer = active.search_buf })
  keymap.invoke("o")
  eq(picker_state.selected_option(active.state, active.spec).value, 7,
    { fail_reason = "normal-mode jump keys should select a visible search result without confirming" })
  eq(actions.previewed, 7, { fail_reason = "search selection changes should publish preview updates" })
  buffer.set(active.search_buf, { "zzzz" })
  vim.api.nvim_exec_autocmds("TextChanged", { buffer = active.search_buf })
  eq(#picker_state.page(active.state, active.spec).option_list, 0,
    { fail_reason = "unmatched search text should produce an explicit empty result set" })
  assert(buffer.text(active.buf):find("No matching options.", 1, true) ~= nil,
    "an empty result set should render its explanatory row")
  eq(vim.api.nvim_win_call(active.win, vim.fn.winsaveview).topline, 1,
    { fail_reason = "an empty result set should reset the presentation view to its title content" })
end

T["picker toggles take precedence over global leader shortcuts"] = function()
  local leader = vim.g.mapleader
  vim.g.mapleader = " "
  MiniTest.finally(function() vim.g.mapleader = leader end)
  require("forge").setup({ harness = { provider = "mock" } })
  local picker = require("forge.views.picker")
  MiniTest.finally(function() pcall(picker.close, false) end)
  picker.open({
    owner = "display", title = "Display",
    page_list = { { id = "layout", title = "Layout", field_navigation = true, option_list = {
      { id = "grid", label = "Grid", fields = { { id = "visible", kind = "toggle", value = false } } },
    } } },
  })
  eq(keymap.get("<Space>", { buffer = picker._state_for_test().buf }).nowait, 1)
end

T["closing a picker keeps a global shortcut changed while it was open"] = function()
  local picker = require("forge.views.picker")
  MiniTest.finally(function() pcall(picker.close, false) end)
  vim.keymap.set("n", "v", "w")
  picker.open({
    owner = "palette", title = "Palette",
    keymaps = { next = "v" },
    page_list = { { id = "colors", title = "Colors", option_list = { { id = "red", label = "Red" } } } },
  })
  eq(keymap.get("v", { buffer = picker._state_for_test().buf }).buffer, 1)
  vim.keymap.set("n", "v", "b")
  picker.close(false)
  eq(keymap.get("v").rhs, "b")
end

T["picker aliases wait only for explicit or local prefixes"] = function()
  require("forge").setup({ harness = { provider = "mock" } })
  local picker = require("forge.views.picker")
  MiniTest.finally(function() pcall(picker.close, false) end)
  picker.open({
    owner = "palette", title = "Palette",
    keymaps = { next = { { "v", nowait = false }, "w", "x" }, previous = "ww" },
    page_list = { { id = "colors", title = "Colors", option_list = { { id = "red", label = "Red" } } } },
  })
  local options = { buffer = picker._state_for_test().buf }
  eq(keymap.get("v", options).nowait, 0)
  eq(keymap.get("w", options).nowait, 0)
  eq(keymap.get("x", options).nowait, 1)
end

T["field_input"] = function()
  vim.o.columns, vim.o.lines = 76, 32
  require("forge").setup({ harness = { provider = "mock" } })

  local picker = require("forge.views.picker")
  local requests = {}
  local value_field = { id = "amount", kind = "input", value = "10", description = "Timeout amount.",
    input = { kind = "integer", minimum = 0, maximum = 4294967295 } }
  local spec = { owner = "field-input-test", title = "Settings", page_navigation = "tabs",
    keymaps = { page_next = "<Tab>", page_previous = "<S-Tab>", next_field = "<C-Right>", previous_field = "<C-Left>" },
    page_list = {
      { id = "first", title = "First", field_navigation = true, field_description_height = 2, option_list = {
        { id = "timeout", label = "Timeout", fields = { value_field,
          { id = "unit", kind = "choice", value = "m" } } },
      } },
      { id = "second", title = "Second", option_list = {} },
    },
    on_field_submit = function(context, value, complete)
      requests[#requests + 1] = { context = context, value = value, complete = complete }
    end,
  }

  local function begin_edit()
    local instance = picker._state_for_test()
    keymap.invoke("<CR>", { buffer = instance.buf })
    local editor = assert(instance.field_editor, "Enter did not open an editor")
    assert(vim.api.nvim_get_current_win() == editor.window)
    assert(vim.bo[editor.buffer].filetype == "ForgePickerFieldInput")
    return editor
  end

  local function assert_draft(editor, text)
    assert(buffer.line(editor.buffer, 1) == text, "draft was replaced")
  end

  MiniTest.finally(function() pcall(picker.close, false) end)
  do
    picker.open(spec)
    local editor = begin_edit()
    assert_draft(editor, "10")
    buffer.set(editor.buffer, { "not a number" })
    keymap.invoke("<CR>", { buffer = editor.buffer })
    assert(#requests == 0 and editor.error, "invalid text was saved")
    assert_draft(editor, "not a number")
    assert(table.concat(picker._state_for_test().frame.lines, " "):find("Enter a whole number.", 1, true))
    for _, invalid in ipairs({ "-1", "1.5", "4294967296", "" }) do
      buffer.set(editor.buffer, { invalid })
      keymap.invoke("<CR>", { buffer = editor.buffer })
      assert(#requests == 0 and editor.error)
    end
    buffer.set(editor.buffer, { "20" })
    assert(keymap.get("<Tab>", { buffer = editor.buffer }).rhs == "<Nop>", "missing key: <Tab>")
    assert(keymap.get("<S-Tab>", { buffer = editor.buffer }).rhs == "<Nop>", "missing key: <S-Tab>")
    assert(picker._state_for_test().state.page_index == 1, "editing changed categories")
    value_field.value = "11"
    vim.o.columns = 40
    picker.update(spec)
    assert_draft(editor, "20")
    assert(vim.api.nvim_get_current_win() == editor.window, "redraw stole editor focus")
    local parent = vim.api.nvim_win_get_config(picker._state_for_test().win)
    local position = vim.api.nvim_win_get_config(editor.window)
    assert(position.col >= parent.col and position.col + position.width <= parent.col + parent.width)
    keymap.invoke("<CR>", { buffer = editor.buffer })
    assert(#requests == 1 and requests[1].value == 20 and editor.pending)
    keymap.invoke("<CR>", { buffer = editor.buffer })
    keymap.invoke("<Esc>", { buffer = editor.buffer })
    assert(#requests == 1 and picker._state_for_test().field_editor == editor, "pending save was submitted twice or cancelled")
    requests[1].complete("Save failed. Retry.")
    assert(not editor.pending and editor.error == "Save failed. Retry.")
    assert_draft(editor, "20")
    assert(vim.bo[editor.buffer].modifiable)
    keymap.invoke("<CR>", { buffer = editor.buffer })
    value_field.value = "20"
    picker.update(spec)
    assert_draft(editor, "20")
    requests[2].complete()
    assert(not picker._state_for_test().field_editor and not vim.api.nvim_win_is_valid(editor.window))
    editor = begin_edit()
    buffer.set(editor.buffer, { "77" })
    keymap.invoke("<Esc>", { buffer = editor.buffer })
    assert(value_field.value == "20" and #requests == 2, "cancel saved a draft")
    editor = begin_edit()
    buffer.set(editor.buffer, { "0" })
    keymap.invoke("<CR>", { buffer = editor.buffer })
    assert(requests[3].value == 0, "zero timeout was rejected")
    picker.open({ owner = "other-session", page_list = { { id = "other", option_list = {} } } })
    assert(not vim.api.nvim_win_is_valid(editor.window), "replacement picker leaked the editor")
    requests[3].complete()
    assert(picker.is_open("other-session"), "late save replaced another picker")
    spec.page_list[1].option_list[2] = { id = "second-timeout", label = "Other timeout", fields = {
      { id = "amount", kind = "input", value = "123", input = { kind = "integer", minimum = 0 } },
    } }
    spec.page_list[1].selected_index = 2
    picker.open(spec)
    editor = begin_edit()
    assert_draft(editor, "123")
    local instance = picker._state_for_test()
    local position = vim.api.nvim_win_get_config(editor.window)
    local parent = vim.api.nvim_win_get_config(instance.win)
    assert(position.row == parent.row + instance.frame.primary_range[2].first,
      "editor attached to another row with the same field id")
    table.remove(spec.page_list[1].option_list, 2)
    picker.update(spec)
    assert(not picker._state_for_test().field_editor and not vim.api.nvim_win_is_valid(editor.window),
      "removed row retained an active editor")
  end
end

--- Select a field by its identity without depending on page or row positions.
local function select_field(id)
  local picker = require("forge.views.picker")
  local instance = picker._state_for_test()
  for page_index, page in ipairs(instance.spec.page_list) do
    for index, option in ipairs(page.option_list) do
      for _, field in ipairs(option.fields or {}) do
        if field.id == id then
          instance.state.page_index = page_index
          instance.state.selected_index_by_page[page.id] = index
          instance.state.field_by_page[page.id] = { [option.id] = id }
          picker.update(instance.spec)
          return
        end
      end
    end
  end
  error("missing field: " .. id)
end

--- Build two real field pages with a callback supplied by the scenario.
local function field_spec(callback)
  return {
    owner = "navigation-fixture", title = "Configuration", page_navigation = "tabs",
    page_list = {
      { id = "models", title = "模型", field_navigation = true, option_list = {
        { id = "main", label = "Main", fields = { { id = "main-model", kind = "choice", value = "first" } } },
      } },
      { id = "tools", title = "Tools", field_navigation = true, option_list = {
        { id = "tool", label = "Tool", key = "]", fields = {
          { id = "tool-value", kind = "choice", value = "first" },
          { id = "tool-enabled", kind = "toggle", value = false },
        } },
      } },
    },
    on_field_action = callback,
  }
end

local function tab_header(chunks)
  local text, active = {}, nil
  for _, chunk in ipairs(chunks) do
    if chunk[2] == "FloatBorder" then break end
    text[#text + 1] = chunk[1]
    if chunk[2] == "ForgePickerSelected" then
      eq(active, nil, { fail_reason = "multiple selected tabs" })
      active = chunk[1]
    end
  end
  return vim.trim(table.concat(text)), active
end

T["picker accent matches in editor and Harness windows"] = function()
  local picker = require("forge.views.picker")
  MiniTest.finally(function() pcall(picker.close, false) end)
  local spec = field_spec(function() end)
  local accent = tonumber(require("theme.palette").salmon:sub(2), 16)
  for _, filetype in ipairs({ "", "ForgeHarness" }) do
    vim.bo.filetype = filetype
    picker.open(spec)
    local window = picker._state_for_test().win
    eq(vim.wo[window].winhighlight:match("ForgePickerSelected:([^,]+)"), nil)
    local highlight = vim.api.nvim_get_hl(0, { name = "ForgePickerSelected", link = false, create = false })
    eq(highlight.fg, accent)
    eq(highlight.bold, true)
    picker.close(true)
  end
end

T["tabs_preserve_page_highlights"] = function()
  vim.o.columns, vim.o.lines = 110, 38
  local picker = setup_picker()
  local layout = require("forge.views.picker.layout")
  local popup_window = require("forge.infra.popup_window")
  local spec = field_spec(function() end)
  local page = spec.page_list[1]
  page.search, page.allow_input = { start_in_normal = true }, true
  page.option_list[1].section = "Models"
  page.option_list[1].child_line_list = { "Child detail" }
  page.option_list[1].fields[1].value = string.rep("界", 95) .. "tail"
  picker.open(spec)
  local instance = picker._state_for_test()
  local parent = vim.api.nvim_win_get_config(instance.win)
  eq({ tab_header(parent.title) }, { "Configuration · 模型 · Tools", "模型" })
  eq(buffer.line(instance.buf, 1), "")
  eq(buffer.line(instance.buf, 2), "  Models")
  local logical = layout.build(page, 1, parent.width, { input_visible = true, search_visible = true })
  local visible = layout.viewport(logical, parent.height)
  for _, module in ipairs({ "input", "search_input" }) do
    local _, window = require("forge.views.picker." .. module).open(instance.win, visible, "draft", instance.origin, function() end)
    MiniTest.finally(function()
      if vim.api.nvim_win_is_valid(window) then pcall(popup_window.close, window, false) end
    end)
    local position = vim.api.nvim_win_get_config(window)
    eq(position.col, parent.col + 2)
    eq(position.width, parent.width - 4)
    eq(position.row, parent.row + (module == "input" and visible.input_start or visible.search_start))
    popup_window.close(window, false)
  end
end

T["overflowing_tabs_keep_active_page_visible"] = function()
  local navigation = require("forge.views.picker.page_navigation")
  local pages = {}
  for _, title in ipairs({ "Models", "Workflow", "Access", "Tools", "System", string.rep("界", 40) }) do
    pages[#pages + 1] = { title = title }
  end
  for _, width in ipairs({ 20, 32, 50, 100 }) do
    for selected, page in ipairs(pages) do
      local chunks = navigation.title("Settings", pages, selected, width)
      local _, active = tab_header(chunks)
      local used = 0
      for _, chunk in ipairs(chunks) do used = used + vim.fn.strdisplaywidth(chunk[1]) end
      assert(used <= width, "tab strip overflowed")
      if vim.fn.strdisplaywidth(page.title) <= width - 3 then
        eq(active, page.title)
      else
        eq(vim.endswith(active, "…"), true)
      end
    end
  end
end

T["tabbed questions preserve the requirement and page count when space is tight"] = function()
  local picker = setup_picker()
  local spec = field_spec(function() end)
  spec.title, spec.show_page_counter = "Questions", true
  local page = spec.page_list[1]
  page.header_title_suffix = " · Required"
  page.title = string.rep("界", 100) .. page.header_title_suffix
  picker.open(spec)
  local config = vim.api.nvim_win_get_config(picker._state_for_test().win)
  local _, active = tab_header(config.title)
  eq(vim.endswith(active, "… · Required"), true)
  eq(vim.trim(config.title[#config.title][1]), "1/2")
end

T["fixed_help_does_not_resize_the_list"] = function()
  vim.o.columns, vim.o.lines = 110, 38
  setup_picker()
  local layout = require("forge.views.picker.layout")
  local page = { field_navigation = true, field_description_height = 2, option_list = {
    { id = "short", label = "Short", fields = {
      { id = "short", kind = "choice", value = "One", description = "Short help." },
    } },
    { id = "long", label = "Long", fields = {
      { id = "long", kind = "choice", value = "Two", description = string.rep("界", 100) },
    } },
    { id = "empty", label = "Empty", fields = {
      { id = "empty", kind = "choice", value = "Three" },
    } },
    { id = "disabled", label = "Disabled", fields = {
      { id = "disabled", kind = "choice", value = "Four", description = "Description.", disabled_reason = "Unavailable." },
    } },
  } }
  for _, width in ipairs({ 32, 60, 100 }) do
    local first_frame = layout.build(page, 1, width)
    for selected = 1, #page.option_list do
      local frame = layout.build(page, selected, width)
      local help = frame.content_range[1]
      eq(help.last - help.first + 1, 2)
      eq(#frame.lines - help.last, 1)
      eq(frame.lines[#frame.lines], "")
      eq(#frame.lines, #first_frame.lines, { fail_reason = "help resized the picker" })
      eq(frame.option_range, first_frame.option_range, { fail_reason = "help displaced setting rows" })
      for _, line in ipairs(frame.lines) do assert(vim.fn.strdisplaywidth(line) <= width) end
      if selected == 2 then assert(frame.lines[help.last]:find("…", 1, true), "overflow is not indicated") end
      if selected == 3 then
        assert(vim.trim(frame.lines[help.first]) == "" and frame.lines[help.last] == "")
      end
      if selected == 4 then assert(frame.lines[help.first]:find("Unavailable.", 1, true)) end
      local visible = layout.viewport(frame, 7)
      local visible_help = visible.content_range[1]
      eq(visible_help.last - visible_help.first + 1, 2)
      eq(#visible.lines - visible_help.last, 1)
      eq(#visible.lines, 7)
    end
  end
end

T["tab_navigation_survives_resize"] = function()
  vim.o.columns, vim.o.lines = 110, 38
  local picker = setup_picker()
  local picker_state = require("forge.views.picker.state")
  local spec = field_spec(function() end)
  spec.page_list[1].option_list[1].fields[1].value = string.rep("界", 600) .. "tail"
  local action_label = "show advanced settings for the selected configuration"
  spec.action_list = { { key = "K", label = action_label, desc = action_label, show_hint = true, callback = function() end } }
  -- Headless Neovim without an attached UI ignores 'columns' and 'lines' for window layout, and the
  -- picker sizes itself from its host windows. Resize the host window itself; a neighboring split
  -- absorbs the columns it releases.
  local host = vim.api.nvim_get_current_win()
  local host_width, host_height = vim.api.nvim_win_get_width(host) - 2, vim.api.nvim_win_get_height(host)
  vim.cmd("rightbelow vnew")
  local neighbor = vim.api.nvim_get_current_win()
  vim.api.nvim_set_current_win(host)
  vim.api.nvim_win_set_width(host, host_width)
  picker.open(spec)
  local wide = picker._state_for_test()
  local wide_footer = vim.api.nvim_win_get_config(wide.win).footer[1][1]
  eq(vim.trim(wide_footer), "K " .. action_label)
  vim.api.nvim_win_set_width(host, 52)
  vim.api.nvim_win_set_height(host, 14)
  picker.update(spec)
  local instance = picker._state_for_test()
  eq({ tab_header(vim.api.nvim_win_get_config(instance.win).title) }, { "Configuration · 模型 · Tools", "模型" })
  local footer = vim.api.nvim_win_get_config(instance.win).footer
  eq(footer, nil)
  eq(buffer.find_row(instance.buf, action_label), nil)
  eq(require("keyhelp.mappings").collect(instance.buf, "n").K.desc, action_label)
  require("keyhelp").open()
  keymap.invoke("<F2>")
  assert(buffer.find_row(0, "show advanced"))
  keymap.invoke("<Esc>")
  assert(#instance.frame.lines <= vim.api.nvim_win_get_height(instance.win), "footer displaced visible content outside the popup")
  assert(instance.frame.option_scroll_max > 0, "long field became unreachable")
  keymap.invoke("<PageDown>", { buffer = picker._state_for_test().buf })
  assert(picker._state_for_test().frame.option_offset > 0, "long field did not scroll")
  vim.api.nvim_win_set_width(host, host_width)
  vim.api.nvim_win_set_height(host, host_height)
  picker.update(spec)
  instance = picker._state_for_test()
  eq({ tab_header(vim.api.nvim_win_get_config(instance.win).title) }, { "Configuration · 模型 · Tools", "模型" })
  eq(picker_state.selected_field(instance.state, instance.spec).id, "main-model")
  for _, line in ipairs(instance.frame.lines) do
    assert(vim.fn.strdisplaywidth(line) <= vim.api.nvim_win_get_width(instance.win), "resized row overflow")
  end
  picker.close(false)
  vim.api.nvim_win_close(neighbor, true)
end

T["section_fields_keep_their_columns"] = function()
  vim.o.columns, vim.o.lines = 110, 38
  setup_picker()
  local layout = require("forge.views.picker.layout")
  local page = { field_navigation = true, option_list = {
    { id = "main", section = "Models", label = "Main", fields = {
      { id = "main-model", kind = "choice", value = "gpt-6.1-sol" },
      { id = "main-thinking", kind = "choice", label = "Thinking", value = "high" },
      { id = "main-speed", kind = "choice", label = "Speed", value = "ultrafast" },
    } },
    { id = "ask", section = "Models", label = "Ask", fields = {
      { id = "ask-model", kind = "choice", value = "Same as planning" },
      { id = "ask-thinking", kind = "choice", label = "Thinking", value = "Default" },
      { id = "ask-speed", kind = "choice", label = "Speed", value = "default" },
      { id = "ask-inherit", kind = "action", value = "Use planning" },
    } },
    { id = "utility", section = "Models", label = "Utility", fields = {
      { id = "utility-model", kind = "choice", value = "gpt-6.1-terra" },
      { id = "utility-thinking", kind = "choice", label = "Thinking", value = "low" },
      { id = "utility-speed", kind = "choice", label = "Speed", value = "default" },
    } },
  } }
  for _, width in ipairs({ 48, 78, 108 }) do
    local first = layout.build(page, 1, width)
    for selected = 1, 3 do
      local frame = layout.build(page, selected, width)
      local text = table.concat(frame.lines, "\n")
      for _, content in ipairs({ "Utility", "gpt-6.1-sol", "gpt-6.1-terra", "Same as planning",
        "Thinking: Default", "Speed: ultrafast" }) do
        assert(text:find(content, 1, true), "responsive fields split " .. content .. " at width " .. width)
      end
      local columns = {}
      for index = 1, 3 do
        local line = frame.lines[frame.option_range[index].first]
        local value = ({ "gpt-6.1-sol", "Same as planning", "gpt-6.1-terra" })[index]
        local value_start = assert(line:find(value, 1, true))
        columns[index] = vim.fn.strdisplaywidth(line:sub(1, value_start - 1))
      end
      eq(columns, { columns[1], columns[1], columns[1] }, { fail_reason = "model values do not share a column" })
      for index, line in ipairs(frame.lines) do
        assert(vim.fn.strdisplaywidth(line) <= width, "responsive form overflowed")
        eq(line:gsub("←", " "):gsub("→", " "):gsub("%s+$", ""),
          first.lines[index]:gsub("←", " "):gsub("→", " "):gsub("%s+$", ""), { fail_reason = "focus moved form columns" })
      end
    end
  end
end

T["category_navigation_does_not_edit_values"] = function()
  vim.o.columns, vim.o.lines = 110, 38
  local picker = setup_picker()
  local config = require("forge.infra.config")
  local changes = {}
  local spec = field_spec(function(context, action)
    changes[#changes + 1] = { context.field.id, action }
  end)
  picker.open(spec)
  keymap.invoke("]", { buffer = picker._state_for_test().buf })
  eq(picker._state_for_test().state.page_index, 2)
  eq(changes, {})
  keymap.invoke("]", { buffer = picker._state_for_test().buf })
  eq(changes, {}, { fail_reason = "category boundary activated the colliding option" })
  keymap.invoke("<Right>", { buffer = picker._state_for_test().buf })
  eq(changes, { { "tool-value", "change" } })
  eq(picker._state_for_test().state.page_index, 2)
  config.options.keymaps.picker.page_previous = "{"
  config.options.keymaps.picker.page_next = "}"
  picker.update(spec)
  keymap.invoke("{", { buffer = picker._state_for_test().buf })
  eq(picker._state_for_test().state.page_index, 1)
  local footer = vim.api.nvim_win_get_config(picker._state_for_test().win).footer
  eq(footer, nil)
  picker.close(false)
end

T["resume_state_preserves_surviving_ids"] = function()
  vim.o.columns, vim.o.lines = 110, 38
  local picker = setup_picker()
  local picker_state = require("forge.views.picker.state")
  local spec = field_spec(function() end)
  spec.page_list[1].option_list[2] = { id = "other", label = "Other", fields = {
    { id = "other-choice", kind = "choice", value = "second" },
  } }
  spec.page_list[2].search = { start_in_normal = true }
  picker.open(spec)
  select_field("other-choice")
  select_field("tool-enabled")
  local instance = picker._state_for_test()
  instance.state.query_by_page.tools = "Tool"
  instance.state.draft_by_page.models = "unsent"
  local snapshot = picker.capture_state()
  local updated = vim.deepcopy(spec)
  updated.page_list[1].option_list = { updated.page_list[1].option_list[2], updated.page_list[1].option_list[1] }
  picker.update(updated)
  instance = picker._state_for_test()
  eq(instance.state.selected_index_by_page.models, 1, { fail_reason = "inactive page lost its row identity" })
  instance.state.field_by_page.tools.tool = "tool-value"
  eq(snapshot.field_by_page.tools.tool, "tool-enabled", { fail_reason = "snapshot retained mutable state" })
  picker.close(false)
  updated.resume_state = snapshot
  picker.open(updated)
  instance = picker._state_for_test()
  eq(instance.state.page_index, 2)
  eq(picker_state.selected_field(instance.state, instance.spec).id, "tool-enabled")
  eq(instance.state.query_by_page.tools, "Tool")
  eq(instance.state.draft_by_page.models, "unsent")
  picker.close(false)
  updated.page_list[1].option_list = { updated.page_list[1].option_list[2] }
  updated.initial_page = 1
  local restored = picker_state.new(updated)
  eq(restored.selected_index_by_page.models, 1, { fail_reason = "removed selection did not clamp" })
  eq(restored.page_index, 1, { fail_reason = "explicit initial page did not win" })
  updated.owner = "different-owner"
  local isolated = picker_state.new(updated)
  eq(isolated.draft_by_page.models, nil, { fail_reason = "resume state crossed picker owners" })
  local initial = field_spec(function() end)
  local initial_state = picker_state.new(initial)
  local initial_snapshot = picker_state.capture(initial_state, initial)
  table.insert(initial.page_list[1].option_list[1].fields, 1, { id = "inserted", kind = "choice", value = "new" })
  initial.resume_state = initial_snapshot
  local shifted = picker_state.new(initial)
  eq(picker_state.selected_field(shifted, initial).id, "main-model", { fail_reason = "default field lost its identity" })
end

T["help_preserves_navigation_and_uses_overrides"] = function()
  vim.o.columns, vim.o.lines = 110, 38
  local picker = setup_picker()
  local spec = field_spec(function() end)
  spec.keymaps = { page_previous = "{", page_next = "}" }
  spec.page_list[1].option_list[1].fields[1].value = string.rep("value ", 100)
  picker.open(spec)
  picker.update(spec)
  local instance = picker._state_for_test()
  local footer = vim.api.nvim_win_get_config(instance.win).footer
  eq(footer, nil)
  local before = picker.capture_state()
  local maps = require("keyhelp.mappings").collect(instance.buf, "n")
  assert(maps["}"].local_map and maps["{"].local_map, "missing category overrides")
  assert(not maps["?"] or not maps["?"].local_map)
  local help_window = require("keyhelp").open()
  eq(vim.bo.filetype, "Keyhelp")
  eq(vim.api.nvim_win_get_config(0).anchor, "SE")
  picker.update(spec)
  eq(vim.api.nvim_get_current_win(), help_window, { fail_reason = "redraw stole focus from help" })
  eq(picker.capture_state(), before, { fail_reason = "help changed navigation state" })
  picker.close(false)
  assert(not vim.api.nvim_win_is_valid(help_window), "closing the picker leaked its help window")
end

T["ordinary_picker_keeps_existing_behavior"] = function()
  vim.o.columns, vim.o.lines = 110, 38
  local picker = setup_picker()
  local spec = { owner = "ordinary-fixture", page_list = {
    { id = "first", title = "First", allow_input = true, search = { start_in_normal = true },
      option_list = { { id = "one", label = "One" } } },
    { id = "second", title = "Second", option_list = { { id = "two", label = "Two" } } },
  } }
  local origin = vim.api.nvim_get_current_win()
  local cursor = vim.o.guicursor
  picker.open(spec)
  local instance = picker._state_for_test()
  eq(tab_header(vim.api.nvim_win_get_config(instance.win).title), "First  1/2")
  keymap.invoke("]", { buffer = picker._state_for_test().buf })
  eq(picker._state_for_test().state.page_index, 2)
  keymap.invoke("[", { buffer = picker._state_for_test().buf })
  keymap.invoke("<Tab>", { buffer = picker._state_for_test().buf })
  instance = picker._state_for_test()
  assert(instance.input_win and vim.api.nvim_win_is_valid(instance.input_win))
  local position = vim.api.nvim_win_get_config(instance.input_win)
  eq(position.width, vim.api.nvim_win_get_width(instance.win) - 4)
  picker.close(false)
  eq(vim.api.nvim_get_current_win(), origin)
  eq(vim.o.guicursor, cursor)
end

local function open_scoped_settings(hold_catalogs, utility_provider)
  -- Headless Neovim can retain its initial window dimensions after a resize.
  stub(require("forge.views.picker.layout"), "host_bounds", function()
    return { top = 0, left = 0, width = 130, height = 38, right = 130, bottom = 38 }
  end)
  vim.o.columns, vim.o.lines = 130, 38
  local directory = temp.directory("scoped settings")
  vim.fn.mkdir(vim.fs.joinpath(directory, ".git"))
  local original = vim.fn.getcwd()
  local picker = setup_picker()
  dofile("nvim/plugins/forge/tests/support/provider_catalog.lua").install()
  local rpc = require("forge.rpc")
  local mock = mock_client.new()
  local layers = { global = { branch_prefix = "team/" }, user = {}, workspace = { branch_prefix = "orchard/" } }
  stub(require("forge.integrations.text_generation"), "load_config", function(callback)
    callback({ data_root = directory })
  end)
  local revision = 3
  local models = { { id = "atlas", label = "Atlas Survey", reasoning = { "low", "high" }, default_reasoning = "low" } }
  local catalog_requests = {}
  mock:respond(rpc.host_trace_status, { level = "none" })
  mock:respond(rpc.provider_model_pin_list, {})
  mock:handle(rpc.settings_get, function(request)
    if request.spec.params.provider_features_only then
      eq(request.spec.params.workspace, vim.fn.getcwd())
      local provider = (layers.global.provider_settings or {}).fixture_alpha
      local codex = (layers.global.provider_settings or {}).codex
      request:reply({ revision = revision, provider_features = {
        {
          provider = "fixture_alpha", section = "Orchard", running = false, default = false,
          saved = provider and provider.features.harvest or false,
          feature = { id = "harvest", label = "Harvest", editable = true, description = "Collect fruit." },
        },
        {
          provider = "codex", section = "Codex", running = "Auto", default = "Auto",
          saved = codex and codex.model_context_window or "Auto",
          feature = { id = "model_context_window", label = "Context window", editable = true, description = "Set the token count." },
        },
      } })
      return
    end
    if request.spec.params.include_models and hold_catalogs then
      eq(request.spec.params.workspace, vim.fn.getcwd())
      catalog_requests[#catalog_requests + 1] = request
      return
    end
    local user = vim.tbl_extend("force", layers.global, layers.user)
    local resolved = { global = layers.global, user = user, workspace = vim.tbl_extend("force", user, layers.workspace) }
    request:reply({ revision = revision, layers = layers, resolved = resolved, selected_provider = "fixture_alpha",
      provider_features = {}, model_catalog = { capability = { model_selection = true }, models = models } })
  end)
  mock:handle(rpc.settings_update, function(request)
    local params = request.spec.params
    eq(params.expected_revision, revision)
    layers[params.scope] = vim.deepcopy(params.desired)
    revision = revision + 1
    request:reply({ revision = revision })
  end)
  mock:handle(rpc.utility_settings, function(request)
    local params = request.spec.params
    local provider = utility_provider or "fixture_alpha"
    local settings = params.settings or {
      provider = provider,
      models = { [provider] = { model = "atlas", thinking = "low" } },
    }
    request:reply({ revision = revision, settings = settings })
  end)
  local win = vim.api.nvim_get_current_win()
  vim.cmd.lcd(vim.fn.fnameescape(directory))
  MiniTest.finally(function() pcall(vim.cmd.lcd, vim.fn.fnameescape(original)) end)
  require("forge.views.harness.global_settings").open({ window_list = { win }, control_win = win })
  local function press(key)
    keymap.invoke(key, { buffer = picker._state_for_test().buf })
  end
  return picker, layers, press, catalog_requests
end

T["provider feature edits show the pending host restart until the saved choice is restored"] = function()
  local picker, layers, press = open_scoped_settings()
  for _ = 1, 4 do press("<Down>") end
  press("<CR>")
  local instance = picker._state_for_test()
  press("<CR>")
  eq(layers.global.provider_settings.fixture_alpha.features.harvest, true)
  local text = buffer.text(instance.buf)
  assert(text:find("restart pending", 1, true), text)
  assert(text:find("Saved on · Running off", 1, true), text)
  press("J")
  eq(layers.global.provider_settings, nil)
  eq(buffer.find_row(instance.buf, "restart pending"), nil)
end

T["provider context window saves an explicit limit and can restore its default"] = function()
  local picker, layers, press = open_scoped_settings()
  for _ = 1, 4 do press("<Down>") end
  press("<CR>")
  press("<Down>")
  press("<CR>")
  local instance = picker._state_for_test()
  local editor = assert(instance.field_editor)
  eq(buffer.line(editor.buffer, 1), "Auto")
  buffer.set(editor.buffer, { "42000" })
  keymap.invoke("<CR>", { buffer = editor.buffer })
  eq(layers.global.provider_settings.codex.model_context_window, 42000)
  assert(buffer.text(instance.buf):find("Saved 42000 · Running Auto", 1, true))
  press("J")
  eq(layers.global.provider_settings, nil)
  eq(buffer.find_row(instance.buf, "restart pending"), nil)
end

T["settings wait for one catalog shared by all model sections"] = function()
  local picker, _, _, requests = open_scoped_settings(true)
  eq(picker.is_open(), false)
  eq(#requests, 1)
  eq(requests[1].spec.params.provider, "fixture_alpha")
  requests[1]:reply({ model_catalog = {
    capability = { model_selection = true, effort_selection = true },
    models = { { id = "atlas", label = "Atlas Survey", reasoning = { "low" }, default_reasoning = "low" } },
  } })
  local instance = picker._state_for_test()
  eq(instance.state.page_index, 1)
  assert(buffer.find_row(instance.buf, "Atlas Survey"))
  assert(buffer.find_row(instance.buf, "Thinking"))
end

T["a catalog failure leaves settings usable after the other provider replies"] = function()
  local previous_notify = vim.notify
  local errors = {}
  vim.notify = function(message) errors[#errors + 1] = message end
  MiniTest.finally(function() vim.notify = previous_notify end)
  local picker, _, _, requests = open_scoped_settings(true, "fixture_beta")
  eq(vim.tbl_map(function(request) return request.spec.params.provider end, requests),
    { "fixture_alpha", "fixture_beta" })
  requests[2]:fail("Catalog unavailable")
  eq(picker.is_open(), false)
  requests[1]:reply({ model_catalog = {
    capability = { model_selection = true },
    models = { { id = "atlas", label = "Atlas Survey" } },
  } })
  eq(picker.is_open("harness-config"), true)
  assert(buffer.find_row(picker._state_for_test().buf, "Atlas Survey"))
  wait_until(function() return #errors > 0 end, "Catalog failure was not reported")
end

T["escape clears the setting highlight before closing settings"] = function()
  local picker, _, press = open_scoped_settings()
  local instance = picker._state_for_test()
  local function highlights()
    local selected = {}
    for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(instance.buf, -1, 0, -1, { details = true })) do
      if mark[4].hl_group == "ForgePickerSelected" then
        local line = buffer.line(instance.buf, mark[2] + 1)
        selected[#selected + 1] = vim.trim(line:sub(mark[3] + 1, mark[4].end_col))
      end
    end
    return selected
  end
  local categories = highlights()
  eq(#categories, 1)
  assert(categories[1]:find("Models", 1, true))
  press("<CR>")
  eq(#highlights(), 2)
  press("<Esc>")
  eq(highlights(), categories)
  press("<Esc>")
  eq(picker.is_open(), false)
end

T["horizontal arrows do not edit directory actions"] = function()
  local _, layers, press = open_scoped_settings()
  press("<Down>")
  press("<Down>")
  press("<Right>")
  eq(layers.global.access, nil)
  press("<CR>")
  press("<Down>")
  press("<Right>")
  press("<Left>")
  eq(layers.global.access, nil)
end

T["settings navigation keeps categories, rows and fields separate"] = function()
  local picker, _, press = open_scoped_settings()
  local instance = picker._state_for_test()
  local state = require("forge.views.picker.state")
  local function focus()
    local page = state.page(instance.state, instance.spec)
    local field = state.selected_field(instance.state, instance.spec)
    return { page.category_title, field and field.id }
  end
  eq(focus(), { "Models" })
  press("<Down>")
  eq(focus(), { "Workflow" })
  press("<Down>")
  press("<CR>")
  eq(focus(), { "Permissions", "readable-directories" })
  press("<Down>")
  eq(focus(), { "Permissions", "writable-directories" })
  press("<Up>")
  eq(focus(), { "Permissions", "readable-directories" })
  press("<Esc>")
  eq(focus(), { "Permissions" })
  press("<Up>")
  eq(focus(), { "Workflow" })
end

T["settings footer keeps scope switching visible and explains how to enter a category"] = function()
  local picker, _, press = open_scoped_settings()
  local instance = picker._state_for_test()
  local function footer() return vim.api.nvim_win_get_config(instance.win).footer[1][1] end
  assert(footer():find("<CR> enter", 1, true), footer())
  assert(footer():find("<Tab> scope", 1, true), footer())
  eq(keymap.find("<C-Up>", { buffer = instance.buf }), nil)
  eq(keymap.find("<C-Down>", { buffer = instance.buf }), nil)
  press("<CR>")
  assert(footer():find("<Tab> scope", 1, true), footer())
  assert(footer():find("<Space> toggle", 1, true), footer())
  assert(footer():find("J unset", 1, true), footer())
  press("<Down>")
  eq(footer():find("<Space> toggle", 1, true), nil)
  press("<Esc>")
  assert(footer():find("<Tab> scope", 1, true), footer())
end

T["settings tabs select scopes while categories stay beside the settings"] = function()
  local picker, _, press = open_scoped_settings()
  local instance = picker._state_for_test()
  eq(vim.tbl_map(function(page) return page.title end, instance.spec.page_list), { "Global", "User", "Workspace" })
  eq(instance.state.page_index, 1)
  assert(buffer.find_row(instance.buf, "Utility model"))
  eq(buffer.find_row(instance.buf, "(default)"), nil)
  eq(buffer.find_row(instance.buf, "Main model"), nil)
  press("<Up>")
  press("<CR>")
  local text = buffer.text(instance.buf)
  assert(text:find("Worktree", 1, true) and text:find("team/ (overridden)", 1, true), text)
  assert(text:match("Workspace%s+orchard/"), text)
  press("<Tab>")
  wait_until(function() return buffer.find_row(instance.buf, "team/ (overridden)") end, "User scope did not inherit Global")
end

T["unsetting a workspace value restores inheritance without changing global settings"] = function()
  local picker, layers, press, requests = open_scoped_settings(true)
  local catalog = { model_catalog = { capability = {}, models = { { id = "atlas" } } } }
  requests[1]:reply(catalog)
  press("<Up>")
  press("<CR>")
  press("<S-Tab>")
  local instance = picker._state_for_test()
  wait_until(function() return requests[2] end, "Workspace catalog request did not start")
  assert(buffer.find_row(instance.buf, "team/ (overridden)"))
  press("J")
  eq(layers.workspace.branch_prefix, "orchard/")
  requests[2]:reply(catalog)
  local field = require("forge.views.picker.state").selected_field(instance.state, instance.spec)
  eq(field.value, "orchard/")
  press("J")
  eq(layers.workspace.branch_prefix, nil)
  eq(layers.global.branch_prefix, "team/")
  requests[3]:reply(catalog)
  assert(buffer.find_row(instance.buf, "team/ (global)"))
end

T["a toggle without a saved value keeps its own display and first choice"] = function()
  local settings = require("forge.views.harness.settings")
  local open_scoped = settings.open_scoped
  local changes = {}
  stub(settings, "open_scoped", function(state, host, resume_state, defaults)
    for _, key in ipairs({ "session_tools", "status_thoughts", "show_token_usage", "auto_scroll_timeline" }) do
      state.session[key] = nil
    end
    defaults.configure = function(change, completed)
      changes[#changes + 1] = change
      completed(true)
    end
    open_scoped(state, host, resume_state, defaults)
  end)
  local picker, _, press = open_scoped_settings()
  local picker_state = require("forge.views.picker.state")
  local function toggle(id)
    local instance = picker._state_for_test()
    local page = picker_state.page(instance.state, instance.spec)
    for index, option in ipairs(page.option_list) do
      if option.id == id then
        instance.state.selected_index_by_page[page.id] = index
        picker.update(instance.spec)
        press("<CR>")
        return option.fields[1].value
      end
    end
    error("missing setting " .. id)
  end
  for _ = 1, 3 do press("<Down>") end
  press("<CR>")
  eq(toggle("session-tools"), false)
  press("<Esc>")
  for _ = 1, 2 do press("<Down>") end
  press("<CR>")
  eq(toggle("status-thoughts"), false)
  eq(toggle("token-usage"), true)
  eq(toggle("auto-scroll-timeline"), true)
  eq(changes, { { session_tools = false }, { status_thoughts = true }, { show_token_usage = true },
    { auto_scroll_timeline = false } })
end

T["utility model settings request the current scope"] = function()
  local picker, _, press = open_scoped_settings()
  press("<CR>")
  local picker_state = require("forge.views.picker.state")
  local instance = picker._state_for_test()
  local page = picker_state.page(instance.state, instance.spec)
  for index, option in ipairs(page.option_list) do
    if option.id == "utility-model" then instance.state.selected_index_by_page[page.id] = index end
  end
  picker.update(instance.spec)
  press("<CR>")
  press("<CR>")
  instance = picker._state_for_test()
  eq(picker_state.selected_field(instance.state, instance.spec).id, "utility-model")
end

T["popup_parity"] = function()
  local fixture = dofile("nvim/plugins/forge/tests/support/status_fixture.lua")
  local status = require("forge.views.status")
  local renderer = require("forge.views.status.render")
  local dialogs = require("forge.views.status.dialogs")
  local confirm = require("forge.infra.confirm")
  local input_count, last_input = 0, nil
  vim.ui.select = function() error("Legacy Forge interactions must not open a Snacks picker") end
  vim.ui.input = function() error("Legacy Forge dialogs must not open a Snacks input") end
  vim.notify = function() end
  local host = mock_client.new()
  host:handle("repository.status.document", function(request)
    local params = request.spec.params
    if params.operation == "stash_list" then request:reply({}) return end
    if params.operation == "open" then
      local snapshot = fixture.snapshot(params.document)
      snapshot.file[2] = fixture.file("second.txt", 2)
      snapshot.section[1].file = { 1, 2 }
      request:reply(snapshot)
    elseif params.operation == "input" then
      input_count, last_input = input_count + 1, params
      request:fail("fixture captured mutation")
    elseif params.operation == "close" then request:reply({ closed = true })
    elseif params.operation == "close_view" then request:reply({})
    else error("Unexpected request " .. params.operation) end
  end)
  local state = status.open({ workspace = vim.fn.getcwd() })
  wait_until(function() return state.ready end, "Status did not open")
  local origin = vim.api.nvim_get_current_win()
  for _, cancel in ipairs({ "n", "q", "<Esc>" }) do
    vim.api.nvim_win_set_cursor(origin, { 4, 0 })
    status.action(state, "discard", false)
    assert(vim.bo.filetype == "ForgeConfirm")
    assert(vim.deep_equal(buffer.lines(0), {
      "Discard ALL changes to file?", "  source.txt",
    }))
    local geometry = vim.api.nvim_win_get_config(0)
    assert(geometry.relative == "editor" and geometry.height == 2)
    eq(vim.trim(geometry.footer[1][1]), "y yes  n cancel")
    keymap.feed(cancel)
    assert(vim.api.nvim_get_current_win() == origin and input_count == 0, "cancel changed Git state or lost the Status window")
  end
  vim.api.nvim_win_set_cursor(origin, { 4, 0 })
  vim.cmd("normal! V2j")
  status.action(state, "discard", true)
  assert(buffer.line(0, 1) == "Discard changes in 2 file(s)?")
  assert(input_count == 0, "discard ran before confirmation")
  keymap.feed("y")
  wait_until(function() return input_count == 1 and not state.request_active end,
    "confirmed discard did not send exactly one input")
  assert(vim.api.nvim_get_current_win() == origin and vim.fn.mode() == "n")
  assert(last_input.selection.target[1].id == 1 and last_input.selection.target[2].id == 2)
  assert(last_input.input.action == "discard")
  state.replica.file[1].record.untracked = true
  assert(dialogs.discard_message(state.replica, { location = { kind = "file", id = 1 } })[1] == "Delete untracked file?")
  state.replica.file[1].display_path = "../source.txt"
  assert(dialogs.discard_message(state.replica, { location = { kind = "file", id = 1 } })[2] == "  ../source.txt")
  assert(dialogs.discard_message(state.replica, { location = { kind = "body", file = 1 } })[1] == "Discard this hunk?")
  assert(dialogs.discard_message(state.replica, { location = { kind = "section", section = "unstaged" } })[1] == "Discard changes in 2 file(s)?")
  local yes, no = 0, 0
  local dialog = confirm.open({ "Cancel on leaving" }, function() yes = yes + 1 end, function() no = no + 1 end)
  vim.api.nvim_set_current_win(origin)
  assert(no == 1 and yes == 0 and not vim.api.nvim_buf_is_valid(dialog))
  vim.api.nvim_win_set_cursor(origin, { 4, 0 })
  status.action(state, "discard", false)
  local stale_dialog = vim.api.nvim_get_current_buf()
  local stale_confirm = keymap.get("y").callback
  status.close(state)
  stale_confirm()
  assert(input_count == 1, "closed Status accepted a retained confirmation")
  assert(not vim.api.nvim_buf_is_valid(stale_dialog))
  local branch_count, branch_name = 0, nil
  local branch = dialogs.branch_name("feature/", function(value) branch_count, branch_name = branch_count + 1, value end)
  assert(vim.bo[branch].filetype == "ForgeBranchPrompt")
  assert(vim.api.nvim_win_get_config(0).height == 1)
  assert(buffer.line(branch, 1) == "feature/")
  buffer.set(branch, { "feature/parity" })
  keymap.feed("<CR>")
  assert(branch_count == 1 and branch_name == "feature/parity" and vim.api.nvim_get_current_win() == origin)
  dialogs.branch_name("feature/", function(value) assert(value == nil) branch_count = branch_count + 1 end)
  keymap.feed("q")
  assert(branch_count == 2)
  local replica = renderer.open("issues", {})
  vim.api.nvim_buf_set_name(replica.buffer, "Status://issues-test")
  local snapshot = fixture.snapshot("issues", { context = { workspace = "fixture", branch = "main", recent = {}, issues = { 12 } } })
  assert(renderer.apply_snapshot(replica, snapshot).kind == "Applied")
  vim.api.nvim_win_set_buf(origin, replica.buffer)
  local saved, complete
  local editor = require("forge.views.status.issues_editor").attach(replica, function(text, callback) saved, complete = text, callback end)
  local _, issue_row = replica.root:position("status:context:issues")
  vim.api.nvim_win_set_cursor(origin, { issue_row + 1, 8 })
  editor.sync()
  assert(vim.bo[replica.buffer].modifiable)
  vim.api.nvim_buf_set_lines(replica.buffer, issue_row, issue_row + 1, false, { "Issues: #12 #34" })
  assert(replica.changedtick == vim.api.nvim_buf_get_changedtick(replica.buffer) and editor.dirty)
  renderer.present_context(replica, { pr = { state = "none" }, about = { state = "ready", text = "new background message" } })
  assert(replica.status == "Applied" and editor.dirty, "background About invalidated the Issues edit")
  snapshot.revision = 1
  assert(renderer.apply_snapshot(replica, snapshot).kind == "Applied")
  -- Replica blocks keep layout only; the buffer holds their text.
  local _, refreshed_issue_row = replica.root:position("status:context:issues")
  assert(buffer.line(replica.buffer, refreshed_issue_row + 1) == "Issues: #12 #34",
    "refresh overwrote the Issues draft")
  vim.cmd("write")
  assert(saved == "Issues: #12 #34")
  complete(false)
  assert(editor.dirty, "failed save discarded the Issues draft")
  vim.cmd("write")
  complete(true)
  assert(not editor.dirty and not vim.bo[replica.buffer].modified)
  vim.api.nvim_buf_set_lines(replica.buffer, issue_row, issue_row + 1, false, { "Issues: #56" })
  editor.save()
  vim.api.nvim_buf_set_lines(replica.buffer, issue_row, issue_row + 1, false, { "Issues: #78" })
  complete(true)
  assert(editor.dirty and editor.text == "Issues: #78", "the save result discarded a newer Issues edit")
  local before_invalid = buffer.lines(replica.buffer)
  vim.api.nvim_buf_set_lines(replica.buffer, issue_row, issue_row + 1, false, { "Issues: #78", "unwanted extra row" })
  wait_until(function() return not editor.repairing end, "multi-line Issues edit was not repaired")
  assert(vim.deep_equal(buffer.lines(replica.buffer), before_invalid), "multi-line edit corrupted Status layout")
  assert(replica.changedtick == vim.api.nvim_buf_get_changedtick(replica.buffer))
  editor.save()
  complete(true)
  snapshot.context.issues = { 12, 34 }
  snapshot.revision = 2
  assert(renderer.apply_snapshot(replica, snapshot).kind == "Applied")
  vim.api.nvim_win_set_cursor(origin, { 1, 0 })
  editor.sync()
  assert(not vim.bo[replica.buffer].modifiable, "non-Issues status rows became editable")
end

T["prompt_picker_restores_active_draft"] = function()
  local picker = require("forge.views.picker")
  local prompt = require("forge.shared.prompt")
  local attachment = require("forge.shared.prompt.attachment")
  local window = vim.api.nvim_get_current_win()
  local host = { control_win = window, window_list = { window } }
  MiniTest.finally(function()
    pcall(function()
      while picker.is_open() do picker.close(false) end
    end)
  end)
  local submitted
  for _, kind in ipairs({ "answer", "assignment", "message" }) do
    local current = true
    local target = kind == "assignment" and { kind = "profile", provider = "mock", workspace = vim.fn.getcwd() }
      or { kind = "turn", workspace = vim.fn.getcwd() }
    target.is_current = function() return current end
    picker.open({
      owner = kind, host = host, initial_page = 2, initial_input_kind = "other",
      page_list = {
        { id = "first", option_list = { { id = "first", label = "First" } } },
        { id = "draft", allow_input = true, prompt_target = target, selected_index = 2,
          option_list = { { id = "first", label = "First" }, { id = "write", label = "Write", input_kind = "other" } } },
      },
      on_confirm = function(result) submitted = result.draft return false end,
    })
    local parent = picker._state_for_test()
    local editor = prompt.get(parent.input_buf)
    vim.cmd("stopinsert")
    vim.api.nvim_buf_set_lines(editor.buffer, 0, -1, false, { "Authored " .. kind })
    local path = vim.fs.joinpath(vim.fn.getcwd(), "reference.png")
    attachment.insert(editor.buffer, { path }, { { offset = 2 } })
    vim.api.nvim_win_set_cursor(parent.input_win, { 1, 3 })
    local draft = attachment.capture(editor.buffer)
    eq(draft.text, "Au[Image #1]thored " .. kind)
    eq(draft.attachments, { path })
    local function open_choices()
      prompt.open_picker(editor, function()
        picker.open({ owner = "choices", host = host, page_list = {
          { id = "choice", option_list = { { id = "model", label = "Model" } } },
        } })
      end)
      eq(picker.is_open("choices"), true)
    end
    local function check_restored()
      eq(picker._state_for_test() == parent, true)
      eq(picker.capture_state().page_id, "draft")
      eq(picker.capture_state().selected_option_id_by_page.draft, "write")
      eq(vim.api.nvim_get_current_win(), parent.input_win)
      eq(vim.api.nvim_win_get_cursor(parent.input_win), { 1, 3 })
      eq(vim.fn.mode(1), "n")
      eq(attachment.capture(editor.buffer), draft)
    end
    open_choices()
    picker.close(true, "user")
    check_restored()
    open_choices()
    keymap.invoke("<CR>", { buffer = picker._state_for_test().buf })
    check_restored()
    local submit_key = require("forge.shared.keymap_setup").view_keys_for("picker", "submit_input")[1]
    keymap.invoke(submit_key, { buffer = editor.buffer })
    wait_until(function() return submitted ~= nil end, "the restored picker did not publish its draft")
    eq(submitted, draft)
    submitted = nil
    open_choices()
    current = false
    picker.close(true, "user")
    eq(picker.is_open(), false)
    eq(vim.api.nvim_buf_is_valid(editor.buffer), false)
  end
end

local function open_session_list(status)
  vim.o.columns, vim.o.lines = 120, 46
  local picker = setup_picker()
  local session_picker = require("forge.views.harness.session_picker")
  local session = require("forge.session")
  local rpc = require("forge.rpc")
  local clock = { seconds = 1000, frame = 0, ticks = {} }
  stub(vim.uv, "now", function() return clock.frame end)
  stub(vim.uv, "gettimeofday", function() return clock.seconds, 500000 end)
  stub(require("forge.integrations.datetime"), "now", function() return clock.seconds end)
  stub(require("forge.infra.render_loop"), "every", function(_, draw)
    clock.ticks[draw] = true
    return function() clock.ticks[draw] = nil end
  end)
  function clock:tick(frame)
    self.frame = frame
    for _, draw in ipairs(vim.tbl_keys(self.ticks)) do
      if self.ticks[draw] then draw(frame) end
    end
  end
  local current = { id = "current", name = "Current", active = true, pinned = true, last_activity_at_ms = 880000 }
  local other = { id = "other", name = "Other", active = true, last_activity_at_ms = 820000 }
  session.harness.session = current
  session.register_harness(current.id, session.harness)
  local background = session.new_harness_state()
  session.register_harness(other.id, background)
  background.status = status
  local mock = mock_client.new()
  mock:respond(rpc.session.list, { current, other })
  mock:defer(rpc.session.preview)
  local window = vim.api.nvim_get_current_win()
  session_picker.open({ transcript_win = window, window_list = { window }, control_win = window })
  MiniTest.finally(function() pcall(session_picker.close) end)
  local list = assert(picker._state_for_test()).buf
  local function shows(pattern)
    return buffer.find_row(list, pattern, { pattern = true }) ~= nil
  end
  return { clock = clock, list = list, background = background, other = other, mock = mock, shows = shows }
end

local function progress_marker(list)
  local namespace = vim.api.nvim_get_namespaces().ForgePicker
  local marks = vim.api.nvim_buf_get_extmarks(list, namespace, 0, -1, { details = true })
  for _, mark in ipairs(marks) do
    eq(mark[4].virt_text, nil)
    local group = mark[4].hl_group
    if group and group:match("^ForgeHarnessProgress") then
      local row = mark[2] + 1
      return { row, buffer.line(list, row):sub(mark[3] + 1, mark[4].end_col), group }
    end
  end
end

T["session_activity_follows_the_working_clock_without_reloading_the_preview"] = function()
  local view = open_session_list({ kind = "working", duration_ms = 1800, started_at_ms = 990100 })
  eq(view.shows("^  Activity"), true)
  eq(buffer.find_row(view.list, "Current"), buffer.find_row(view.list, "Activity") + 1)
  eq(view.shows("^  Inactive$"), false)
  eq(view.shows("^ 2 minutes ago +Current"), true)
  eq(view.shows("^  12s working +◉  Other"), true)
  keymap.invoke("<Down>", { buffer = view.list })
  local selected = vim.api.nvim_win_get_cursor(0)
  local highlights = require("forge.infra.highlights")
  local revision = vim.api.nvim_buf_get_changedtick(view.list)
  eq(progress_marker(view.list), { selected[1], "◉", highlights.progress_marker(0) })
  view.clock:tick(800)
  eq(progress_marker(view.list), { selected[1], "◉", highlights.progress_marker(800) })
  eq(vim.api.nvim_buf_get_changedtick(view.list), revision)
  view.clock.seconds = view.clock.seconds + 1
  view.clock:tick(1000)
  eq(view.shows("13s working +◉  Other"), true)
  eq(progress_marker(view.list), { selected[1], "◉", highlights.progress_marker(1000) })
  eq(vim.api.nvim_win_get_cursor(0), selected)
  eq(#view.mock.requests, 2)
  require("forge.views.harness.session_picker").close()
  eq(next(view.clock.ticks), nil)
end

local function publish_activity(view)
  view.mock:publish("activity_changed", { activity = view.background.status }, view.other.id)
  local processed = false
  vim.schedule(function() processed = true end)
  wait_until(function() return processed end, "The session picker did not process the activity change")
end

T["session_activity_starts_with_the_turn_and_returns_to_the_last_closure"] = function()
  local view = open_session_list({ kind = "working", handing_off = true })
  eq(view.shows("3 minutes ago +Other"), true)
  eq(next(view.clock.ticks), nil)
  keymap.invoke("<Tab>", { buffer = view.list })
  view.background.status = { kind = "working", duration_ms = 7800, started_at_ms = vim.NIL }
  publish_activity(view)
  eq(view.shows("7s working +◉  Other"), true)
  view.background.status = { kind = "finalizing" }
  publish_activity(view)
  eq(progress_marker(view.list), nil)
  eq(next(view.clock.ticks), nil)
  view.background.status = { kind = "idle" }
  view.other.last_activity_at_ms = view.clock.seconds * 1000
  publish_activity(view)
  eq(view.shows("just now +Other"), true)
end

T["session_activity_refreshes_on_return_without_focusing_a_background_picker"] = function()
  local view = open_session_list({ kind = "idle" })
  local tab = vim.api.nvim_get_current_tabpage()
  vim.cmd.tabnew()
  local window = vim.api.nvim_get_current_win()
  view.background.status = { kind = "working", duration_ms = 0, started_at_ms = 1000500 }
  publish_activity(view)
  eq(vim.api.nvim_get_current_win(), window)
  vim.api.nvim_set_current_tabpage(tab)
  eq(view.shows("0s working +◉  Other"), true)
  view.background.host_error = "Session stopped"
  view.clock:tick(100)
  eq(view.shows("3 minutes ago +Other"), true)
  eq(next(view.clock.ticks), nil)
end

T["late_session_preview_keeps_the_highlighted_transcript"] = function()
  vim.o.columns, vim.o.lines = 110, 38
  local picker = setup_picker()
  local session_picker = require("forge.views.harness.session_picker")
  local rpc = require("forge.rpc")
  local transcript_win = vim.api.nvim_get_current_win()
  local workspace = vim.fn.getcwd()
  local current = { id = "current", name = "Current session", workspace = workspace, active = true }
  require("forge.session").harness.session = current
  local preview_by_session = {}
  local mock = mock_client.new()
  mock:respond(rpc.session.list, {
    current,
    { id = "first", name = "First saved session", workspace = workspace },
    { id = "second", name = "Second saved session", workspace = workspace },
  })
  mock:handle(rpc.session.preview, function(request)
    preview_by_session[request.spec.params.session_id] = request
  end)
  session_picker.open({ transcript_win = transcript_win, window_list = { transcript_win }, control_win = transcript_win })
  MiniTest.finally(function() pcall(session_picker.close) end)

  local function deliver(session_id, text)
    local request = assert(preview_by_session[session_id], "session selection did not request its preview")
    request:reply({
      document = "session-preview", revision = 0,
      block = { { id = session_id, text = { text }, metadata = { decoration = {}, target = {}, editable_region = {} } } },
    })
  end
  local function visible(needle)
    return vim.iter(vim.api.nvim_tabpage_list_wins(0)):any(function(window)
      local config = vim.api.nvim_win_get_config(window)
      return config.relative ~= "" and not config.focusable and buffer.find_row(vim.api.nvim_win_get_buf(window), needle) ~= nil
    end)
  end

  local picker_buffer = picker._state_for_test().buf
  local header = buffer.find_row(picker_buffer, "Activity")
  eq(buffer.find_row(picker_buffer, "Current session"), header + 1)
  eq(buffer.line(picker_buffer, header + 2), "")
  eq(buffer.line(picker_buffer, header + 3), "  Inactive")
  eq(buffer.find_row(picker_buffer, "First saved session"), header + 4)
  keymap.invoke("<Down>", { buffer = picker_buffer })
  keymap.invoke("<Down>", { buffer = picker_buffer })
  deliver("second", "Latest highlighted transcript")
  wait_until(function() return visible("Latest highlighted transcript") end, "selected transcript did not render")
  deliver("first", "Earlier highlighted transcript")
  isolation.drain_scheduled_work()
  eq(visible("Latest highlighted transcript"), true)
  eq(visible("Earlier highlighted transcript"), false)
end

T["toggling_an_mcp_server_uses_the_selected_scope"] = function()
  vim.o.columns, vim.o.lines = 110, 38
  local picker = setup_picker()
  local provider_picker = require("forge.views.harness.provider_picker")
  local rpc = require("forge.rpc")
  require("forge.session").harness.session = { id = "mcp-session", provider = "mock", workspace = vim.fn.getcwd() }
  local window = vim.api.nvim_get_current_win()
  local mock = mock_client.new()
  mock:defer(rpc.active.provider_mcp_list)
  mock:defer(rpc.settings_mcp_set_enabled)
  provider_picker.open_mcp({ host = { window_list = { window }, control_win = window } })
  local global = { name = "fixture", scope = "global", resource_id = "import:global", enabled = false, status = "disabled" }
  local workspace = { name = "fixture", scope = "workspace", resource_id = "import:workspace", enabled = false, status = "disabled" }
  mock:take(rpc.active.provider_mcp_list):reply({ global, workspace })

  local picker_buffer = picker._state_for_test().buf
  keymap.invoke("<Down>", { buffer = picker_buffer })
  keymap.invoke("<Space>", { buffer = picker_buffer })
  local toggle = mock:take(rpc.settings_mcp_set_enabled)
  eq(toggle.spec.params, { name = "fixture", scope = "workspace", resource_id = "import:workspace", enabled = true })
  eq(buffer.find_row(picker_buffer, "○ fixture.*Workspace", { pattern = true }) ~= nil, true)
  toggle:reply({ name = "fixture", enabled = true })
  eq(buffer.find_row(picker_buffer, "○ fixture.*Workspace", { pattern = true }) ~= nil, true)
  mock:take(rpc.active.provider_mcp_list):reply({
    global, vim.tbl_extend("force", workspace, { enabled = true, status = "connected" }),
  })
  eq(buffer.find_row(picker_buffer, "○ fixture.*Global", { pattern = true }) ~= nil, true)
  eq(buffer.find_row(picker_buffer, "● fixture.*Workspace", { pattern = true }) ~= nil, true)
  eq(buffer.find_row(picker_buffer, "Status"), nil)
  eq(#picker._state_for_test().spec.action_list, 1)
end

T["mcp_rows_show_only_enablement_and_errors"] = function()
  vim.o.columns, vim.o.lines = 120, 38
  local picker = setup_picker()
  local rpc = require("forge.rpc")
  local window = vim.api.nvim_get_current_win()
  local mock = mock_client.new()
  mock:respond(rpc.active.provider_mcp_list, {
    { name = "cider", enabled = true, status = "loading" },
    { name = "pears", enabled = true, status = "unavailable", status_detail = "No observations" },
    { name = "apples", enabled = true, status = "failed", status_detail = "Connection refused" },
    { name = "figs", enabled = true, status = "needs_authentication" },
  })
  require("forge.views.harness.provider_picker").open_mcp({ host = { window_list = { window }, control_win = window } })
  local view = picker._state_for_test()
  for _, name in ipairs({ "cider", "pears", "apples", "figs" }) do
    eq(buffer.find_row(view.buf, "● " .. name) ~= nil, true)
  end
  for _, label in ipairs({ "starting", "unavailable", "No observations" }) do
    eq(buffer.find_row(view.buf, label), nil)
  end
  for _, label in ipairs({ "Status", "Connection refused", "authentication required" }) do
    eq(buffer.find_row(view.buf, label) ~= nil, true)
  end
end

T["resource pickers distinguish unavailable discovery from empty reports"] = function()
  vim.o.columns, vim.o.lines = 120, 38
  local picker = setup_picker()
  local catalog = require("forge.views.harness.provider_picker")
  local rpc = require("forge.rpc")
  local window = vim.api.nvim_get_current_win()
  local mock = mock_client.new()
  local function check(open, method, empty_text)
    mock:defer(method)
    for _, case in ipairs({ { vim.NIL, "discovery is unavailable" }, { {}, empty_text } }) do
      open({
        host = { window_list = { window }, control_win = window }, session_id = "demo",
        is_current = function() return true end,
      })
      mock:take(method):reply(case[1])
      local view = picker._state_for_test()
      eq(buffer.find_row(view.buf, case[2]) ~= nil, true)
      eq(#(view.spec.action_list or {}), 0)
      picker.close(false)
    end
  end
  check(catalog.open_instructions, rpc.active.provider_instructions_list, "no instruction sources")
  check(catalog.open_skills, rpc.active.provider_skill_list, "no user-invocable skills")
  check(catalog.open_mcp, rpc.active.provider_mcp_list, "no MCP servers")
end

T["mcp defaults list only reported servers and toggle the reported selection"] = function()
  local picker = setup_picker()
  local rpc = require("forge.rpc")
  local window = vim.api.nvim_get_current_win()
  local mock = mock_client.new()
  mock:defer(rpc.settings_get)
  mock:defer(rpc.settings_mcp_set_enabled)
  require("forge.views.harness.provider_picker").open_mcp({
    host = { window_list = { window }, control_win = window },
    state = { session = { provider = "mock" } }, workspace = vim.fn.getcwd(), future_defaults = true,
  })
  local request = mock:take(rpc.settings_get)
  eq(request.spec.params.include_mcp, true)
  request:reply({
    mcp_catalog = { { resource_id = "orchard", name = "fruit", scope = "global", enabled = false } },
    catalog = { mcp = { { id = "barn", name = "grain", scope = "global", enabled = true } } },
    desired = { mcp = { orchard = true, barn = true } },
  })
  local view = picker._state_for_test()
  eq(buffer.find_row(view.buf, "grain"), nil)
  eq(buffer.find_row(view.buf, "○ fruit") ~= nil, true)
  eq(#view.spec.action_list, 1)
  keymap.invoke("<Space>", { buffer = view.buf })
  eq(mock:take(rpc.settings_mcp_set_enabled).spec.params, {
    provider = "mock", workspace = vim.fn.getcwd(), resource_id = "orchard", name = "fruit", scope = "global", enabled = true,
  })
end

local function github_picker()
  stub(require("github.repo_cache"), "hostname", function() return "github.com" end)
  vim.o.columns, vim.o.lines = 150, 46
  local directory = temp.directory("github-picker")
  local original = vim.fn.stdpath
  stub(vim.fn, "stdpath", function(kind)
    if kind == "state" or kind == "data" then return directory end
    return original(kind)
  end)
  stub(require("github.repo_cache"), "active_repo", function() return "sample/project" end)
  local picker = require("forge.views.picker")
  MiniTest.finally(function() pcall(picker.close, false) end)
  local first = { kind = "pr", number = 7, repo = "sample/project", title = "First change",
    author = "alice", url = "https://github.com/sample/project/pull/7", comments_count = 3, state = "OPEN",
    updated_at = "2026-02-02T00:00:00Z" }
  local second = vim.tbl_extend("force", first, { repo = "other/project", title = "Second change",
    url = "https://github.com/other/project/pull/7", updated_at = "2026-02-01T00:00:00Z" })
  local gh = require("github.gh")
  local function list(_, reply, repository)
    reply({ ok = true, items = repository and { first } or { second, first } })
  end
  stub(gh, "search_review_requests_async", list)
  stub(gh, "search_open_prs_async", list)
  stub(gh, "pr_status_async", function() end)
  stub(require("forge.git.process"), "run", function(_, _, done)
    done({ ok = true, stdout = "" })
  end)
  return mock_client.new(), require("forge.rpc").github, first
end

local function issue_projects()
  return {
    { id = "board", title = "Roadmap", item_id = "card", fields = {
      { id = "priority", name = "Priority", kind = "single_select", value = "normal",
        options = { { id = "normal", name = "Normal" }, { id = "urgent", name = "Urgent" } } },
    } },
    { id = "plan", title = "Planning", fields = {
      { id = "points", name = "Points", kind = "number" },
    } },
  }
end

local function preview_buffer(text, filetype)
  for _, window in ipairs(vim.api.nvim_tabpage_list_wins(0)) do
    local candidate = vim.api.nvim_win_get_buf(window)
    if not vim.api.nvim_win_get_config(window).focusable and (not filetype or vim.bo[candidate].filetype == filetype)
      and buffer.find_row(candidate, text) then
      return candidate
    end
  end
end

T["GitHub review picker shows a read-only PR Overview and restores the origin"] = function()
  local host, github = github_picker()
  local origin = vim.api.nvim_get_current_buf()
  local host_reply = mock_client.recording("review-semantic.json").initial
  host:respond(github.issue_list, { issues = { { number = 4, title = "Linked issue" } } })
  host_reply.snapshot.block[14].text[1] = "See issue #4"
  host:respond(github.review_document_open, { document = host_reply.snapshot.document, field = host_reply.field })
  host:respond(github.review_document_header_load, {})
  host:defer(github.review_document_load)
  host:defer(github.review_document_render)
  host:defer(github.review_document_close)
  host:respond(require("forge.rpc").review_thread_list, {})
  host:defer(github.issue_document)
  host:defer(require("forge.rpc").markdown_source_style)
  require("github.pickers").reviews()
  local list = vim.api.nvim_get_current_buf()
  local header = { document = host_reply.snapshot.document, revision = 0, block = vim.list_slice(host_reply.snapshot.block, 1, 14) }
  host:take(github.review_document_render):reply({ snapshot = header, comment = {}, inline_anchor = {} })
  local sections = host:take(github.review_document_load)
  local preview = assert(preview_buffer("Initial title"))
  eq(host:take(require("forge.rpc").markdown_source_style).spec.params.source, "See issue #4")
  local projects = host:take(github.issue_document)
  eq(projects.spec.params.operation, "projects")
  projects:reply({ content_id = "pr-7", projects = issue_projects() })
  sections:reply({})
  host:take(github.review_document_render):reply(host_reply)
  wait_until(function() return buffer.find_row(preview, "Changes (1)") end, "PR sections did not appear")
  isolation.drain_scheduled_work()
  local metadata = assert(preview_buffer("Assignees", "ForgeGithubSidebarPreview"))
  assert(metadata ~= preview)
  eq(buffer.line(metadata, 1), "Head")
  eq(buffer.find_row(metadata, "Repo"), nil)
  eq(buffer.find_row(metadata, "Author"), nil)
  eq(buffer.line(metadata, assert(buffer.find_row(metadata, "Projects")) + 1), "Roadmap")
  eq(buffer.line(metadata, assert(buffer.find_row(metadata, "Priority")) + 1), "Normal")
  eq(vim.bo[metadata].modifiable, false)
  local description = assert(buffer.find_row(preview, "Description:"))
  eq(buffer.line(preview, description + 1), "See issue #4")
  local references = assert(vim.api.nvim_get_namespaces().ForgeReviewReferences, "missing PR reference annotations")
  local titles
  wait_until(function()
    titles = vim.api.nvim_buf_get_extmarks(preview, references, { description, 0 }, { description, -1 }, { details = true })
    return #titles == 1
  end, "issue title did not load beside its reference")
  eq(titles[1][4].virt_text[1][1], " (Linked issue)")
  eq(vim.fn.execute("messages"):find("W10:", 1, true), nil)
  eq(vim.bo[preview].readonly, true)
  eq(vim.bo[preview].modifiable, false)
  eq(vim.api.nvim_get_current_buf(), list)
  eq(buffer.find_row(list, "alice") ~= nil, true)
  host:expect_no_request(github.review_document_close)
  keymap.invoke("q")
  host:take(github.review_document_close):reply({})
  eq(vim.api.nvim_get_current_buf(), origin)
  eq(vim.api.nvim_buf_is_valid(preview), false)
  eq(vim.api.nvim_buf_is_valid(metadata), false)
end

local function pr_handoff(kind)
  local host, github = github_picker()
  local host_reply = mock_client.recording("review-semantic.json").initial
  stub(require("forge.text"), "attach", function() end)
  stub(require("github.repo_users"), "ensure_metadata", function() end)
  stub(require("github.issue_index"), "ensure_repo", function() end)
  stub(require("forge.views.review.open"), "open_pr_number", function() error("Refetched a picker PR") end)
  host:respond(github.actor_get, { login = "viewer" })
  host:respond(github.issue_document, { content_id = "pr-7", projects = {} })
  host:respond(require("forge.rpc").review_thread_list, {})
  host:defer(require("forge.rpc").markdown_source_style)
  host:respond(github.review_document_view_set, vim.NIL)
  host:defer(github.review_document_open)
  host:respond(github.review_document_header_load, {})
  host:defer(github.review_document_render)
  host:defer(github.review_document_load)
  host:respond(github.review_document_close, {})
  require("github.pickers")[kind]()
  host:take(github.review_document_open):reply({ document = host_reply.snapshot.document, field = host_reply.field })
  return host, github, host_reply
end

T["My PRs promotes the displayed Overview buffer synchronously"] = function()
  local host, github, host_reply = pr_handoff("prs")
  host:take(github.review_document_render):reply({ snapshot = { document = host_reply.snapshot.document,
    revision = 0, block = vim.list_slice(host_reply.snapshot.block, 1, 14) }, comment = {}, inline_anchor = {} })
  host:take(github.review_document_load):reply({})
  host:take(github.review_document_render):reply(host_reply)
  wait_until(function() return preview_buffer("Changes (1)") end, "Overview not ready")
  local preview = preview_buffer("Changes (1)")
  keymap.invoke("<CR>")
  eq(vim.api.nvim_get_current_buf(), preview)
  eq(vim.bo.buftype, "acwrite")
  eq(vim.bo.readonly, false)
  assert(vim.fn.maparg("or", "n") ~= "")
  host:expect_no_request(github.review_document_close)
  eq(#vim.tbl_filter(function(r) return r.spec.method == require("forge.rpc").method_name(github.review_document_open) end,
    host.requests), 1)
end

T["Review requests keep the picker visible until the selected header arrives"] = function()
  local host, github, host_reply = pr_handoff("reviews")
  local header = host:take(github.review_document_render)
  local list = vim.api.nvim_get_current_buf()
  keymap.invoke("<CR>")
  eq(vim.api.nvim_get_current_buf(), list)
  header:reply({ snapshot = { document = host_reply.snapshot.document, revision = 0,
    block = vim.list_slice(host_reply.snapshot.block, 1, 14) }, comment = {}, inline_anchor = {} })
  local sections = host:take(github.review_document_load)
  eq(vim.bo.buftype, "acwrite")
  assert(buffer.find_row(0, "Initial title"))
  local editor = vim.api.nvim_get_current_buf()
  sections:reply({})
  host:take(github.review_document_render):reply(host_reply)
  wait_until(function() return buffer.find_row(editor, "Changes (1)") end, "Sections did not reach Overview")
  eq(vim.api.nvim_get_current_buf(), editor)
  host:expect_no_request(github.review_document_close)
end

local function subject_picker(item, preview)
  local picker = require("forge.views.picker")
  local directory = vim.fn.getcwd()
  picker.open({
    owner = "github-subject-fixture", placement = "bottom", width_ratio = 1, size_ratio = 0.35,
    page_list = { { id = "subjects", search = { start_in_normal = true },
      option_list = { { id = "first", label = item.title }, { id = "second", label = "Another notification" } } } },
    action_list = { { command = "select_tab", callback = function()
      require("github.subject").open(item, directory, true)
    end } },
    on_change = preview and function(context) preview.select(item, context.preview_height) end,
    on_dispose = preview and preview.close,
  })
  return picker
end

local function mock_issue_markdown()
  stub(require("forge.render.markdown_preview"), "request", function(id, source, _, receive)
    if source == "See **the follow-up** for details about this change." then
      source = "See the follow-up for details about this change."
    end
    if source == "> See **the follow-up** for details about this change." then
      source = "│ See the follow-up for details about this change."
    end
    if source == "# Heading\n\nParagraph" then
      receive({ generation = 1, block = { id = id, text = { "Heading", "", "Paragraph" }, metadata = {
        decoration = { { capture = "ForgeMarkdownH1Bg", priority = 100,
          range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = 7 } } } },
      } } })
      return
    end
    receive({ generation = 1, block = { id = id, text = vim.split(source, "\n", { plain = true }), metadata = {} } })
  end)
end

T["GitHub Shift Enter preserves the picker and issue preview while opening a tab"] = function()
  local host, github, item = github_picker()
  mock_issue_markdown()
  item.kind, item.url = "issue", "https://github.com/sample/project/issues/7"
  item.metadata = { project_titles = { "Roadmap (Active)" } }
  stub(require("forge.text"), "attach", function() end)
  host:defer(require("forge.rpc").markdown_source_style)
  host:defer(github.issue_document)
  local origin = vim.api.nvim_get_current_win()
  local picker = subject_picker(item, require("github.picker_preview").new(origin, { origin }, vim.fn.getcwd()))
  local snapshot = mock_client.recording("issue-preview.json")
  local preview_request = host:take(github.issue_document)
  snapshot.document = preview_request.spec.params.document
  preview_request:reply(vim.deepcopy(snapshot))
  wait_until(function() return preview_buffer("Original title") end, "issue preview did not render")
  local window, preview = vim.api.nvim_get_current_win(), preview_buffer("Original title")
  for _, call in ipairs(host.requests) do
    assert(call.spec.params.operation ~= "projects", "issue preview fetched project fields")
  end
  isolation.drain_scheduled_work()
  eq(vim.fn.execute("messages"):find("W10:", 1, true), nil)
  local metadata = assert(preview_buffer("Assignees", "ForgeGithubSidebarPreview"))
  assert(metadata ~= preview)
  eq(buffer.line(metadata, 1), "Status")
  eq(buffer.find_row(metadata, "Repo"), nil)
  eq(buffer.find_row(metadata, "Author"), nil)
  eq(buffer.line(metadata, assert(buffer.find_row(metadata, "Labels")) + 1), "bug")
  eq(buffer.line(metadata, assert(buffer.find_row(metadata, "Projects")) + 1), "Roadmap (Active)")
  local navigation = picker.capture_state()
  keymap.invoke("<S-CR>")
  local opening = host:take(github.issue_document)
  eq(opening.spec.params.operation, "open")
  snapshot = mock_client.recording("issue-thread.json")
  snapshot.document = opening.spec.params.document
  host:handle(github.issue_document, function(request)
    if request.spec.params.operation == "projects" then
      request:reply({ content_id = "issue-7", projects = {} })
    end
  end)
  opening:reply({ snapshot = snapshot })
  local view = host:take(github.issue_document)
  eq(view.spec.params.operation, "view")
  view:reply(vim.NIL)
  eq(vim.api.nvim_get_current_win(), window)
  eq(picker.capture_state(), navigation)
  eq(preview_buffer("Original title"), preview)
  local issue = vim.api.nvim_win_get_buf(vim.api.nvim_tabpage_get_win(vim.api.nvim_list_tabpages()[2]))
  eq(vim.bo[issue].buftype, "acwrite")
  eq(buffer.line(issue, 1), "Title:       Original title")
end

T["GitHub delayed PR open leaves the next picker selection focused"] = function()
  local host, github, item = github_picker()
  host:respond(github.issue_document, { content_id = "pr-7", projects = {} })
  stub(require("forge.text"), "attach", function() end)
  stub(require("github.repo_users"), "ensure_metadata", function() end)
  stub(require("github.issue_index"), "ensure_repo", function() end)
  local host_reply = mock_client.recording("review-semantic.json").initial
  host:respond(github.actor_get, { login = "viewer" })
  host:respond(github.review_document_open, { document = host_reply.snapshot.document, field = host_reply.field })
  host:respond(github.review_document_header_load, {})
  host:respond(github.review_document_view_set, vim.NIL)
  host:respond(github.review_document_close, {})
  host:defer(github.review_document_render)
  host:defer(github.review_document_load)
  local picker = subject_picker(item)
  local window = vim.api.nvim_get_current_win()
  keymap.invoke("<S-CR>")
  local rendering = host:take(github.review_document_render)
  keymap.invoke("<Down>")
  local navigation = picker.capture_state()
  eq(navigation.selected_option_id_by_page.subjects, "second")
  rendering:reply({ snapshot = { document = host_reply.snapshot.document, revision = 0,
    block = { host_reply.snapshot.block[1] } } })
  host:take(github.review_document_load)
  eq(vim.api.nvim_get_current_win(), window)
  eq(picker.capture_state(), navigation)
  local pr = vim.api.nvim_win_get_buf(vim.api.nvim_tabpage_get_win(vim.api.nvim_list_tabpages()[2]))
  eq(buffer.line(pr, 1), "Title:       Initial title")
  eq(vim.bo[pr].buftype, "acwrite")
end

local function issue_picker_editor(handle, choices, projects, configure_snapshot, head)
  local host, github, item = github_picker()
  mock_issue_markdown()
  stub(require("github.repo_cache"), "contributors", function() return {} end)
  item.kind = "issue"
  stub(require("forge.text"), "attach", function() end)
  stub(require("github.issue_index"), "search_page", function(_, _, receive)
    receive({ ok = true, items = { item }, revision = 1 })
  end)
  stub(require("github.issue_index"), "ensure_repo", function() end)
  host:defer(require("forge.rpc").markdown_source_style)
  host:handle(github.issue_document, function(request)
    local params = request.spec.params
    if params.operation == "open" or params.operation == "preview" then
      local snapshot = mock_client.recording(params.operation == "open" and "issue-thread.json" or "issue-preview.json")
      snapshot.document = params.document
      if configure_snapshot and params.operation == "open" then configure_snapshot(snapshot) end
      request:reply(params.operation == "open" and { snapshot = snapshot } or snapshot)
    elseif params.operation == "projects" then
      request:reply({ content_id = "issue-7", projects = vim.deepcopy(projects or {}) })
    elseif params.operation == "conversation_head" then
      if head then head(request) else request:reply({ parent_node_id = "issue-7" }) end
    elseif params.operation == "choices" and choices then
      request:reply(assert(choices[params.field]))
    elseif handle and (params.operation == "save" or params.operation == "choices" or params.operation == "snapshot"
        or params.operation == "reply" or params.operation == "refresh" or params.operation == "project_change"
        or params.operation == "upload_image") then
      handle(request)
    elseif params.operation == "close" then
      request:reply({ collected = true })
    else
      request:reply(vim.NIL)
    end
  end)
  require("github.pickers").issues()
  wait_until(function() return buffer.find_row(0, item.title) end, "issue list did not open")
  keymap.invoke("<CR>")
  wait_until(function() return vim.bo.filetype == "ForgeGithubIssue" end, "issue did not open")
  return vim.api.nvim_get_current_buf()
end

local function open_issue_field(label)
  local row = assert(buffer.find_row(0, label))
  vim.api.nvim_win_set_cursor(0, { row, 0 })
  keymap.invoke("<CR>")
  wait_until(function() return vim.bo.filetype == "ForgeInputPicker" end, "missing picker for " .. label)
  vim.cmd("stopinsert")
  return row
end

local function choice_text()
  local lines = {}
  for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(0, -1, 0, -1, { details = true })) do
    for _, line in ipairs(mark[4].virt_lines or {}) do
      local text = {}
      for _, chunk in ipairs(line) do text[#text + 1] = chunk[1] end
      lines[#lines + 1] = table.concat(text)
    end
  end
  return table.concat(lines, "\n")
end

local function has_sync_marker(buf, line)
  local row = line - 1
  for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(buf, -1, { row, 0 }, { row, -1 }, { details = true })) do
    for _, chunk in ipairs(mark[4].virt_text or {}) do
      if vim.trim(chunk[1]) == "*" and chunk[2] == "DiagnosticWarn" then return true end
    end
  end
  return false
end

T["an empty issue milestone opens a one-line search over virtual results"] = function()
  local issue = issue_picker_editor(nil, { milestone = { "v1", "v2" } })
  isolation.drain_scheduled_work()
  vim.cmd("wincmd l")
  eq(vim.bo.filetype, "ForgeGithubSidebar")
  local side = vim.api.nvim_get_current_buf()
  eq(buffer.line(side, 1), "Status")
  eq(buffer.find_row(side, "Repo"), nil)
  eq(buffer.find_row(side, "Author"), nil)
  local labels = assert(buffer.find_row(side, "Labels"))
  local first = vim.fn.screenpos(0, 1, 1)
  eq(first.row, vim.fn.screenpos(vim.fn.bufwinid(issue), 1, 1).row)
  keymap.feed(labels .. "G0")
  keymap.invoke("]e")
  local cursor = vim.api.nvim_win_get_cursor(0)
  eq(cursor[1], labels + 3)
  eq(vim.api.nvim_get_current_line(), "Milestone")
  eq(buffer.line(side, cursor[1] + 1), "None")
  vim.cmd.redraw()
  local column = vim.fn.screenpos(0, cursor[1] + 1, 1).col - 1
  keymap.invoke("<CR>")
  wait_until(function() return vim.bo.filetype == "ForgeInputPicker" end, "missing milestone picker")
  eq(vim.api.nvim_win_get_config(0).col, column)
  local config = vim.api.nvim_win_get_config(0)
  assert(vim.fn.strdisplaywidth(config.footer[1][1]) <= config.width, "picker hints clipped")
  vim.cmd("stopinsert")
  eq(buffer.lines(0), { "" })
  assert(choice_text():find("v1", 1, true))
  keymap.feed("Av2<Esc>")
  vim.api.nvim_exec_autocmds("TextChanged", { buffer = 0 })
  eq(buffer.lines(0), { "v2" })
  eq(choice_text():find("v1", 1, true), nil)
  assert(choice_text():find("v2", 1, true))
  keymap.invoke("<CR>")
  isolation.drain_scheduled_work()
  eq(vim.api.nvim_get_current_buf(), side)
  eq(vim.api.nvim_win_get_cursor(0), cursor)
  eq(buffer.line(side, cursor[1] + 1), "v2")
  eq(has_sync_marker(side, cursor[1]), true)
  eq(vim.bo[issue].modified, true)
end

T["wide issues put project inputs below their names in a right split and save through the issue"] = function()
  vim.o.columns = 132
  local pending
  local issue = issue_picker_editor(function(request) pending = request end, nil, issue_projects())
  local main = vim.api.nvim_get_current_win()
  local side
  wait_until(function()
    for _, win in ipairs(vim.api.nvim_tabpage_list_wins(0)) do
      local buf = vim.api.nvim_win_get_buf(win)
      if vim.bo[buf].filetype == "ForgeGithubSidebar" and buffer.find_row(buf, "Priority") then side = win return true end
    end
  end, "issue metadata split did not open")
  eq(vim.api.nvim_get_current_win(), main)
  eq(vim.api.nvim_win_get_width(side), 24)
  assert(vim.api.nvim_win_get_position(side)[2] > vim.api.nvim_win_get_position(main)[2])
  keymap.feed("gg")
  keymap.invoke("]e")
  eq(vim.api.nvim_get_current_win(), side)
  eq(vim.api.nvim_get_current_line(), "Status")
  local row = assert(buffer.find_row(0, "Priority"))
  eq(buffer.line(0, row + 1), "Normal")
  open_issue_field("Priority")
  keymap.feed("AUrgent<Esc><CR>")
  wait_until(function() return buffer.line(0, row + 1) == "Urgent" end, "new priority did not appear")
  eq(has_sync_marker(0, row), true)
  eq(vim.bo[issue].modified, true)
  wait_until(function() return pending end, "missing project save from sidebar")
  eq(pending.spec.params.change.value, "urgent")
end

T["project text fields retain multiple lines when edited"] = function()
  local projects = issue_projects()
  projects[1].fields[2] = { id = "notes", name = "Notes", kind = "text", value = "One\nTwo" }
  local pending
  local issue = issue_picker_editor(function(request) pending = request end, nil, projects)
  wait_until(function() return buffer.find_row(issue, "One Two") end, "missing project text")
  open_issue_field("Notes:")
  eq(buffer.lines(0), { "One", "Two" })
  keymap.feed("GA!<Esc><C-s>")
  assert(buffer.find_row(issue, "One Two!"))
  wait_until(function() return pending end, "project note was not submitted")
  eq(pending.spec.params.change.value, "One\nTwo!")
end

T["issue project membership saves immediately and supplies the identity for the next input"] = function()
  local requests = {}
  local issue = issue_picker_editor(function(request) requests[#requests + 1] = request end, nil, issue_projects())
  wait_until(function() return buffer.find_row(issue, "Priority") end, "missing assigned project field")
  eq(buffer.find_row(issue, "Points"), nil)
  open_issue_field("Projects:")
  assert(choice_text():match("%[x%].-Roadmap"))
  keymap.feed("APlanning<Esc><CR>")
  eq(vim.bo.filetype, "ForgeInputPicker")
  eq(buffer.find_row(issue, "Points"), nil)
  keymap.invoke("<C-s>")
  eq(vim.bo[issue].modified, true)
  wait_until(function() return requests[1] end, "project membership was not submitted")
  local add = requests[1].spec.params.change
  eq({ add.action, add.project_id, add.content_id }, { "add", "plan", "issue-7" })
  eq(#requests, 1)
  requests[1]:reply({ item_id = "new-card" })
  isolation.drain_scheduled_work()
  open_issue_field("Points")
  keymap.feed("cc13<Esc><CR>")
  wait_until(function() return requests[2] end, "field was not submitted after adding the item")
  local change = requests[2].spec.params.change
  eq({ change.action, change.item_id, change.field_id, change.kind, change.value },
    { "set", "new-card", "points", "number", "13" })
end

T["failed issue project writes retain the selected option and show the error"] = function()
  local errors = notify.capture({ notifications = true })
  local saving
  local issue = issue_picker_editor(function(request) saving = request end, nil, issue_projects())
  wait_until(function() return buffer.find_row(issue, "Normal") end, "missing priority name")
  open_issue_field("Priority")
  keymap.feed("AUrgent<Esc><CR>")
  assert(buffer.find_row(issue, "Urgent"))
  wait_until(function() return saving end, "project option was not submitted")
  local change = saving.spec.params.change
  eq({ change.action, change.item_id, change.field_id, change.value }, { "set", "card", "priority", "urgent" })
  saving:fail("Project write denied")
  wait_until(function() return table.concat(errors:messages(), "\n"):find("Project write denied", 1, true) end,
    "missing project write error")
  eq(vim.bo[issue].modified, true)
  assert(buffer.find_row(issue, "Urgent"))
  assert(buffer.find_row(issue, "See the follow-up"))
end

T["refreshing an issue shows newly assigned project fields alongside the thread"] = function()
  local projects = issue_projects()
  local issue = issue_picker_editor(function(request)
    eq(request.spec.params.operation, "refresh")
    request:reply({ fields = {}, fresh_required = false })
  end, nil, projects)
  wait_until(function() return buffer.find_row(issue, "Priority") end, "missing original project")
  projects[1].item_id, projects[2].item_id = nil, "other-card"
  keymap.invoke("R")
  wait_until(function() return buffer.find_row(issue, "Points") end, "project fields did not refresh")
  eq(buffer.find_row(issue, "Priority"), nil)
  assert(buffer.find_row(issue, "See the follow-up"))
  eq(vim.bo[issue].modified, false)
end

T["pinning a label keeps focus and ranks it first across filters and reopen without changing the draft"] = function()
  local issue = issue_picker_editor(function(request)
    if request.spec.params.operation == "save" then
      request:reply({ fields = { { region = "labels", revision = 1, dirty = false } } })
    end
  end, { labels = { "bug", "debugging" } })
  local row = open_issue_field("Labels:")
  keymap.feed("jp")
  assert(choice_text():match("› %[%s%]  debugging.-bug"))
  keymap.feed("Abug<Esc>")
  vim.api.nvim_exec_autocmds("TextChanged", { buffer = 0 })
  assert(choice_text():match(" debugging.-bug"))
  keymap.invoke("q")
  eq(vim.bo[issue].modified, false)
  open_issue_field("Labels:")
  assert(choice_text():match(" debugging.-bug"))
  keymap.invoke("<CR>")
  keymap.invoke("<C-s>")
  eq(buffer.line(issue, row), "Labels:      bug, debugging")
  isolation.drain_scheduled_work()
  open_issue_field("Labels:")
  keymap.invoke("p")
  eq(choice_text():find("", 1, true), nil)
  keymap.invoke("q")
  open_issue_field("Labels:")
  assert(choice_text():match("bug.-debugging"))
  keymap.invoke("q")
end

T["single-select pins persist separately for each field"] = function()
  local issue = issue_picker_editor(nil, { milestone = { "Closed", "Open" } })
  local row = open_issue_field("Status:")
  keymap.feed("jpq")
  open_issue_field("Milestone:")
  eq(choice_text():find("", 1, true), nil)
  keymap.invoke("q")
  open_issue_field("Status:")
  assert(choice_text():match(" Closed.-Open"))
  keymap.invoke("<CR>")
  eq(buffer.line(issue, row), "Status:      Closed")
end

T["the input picker owns Insert Enter through immediate multi-select apply"] = function()
  local issue = issue_picker_editor(nil, { labels = { "bug", "documentation" } })
  local row = open_issue_field("Labels:")
  eq(vim.b.completion, false, { fail_reason = "the suggestion menu can intercept Enter and defer it until after apply" })
  keymap.feed("Adoc<CR><C-s>")
  eq(vim.api.nvim_get_current_buf(), issue)
  eq(buffer.line(issue, row), "Labels:      bug, documentation")
end

T["issue status navigation only writes the accepted choice"] = function()
  local saves = {}
  local issue = issue_picker_editor(function(request) saves[#saves + 1] = request end)
  local row = open_issue_field("Status:")
  keymap.feed("j")
  assert(choice_text():match("› [^\n]*Closed"))
  keymap.feed("k")
  assert(choice_text():match("› [^\n]*Open"))
  eq(#saves, 0)
  keymap.feed("t<CR>")
  eq(#saves, 1)
  eq(saves[1].spec.params.region, "status")
  eq(vim.api.nvim_get_current_buf(), issue)
  eq(buffer.line(issue, row), "Status:      Closed")
  eq(vim.bo.modified, true)
end

T["issue title accepts native paste and word motion in its prefilled editor"] = function()
  local issue = issue_picker_editor()
  open_issue_field("Title:")
  eq(buffer.lines(0), { "Original title" })
  vim.fn.setreg("t", " fixed", "v")
  keymap.feed('$"tpb')
  eq(vim.api.nvim_win_get_cursor(0), { 1, 15 })
  keymap.invoke("<CR>")
  eq(buffer.line(issue, 1), "Title:       Original title fixed")
end

T["multiline input cannot be applied to an issue title"] = function()
  local issue = issue_picker_editor()
  open_issue_field("Title:")
  buffer.set(0, { "Invalid", "title" })
  keymap.invoke("<CR>")
  eq(vim.bo.filetype, "ForgeInputPicker")
  keymap.invoke("<Esc>")
  eq(vim.api.nvim_get_current_buf(), issue)
  eq(buffer.line(issue, 1), "Title:       Original title")
  eq(vim.bo.modified, false)
end

local function open_issue_composer(key, text)
  if text then vim.api.nvim_win_set_cursor(0, { assert(buffer.find_row(0, text)), 0 }) end
  keymap.invoke(key)
  eq(vim.bo.filetype, "ForgeReviewCommentInput")
  vim.cmd("stopinsert")
end

local function submit_issue_reply(text)
  vim.api.nvim_win_set_cursor(0, { 1, 0 })
  open_issue_composer("A")
  buffer.set(0, text)
  keymap.invoke("<C-s>")
  eq(vim.bo.filetype, "ForgeReviewCommentInput")
end

local function issue_frame(issue)
  local frame = {}
  for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(issue, -1, 0, -1, { details = true })) do
    local options = mark[4]
    local chunks = options.virt_lines and options.virt_lines[1] or options.virt_text
    if chunks then
      local prefix = chunks[1][1]
      if prefix == "╭─" or prefix == "├─" then
        frame[prefix] = chunks[2][1]
      elseif prefix == "│ " then
        frame[mark[2] + 1] = prefix
      elseif prefix:find("^╰") then
        frame.footer = prefix
      end
    end
  end
  return frame
end

T["issue Markdown heading padding stays inside the card before resize"] = function()
  local issue = issue_picker_editor(nil, nil, nil, function(snapshot)
    for _, block in ipairs(snapshot.block) do
      if block.id == "region:body" then
        block.text = { "# Heading", "", "Paragraph" }
        block.metadata.editable_region[1].range["end"].column = 9
      end
    end
  end)
  wait_until(function() return buffer.find_row(issue, "Paragraph") and not buffer.find_row(issue, "# Heading") end,
    "missing rendered heading")
  local row = buffer.find_row(issue, "Heading") - 1
  local marks = vim.api.nvim_buf_get_extmarks(issue, -1, { row, 0 }, { row + 1, -1 }, { details = true })
  for _, mark in ipairs(marks) do
    local chunks = mark[4].virt_text
    if chunks and chunks[1][2] == "ForgeMarkdownH1Bg" then
      eq({ mark[2], mark[4].virt_text_win_col }, { row, 2 + #"Heading" })
      return
    end
  end
  error("missing single-cell heading padding")
end

T["issue cards start at the left edge and show only author, time and edit status"] = function()
  local issue = issue_picker_editor()
  wait_until(function() return buffer.find_row(issue, "│ See the follow-up") end, "missing rendered quote")
  local headings = {}
  for _, block in ipairs(mock_client.recording("issue-thread.json").block) do
    headings[block.id] = block.text[1]
  end
  local root = " " .. headings["issue:body-heading"] .. " "
  local reply = " " .. headings["issue:comment:0:label"] .. " "
  assert(root:match("^ author · .+ $"))
  eq(root:find("edited", 1, true), nil)
  assert(reply:match("reviewer · .+ · edited $"))
  local frame = issue_frame(issue)
  eq(frame["╭─"], root)
  eq(frame["├─"], reply)
  eq(frame[buffer.find_row(issue, "exact")], "│ ")
  eq(frame[buffer.find_row(issue, "See the follow-up")], "│ ")
  assert(frame.footer)
  vim.api.nvim_win_set_cursor(0, { assert(buffer.find_row(issue, "exact")), 0 })
  keymap.invoke("<Tab>")
  eq(issue_frame(issue)["╭─"], root)
end

T["Tab folds the selected issue message and leaves the rest of the thread visible"] = function()
  local issue = issue_picker_editor()
  eq(buffer.find_row(issue, "Description:"), nil)
  eq(buffer.find_row(issue, "Comments"), nil)
  local root = assert(buffer.find_row(issue, "exact"))
  wait_until(function() return buffer.find_row(issue, "│ See the follow-up") end, "missing rendered quote")
  local reply = assert(buffer.find_row(issue, "│ See the follow-up"))
  assert(reply > root)
  vim.api.nvim_win_set_cursor(0, { reply, 0 })
  keymap.invoke("<Tab>")
  eq(vim.api.nvim_get_current_line(), "...")
  eq(buffer.find_row(issue, "exact"), root)
  eq(buffer.find_row(issue, "See the follow-up"), nil)
  local frame = issue_frame(issue)
  assert(frame["├─"]:find("reviewer", 1, true))
  keymap.invoke("z")
  keymap.invoke("<Tab>")
  eq(vim.api.nvim_get_current_line(), "...")
  eq(buffer.find_row(issue, "exact"), nil)
  eq(buffer.line(issue, root + 1), "...")
  keymap.invoke("y")
  keymap.invoke("<Tab>")
  wait_until(function() return buffer.find_row(issue, "│ See the follow-up") end, "quote did not render after expanding")
  eq(buffer.line(issue, root), "...")
  keymap.invoke("z")
  keymap.invoke("<Tab>")
  eq(buffer.find_row(issue, "exact"), root)
  eq(buffer.find_row(issue, "See the follow-up"), reply)
  eq(vim.bo[issue].modified, false)
end

T["issue message navigation visits replies by other users without allowing edits"] = function()
  local errors = notify.capture({ min_level = vim.log.levels.ERROR })
  local issue = issue_picker_editor(nil, nil, nil, function(snapshot)
    for _, block in ipairs(snapshot.block) do
      if block.id == "issue:comment:0:label" then block.metadata.target[1].id = "issue:comment:0:browse" end
    end
  end)
  local root = assert(buffer.find_row(issue, "exact"))
  local reply = assert(buffer.find_row(issue, "See the follow-up"))
  vim.api.nvim_win_set_cursor(0, { root, 0 })
  keymap.invoke("y")
  eq(vim.api.nvim_win_get_cursor(0)[1], reply)
  keymap.invoke("E")
  eq(vim.api.nvim_get_current_buf(), issue)
  assert(#errors > 0)
  keymap.invoke("J")
  eq(buffer.find_row(issue, "See the follow-up"), reply)
  keymap.invoke("z")
  eq(vim.api.nvim_win_get_cursor(0)[1], root)
  eq(vim.bo[issue].modified, false)
end

T["E immediately publishes the selected issue comment and waits for confirmation"] = function()
  local requests = {}
  local issue = issue_picker_editor(function(request) requests[#requests + 1] = request end)
  open_issue_composer("E", "See the follow-up")
  eq(buffer.lines(0), { "> See **the follow-up** for details about this change." })
  buffer.set(0, "Final reply")
  keymap.invoke("<C-s>")
  eq(vim.bo.filetype, "ForgeReviewCommentInput")
  eq(has_sync_marker(issue, assert(buffer.find_row(issue, "Final reply"))), true)
  local params = requests[1].spec.params
  eq({ params.operation, params.comment_id, params.body }, { "reply", 42, "Final reply" })
  requests[1]:reply({ outcome = "confirmed" })
  wait_until(function() return requests[2] end, "comment edit did not trigger refresh")
  eq(requests[2].spec.params.operation, "refresh")
  eq(vim.api.nvim_get_current_buf(), issue)
  eq(vim.bo[issue].modified, false)
  local row = assert(buffer.find_row(issue, "Final reply"))
  eq(has_sync_marker(issue, row), false)
  eq(buffer.find_row(issue, "Final reply", { first_row = row + 1 }), nil)
end

T["cancelling an issue comment edit keeps the published Markdown without a write"] = function()
  local issue = issue_picker_editor(function() error("unexpected write") end)
  open_issue_composer("E", "See the follow-up")
  buffer.set(0, "Discard this change")
  keymap.invoke("<Esc>")
  wait_until(function() return buffer.find_row(issue, "│ See the follow-up") end, "posted reply was not restored")
  eq(buffer.find_row(issue, "Discard this change"), nil)
  eq(vim.bo[issue].modified, false)
end

T["confirming a multiline issue description publishes only its body"] = function()
  local requests = {}
  local issue = issue_picker_editor(function(request) requests[#requests + 1] = request end)
  open_issue_composer("E", "exact")
  eq(buffer.lines(0), { "exact\r", "body", "" })
  buffer.set(0, { "New opening", "", "New ending" })
  keymap.invoke("<C-s>")
  assert(buffer.find_row(issue, "New opening"))
  assert(buffer.find_row(issue, "See the follow-up"))
  eq(vim.bo[issue].modified, true)
  local params = requests[1].spec.params
  eq({ params.operation, params.region }, { "save", "body" })
  eq(#params.capture, 1)
  eq({ params.capture[1].region, params.capture[1].text }, { "body", "New opening\n\nNew ending" })
end

T["a rejected description stays open and can be corrected against the accepted draft revision"] = function()
  notify.capture({ notifications = true })
  local requests = {}
  issue_picker_editor(function(request) requests[#requests + 1] = request end)
  open_issue_composer("E", "exact")
  local composer = vim.api.nvim_get_current_buf()
  buffer.set(0, "Changed")
  keymap.invoke("<C-s>")
  requests[1]:reply({ fields = { { region = "body", revision = 3, dirty = true } }, diagnostic = "Rejected" })
  isolation.drain_scheduled_work()
  eq(vim.api.nvim_get_current_buf(), composer)
  eq(vim.bo.modifiable, true)
  eq(#requests, 1)
  keymap.feed("A again<Esc><C-s>")
  local retry = requests[2].spec.params.capture[1]
  eq({ retry.text, retry.base }, { "Changed again", 3 })
end

T["declining a new issue comment leaves the same editable composer and rechecks on approval"] = function()
  local requests, reads = {}, {}
  local issue = issue_picker_editor(function(request) requests[#requests + 1] = request end, nil, nil, nil,
    function(request) reads[#reads + 1] = request end)
  submit_issue_reply("First draft")
  local composer = vim.api.nvim_get_current_buf()
  eq(#reads, 1)
  reads[1]:reply({ parent_node_id = "issue-7" })
  local function latest(id)
    reads[#reads]:reply({ parent_node_id = "issue-7", latest_id = id, latest_created_at = "2026-01-01T00:00:00Z" })
    wait_until(function() return vim.bo.filetype == "ForgeConfirm" end, "missing new comment warning")
    assert(buffer.find_row(0, "A new comment"))
    eq(#requests, 0)
  end
  latest("second")
  keymap.invoke("n")
  eq(vim.api.nvim_get_current_buf(), composer)
  eq(vim.bo.modifiable, true)
  eq(buffer.text(0), "First draft")
  eq(vim.bo[issue].modified, false)
  keymap.feed("A revised<Esc><C-s>")
  latest("second")
  keymap.invoke("y")
  latest("third")
  keymap.invoke("y")
  reads[#reads]:reply({ parent_node_id = "issue-7", latest_id = "third", latest_created_at = "2026-01-01T00:00:00Z" })
  eq(requests[1].spec.params.body, "First draft revised")
  eq(#requests, 1)
end

T["declining the warning in Insert mode resumes typing at the end of the same reply"] = function()
  local reads, writes = 0, 0
  issue_picker_editor(function() writes = writes + 1 end, nil, nil, nil, function(request)
    reads = reads + 1
    request:reply({ parent_node_id = "issue-7", latest_id = tostring(reads), latest_created_at = "2026-01-01T00:00:00Z" })
  end)
  open_issue_composer("A")
  local composer = vim.api.nvim_get_current_buf()
  keymap.feed("iFirst draft<C-s>")
  eq(vim.bo.filetype, "ForgeConfirm")
  keymap.feed("n!<Esc>")
  eq(vim.api.nvim_get_current_buf(), composer)
  eq(vim.bo.modifiable, true)
  eq(buffer.text(0), "First draft!")
  eq(writes, 0)
end

T["a failed preflight leaves the reply editable and sends nothing"] = function()
  notify.capture({ notifications = true })
  local requests, first = {}, true
  issue_picker_editor(function(request) requests[#requests + 1] = request end, nil, nil, nil, function(request)
    if first then request:reply({ parent_node_id = "issue-7" }) else request:fail("Failed to check comments") end
    first = false
  end)
  submit_issue_reply("My reply")
  isolation.drain_scheduled_work()
  eq(vim.bo.modifiable, true)
  eq(buffer.text(0), "My reply")
  eq(#requests, 0)
end

T["removing the latest comment does not warn about an older comment"] = function()
  local requests = {}
  local index = 2
  issue_picker_editor(function(request) requests[#requests + 1] = request end, nil, nil, nil, function(request)
    request:reply({ parent_node_id = "issue-7", latest_id = tostring(index),
      latest_created_at = "2026-01-0" .. index .. "T00:00:00Z" })
    index = index - 1
  end)
  submit_issue_reply("Reply")
  eq(requests[1].spec.params.body, "Reply")
end

T["confirming a reply once waits for GitHub and refreshes on confirmation"] = function()
  local requests = {}
  local issue = issue_picker_editor(function(request) requests[#requests + 1] = request end)
  submit_issue_reply("Ready to post")
  local params = requests[1].spec.params
  eq({ params.operation, params.body }, { "reply", "Ready to post" })
  assert(params.operation_id and params.operation_id ~= "")
  keymap.invoke("<C-s>")
  eq(#requests, 1)
  requests[1]:reply({ outcome = "confirmed" })
  wait_until(function() return requests[2] end, "confirmed reply did not trigger a refresh")
  eq(requests[2].spec.params.operation, "refresh")
  eq(requests[2].spec.params.document, params.document)
  eq(vim.api.nvim_get_current_buf(), issue)
  eq(vim.bo[issue].modified, false)
end

local issue_image = github_image.file

local function submit_issue_image(path)
  open_issue_composer("A")
  vim.paste({ path }, -1)
  wait_until(function() return buffer.find_row(0, "forge-image://") end, "drop did not insert image Markdown")
  local markdown = buffer.text(0)
  assert(markdown:match("^!%[[^%]]+%]%(forge%-image://%x+%)$"), "expected an opaque image reference")
  eq(markdown:find("github-images", 1, true), nil)
  keymap.invoke("<C-s>")
  isolation.drain_scheduled_work()
  eq(vim.bo.filetype, "ForgeReviewCommentInput")
  eq(buffer.text(0), markdown)
  return markdown
end

T["rendered issue cards preview dropped PNGs from Markdown link marks"] = function()
  local placed = github_image.placements()
  local url = "https://github.com/user-attachments/assets/4e882118-01ff-4269-8de7-d49347c15e60"
  local issue = issue_picker_editor(function(request)
    if request.spec.params.operation == "upload_image" then request:reply({ url = url }) end
  end)
  open_issue_composer("A")
  local path = issue_image()
  vim.paste({ vim.uri_from_fname(path) }, -1)
  local uri = assert(buffer.text(0):match("forge%-image://%x+"))
  stub(require("forge.render.markdown_preview"), "request", function(id, _, _, receive)
    receive({ generation = 2, link = { { target = "image", destination = url } },
      block = { id = id, text = { "capture.png" }, metadata = { target = { {
        id = "image", range = { start = { row = 0, column = 0 }, ["end"] = { row = 0, column = 11 } },
      } } } } })
  end)
  keymap.invoke("<C-s>")
  wait_until(function() return placed[issue] end, "missing image preview in issue")
  eq(placed[issue], { 1, 1, 1 })
  eq(buffer.find_row(issue, uri), nil)
  local namespace = vim.api.nvim_get_namespaces()["github.image_preview"]
  local mark = vim.api.nvim_buf_get_extmarks(issue, namespace, 0, -1, { details = true })[1]
  local frame = mark[4].virt_lines[1]
  eq({ frame[1] and frame[1][1], frame[3] and frame[3][1] }, { "│ ", "│" })
end

T["issue save uploads a dropped image before publishing the rewritten reply"] = function()
  stub(require("github.repo_cache"), "hostname", function() return "github.com" end)
  local requests = {}
  local issue = issue_picker_editor(function(request) requests[#requests + 1] = request end)
  local path = issue_image()
  local markdown = submit_issue_image(path)
  wait_until(function() return requests[1] end, "missing image upload")
  local params = requests[1].spec.params
  eq(params.operation, "upload_image")
  eq(params.repository, { hostname = "github.com", owner = "sample", name = "project" })
  eq(vim.fs.normalize(params.path), vim.fs.normalize(path))
  assert(params.digest:match("^%x+$"))
  eq(#requests, 1)
  local url = "https://github.com/user-attachments/assets/4e882118-01ff-4269-8de7-d49347c15e60"
  requests[1]:reply({ url = url })
  wait_until(function() return requests[2] end, "upload did not resume reply publication")
  local reply = requests[2].spec.params
  eq(reply.operation, "reply")
  eq(reply.body, (markdown:gsub("forge%-image://%x+", url)))
end

T["a failed image upload leaves the issue reply editable without posting"] = function()
  local errors = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local requests = {}
  local issue = issue_picker_editor(function(request) requests[#requests + 1] = request end)
  local markdown = submit_issue_image(issue_image())
  wait_until(function() return requests[1] end, "missing image upload")
  eq(requests[1].spec.params.operation, "upload_image")
  requests[1]:fail("Image rejected")
  wait_until(function() return table.concat(errors:messages(), "\n"):find("Image rejected", 1, true) end,
    "missing upload failure diagnostic")
  eq(vim.bo[issue].modified, false)
  eq(vim.bo.modifiable, true)
  eq(buffer.text(0), markdown)
  keymap.invoke("<Esc>")
  isolation.drain_scheduled_work()
  eq(#requests, 1)
end

T["typing local image Markdown in an issue reply never uploads the file"] = function()
  local requests = {}
  local issue = issue_picker_editor(function(request) requests[#requests + 1] = request end)
  local markdown = "![manual](" .. issue_image() .. ")"
  submit_issue_reply(markdown)
  wait_until(function() return requests[1] end, "missing reply")
  local params = requests[1].spec.params
  eq({ params.operation, params.body }, { "reply", markdown })
  eq(#requests, 1)
end

T["a rejected issue reply reports the failure and keeps the editable draft"] = function()
  local errors = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local requests = {}
  local issue = issue_picker_editor(function(request) requests[#requests + 1] = request end)
  submit_issue_reply("Keep this text")
  wait_until(function() return requests[1] end, "missing reply request")
  eq(requests[1].spec.params.operation, "reply")
  requests[1]:reply({ outcome = "rejected", diagnostic = "Permission denied" })
  wait_until(function() return table.concat(errors:messages(), "\n"):find("Permission denied", 1, true) end,
    "missing rejection diagnostic")
  eq(vim.bo[issue].modified, false)
  eq(vim.bo.filetype, "ForgeReviewCommentInput")
  eq(vim.bo.modifiable, true)
  eq(buffer.lines(0), { "Keep this text" })
  keymap.invoke("<Esc>")
  eq(#requests, 1)
end

T["an uncertain issue reply stays visible and cannot be submitted twice"] = function()
  local errors = notify.capture({ min_level = vim.log.levels.ERROR, notifications = true })
  local requests = {}
  local issue = issue_picker_editor(function(request) requests[#requests + 1] = request end)
  submit_issue_reply("Check outcome")
  keymap.invoke("<C-s>")
  wait_until(function() return requests[1] end, "missing reply request")
  eq(requests[1].spec.params.operation, "reply")
  requests[1]:reply({ outcome = "uncertain", diagnostic = "Submission outcome unknown" })
  wait_until(function() return table.concat(errors:messages(), "\n"):find("Submission outcome unknown", 1, true) end,
    "missing response diagnostic")
  keymap.invoke("<C-s>")
  isolation.drain_scheduled_work()
  eq(#requests, 1)
  assert(buffer.find_row(issue, "Check outcome"))
  eq(vim.bo[issue].modified, true)
end

T["issue help lists thread commands and returns to the issue"] = function()
  local issue = issue_picker_editor()
  require("keyhelp").open()
  eq(vim.bo.filetype, "Keyhelp")
  keymap.invoke("<F2>")
  for _, key in ipairs({ "A", "E", "J" }) do
    assert(buffer.find_row(0, " " .. key .. " +%S", { pattern = true }), "missing issue help for " .. key)
  end
  keymap.invoke("<Esc>")
  eq(vim.api.nvim_get_current_buf(), issue)
end

T["cancelling a choice popup resumes typing after the last character"] = function()
  local popup = require("forge.infra.choice_popup")
  local source = vim.api.nvim_get_current_buf()
  MiniTest.finally(function() pcall(vim.keymap.del, "i", "<F9>", { buffer = source }) end)
  vim.keymap.set("i", "<F9>", function()
    popup.open({ title = "Save changes?", options = { { key = "y", label = "Save", value = true } },
      on_choice = function() end })
  end, { buffer = source })
  keymap.feed("i@sam<F9>")
  eq(vim.bo.filetype, "ForgeChoicePopup")
  keymap.feed("q!<Esc>")
  eq(vim.api.nvim_get_current_buf(), source)
  eq(vim.api.nvim_get_current_line(), "@sam!")
end

T["issue assignee confirmation precedes replacement and immediate publication"] = function()
  local saves = {}
  local issue = issue_picker_editor(function(request) saves[#saves + 1] = request end,
    { assignees = { "keep", "remove", "new" } })
  local function propose()
    local row = open_issue_field("Assignees:")
    keymap.feed("Aremove<Esc><CR>")
    keymap.feed("ccnew<Esc><CR>")
    keymap.invoke("<C-s>")
    wait_until(function() return vim.bo.filetype == "ForgeConfirm" end, "missing assignment confirmation")
    assert(buffer.find_row(0, "Assign @new"))
    assert(buffer.find_row(0, "Unassign @remove"))
    eq(buffer.line(issue, row), "Assignees:   @keep, @remove")
    eq(#saves, 0)
    return row
  end
  local row = propose()
  keymap.invoke("n")
  eq(vim.api.nvim_get_current_buf(), issue)
  eq(buffer.line(issue, row), "Assignees:   @keep, @remove")
  eq(vim.bo.modified, false)
  propose()
  keymap.invoke("y")
  wait_until(function() return #saves == 1 end, "confirmed assignment was not saved")
  eq(buffer.line(issue, row), "Assignees:   @keep, @new")
  eq(#saves[1].spec.params.capture, 1)
  eq(saves[1].spec.params.region, "assignees")
end

T["sync keeps issue Markdown rendered when a code line exceeds the thread width"] = function()
  local function updated()
    local snapshot = mock_client.recording("issue-thread.json")
    for _, block in ipairs(snapshot.block) do
      if block.id == "region:body" then
        block.text = { "# Updated", "", "code" }
        block.metadata.editable_region[1].range["end"] = { row = 2, column = 4 }
      end
    end
    return snapshot
  end
  local issue = issue_picker_editor(function(request)
    local params = request.spec.params
    if params.operation == "snapshot" then
      local snapshot = updated()
      snapshot.document, snapshot.revision = params.document, 1
      request:reply({ snapshot = snapshot, fields = {} })
    else request:reply({ fields = {} }) end
  end)
  stub(require("forge.render.markdown_preview"), "request", function(id, source, width, receive)
    local wide = string.rep("x", width.columns) .. "yz"
    local rows = source:match("^# Updated") and { "Updated", "", wide } or { "Reply" }
    local metadata = {}
    if #rows == 3 then
      metadata.target = { { id = "link", range = { start = { row = 2, column = #wide - 3 },
        ["end"] = { row = 2, column = #wide } } } }
    end
    receive({ generation = 2, block = { id = id, text = rows, metadata = metadata },
      link = { { target = "link", destination = "https://example.org" } } })
  end)
  vim.cmd.write()
  wait_until(function() return buffer.find_row(issue, "Updated") end, "missing sync result")
  isolation.drain_scheduled_work()
  eq(buffer.find_row(issue, "# Updated"), nil)
  local last = assert(buffer.find_row(issue, "yz"))
  eq(buffer.line(issue, last), "yz")
  local links = {}
  for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(issue, -1, 0, -1, { details = true })) do
    if mark[4].url == "https://example.org" then links[#links + 1] = mark[4].end_col - mark[3] end
  end
  eq(links, { 1, 2 })
end

T["issue write shows the confirmed snapshot and clears modified"] = function()
  local confirmed = "é100%   title 123456789"
  local issue = issue_picker_editor(function(request)
    local params = request.spec.params
    local fields = { { region = "title", revision = 1, sequence = 1, baseline = confirmed, dirty = false } }
    if params.operation == "snapshot" then
      local snapshot = mock_client.recording("issue-thread.json")
      snapshot.document, snapshot.revision = params.document, 1
      snapshot.block[1].text[1] = "Title:       " .. confirmed
      local title = snapshot.block[1].metadata.editable_region[1]
      title.sequence, title.revision, title.range["end"].column = 1, 1, #snapshot.block[1].text[1]
      request:reply({ snapshot = snapshot, fields = fields, fresh_required = false })
    else
      request:reply({ fields = fields, fresh_required = false })
    end
  end)
  open_issue_field("Title:")
  keymap.feed("ccProposed title<Esc><CR>")
  eq(buffer.line(issue, 1), "Title:       Proposed title")
  eq(has_sync_marker(issue, 1), true)
  wait_until(function() return buffer.line(issue, 1) == "Title:       " .. confirmed end, "issue did not adopt the confirmed title")
  eq(has_sync_marker(issue, 1), false)
  eq(vim.bo[issue].modified, false)
  isolation.drain_scheduled_work()
  local tabs = vim.api.nvim_eval_statusline(vim.o.tabline, { use_tabline = true, maxwidth = 200 }).str
  assert(tabs:find(" i:é100% title 1234 ", 1, true), tabs)
end

T["an immediate issue write isolates a previously rejected field"] = function()
  local requests = {}
  notify.capture({ notifications = true })
  local issue = issue_picker_editor(function(request) requests[#requests + 1] = request end,
    { labels = { "bug", "docs, examples" }, milestone = { "v2.0", "v3.0" } })
  local row = open_issue_field("Labels:")
  keymap.feed("Adocs<Esc><CR>")
  keymap.invoke("<C-s>")
  eq(vim.api.nvim_win_get_cursor(0)[1], row)
  eq(buffer.line(issue, row), 'Labels:      bug, "docs, examples"')
  eq(requests[1].spec.params.region, "labels")
  requests[1]:fail("Update rejected")
  isolation.drain_scheduled_work()
  local milestone = open_issue_field("Milestone:")
  keymap.feed("Av2<Esc><CR>")
  eq(buffer.line(issue, milestone), "Milestone:   v2.0")
  local fields = requests[2].spec.params.capture
  eq(#fields, 1)
  eq({ fields[1].region, fields[1].text }, { "milestone", "v2.0" })
  requests[2]:reply({ fields = { { region = "milestone", revision = 1, dirty = false } }, fresh_required = false })
  isolation.drain_scheduled_work()
  eq(buffer.line(issue, row), 'Labels:      bug, "docs, examples"')
  eq(vim.bo[issue].modified, true)
end

T["late label choices cannot replace a different issue field picker"] = function()
  local pending
  local issue = issue_picker_editor(function(request) pending = request end)
  local row = open_issue_field("Labels:")
  eq(pending.spec.params.field, "labels")
  keymap.invoke("q")
  open_issue_field("Status:")
  pending:reply({ "docs, examples" })
  isolation.drain_scheduled_work()
  eq(vim.bo.filetype, "ForgeInputPicker")
  assert(choice_text():find("Closed", 1, true))
  eq(choice_text():find("docs, examples", 1, true), nil)
  keymap.invoke("q")
  eq(buffer.line(issue, row), "Labels:      bug")
  eq(vim.bo[issue].modified, false)
end

T["issue picker opens and closes a dedicated tab from a pinned window"] = function()
  local window, origin = vim.api.nvim_get_current_win(), vim.api.nvim_get_current_buf()
  vim.wo[window].winfixbuf = true
  local issue = issue_picker_editor()
  eq(vim.api.nvim_win_get_buf(window), origin)
  eq(vim.wo[window].winfixbuf, true)
  eq(#vim.api.nvim_list_tabpages(), 2)
  open_issue_field("Title:")
  keymap.feed("ccLocal draft<Esc><CR>")
  keymap.invoke("q")
  eq(vim.api.nvim_get_current_win(), window)
  eq(#vim.api.nvim_list_tabpages(), 1)
  require("github.pickers").issues("sample/project 7")
  eq(vim.api.nvim_get_current_buf(), issue)
  eq(buffer.line(issue, 1), "Title:       Local draft")
  eq(vim.wo[window].winfixbuf, true)
end

T["issue picker buffer round trips through the URI used by Harper"] = function()
  local issue = issue_picker_editor()
  eq(vim.uri_to_bufnr(vim.uri_from_bufnr(issue)), issue)
  eq(vim.bo[issue].modified, false)
  keymap.invoke("q")
  wait_until(function() return not vim.api.nvim_buf_is_valid(issue) end, "issue did not close")
end

T["narrow issue previews keep project fields inline above the Markdown conversation"] = function()
  local host, github, item = github_picker()
  mock_issue_markdown()
  vim.o.columns = 70
  item.kind = "issue"
  item.metadata = { project_titles = { "Roadmap (Active)" } }
  host:defer(github.issue_document)
  local origin = vim.api.nvim_get_current_win()
  subject_picker(item, require("github.picker_preview").new(origin, { origin }, vim.fn.getcwd()))
  local snapshot = mock_client.recording("issue-preview.json")
  local request = host:take(github.issue_document)
  snapshot.document = request.spec.params.document
  request:reply(snapshot)
  for _, call in ipairs(host.requests) do
    assert(call.spec.params.operation ~= "projects", "issue preview fetched project fields")
  end
  isolation.drain_scheduled_work()
  local preview = assert(preview_buffer("Original title"))
  eq(preview_buffer("Projects", "ForgeGithubSidebarPreview"), nil)
  local window = vim.fn.bufwinid(preview)
  vim.cmd.redraw()
  eq(vim.fn.screenpos(window, assert(buffer.find_row(preview, "Status:")), 1).row,
    vim.fn.screenpos(window, 1, 1).row + 1)
  local row = assert(buffer.find_row(preview, "Roadmap"))
  assert(buffer.line(preview, row):find("Active"))
  assert(buffer.find_row(preview, "exact") > row)
  eq(issue_frame(preview)["╭─"], " author · September 7, 2026 ")
end

T["issue search replaces the current page and ignores a late response"] = function()
  local host, github, first = github_picker()
  stub(require("github.issue_index"), "ensure_repo", function() end)
  host:defer(github.issue_list)
  host:defer(github.issue_document)
  require("github.pickers").issues()
  local initial = host:take(github.issue_list)
  eq(initial.spec.params.request.search.offset, 0)
  initial:reply({ issues = { first }, more = false, revision = 1 })
  local active = require("forge.views.picker")._state_for_test()
  keymap.invoke("/")
  local function search(text)
    buffer.set(active.search_buf, { text })
    vim.api.nvim_exec_autocmds("TextChangedI", { buffer = active.search_buf })
    return host:take(github.issue_list)
  end
  local old = search("fo")
  local current = search("forest")
  eq(current.spec.params.request.search.query, "forest")
  local match = vim.tbl_extend("force", first, { title = "Forest trail", number = 123 })
  current:reply({ issues = { match }, more = false, revision = 1 })
  old:reply({ issues = { first }, more = false, revision = 1 })
  eq(require("forge.views.picker.state").selected_option(active.state, active.spec).label, "Forest trail")
  eq(vim.api.nvim_get_current_win(), active.search_win)
end

T["GitHub issue picker rejects a stale document after changing selection"] = function()
  local host, github, first = github_picker()
  mock_issue_markdown()
  local index = require("github.issue_index")
  first.kind, first.labels = "issue", { "defect" }
  local second = vim.tbl_extend("force", first, { number = 8, title = "Second issue" })
  stub(index, "search_page", function(_, _, receive)
    receive({ ok = true, items = { first, second }, revision = 1 })
  end)
  stub(index, "ensure_repo", function() end)
  host:defer(github.issue_document)
  host:defer(require("forge.rpc").markdown_source_style)
  local timers = {}
  local defer = vim.defer_fn
  stub(vim, "defer_fn", function(callback, delay)
    if delay ~= 100 then return defer(callback, delay) end
    table.insert(timers, callback)
  end)
  require("github.pickers").issues()
  local earlier = host:take(github.issue_document)
  eq(buffer.find_row(0, "defect"), nil)
  keymap.invoke("<Down>")
  local later = host:take(github.issue_document)
  local snapshot = mock_client.recording("issue-preview.json")
  snapshot.document = later.spec.params.document
  later:reply(snapshot)
  earlier:fail("Stale issue document")
  wait_until(function() return preview_buffer("Original title") end, "selected issue preview did not render")
  local preview = preview_buffer("Original title")
  isolation.drain_scheduled_work()
  local frame = issue_frame(preview)
  eq(frame["╭─"], " author · September 7, 2026 ")
  eq(buffer.find_row(preview, "See the follow-up for details"), nil)
  eq(buffer.find_row(preview, "exact") ~= nil, true)
  eq(vim.bo[preview].readonly, true)
  eq(vim.bo[preview].modifiable, false)
  eq(preview_buffer("Stale issue document"), nil)
end

T["My PRs shows CI and HEAD and switches from Current to All Repositories"] = function()
  local host, github = github_picker()
  host:defer(github.review_document_open)
  local gh = require("github.gh")
  local statuses
  stub(gh, "pr_status_async", function(_, _, callback) statuses = callback end)
  require("github.pickers").prs()
  wait_until(function() return buffer.find_row(0, "First change") end, "PR list did not load")
  assert(buffer.find_row(0, "Activity%s+Author%s+C%s+CI%s+PR%s+HEAD", { pattern = true }))
  eq(buffer.find_row(0, "sample/project"), nil)
  eq(buffer.find_row(0, "Second change"), nil)
  statuses({ ["https://github.com/sample/project/pull/7"] = { ci = "passed", commit = "123456789" } })
  eq(buffer.find_row(0, "Review"), nil)
  eq(buffer.find_row(0, "#7"), nil)
  assert(buffer.find_row(0, "alice%s+3%s+✓%s+ First change%s+1234567%s*$", { pattern = true }))
  keymap.invoke("p")
  keymap.invoke("<Tab>")
  wait_until(function() return buffer.find_row(0, "Second change") end, "All Repositories did not load")
  assert(buffer.find_row(0, "Activity%s+Repository%s+Author%s+C%s+CI%s+PR%s+HEAD", { pattern = true }))
  assert(buffer.find_row(0, "sample/project%s+alice%s+3", { pattern = true }))
  eq(buffer.find_row(0, ""), buffer.find_row(0, "sample/project"))
  assert(buffer.find_row(0, "other/project"))
end

T["review requests keep pins while the batched CI and HEAD results arrive"] = function()
  local host, github, first = github_picker()
  first.is_draft = true
  host:defer(github.review_document_open)
  local reply
  stub(require("github.gh"), "pr_status_async", function(_, _, done) reply = done end)
  require("github.pickers").reviews()
  wait_until(function() return reply ~= nil end, "Missing review status request")
  keymap.invoke("<Down>")
  keymap.invoke("p")
  reply({
    [first.url] = { ci = "running", commit = "aaaaaaa12" },
    ["https://github.com/other/project/pull/7"] = { ci = "failed", commit = "bbbbbbb34" },
  })
  assert(buffer.find_row(0, "Activity%s+Repository%s+Author%s+C%s+CI%s+PR%s+HEAD", { pattern = true }))
  local pinned = assert(buffer.find_row(0, "✗%s+ Second change%s+bbbbbbb%s*$", { pattern = true }))
  eq(buffer.find_row(0, ""), pinned)
  assert(pinned < assert(buffer.find_row(0, "alice%s+3%s+!%s+ First change%s+aaaaaaa%s*$", { pattern = true })))
  assert(not require("forge.views.picker")._state_for_test().stop_animation)
end

local function local_pr_picker(local_tip, path)
  local host, github, item = github_picker()
  host:defer(github.review_document_open)
  local method = require("forge.rpc").repository_status_context
  host:defer(method)
  local flow = { tip = local_tip, head = string.rep("a", 40), commands = {} }
  function flow.request() return host:take(method) end
  stub(require("github.repo_cache"), "hostname", function() return "github.com" end)
  stub(require("github.gh"), "pr_status_async", function(_, _, reply)
    reply({ [item.url] = { branch = "main", commit = flow.head, fork = false } })
  end)
  stub(require("forge.git.process"), "run", function(_, args, done)
    flow.commands[#flow.commands + 1] = args
    local output = ""
    if args[1] == "remote" then output = "origin\tgit@github.com:sample/project.git (fetch)\n"
    elseif args[1] == "for-each-ref" and flow.tip then output = "main\t" .. flow.tip .. "\t" .. (path or "") .. "\n" end
    done({ ok = args[1] ~= "merge-base", code = args[1] == "merge-base" and 1 or 0, stdout = output })
  end)
  local terminal = require("forge.views.status.worktree_terminal")
  stub(terminal, "check", function() end)
  stub(terminal, "preflight", function(done) done() end)
  stub(terminal, "open", function(_, checkout) flow.opened = checkout end)
  require("github.pickers").prs()
  wait_until(function() return buffer.find_row(0, "First change") end, "Missing local PR")
  return flow
end

T["G reuses a verified PR checkout in WezTerm"] = function()
  local repository = mock_client.recording("status-worktrees.json")
  local checkout = repository.checkouts[1]
  local flow = local_pr_picker(checkout.commit, checkout.path)
  assert(buffer.find_row(0, ""))
  keymap.invoke("G")
  local list = flow.request()
  eq(list.spec.params.operation, "worktree_branches")
  list:reply(repository)
  local verify = flow.request()
  eq(verify.spec.params.operation, "worktree_verify")
  eq(flow.opened, nil)
  verify:reply(checkout)
  eq(flow.opened, checkout)
end

T["G creates a tracking worktree for a PR without a local branch"] = function()
  local flow = local_pr_picker()
  eq(buffer.find_row(0, ""), nil)
  keymap.invoke("G")
  local fetch = flow.commands[#flow.commands]
  eq(fetch[#fetch], "refs/heads/main:refs/remotes/origin/main")
  local repository = mock_client.recording("status-worktrees.json")
  table.remove(repository.checkouts, 1)
  table.remove(repository.bases, 1)
  repository.bases[1].commit = flow.head
  flow.request():reply(repository)
  local request = flow.request()
  local params = request.spec.params
  eq({ params.operation, params.mode, params.branch, params.base }, { "worktree_create", "remote", "main", repository.bases[1] })
  request:fail("Destination unavailable")
end

T["P fast-forwards a downloaded PR without a checkout and clears its arrow"] = function()
  local flow = local_pr_picker(string.rep("b", 40))
  assert(buffer.find_row(0, "↓"))
  stub(vim.fn, "executable", function() return 1 end)
  local fetch
  stub(vim, "system", function(args, _, done)
    local output = "refs/heads/main\t" .. flow.tip .. "\t\t\n"
    if args[2] == "fetch" then fetch, flow.tip = args, flow.head end
    done({ code = 0, signal = 0, stdout = output })
  end)
  keymap.invoke("P")
  wait_until(function() return buffer.find_row(0, "") end, "Downloaded state did not refresh")
  eq(fetch[#fetch], "refs/heads/main:refs/heads/main")
  eq(buffer.find_row(0, "↓"), nil)
end

T["GitHub pins and archives distinguish equal PR numbers across repositories"] = function()
  local host, github = github_picker()
  host:defer(github.review_document_open)
  require("github.pickers").reviews()
  wait_until(function() return buffer.find_row(0, "First change") end, "PR list did not load")
  keymap.invoke("<Down>")
  keymap.invoke("p")
  eq(buffer.find_row(0, "Second change") < buffer.find_row(0, "First change"), true)
  keymap.invoke("A")
  eq(buffer.find_row(0, "First change"), nil)
  keymap.invoke("q")
  require("github.pickers").reviews()
  wait_until(function() return buffer.find_row(0, "Second change") end, "pinned PR missing")
  eq(buffer.find_row(0, ""), buffer.find_row(0, "Second change"))
  eq(buffer.find_row(0, "First change"), nil)
  keymap.invoke("<C-a>")
  eq(buffer.find_row(0, "First change") ~= nil, true)
  keymap.invoke("A")
  keymap.invoke("<C-a>")
  keymap.invoke("<Tab>")
  wait_until(function() return buffer.find_row(0, "First change") end, "repository scope did not load")
  eq(buffer.find_row(0, "Second change"), nil)
  isolation.drain_scheduled_work()
  local pending = host.requests[#host.requests]
  eq(pending.spec.method, require("forge.rpc").method_name(github.review_document_open))
  eq(pending.spec.params.repository.owner, "sample")
  pending:fail("Preview unavailable")
  wait_until(function() return preview_buffer("Preview unavailable") end, "Missing preview failure")
  local opened
  stub(require("forge.views.review.open"), "open_pr_number", function(number, options) opened = { number, options.repo } end)
  keymap.invoke("<CR>")
  eq(opened, { 7, "sample/project" })
end

return T
