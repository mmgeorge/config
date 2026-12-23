local M = {}
local keymap_setup = require("forge.shared.keymap_setup")
local display_text = require("forge.render.display_text")

---@class HarnessStatusContext
---@field status_notice? table
---@field turn_status? string
---@field message_notice? table
---@field restore_recovery? table
---@field rename_status? string
---@field background_terminals? table
---@field recap? table
---@field questions? ForgeQuestionView
---@field can_interrupt_steering? fun(): boolean
---@field recoverable_drafts? string[]
---@field queue_pause_hint? string

local function clip_thought(text, available)
  if display_text.take_prefix(text, available).remainder == "" then return text end
  local ellipsis_width = vim.fn.strdisplaywidth("…")
  if available < ellipsis_width then return "" end
  local prefix = display_text.take_prefix(text, available - ellipsis_width).prefix
  return prefix .. "…"
end

local function highlight_thought(content, row, column, text)
  if text == "" then return end
  content.highlights[#content.highlights + 1] = {
    row = row, column = column, end_column = column + #text, capture = "ForgeHarnessFooterThought", priority = 105,
  }
end

local function inside_thought(first, last, thoughts)
  for _, thought in ipairs(thoughts) do
    if first.row == thought.start.row and first.column >= thought.start.column
      and last.column <= thought["end"].column then return true end
  end
  return false
end

local function clock_reserved_cells(clocks, row)
  local cells = 0
  for _, clock in ipairs(clocks or {}) do
    if clock.row == row then
      cells = cells + vim.fn.strdisplaywidth(clock.prefix or "")
        + (clock.width or 4)
        + vim.fn.strdisplaywidth(clock.suffix or "")
    end
  end
  return cells
end

---Compose complete status text without mutating the native snapshot.
---@param snapshot table
---@param context HarnessStatusContext
---@param commands ForgeViewCommandSet
---@param width? integer Available display columns, including status indentation.
---@return table
function M.compose(snapshot, context, commands, width)
  local content = { lines = {}, highlights = {}, spinners = {}, clocks = {} }
  local inventory = context.background_terminals
  local terminal_notice = inventory and inventory.unavailable and "Terminal status unavailable"
    or inventory and inventory.starting and "Terminal status: starting" or nil
  local pending_questions = {}
  for _, question in ipairs((context.questions or {}).questions or {}) do
    if question.resolution.kind == "pending" then pending_questions[#pending_questions + 1] = question end
  end
  local questions_drawn = false
  local function hints(surface)
    local text = {}
    for _, entry in ipairs(keymap_setup.view_hint_entries("harness", commands, context, surface)) do
      text[#text + 1] = entry.key .. " " .. entry.label
    end
    return table.concat(text, " · ")
  end
  local function append(text, capture, inset)
    for _, line in ipairs(vim.split(text, "\n", { plain = true })) do
      content.lines[#content.lines + 1] = (inset or "  ") .. line
      content.highlights[#content.highlights + 1] = { row = #content.lines - 1, capture = capture }
    end
  end
  ---Append two-line question previews without changing their full picker content.
  local function append_questions()
    if questions_drawn or #pending_questions == 0 then return end
    questions_drawn = true
    local preview_width = math.max(1, width or vim.o.columns)
    for index, question in ipairs(pending_questions) do
      local last = index == #pending_questions
      local prefix = last and "└ " or "├ "
      local continuation = last and "  " or "│ "
      local lines = display_text.wrap(question.content.question:gsub("%s+", " "), preview_width, prefix, continuation)
      if #lines > 2 then
        lines[2] = display_text.take_prefix(lines[2], preview_width - 1).prefix:gsub("%s+$", "") .. "…"
      end
      for line_index = 1, math.min(2, #lines) do append(lines[line_index], "ForgeStatusHint", "") end
    end
  end
  local notice = context.status_notice
  ---Append the local notice, which takes the status row's icon because it explains that row.
  local function append_notice()
    if not notice then return end
    content.animated, content.waiting = nil, nil
    local row = #content.lines
    local suffix = notice.hint and hints(notice.hint .. "_status") or ""
    append(notice.text .. (suffix ~= "" and " · " .. suffix or ""), notice.failed and "ForgeHarnessToolFailure" or "ForgeStatusHint")
    if notice.animated then content.animated = row end
    if notice.waiting then content.waiting = row end
    notice = nil
  end
  for _, block in ipairs(snapshot.block or {}) do
    local metadata = block.metadata or {}
    local status = metadata.status
    local rendered_rows = {}
    local column_shift = {}
    local root_thought
    local inline_thoughts = {}
    for _, thought in ipairs(metadata.thought or {}) do
      if thought.start.column == 0 then
        root_thought = thought
      else
        inline_thoughts[#inline_thoughts + 1] = thought
      end
    end
    for index, line in ipairs(block.text) do
      if not root_thought or index ~= root_thought.start.row + 1 then
        local row = #content.lines
        rendered_rows[index] = row
        local pause_hint = context.queue_pause_hint
        if block.id == "harness:staging" and pause_hint then
          if line == "Queued follow-up inputs" then line = line .. " · paused" end
          if line == "Queued follow-up inputs · paused" and pause_hint ~= "" then line = line .. " · " .. pause_hint end
        end
        local inset = type(status) == "table" and index > status.row + 1 and "" or "  "
        column_shift[row] = #inset
        append(line, "ForgeTimelineStatus", inset)
        if type(status) == "table" and index == status.row + 1 then
          content.phase_row = row
          if status.animated then content.animated = row else content.waiting = row end
          local surface = status.hint
          if surface == "working" and status.animated and not status.handoff and context.turn_status then
            content.lines[row + 1] = content.lines[row + 1] .. " · " .. context.turn_status
          end
          if surface == "question" and #pending_questions > 0 then surface = "pending_question" end
          local suffix = type(surface) == "string" and hints(surface .. "_status") or ""
          if not questions_drawn and #pending_questions > 0 and surface ~= "pending_question" and surface ~= "permission" then
            local question_hint = hints("pending_question_status")
            if question_hint ~= "" then suffix = suffix .. (suffix ~= "" and " · " or "") .. question_hint end
          end
          if suffix ~= "" then content.lines[row + 1] = content.lines[row + 1] .. " · " .. suffix end
          if root_thought then
            local preview = block.text[root_thought.start.row + 1]:sub(1, root_thought["end"].column)
            local label = content.lines[row + 1] .. " │ "
            local reserved = clock_reserved_cells(metadata.clocks, index - 1)
            local available = (width or vim.o.columns) - vim.fn.strdisplaywidth(label) - reserved
            local visible = clip_thought(preview, available)
            if visible ~= "" then
              content.lines[row + 1] = label .. visible
              highlight_thought(content, row, #label, visible)
            end
          end
        end
      end
    end
    if type(status) == "table" and #pending_questions > 0 and not questions_drawn then
      local final_branch
      for index, line in ipairs(block.text) do
        if rendered_rows[index] and vim.startswith(line, "└ ") then final_branch = index end
      end
      if final_branch then
        local row = rendered_rows[final_branch]
        content.lines[row + 1] = content.lines[row + 1]:gsub("^└ ", "├ ", 1)
        for index = final_branch + 1, #block.text do
          local child_row = rendered_rows[index]
          if child_row and vim.startswith(block.text[index], "  ") then
            content.lines[child_row + 1] = content.lines[child_row + 1]:gsub("^  ", "│ ", 1)
            column_shift[child_row] = column_shift[child_row] + #"│" - 1
          end
        end
      end
      append_questions()
    end
    for _, thought in ipairs(inline_thoughts) do
      local index = thought.start.row + 1
      local row = rendered_rows[index]
      if row then
        local column = thought.start.column + column_shift[row]
        local text = block.text[index]:sub(thought.start.column + 1, thought["end"].column)
        highlight_thought(content, row, column, text)
      end
    end
    for _, clock in ipairs(metadata.clocks or {}) do
      local rendered_row = rendered_rows[clock.row + 1]
      if rendered_row then
        content.clocks[#content.clocks + 1] = {
          row = rendered_row,
          column = clock.column + column_shift[rendered_row],
          started_at_ms = clock.started_at_ms,
          base_elapsed_ms = clock.base_elapsed_ms,
          countdown_to_ms = clock.countdown_to_ms,
          prefix = clock.prefix,
          suffix = clock.suffix,
          width = clock.width,
          capture = clock.capture,
        }
      end
    end
    for _, decoration in ipairs(metadata.decoration or {}) do
      if decoration.capture == "ForgeTimelineStatusSpinner" then
        local rendered_row = rendered_rows[decoration.range.start.row + 1]
        if rendered_row then
          local column = decoration.range.start.column + column_shift[rendered_row]
          content.spinners[#content.spinners + 1] = { row = rendered_row, column = column }
        end
      end
      local first, last = decoration.range.start, decoration.range["end"]
      if decoration.capture ~= "ForgeTimelineStatusSpinner" then
        if first.row == last.row and last.column > first.column then
          local rendered_row = rendered_rows[first.row + 1]
          if rendered_row and not inside_thought(first, last, inline_thoughts) then
            content.highlights[#content.highlights + 1] = {
              row = rendered_row, column = first.column + column_shift[rendered_row],
              end_column = last.column + column_shift[rendered_row], capture = decoration.capture,
              priority = decoration.priority or 100,
            }
          end
        else
          for row = first.row, last.row - 1 do
            local rendered_row = rendered_rows[row + 1]
            if rendered_row then
              for _, highlight in ipairs(content.highlights) do
                if highlight.row == rendered_row and highlight.column == nil then
                  highlight.capture = decoration.capture
                  break
                end
              end
            end
          end
        end
      end
    end
    -- Keep the notice beside the phase block it explains.
    if type(status) == "table" then append_notice() end
  end
  append_notice()
  if not questions_drawn and #pending_questions > 0 then
    local suffix = hints("pending_question_status")
    append("Questions" .. (suffix ~= "" and " · " .. suffix or ""), "ForgeStatusHint")
    append_questions()
  end
  if context.message_notice then append(context.message_notice.text, context.message_notice.failed and "ForgeHarnessToolFailure" or "ForgeStatusHint") end
  local drafts = context.recoverable_drafts
  if drafts and #drafts > 0 then
    append("Drafts to recover", "ForgeStatusHint")
    for _, text in ipairs(drafts) do append(text, "ForgeHarnessToolFailure") end
  end
  if context.restore_recovery then append("Restore interrupted. Open Harness undo to continue or recover pre-restore files.", "ErrorMsg") end
  if context.rename_status then append(context.rename_status, "ForgeStatusHint") end
  if terminal_notice then append(terminal_notice, "ForgeStatusHint") end
  if context.recap then
    local text = context.recap.loading and "Loading..." or context.recap.text
    if text then append("Recap: " .. text, "ForgeHarnessRecap") end
  end
  return content
end

return M
