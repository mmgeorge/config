local PickerLayout = {}

--- Rendered row interval and optional first-row text styling.
---@class ForgePickerRowRange
---@field first integer First one-based rendered row.
---@field last integer Last one-based rendered row, inclusive.
---@field spans? ForgePickerColumnSpan[] Byte spans attached to the first row.
---@field key_start? integer First byte of an option shortcut.
---@field key_end? integer Exclusive byte end of an option shortcut.
---@field group? string Highlight group for content rows.
---@field priority? integer Highlight priority for content rows.

--- Page text and geometry shared by the viewport, navigation, renderer, and overlays.
---@class ForgePickerFrame
---@field lines string[] Rendered buffer rows.
---@field header_height integer Number of logical header rows before options.
---@field body_end integer Last logical body row before input and footer.
---@field option_range table<integer, ForgePickerRowRange> Visible option row intervals.
---@field primary_range table<integer, ForgePickerRowRange> Option intervals excluding child rows.
---@field child_range table<integer, ForgePickerRowRange> Child row intervals.
---@field section_line integer[] Visible section headings.
---@field content_range ForgePickerRowRange[] Styled content intervals.
---@field content_span_list table[] Per-row byte spans.
---@field details_note_first? integer First italic row within the side pane.
---@field selected_index integer Selected option index.
---@field highlight_selected_line boolean Whether selection receives a background.
---@field highlight_selected_text boolean Whether selection receives foreground styling.
---@field search_start? integer Rendered search editor anchor.
---@field input_start? integer Rendered input editor anchor.
---@field [string] any Existing viewport, input, selection, and scrolling metadata.

---@class ForgePickerColumnSpan
---@field first integer Zero-based byte offset in the rendered row.
---@field last integer Exclusive byte offset in the rendered row.
---@field group string
---@field priority? integer
---@field field_id? string Field owning this span.
---@field edit_start? integer Zero-based byte position of an editable value.

---@class ForgePickerContent
---@field text string
---@field group? string
---@field preformatted? boolean
---@field spans? ForgePickerColumnSpan[]
---@field focus_offset? integer Zero-based byte offset initially kept visible.

---@class ForgePickerContentOption
---@field child_content_list? ForgePickerContent[] Styled expandable content below the option.

---@class ForgePickerInspectionOption
---@field label string
---@field description? string Primary explanation.
---@field description_note? string Secondary explanation displayed in a separate italic paragraph.

--- Configuration field rendered beneath an option, aligned with its sibling values.
---@class ForgePickerDetailField
---@field label string Field name, including indentation for nested properties.
---@field value string Field value; an empty label continues the preceding list.

local function wrap(text, width, prefix, continuation)
  local result = {}
  local current = prefix
  continuation = continuation or string.rep(" ", vim.fn.strdisplaywidth(prefix))
  for word in tostring(text or ""):gmatch("%S+") do
    local separator = current == prefix and "" or " "
    if vim.fn.strdisplaywidth(current .. separator .. word) > width and current ~= prefix then
      result[#result + 1] = current
      current, separator = continuation, ""
    end
    local word_prefix = current .. separator
    while vim.fn.strdisplaywidth(word_prefix .. word) > width do
      local count = 0
      while count < vim.fn.strchars(word)
        and vim.fn.strdisplaywidth(word_prefix .. vim.fn.strcharpart(word, 0, count + 1)) <= width do
        count = count + 1
      end
      count = math.max(1, count)
      result[#result + 1] = word_prefix .. vim.fn.strcharpart(word, 0, count)
      word = vim.fn.strcharpart(word, count)
      word_prefix = continuation
    end
    current = word_prefix .. word
  end
  result[#result + 1] = current
  return result
end

local function append(target, source)
  for _, line in ipairs(source) do target[#target + 1] = line end
end

---@param text string
---@param width integer
---@return { text: string, first: integer }[]
local function wrap_cell(text, width)
  local result = {}
  local source_offset = 0
  for _, paragraph in ipairs(vim.split(text, "\n", { plain = true })) do
    local remaining = paragraph
    local consumed = 0
    while vim.fn.strdisplaywidth(remaining) > width do
      local count = 0
      while count < vim.fn.strchars(remaining)
        and vim.fn.strdisplaywidth(vim.fn.strcharpart(remaining, 0, count + 1)) <= width do
        count = count + 1
      end
      local fragment = vim.fn.strcharpart(remaining, 0, math.max(1, count))
      local boundary = fragment:match("()%s+%S*$")
      if boundary and boundary > 1 then fragment = fragment:sub(1, boundary - 1) end
      result[#result + 1] = { text = fragment, first = source_offset + consumed }
      local advance = #fragment + #(remaining:sub(#fragment + 1):match("^%s*") or "")
      remaining = remaining:sub(advance + 1)
      consumed = consumed + advance
    end
    result[#result + 1] = { text = remaining, first = source_offset + consumed }
    source_offset = source_offset + #paragraph + 1
  end
  return result
end

local function wrap_preformatted(text, width)
  local result, segment_list = {}, {}
  local source_offset = 0
  local function append_segment(source, prefix, offset)
    result[#result + 1] = prefix .. source
    segment_list[#segment_list + 1] = { line = #result, first = offset, last = offset + #source, prefix = #prefix }
  end
  for _, source in ipairs(vim.split(text, "\n", { plain = true })) do
    local line_size, consumed = #source, 0
    local indent = source:match("^%s*") or ""
    local prefix = "  "
    while vim.fn.strdisplaywidth(prefix .. source) > width do
      local count = 0
      while count < vim.fn.strchars(source)
        and vim.fn.strdisplaywidth(prefix .. vim.fn.strcharpart(source, 0, count + 1)) <= width do
        count = count + 1
      end
      count = math.max(1, count)
      local segment = vim.fn.strcharpart(source, 0, count)
      append_segment(segment, prefix, source_offset + consumed)
      consumed = consumed + #segment
      source = vim.fn.strcharpart(source, count)
      prefix = "  " .. indent .. "  "
      if vim.fn.strdisplaywidth(prefix) >= width - 1 then prefix = "    " end
    end
    append_segment(source, prefix, source_offset + consumed)
    source_offset = source_offset + line_size + 1
  end
  return { lines = result, segment_list = segment_list }
end

--- Append reusable styled content while mapping spans through wrapping.
---@param lines string[]
---@param ranges ForgePickerRowRange[]
---@param spans table[]
---@param content ForgePickerContent
---@param width integer
---@return integer? focus_line
local function append_content(lines, ranges, spans, content, width)
  local first, focus_line = #lines + 1, nil
  if content.preformatted then
    local wrapped = wrap_preformatted(content.text, width)
    append(lines, wrapped.lines)
    for _, segment in ipairs(wrapped.segment_list) do
      local row = first + segment.line - 1
      if content.focus_offset and not focus_line
        and content.focus_offset >= segment.first and content.focus_offset < segment.last then focus_line = row end
      for _, span in ipairs(content.spans or {}) do
        local start, final = math.max(span.first, segment.first), math.min(span.last, segment.last)
        if start < final then
          spans[#spans + 1] = { line = row, first = segment.prefix + start - segment.first,
            last = segment.prefix + final - segment.first, group = span.group, priority = span.priority }
        end
      end
    end
  else
    append(lines, wrap(content.text, width, "  "))
  end
  ranges[#ranges + 1] = { first = first, last = #lines, group = content.group, priority = 110 }
  return focus_line
end

--- Keep field values aligned while retaining whitespace and wrapping complete content.
---@param fields ForgePickerDetailField[]
---@param width integer
---@return string[]
local function detail_field_lines(fields, width)
  local result = {}
  local label_width = 0
  for _, field in ipairs(fields) do label_width = math.max(label_width, vim.fn.strdisplaywidth(field.label)) end
  local stacked = label_width + 6 >= width
  local value_prefix = stacked and "      " or string.rep(" ", label_width + 6)
  local value_width = math.max(1, width - vim.fn.strdisplaywidth(value_prefix))
  for _, field in ipairs(fields) do
    if stacked and field.label ~= "" then
      for _, fragment in ipairs(wrap_cell(field.label, width - 4)) do result[#result + 1] = "    " .. fragment.text end
    end
    local prefix = stacked and value_prefix
      or "    " .. field.label .. string.rep(" ", label_width - vim.fn.strdisplaywidth(field.label) + 2)
    if field.value == "" then
      if not stacked then result[#result + 1] = "    " .. field.label end
    else
      for index, fragment in ipairs(wrap_cell(field.value, value_width)) do
        result[#result + 1] = (index == 1 and prefix or value_prefix) .. fragment.text
      end
    end
  end
  return result
end

---@param page ForgePickerPage
---@param selected_index integer
---@param width integer
---@param options? { input_visible?: boolean, search_visible?: boolean, field_by_option?: table<string, string>, field_message?: string, available_height?: integer }
---@return table
function PickerLayout.build(page, selected_index, width, options)
  options = options or {}
  local field_renderer = require("forge.views.picker.field")
  local source_page = page
  if page.field_navigation then
    page = vim.tbl_extend("force", page, { option_list = {} })
    for index, source in ipairs(source_page.option_list) do
      local option = vim.tbl_extend("force", source, {})
      option.columns, option.column_segments = field_renderer.columns(source,
        (options.field_by_option or {})[source.id], index == selected_index)
      page.option_list[index] = option
    end
  end
  local lines = { "" }
  local option_range = {}
  local primary_range = {}
  local child_range = {}
  local section_line = {}
  local content_range = {}
  local content_span_list, content_focus_line = {}, nil
  local usable_width = math.max(20, width - 4)
  if page.category_title and width < 60 then
    append(lines, wrap(page.category_title, usable_width, "  "))
  end
  if page.subtitle and page.subtitle ~= "" then
    append(lines, wrap(page.subtitle, usable_width, "  "))
    lines[#lines + 1] = ""
  end
  local search_start = nil
  if page.search and options.search_visible ~= false then
    search_start = #lines + 1
    lines[#lines + 1] = ""
    lines[#lines + 1] = ""
  end
  local content_start = #lines + 1
  for _, content in ipairs(page.content_list or {}) do
    local focus_line = append_content(lines, content_range, content_span_list, content, usable_width)
    content_focus_line = content_focus_line or focus_line
  end
  local content_end = #lines
  if #(page.content_list or {}) > 0 and #page.option_list > 0 then lines[#lines + 1] = "" end

  local category_width = page.category_list and width >= 60 and 14 or 0
  local center_width = width - category_width
  local divider, details
  if page.field_details_pane and (width >= 104 or category_width > 0) then
    divider = math.floor(center_width * (category_width > 0 and 0.59 or 0.55))
    usable_width = divider - 2
  end
  local column_width = {}
  local reserved_width = {}
  for column, heading in ipairs(page.column_headers or {}) do
    if heading == "Activity" then reserved_width[column] = #"59 minutes ago" end
    column_width[column] = reserved_width[column] or vim.fn.strdisplaywidth(heading)
  end
  local prefix_width = 2
  for _, option in ipairs(page.option_list) do
    if option.key then prefix_width = math.max(prefix_width, 4 + vim.fn.strdisplaywidth(option.key)) end
    for column, value in ipairs(option.columns or { option.label or "", option.detail or "" }) do
      column_width[column] = math.max(column_width[column] or 0, vim.fn.strdisplaywidth(value))
    end
  end
  local total = prefix_width + math.max(0, #column_width - 1) * 2
  local fixed = page.fixed_column
  local fixed_index = fixed and fixed.index
  if fixed_index and column_width[fixed_index] then
    local reserved = total
    for column, size in ipairs(column_width) do
      if column ~= fixed_index and size > 0 then reserved = reserved + 1 end
    end
    column_width[fixed_index] = math.max(1, math.min(math.floor(width * fixed.width_ratio), usable_width - reserved))
  end
  for _, size in ipairs(column_width) do total = total + size end
  if page.flexible_column and page.flexible_column ~= fixed_index and column_width[page.flexible_column] then
    local reduction = math.min(math.max(0, total - usable_width), math.max(0, column_width[page.flexible_column] - 3))
    column_width[page.flexible_column] = column_width[page.flexible_column] - reduction
    total = total - reduction
  end
  local minimum = fixed_index and 1 or 3
  while total > usable_width do
    local widest = nil
    for column, size in ipairs(column_width) do
      local floor = reserved_width[column] or minimum
      if column ~= fixed_index and size > floor and (not widest or size > column_width[widest]) then widest = column end
    end
    if not widest then break end
    column_width[widest] = column_width[widest] - 1
    total = total - 1
  end
  local field_grid = page.field_navigation
    and require("forge.views.picker.field_layout").measure(page.option_list, usable_width, prefix_width) or {}
  ---@param values string[]
  ---@param prefix string
  ---@param column_segments? table<integer, table[]> Ordered text and highlight tuples for each column.
  ---@param column_spans? table<integer, ForgePickerColumnSpan[]> Overlapping source captures for each column.
  ---@param source_offsets? table<integer, integer> Source byte offset of each wrapped cell fragment.
  ---@return { text: string, spans: ForgePickerColumnSpan[] }
  local function column_row(values, prefix, column_segments, column_spans, source_offsets)
    local cells = {}
    local spans = {}
    local offset = #prefix
    for column, value in ipairs(values) do
      local size = column_width[column]
      local retained = #value
      if vim.fn.strdisplaywidth(value) > size then
        local count = vim.fn.strchars(value)
        repeat count = count - 1 until count == 0 or vim.fn.strdisplaywidth(vim.fn.strcharpart(value, 0, count)) <= size - 1
        value = vim.fn.strcharpart(value, 0, count)
        retained = #value
        value = value .. "…"
      end
      local padding = string.rep(" ", math.max(0, size - vim.fn.strdisplaywidth(value)))
      local right = page.right_aligned_columns and page.right_aligned_columns[column]
      local cell_start = offset
      if right then offset = offset + #padding end
      local source_offset = source_offsets and source_offsets[column] or 0
      local segment_offset = 0
      for _, segment in ipairs(column_segments and column_segments[column] or {}) do
        local start = math.max(source_offset, segment_offset)
        local final = math.min(source_offset + retained, segment_offset + #segment[1])
        if segment[2] and start < final then
          spans[#spans + 1] = { first = offset + start - source_offset, last = offset + final - source_offset, group = segment[2],
            field_id = segment[3], edit_start = segment[4] and (offset + segment_offset + segment[4] - source_offset) or nil }
        end
        segment_offset = segment_offset + #segment[1]
      end
      ---@type ForgePickerColumnSpan[]
      local source_spans = column_spans and column_spans[column] or {}
      for _, span in ipairs(source_spans) do
        local start = math.max(source_offset, span.first)
        local final = math.min(source_offset + retained, span.last)
        if start < final then
          spans[#spans + 1] = { first = offset + start - source_offset, last = offset + final - source_offset, group = span.group, priority = span.priority }
        end
      end
      cells[column] = right and (padding .. value) or (value .. padding)
      offset = cell_start + #cells[column] + 2
    end
    local text = prefix .. table.concat(cells, "  "):gsub("%s+$", "")
    local visible_spans = {}
    for _, span in ipairs(spans) do
      span.last = math.min(span.last, #text)
      if span.first < span.last then visible_spans[#visible_spans + 1] = span end
    end
    return { text = text, spans = visible_spans }
  end
  if page.column_headers then
    lines[#lines + 1] = column_row(page.column_headers, string.rep(" ", prefix_width)).text
    content_range[#content_range + 1] = { first = #lines, last = #lines, group = "ForgePickerHint" }
  end
  local section_indent = 2
  local leading_width = 0
  for column, heading in ipairs(page.column_headers or {}) do
    if heading:find("%S") then
      if column > 1 then section_indent = prefix_width + leading_width end
      break
    end
    leading_width = leading_width + column_width[column] + 2
  end
  local section_prefix = string.rep(" ", section_indent)
  local header_height = #lines
  ---@type ForgePickerInspectionOption?
  local selected = page.option_list[selected_index]
  local description_lines = {}
  local note_first
  if page.inspect_only and selected then
    local detail_width = divider and center_width - divider - 3 or usable_width
    if divider then
      details = wrap(selected.label, detail_width, "  ")
      details[#details + 1] = ""
    end
    local target = details or description_lines
    for paragraph in (selected.description or ""):gmatch("[^\n]+") do
      append(target, wrap(paragraph, detail_width, "  "))
    end
    if selected.description_note then
      target[#target + 1] = ""
      note_first = #target + 1
      append(target, wrap(selected.description_note, detail_width, "  "))
    end
  end
  -- Let the selected row scroll with its explanation if a fixed footer would hide the list.
  local inline_description = #description_lines + header_height + 3 > (options.available_height or math.huge)
  local previous_section = page.section_dividers and page.option_list[1] and page.option_list[1].section
  for index, option in ipairs(page.option_list) do
    if option.section and option.section ~= previous_section then
      if #lines > 0 and lines[#lines] ~= "" then lines[#lines + 1] = "" end
      if option.section ~= "" then
        section_line[#section_line + 1] = #lines + 1
        lines[#lines + 1] = section_prefix .. option.section
      end
      previous_section = option.section
    end
    local key = option.key and (option.key .. "  ") or ""
    local gutter = option.pinned and " " or "  "
    local prefix = gutter .. key
    prefix = prefix .. string.rep(" ", prefix_width - vim.fn.strdisplaywidth(prefix))
    local first = #lines + 1
    local values = option.columns or { option.label or "", option.detail or "" }
    local row
    if option.wrap_label then
      append(lines, wrap(option.label, usable_width, prefix, string.rep(" ", prefix_width)))
      row = { text = lines[first], spans = {} }
    elseif option.fields then
      local grid = field_grid[index]
      local label_offset = option.inline_fields and 0 or 1
      local fields_per_row = grid and grid.fields_per_row or #values - label_offset
      local previous_width = column_width
      column_width = grid and grid.column_width or column_width
      for field_offset = 0, #values - label_offset - 1, fields_per_row do
        local cells, segments, height = {}, {}, 1
        if label_offset == 1 then
          cells[1] = wrap_cell(field_offset == 0 and values[1] or "", column_width[1])
          height = #cells[1]
        end
        for slot = 1, math.min(fields_per_row, #values - label_offset - field_offset) do
          local source = label_offset + field_offset + slot
          local column = label_offset + slot
          cells[column] = wrap_cell(values[source]:gsub("%s+$", ""), column_width[column])
          segments[column] = option.column_segments and option.column_segments[source]
          height = math.max(height, #cells[column])
        end
        for fragment_index = 1, height do
          local fragments, offsets = {}, {}
          for column, cell in ipairs(cells) do
            local fragment = cell[fragment_index]
            fragments[column], offsets[column] = fragment and fragment.text or "", fragment and fragment.first or 0
          end
          local fragment_row = column_row(fragments, #lines == first - 1 and prefix or string.rep(" ", prefix_width),
            segments, nil, offsets)
          lines[#lines + 1] = fragment_row.text
          if not row then row = fragment_row else
            for _, span in ipairs(fragment_row.spans) do
              content_span_list[#content_span_list + 1] = vim.tbl_extend("force", span, { line = #lines })
            end
          end
        end
      end
      column_width = previous_width
    elseif page.wrap_column and values[page.wrap_column] then
      local column = page.wrap_column
      for fragment_index, fragment in ipairs(wrap_cell(values[column], column_width[column])) do
        local fragment_values = {}
        for value_index, value in ipairs(values) do
          fragment_values[value_index] = value_index == column and fragment.text or fragment_index == 1 and value or ""
        end
        local fragment_row = column_row(fragment_values, fragment_index == 1 and prefix or string.rep(" ", prefix_width),
          option.column_segments, option.column_spans, { [column] = fragment.first })
        lines[#lines + 1] = fragment_row.text
        if fragment_index == 1 then
          row = fragment_row
        else
          for _, span in ipairs(fragment_row.spans) do
            content_span_list[#content_span_list + 1] = vim.tbl_extend("force", span, { line = #lines })
          end
        end
      end
    else
      row = column_row(values, prefix, option.column_segments, option.column_spans)
      lines[#lines + 1] = row.text
    end
    local primary = assert(row, "picker option must render at least one row")
    local primary_last = #lines
    if inline_description and index == selected_index then
      local first = #lines + 1
      append(lines, description_lines)
      if note_first then
        content_range[#content_range + 1] = {
          first = first + note_first - 1, last = #lines, group = "ForgePickerNote", priority = 110,
        }
      end
    end
    for _, child in ipairs(option.child_line_list or {}) do
      append(lines, wrap(child, usable_width, "    ", "      "))
    end
    append(lines, detail_field_lines(option.child_field_list or {}, usable_width))
    for _, content in ipairs(option.child_content_list or {}) do
      append_content(lines, content_range, content_span_list, content, usable_width)
    end
    option_range[index] = { first = first, last = #lines }
    primary_range[index] = { first = first, last = primary_last, spans = primary.spans,
      key_start = option.key and #gutter, key_end = option.key and (#gutter + #option.key) }
    if primary_last < #lines then child_range[index] = { first = primary_last + 1, last = #lines } end
  end
  if #page.option_list == 0 then append(lines, wrap(page.empty_text or "No matching options.", usable_width, "  ")) end
  if details then
    -- A short inspection list still needs room for the selected explanation.
    while #lines < header_height + #details do lines[#lines + 1] = "" end
  end

  local body_end = #lines
  local input_start = nil
  if options.input_visible then
    lines[#lines + 1] = ""
    input_start = #lines + 1
    local reserve = math.max(3, page.input_height or 3)
    for _ = 1, reserve do lines[#lines + 1] = "" end
  end
  if not inline_description and #description_lines > 0 then
    lines[#lines + 1] = ""
    local first = #lines + 1
    append(lines, description_lines)
    content_range[#content_range + 1] = {
      first = first, last = note_first and first + note_first - 2 or #lines, group = "ForgePickerHint",
    }
    if note_first then
      content_range[#content_range + 1] = {
        first = first + note_first - 1, last = #lines, group = "ForgePickerNote",
      }
    end
  elseif page.field_navigation and page.field_descriptions ~= false then
    local option = page.option_list[selected_index]
    local selected_id = option and (options.field_by_option or {})[option.id]
    local field = option and option.fields and option.fields[1]
    for _, candidate in ipairs(option and option.fields or {}) do
      if candidate.id == selected_id then field = candidate break end
    end
    local description = options.field_message or field and (field.disabled_reason or field.description)
    if not options.field_message and page.category_list and field and field.disabled_reason and field.description then
      description = field.disabled_reason .. "\n\n" .. field.description
    end
    if divider then
      local detail_width = center_width - divider - 3
      details = wrap(option and option.label or "", detail_width, "  ")
      details[#details + 1] = ""
      for _, paragraph in ipairs(vim.split(description or "", "\n", { plain = true })) do
        append(details, wrap(paragraph, detail_width, "  "))
      end
    elseif description or page.field_description_height then
      lines[#lines + 1] = ""
      local first = #lines + 1
      local description_lines = wrap(description or "", usable_width, "  ")
      local height = page.field_description_height or #description_lines
      for index = 1, height do
        local line = description_lines[index] or ""
        if index == height and #description_lines > height then
          while vim.fn.strdisplaywidth(line .. "…") > usable_width do
            line = vim.fn.strcharpart(line, 0, vim.fn.strchars(line) - 1)
          end
          line = line .. "…"
        end
        lines[#lines + 1] = line
      end
      content_range[#content_range + 1] = { first = first, last = #lines, group = "ForgePickerHint" }
    end
  end
  -- Keep the space above the border footer in the fixed suffix.
  lines[#lines + 1] = ""
  return {
    lines = lines,
    header_height = page.read_only and body_end or header_height,
    divider = divider,
    details = details,
    details_note_first = details and note_first,
    category_width = category_width,
    category_list = page.category_list,
    category_index = page.category_index,
    body_end = body_end,
    option_range = page.read_only and {} or option_range,
    primary_range = primary_range,
    child_range = child_range,
    section_line = section_line,
    content_range = content_range,
    content_span_list = content_span_list,
    content_focus_line = content_focus_line,
    scroll_range = page.read_only and body_end >= content_start and { first = content_start, last = body_end }
      or page.scroll_content and content_end >= content_start and { first = content_start, last = content_end } or nil,
    selected_index = selected_index,
    highlight_selected_line = page.highlight_selected_line == true,
    highlight_selected_text = page.highlight_selected_text ~= false,
    search_start = search_start,
    input_start = input_start,
  }
end

local function prepend_categories(projected, frame, header_height, body_rows)
  local prefixes = {}
  for index = 1, body_rows do
    local row = header_height + index
    local label = frame.category_list[index] or ""
    local padding = string.rep(" ", math.max(0, frame.category_width - 2 - vim.fn.strdisplaywidth(label)))
    local prefix = " " .. label .. padding .. "│"
    prefixes[row] = #prefix
    projected.lines[row] = prefix .. projected.lines[row]
  end
  for _, span in ipairs(projected.content_span_list) do
    local offset = prefixes[span.line] or 0
    span.first, span.last = span.first + offset, span.last + offset
  end
  for _, range in pairs(projected.primary_range) do
    local offset = prefixes[range.first] or 0
    if range.key_start then range.key_start, range.key_end = range.key_start + offset, range.key_end + offset end
    for _, span in ipairs(range.spans or {}) do
      span.first, span.last = span.first + offset, span.last + offset
      if span.edit_start then span.edit_start = span.edit_start + offset end
    end
  end
  for index = 1, body_rows do
    local row = header_height + index
    local spans = projected.content_span_list
    spans[#spans + 1] = {
      line = row, first = 0, last = prefixes[row],
      group = index == frame.category_index and "ForgePickerSelected" or "ForgePickerHint",
    }
  end
end

---@param frame table
---@param height integer
---@param previous_top? integer
---@param content_offset? integer
---@param option_offset? integer Offset within a selected option taller than the viewport.
---@param fill_height? boolean Pad short bodies so the help and footer remain at the bottom.
---@return table
function PickerLayout.viewport(frame, height, previous_top, content_offset, option_offset, fill_height)
  local header_height = frame.header_height
  local suffix_height = #frame.lines - frame.body_end
  local visible_header_height = header_height
  local content_first, content_last, content_hint
  local scroll = frame.scroll_range
  if scroll then
    local content_height = scroll.last - scroll.first + 1
    local fixed_height = header_height - content_height
    local option_height = math.min(7, frame.body_end - header_height)
    local content_capacity = math.max(1, height - fixed_height - suffix_height - option_height)
    if content_height > content_capacity then
      content_capacity = math.max(1, content_capacity - 1)
      local initial_offset = frame.content_focus_line and frame.content_focus_line - scroll.first - math.floor(content_capacity / 2) or 0
      content_first = scroll.first + math.max(0, math.min(content_offset or initial_offset, content_height - content_capacity))
      content_last = content_first + content_capacity - 1
      visible_header_height = fixed_height + content_capacity + 1
      content_hint = ("  Lines %d–%d of %d"):format(
        content_first - scroll.first + 1, content_last - scroll.first + 1, content_height)
    end
  end
  local capacity = math.max(1, height - visible_header_height - suffix_height)
  local top = math.max(header_height + 1, previous_top or header_height + 1)
  local selected = frame.option_range[frame.selected_index]
  local option_scroll_max = selected and math.max(0, selected.last - selected.first + 1 - capacity) or 0
  if frame.details then option_scroll_max = math.max(option_scroll_max, #frame.details - capacity) end
  option_offset = math.max(0, math.min(option_offset or 0, option_scroll_max))
  if selected then
    if selected.first < top then top = selected.first end
    if selected.last - selected.first + 1 <= capacity then
      if selected.last >= top + capacity then top = selected.last - capacity + 1 end
    else
      top = selected.first + option_offset
    end
  end
  top = math.max(header_height + 1, math.min(top, frame.body_end - capacity + 1))
  local last = math.min(frame.body_end, top + capacity - 1)
  local section_set = {}
  for _, row in ipairs(frame.section_line) do section_set[row] = true end
  while last > top and (section_set[last] or frame.lines[last] == "") do last = last - 1 end
  local projected = vim.deepcopy(frame)
  projected.lines = {}
  local row_map = {}
  local body_rows = 0
  for row, line in ipairs(frame.lines) do
    local hidden_content = content_first and row >= scroll.first and row <= scroll.last
      and (row < content_first or row > content_last)
    if not hidden_content and (row <= header_height or (row >= top and row <= last) or row > frame.body_end) then
      projected.lines[#projected.lines + 1] = line
      row_map[row] = #projected.lines
      if row > header_height and row <= frame.body_end then body_rows = body_rows + 1 end
    end
    if fill_height and row == frame.body_end then
      for _ = body_rows + 1, capacity do projected.lines[#projected.lines + 1] = "" end
    end
    if content_hint and row == scroll.last then
      projected.lines[#projected.lines + 1] = content_hint
      projected.content_hint_line = #projected.lines
    end
  end
  for _, field in ipairs({ "option_range", "primary_range", "child_range", "content_range" }) do
    projected[field] = {}
    for index, range in pairs(frame[field]) do
      local first, final
      for row = range.first, range.last do
        if row_map[row] then first = first or row_map[row] final = row_map[row] end
      end
      if first then
        local mapped = vim.deepcopy(range)
        mapped.first, mapped.last = first, final
        if not row_map[range.first] then
          mapped.spans, mapped.key_start, mapped.key_end = nil, nil, nil
        end
        projected[field][index] = mapped
      end
    end
  end
  if projected.content_hint_line then
    projected.content_range[#frame.content_range + 1] = {
      first = projected.content_hint_line, last = projected.content_hint_line, group = "ForgePickerHint",
    }
  end
  projected.section_line = {}
  projected.content_span_list = {}
  for _, span in ipairs(frame.content_span_list or {}) do
    if row_map[span.line] then
      local visible = vim.tbl_extend("force", span, { line = row_map[span.line] })
      projected.content_span_list[#projected.content_span_list + 1] = visible
    end
  end
  for _, row in ipairs(frame.section_line) do
    if row_map[row] then projected.section_line[#projected.section_line + 1] = row_map[row] end
  end
  for _, field in ipairs({ "search_start", "input_start" }) do
    projected[field] = row_map[frame[field]]
  end
  -- Rows past the window's edges scroll into view with the selection; the frame names the ones it
  -- shows so the picker can say that the list continues beyond them.
  local option_count = #frame.option_range
  local first_visible, last_visible
  for index = 1, option_count do
    if projected.option_range[index] then
      first_visible = first_visible or index
      last_visible = index
    end
  end
  if first_visible and (first_visible > 1 or last_visible < option_count) then
    projected.option_overflow = { first = first_visible, last = last_visible, count = option_count }
  end
  -- Compose after scrolling so the focused description stays at the top of the body.
  if frame.details then
    for index = 1, fill_height and capacity or body_rows do
      local line = visible_header_height + index
      local left = projected.lines[line]
      local prefix = left .. string.rep(" ", math.max(0, frame.divider - vim.fn.strdisplaywidth(left)))
      local detail_index = index + math.min(option_offset, math.max(0, #frame.details - capacity))
      local text = prefix .. "│" .. (frame.details[detail_index] or "")
      projected.lines[line] = text
      local spans = projected.content_span_list
      spans[#spans + 1] = {
        line = line, first = #prefix, last = #prefix + #"│", group = "ForgePickerHint",
      }
      if #text > #prefix + #"│" then
        spans[#spans + 1] = {
          line = line, first = #prefix + #"│", last = #text,
          group = detail_index == 1 and "ForgePickerSection"
            or frame.details_note_first and detail_index >= frame.details_note_first and "ForgePickerNote"
            or "ForgePickerText",
        }
      end
    end
  end
  if (frame.category_width or 0) > 0 then
    prepend_categories(projected, frame, visible_header_height, fill_height and capacity or body_rows)
  end
  projected.viewport_top = top
  projected.option_offset = option_offset
  projected.option_scroll_max = option_scroll_max
  projected.option_page_size = capacity
  projected.content_offset = content_first and content_first - scroll.first or 0
  projected.content_page_size = content_first and content_last - content_first + 1 or 1
  return projected
end

---@param window_list integer[]
---@return table
function PickerLayout.host_bounds(window_list)
  local top, left = math.huge, math.huge
  local bottom, right = 0, 0
  for _, win in ipairs(window_list) do
    if vim.api.nvim_win_is_valid(win) then
      local position = vim.api.nvim_win_get_position(win)
      top = math.min(top, position[1])
      left = math.min(left, position[2])
      bottom = math.max(bottom, position[1] + vim.api.nvim_win_get_height(win))
      right = math.max(right, position[2] + vim.api.nvim_win_get_width(win))
    end
  end
  assert(top < math.huge, "picker requires a valid host window")
  return { top = top, left = left, bottom = bottom, right = right, width = right - left, height = bottom - top }
end

return PickerLayout
