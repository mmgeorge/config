local M = {}
local perf = require("forge.infra.perf")

local failed = false
local renderer_incompatible = false
local language_registered = false
local layout_ranges = {}
--- Buffers that render-markdown has been given the transcript configuration for.
--- render-markdown keeps the configuration of the first update it runs for a buffer, and `M.render`
--- passes the transcript's configuration only once its parse has finished. An update requested
--- before then would leave the buffer on render-markdown's defaults, which do not render this
--- filetype, so every later update would clear the rendering.
---@type table<integer, boolean>
local renderer_configured = {}
local code_indent_namespace = vim.api.nvim_create_namespace("ForgeHarnessCodeIndent")
local rust_fence_query
local layout_handlers = false
local cursor_attached = {}
local render_epoch = {}
---@type table<integer, {epoch: integer, window: integer, tick: integer, rendered?: boolean, done?: (fun(rendered: boolean))[]}>
local render_pending = {}
local render_observer_installed = false

---@param buf integer
---@param epoch integer
---@param rendered boolean
local function finish_render(buf, epoch, rendered)
  local pending = render_pending[buf]
  if not pending or pending.epoch ~= epoch or pending.rendered ~= nil then return end
  pending.rendered = rendered
  local done_list = pending.done or {}
  pending.done = nil
  for _, done in ipairs(done_list) do done(rendered) end
end

---Run `done` once the Markdown geometry of the render in flight settles, or at once when none is.
---Navigation and scroll limits read rendered heights, so they wait here. Each caller checks for
---itself whether its request is still the latest when `done` runs.
---@param buf integer
---@param done fun(rendered: boolean)
function M.after_render(buf, done)
  local pending = render_pending[buf]
  if pending and pending.rendered == nil then
    pending.done = pending.done or {}
    table.insert(pending.done, done)
  else
    done(not pending or pending.rendered == true)
  end
end

--- Registers markdown Tree-sitter parser support for the Harness filetype.
---@return boolean registered True if registration succeeded.
local function ensure_language()
  if language_registered then return true end
  local ok, register_error = pcall(vim.treesitter.language.register, "markdown", { "ForgeHarness", "ForgePlan" })
  if ok then
    language_registered = true
    return true
  end
  if not failed then
    failed = true
    vim.notify(
      "Harness markdown language registration failed: " .. tostring(register_error),
      vim.log.levels.WARN,
      { title = "ForgeHarness" }
    )
  end
  return false
end

---@type string|false|nil
local transcript_highlights

--- Returns the installed Markdown highlight query without its `conceal_lines` directives.
--- A highlighter whose query hides whole lines parses every visible row synchronously inside each
--- buffer edit, so transcript edits would wait on Tree-sitter. render-markdown hides fence rows.
---@return string? query Query text, or nil when the installed query cannot be read.
local function transcript_highlight_query()
  if transcript_highlights ~= nil then return transcript_highlights or nil end
  local part_list = {}
  for _, path in ipairs(vim.treesitter.query.get_files("markdown", "highlights")) do
    local file = io.open(path, "r")
    if file then
      part_list[#part_list + 1] = file:read("*a")
      file:close()
    end
  end
  local text = table.concat(part_list, "\n")
  if text == "" then
    transcript_highlights = false
    return nil
  end
  transcript_highlights = text:gsub('%(#set!%s+conceal_lines%s+""%)', "")
  return transcript_highlights
end

--- Tests whether a zero-based row index is enclosed by any range in the list.
---@param row integer Zero-based row index.
---@param range_list ForgeMarkdownRange[] Array of range boundaries.
---@return boolean in_range True if row falls inside any range.
local function row_in_range(row, range_list)
  for _, range in ipairs(range_list) do
    if row >= range.first0 and row < range.after0 then return true end
  end
  return false
end

---@class ForgeMarkdownRange
---@field first0 integer First physical row, zero-based.
---@field after0 integer Exclusive end row.
---@field indent? integer Display indentation.
---@field source_indent? integer Prefix bytes to skip on each row.
---@field annotation? boolean An independently parsed Plan Review message.
---@field frame? {width: integer, indent: integer} Text area inside a Plan Review card.
---@field footer? {namespace: integer, id: integer, anchor: integer, lines: table[]} Virtual bottom border on the last body row.
---@field continues_region? boolean Parse with the previous range while skipping intervening rows.
---@field heading_icons? table<integer, string> Inline heading icons by physical row.

--- Format line ranges as Tree-sitter parser regions.
---@param range_list ForgeMarkdownRange[] Array of range boundaries.
---@return table[] regions Nested parser region coordinates.
local function parser_region_list(range_list)
  local region_list = {}
  for _, range in ipairs(range_list) do
    if range.after0 > range.first0 then
      local region = range.continues_region and region_list[#region_list]
      if not region then
        region = {}
        region_list[#region_list + 1] = region
      end
      if (range.source_indent or 0) > 0 then
        for row = range.first0, range.after0 - 1 do
          region[#region + 1] = { row, range.source_indent, row + 1, 0 }
        end
      else
        region[#region + 1] = { range.first0, 0, range.after0, 0 }
      end
    end
  end
  return region_list
end

--- Whether the last render of `buf` still describes it, given that `range_list` is the range list
--- that render used and the buffer has changed since.
---
--- An edit outside every message leaves the rendered marks correct, with one exception: rows
--- inserted exactly at a message's end stretch Tree-sitter's included region over them, and the
--- highlighter would then style those rows as Markdown. The parser reports its regions as edits
--- have moved them, so comparing them with the message ranges detects that case exactly. A render
--- that is still in flight, or that finished against an older buffer, is never current.
---@param buf integer
---@param range_list ForgeMarkdownRange[]
---@return boolean
function M.current(buf, range_list)
  local pending = render_pending[buf]
  if not pending or pending.rendered ~= true then return false end
  local parser_ok, parser = pcall(vim.treesitter.get_parser, buf, "markdown")
  if not parser_ok or not parser then return false end
  local expected, actual = parser_region_list(range_list), parser:included_regions()
  if #expected ~= #actual then return false end
  for index, region in ipairs(expected) do
    local live = actual[index]
    if not live or #live ~= #region then return false end
    for part, range in ipairs(region) do
      -- Tree-sitter reports six fields per range, with the byte offsets third and sixth.
      local moved = live[part]
      if moved[1] ~= range[1] or moved[2] ~= range[2] or moved[4] ~= range[3] or moved[5] ~= range[4] then
        return false
      end
    end
  end
  return true
end

--- Anchors render-markdown replacement lines that would otherwise follow the final buffer line.
--- render-markdown conceals each wrapped table row and attaches its replacement lines above the next
--- visible row. When the concealed rows end the buffer, no such row exists: the anchor lands past the
--- final line, where a window scrolled to the end cannot show it, so a response ending in a wrapped
--- table loses its body rows and bottom border. Attach those lines below the last visible row instead.
local function install_final_replacement_anchor(replacements)
  local resolve = replacements.resolve
  replacements.resolve = function(visible, line_count)
    local groups = resolve(visible, line_count)
    local hidden = {}
    local table_gutter = false
    for _, mark in ipairs(visible) do
      if mark.replace and mark.table_gutter then table_gutter = true end
      if mark.opts.conceal_lines then
        local end_row = mark.opts.end_row or mark.start_row
        if end_row > mark.start_row and mark.opts.end_col == 0 then end_row = end_row - 1 end
        for row = mark.start_row, end_row do hidden[row] = true end
      end
    end
    for _, group in ipairs(groups) do
      if table_gutter then group.opts.virt_lines_leftcol = true end
      local anchor = group.start_row
      if anchor >= line_count then
        anchor = line_count - 1
        while anchor >= 0 and hidden[anchor] do anchor = anchor - 1 end
        if anchor >= 0 then group.start_row, group.opts.virt_lines_above = anchor, false end
      end
    end
    return groups
  end
end

--- Resolves the Markdown owners in and near the window without traversing distant history.
--- An unrendered message has different row heights from its rendered form, so a message that
--- scrolled into view unrendered made the text jump once its render landed. The margin of one
--- window height on each side renders a message before a page or half-page scroll can reach it.
---@param session table Native document replica with an indexed block sequence.
---@param window integer Transcript window.
---@return table[] range_list Full message ranges with retained content versions.
function M.viewport(session, window)
  if not vim.api.nvim_win_is_valid(window) or vim.api.nvim_win_get_buf(window) ~= session.buffer then return {} end
  return vim.api.nvim_win_call(window, function()
    local range_list = {}
    local margin = vim.api.nvim_win_get_height(window)
    local row = math.max(0, vim.fn.line("w0") - 1 - margin)
    local after = math.min(vim.fn.line("w$") + margin, session.sequence:rows())
    while row < after do
        local node = session.sequence:locate(row)
        if not node then break end
        local _, first = session.sequence:position(node.id)
        local entry = node.entry
        if entry.metadata.markdown then
          local layout = entry.metadata.layout or {}
          range_list[#range_list + 1] = { first0 = first, after0 = first + entry.row_count,
            indent = layout.indent or 2, source_indent = layout.source_indent or 0,
            id = node.id, version = entry.version, generation = session.markdown_generation }
        end
        row = first + entry.row_count
    end
    return range_list
  end)
end

--- Sibling positions computed during the current render-markdown parse, keyed by node identity.
local sibling_position = {}

--- Makes render-markdown's list-item numbering linear in the list length.
--- `Node:sibling_count` walks every preceding sibling for each item it numbers, so one parse of a
--- long list costs O(n²) Tree-sitter steps on the editor thread, and a sibling chain that revisits
--- a node never terminates. Both blocked the event loop while the transcript re-rendered. This
--- override memoizes each walked position for the current parse and stops at a revisited node.
local function install_linear_sibling_count()
  local Node = require("render-markdown.lib.node")
  if Node.forge_linear_sibling_count then return end
  Node.forge_linear_sibling_count = true
  ---@param target string
  ---@param level? integer
  ---@return integer
  function Node:sibling_count(target, level)
    local scope = target .. ":" .. tostring(level)
    local walked, visited = {}, {}
    local base = 0
    local node = self.node ---@type TSNode?
    while node and node:type() == target
      and (level == nil or self:create(node):level(false) == level) do
      local key = scope .. ":" .. node:id()
      local known = sibling_position[key]
      if known then
        base = known
        break
      end
      if visited[key] then break end
      visited[key] = true
      walked[#walked + 1] = key
      node = node:prev_sibling()
    end
    for offset = #walked, 1, -1 do
      base = base + 1
      sibling_position[walked[offset]] = base
    end
    return base
  end
end

-- A table's replacement height and column widths must not depend on which of its rows
-- happened to intersect the viewport before tail positioning.
local function install_complete_table_rows()
  local View = require("render-markdown.request.view")
  local overlaps = View.overlaps
  function View:overlaps(node)
    local ranges = layout_ranges[self.buf]
    local kind = node:type()
    if ranges and (kind == "pipe_table_header" or kind == "pipe_table_row") then
      return row_in_range(node:start(), ranges)
    end
    return overlaps(self, node)
  end
end

local function install_table_gutter_tags()
  local renderer = require("render-markdown.render.markdown.table")
  local run = renderer.run
  function renderer:run()
    local context = self.context
    if not layout_ranges[context.buf] or vim.bo[context.buf].filetype ~= "ForgeHarness"
      or not vim.api.nvim_win_is_valid(context.win)
      or not vim.wo[context.win].statuscolumn:find("forge.nodes", 1, true) then return run(self) end
    local marks = self.marks:get()
    local first = #marks + 1
    run(self)
    for index = first, #marks do
      local mark = marks[index]
      if mark.replace or mark.opts.virt_lines then mark.table_gutter = true end
    end
  end
end

---Draw the gutter as part of the virtual table rows so it follows their source, not their anchor.
---@param buffer integer
---@param mark render.md.Mark
local function draw_table_gutter(buffer, mark)
  local lines = mark.replace or mark.opts.virt_lines
  local capture, last = require("forge.nodes").table_guide(buffer, mark.start_row)
  for index, line in ipairs(lines) do
    local ending = last and index == #lines and not mark.opts.virt_lines_above
    table.insert(line, 1, { capture and (ending and "╰ " or "│ ") or "  ", capture or "Normal" })
  end
  if mark.opts.virt_lines then mark.opts.virt_lines_leftcol = true end
end

--- Keeps a wrapped table row rendered while the cursor is on it.
--- render-markdown hides a wrapped row and draws it as virtual lines, then reveals the row's source
--- under the cursor because a hidden row has no cell to edit. The transcript is read, not edited,
--- and the reveal changes the row's height: every cursor move through a wide table then shifted
--- the text below it and moved the last row the scroll boundary allows.
local function install_cursor_independent_rows()
  local updater = require("render-markdown.core.ui").updater
  local hide = updater.hide
  function updater:hide(extmark, range)
    if not layout_ranges[self.buf] then return hide(self, extmark, range) end
    local mark = extmark:get()
    local replace = mark.replace
    -- The cursor-row reveal applies only to a mark flagged as a replacement.
    mark.replace = nil
    local hidden = hide(self, extmark, range)
    mark.replace = replace
    return hidden
  end
end

--- Renders a transcript one window height beyond each window, and renders again once a window
--- comes within half a window height of the rendered edge.
--- render-markdown renders ten rows beyond a window and waits for the window to leave that span.
--- A rendered row differs in height from its source, so a page or half-page scroll showed source
--- rows first and the text jumped when their render landed.
local function install_scroll_margin()
  local View = require("render-markdown.request.view")
  local env = require("render-markdown.lib.env")
  local interval = require("render-markdown.lib.interval")
  local new, contains = View.new, View.contains
  function View.new(buf)
    local view = new(buf)
    if not layout_ranges[buf] then return view end
    local rendered = {}
    for _, win in ipairs(env.buf.wins(buf)) do
      rendered[#rendered + 1] = env.range(buf, win, vim.api.nvim_win_get_height(win))
    end
    view.ranges = interval.coalesce(rendered)
    return view
  end
  function View:contains(win)
    if not layout_ranges[self.buf] then return contains(self, win) end
    local approached = env.range(self.buf, win, math.floor(vim.api.nvim_win_get_height(win) / 2))
    for _, range in ipairs(self.ranges) do
      if interval.contains(range, approached) then return true end
    end
    return false
  end
end

--- Lets render-markdown render the rows a scroll brought toward a window's edge.
--- A scroll that keeps the same messages near the window needs no new parser regions, but
--- render-markdown renders only the rows around the window, and nothing else tells it the window
--- moved when the cursor did not. `after_render` then waits for the rows this call renders.
--- A buffer whose first render is still parsing has nothing to follow yet: that render covers the
--- window once it runs, and an update before it would fix the buffer on render-markdown's defaults.
---@param buf integer
---@param win integer
function M.follow_view(buf, win)
  if not renderer_configured[buf] or not layout_ranges[buf]
    or not vim.api.nvim_win_is_valid(win) or vim.api.nvim_win_get_buf(win) ~= buf then return end
  if require("render-markdown.request.context").contains(buf, win) then return end
  local pending = render_pending[buf]
  if pending and pending.rendered ~= nil then
    render_pending[buf] = { epoch = pending.epoch, window = win, tick = vim.api.nvim_buf_get_changedtick(buf) }
  end
  require("render-markdown.core.ui").update(buf, win, "WinScrolled", false)
end

---Redraw the virtual table gutters when the transcript guide setting changes.
---@param buf integer
function M.refresh_guides(buf)
  if not renderer_configured[buf] then return end
  local pending = render_pending[buf]
  local win = pending and pending.window
  if not win or not vim.api.nvim_win_is_valid(win) or vim.api.nvim_win_get_buf(win) ~= buf then
    win = vim.fn.win_findbuf(buf)[1]
  end
  if win then require("render-markdown.core.ui").update(buf, win, "TranscriptGuides", true) end
end

--- Removes render-markdown extmarks that fall outside designated markdown ranges.
---@param buf integer Target buffer number.
---@param range_list ForgeMarkdownRange[] Array of range boundaries.
local function prune_extmarks(buf, range_list)
  local ok, ui = pcall(require, "render-markdown.core.ui")
  if not ok or not ui.ns then return end
  perf.trace("harness", "ui.markdown.prune", { buf = buf, count = #range_list }, function()
    for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(buf, ui.ns, 0, -1, {})) do
      if not row_in_range(mark[2], range_list) then pcall(vim.api.nvim_buf_del_extmark, buf, ui.ns, mark[1]) end
    end
  end)
end

--- Neovim hides a row's virtual lines together with its Markdown delimiter.
--- Keep the border below the last visible body row when Markdown hides the end fence.
local function align_card_footers(buf, ranges, markdown_namespace)
  for _, range in ipairs(ranges) do
    local footer = range.footer
    if footer then
      local row = range.after0 - 1
      while row > 0 do
        local marks = vim.api.nvim_buf_get_extmarks(buf, markdown_namespace, { row, 0 }, { row, -1 },
          { details = true, overlap = true })
        if not vim.iter(marks):any(function(mark)
          local opts = mark[4]
          return opts.conceal_lines and (mark[2] == row or opts.end_row > row or opts.end_col > 0)
        end) then break end
        row = row - 1
      end
      if row ~= footer.anchor then
        vim.api.nvim_buf_set_extmark(buf, footer.namespace, row, 0, { id = footer.id, virt_lines = footer.lines })
        footer.anchor = row
      end
    end
  end
end

--- Compress conventional four-space Rust indentation without editing the fenced source.
local function render_code_indent(buf, parser)
  vim.api.nvim_buf_clear_namespace(buf, code_indent_namespace, 0, -1)
  if vim.bo[buf].filetype ~= "ForgeHarness" then return end
  rust_fence_query = rust_fence_query or vim.treesitter.query.parse("markdown", [[
    ((fenced_code_block
      (info_string (language) @_language)
      (code_fence_content) @content) @fence
      (#eq? @_language "rust"))
  ]])
  for _, tree in ipairs(parser:trees()) do
    for _, match in rust_fence_query:iter_matches(tree:root(), buf, 0, -1) do
      local fence, content
      for capture, nodes in pairs(match) do
        local name = rust_fence_query.captures[capture]
        if name == "fence" then fence = nodes[1] end
        if name == "content" then content = nodes[1] end
      end
      if fence and content then
        local _, margin = fence:range()
        local first, _, after, final_column = content:range()
        if final_column > 0 then after = after + 1 end
        local lines = vim.api.nvim_buf_get_lines(buf, first, after, false)
        local minimum
        local indent_by_line = {}
        for index, line in ipairs(lines) do
          local spaces = line:sub(margin + 1):match("^( +)%S")
          if spaces then
            indent_by_line[index] = #spaces
            minimum = math.min(minimum or #spaces, #spaces)
          end
        end
        -- Leave existing two-space snippets alone, including deeper lines indented by four.
        if minimum == 4 then
          for index, indent in pairs(indent_by_line) do
            local hidden = math.floor(indent / 4) * 2
            local row = first + index - 1
            vim.api.nvim_buf_set_extmark(buf, code_indent_namespace, row, margin, {
              end_col = margin + hidden, conceal = "",
            })
          end
        end
      end
    end
  end
end

--- Clears markdown parser regions and rendered extmarks from a buffer.
---@param buf integer Target buffer number.
function M.clear(buf)
  render_epoch[buf] = (render_epoch[buf] or 0) + 1
  local pending = render_pending[buf]
  if pending then finish_render(buf, pending.epoch, false) end
  render_pending[buf] = nil
  layout_ranges[buf] = nil
  renderer_configured[buf] = nil
  local math_handler = package.loaded["markdown_math.display_handler"]
  if math_handler then math_handler.invalidate(buf) end
  if not vim.api.nvim_buf_is_valid(buf) then return end
  vim.api.nvim_buf_clear_namespace(buf, code_indent_namespace, 0, -1)
  vim.treesitter.stop(buf)
  local parser_ok, parser = pcall(vim.treesitter.get_parser, buf, "markdown")
  if parser_ok and parser then
    -- Neovim has no public setter for restricting a live buffer parser to transcript regions.
    ---@diagnostic disable-next-line: invisible
    pcall(parser.set_included_regions, parser, {})
  end
  local ui_ok, ui = pcall(require, "render-markdown.core.ui")
  if ui_ok and ui.ns then pcall(vim.api.nvim_buf_clear_namespace, buf, ui.ns, 0, -1) end
end

--- Fence labels and rules can span a whole window. Keep their virtual text inside a card.
local function clip_chunks(chunks, width)
  local clipped = {}
  for _, chunk in ipairs(chunks) do
    if width <= 0 then break end
    local text = chunk[1]
    local used = vim.fn.strdisplaywidth(text)
    if used > width then
      clipped[#clipped + 1] = { require("forge.render.display_text").take_prefix(text, width).prefix, chunk[2] }
      break
    end
    clipped[#clipped + 1] = chunk
    width = width - used
  end
  return clipped
end

--- Fit window-wide decorations to the content area after the card's inline border.
local function fit_frame_mark(buf, mark, frame)
  local options = mark.opts
  options.hl_eol = nil
  if options.virt_text then
    local column = options.virt_text_win_col
    if not column then
      column = 0
      if mark.start_col > 0 then
        local text = vim.api.nvim_buf_get_lines(buf, mark.start_row, mark.start_row + 1, false)[1]
        column = vim.fn.strdisplaywidth(text:sub(1, mark.start_col), frame.indent)
      elseif options.virt_text_pos == "overlay" then
        options.virt_text_win_col = frame.indent
      end
    else
      options.virt_text_win_col = frame.indent + column
    end
    options.virt_text = clip_chunks(options.virt_text, frame.width - column)
  end
  for index, line in ipairs(options.virt_lines or {}) do
    options.virt_lines[index] = clip_chunks(line, frame.width)
    table.insert(options.virt_lines[index], 1, { string.rep(" ", frame.indent), "Normal" })
  end
end

--- Configures Tree-sitter regions and triggers markdown rendering for specified buffer ranges.
---@param buf integer Target buffer number.
---@param win integer? Target window handle.
---@param range_list ForgeMarkdownRange[] Array of zero-based line ranges.
function M.render(buf, win, range_list)
  if #range_list == 0 then
    M.clear(buf)
    return
  end
  if renderer_incompatible or not (win and vim.api.nvim_win_is_valid(win)) then return end
  local ok, render_markdown = pcall(require, "render-markdown")
  if not ok or type(render_markdown.render) ~= "function" then return end
  local replacements
  if not layout_handlers then
    local loaded, module = pcall(require, "render-markdown.lib.replacements")
    if not loaded or type(module) ~= "table" or type(module.resolve) ~= "function" then
      renderer_incompatible = true
      vim.notify(
        "Harness needs a newer version of render-markdown.nvim.\n"
          .. "Run :Lazy update render-markdown.nvim, then restart Neovim.",
        vim.log.levels.WARN,
        { title = "ForgeHarness" }
      )
      return
    end
    replacements = module
  end
  if not ensure_language() then return end
  render_markdown.setup()
  local parser_ok, parser = pcall(vim.treesitter.get_parser, buf, "markdown")
  if not parser_ok or not parser then return end
  perf.trace("harness", "ui.markdown.regions", { buf = buf, count = #range_list }, function()
    -- Preserve source coordinates while excluding non-Markdown and folded transcript content.
    local regions = parser_region_list(range_list)
    ---@diagnostic disable-next-line: invisible
    pcall(parser.set_included_regions, parser, regions)
    -- An annotation edit can shift included ranges without invalidating the Markdown tree.
    -- Recompute injections in case the edit interrupted parsing before their trees were built.
    if vim.iter(range_list):any(function(range) return range.continues_region or range.annotation end) then
      parser:invalidate()
    end
  end)
  local epoch = (render_epoch[buf] or 0) + 1
  render_epoch[buf] = epoch
  local previous = render_pending[buf]
  render_pending[buf] = { epoch = epoch, window = win, tick = vim.api.nvim_buf_get_changedtick(buf),
    done = previous and previous.done }
  layout_ranges[buf] = range_list
  if not render_observer_installed then
    local state = require("render-markdown.state")
    local on_render = state.on.render
    state.on.render = function(context)
      on_render(context)
      local pending = render_pending[context.buf]
      local ranges = layout_ranges[context.buf]
      if pending and pending.tick == vim.api.nvim_buf_get_changedtick(context.buf)
        and ranges and ranges[#ranges] and ranges[#ranges].annotation then
        align_card_footers(context.buf, layout_ranges[context.buf], require("render-markdown.core.ui").ns)
      end
      if not pending or pending.rendered ~= nil or pending.window ~= context.win then return end
      finish_render(context.buf, pending.epoch,
        vim.api.nvim_buf_get_changedtick(context.buf) == pending.tick)
    end
    render_observer_installed = true
  end
  local function after_parse()
    if render_epoch[buf] ~= epoch or not vim.api.nvim_buf_is_valid(buf)
      or not vim.api.nvim_win_is_valid(win) or vim.api.nvim_win_get_buf(win) ~= buf then
      finish_render(buf, epoch, false)
      return
    end
    local highlight_ok, highlight_error = pcall(perf.trace, "harness", "ui.markdown.highlight", { buf = buf }, function()
      local query = transcript_highlight_query()
      vim.treesitter.highlighter.new(parser, query and { queries = { markdown = query } } or nil)
      render_code_indent(buf, parser)
    end)
    if not highlight_ok then
      if not failed then
        failed = true
        vim.notify("Harness markdown highlighting failed: " .. tostring(highlight_error), vim.log.levels.WARN, { title = "ForgeHarness" })
      end
      finish_render(buf, epoch, false)
      return
    end
    local conceallevel = vim.api.nvim_get_option_value("conceallevel", { scope = "local", win = win })
    local concealcursor = vim.api.nvim_get_option_value("concealcursor", { scope = "local", win = win })
    local function handler(base)
      return { parse = function(context)
        return perf.trace("harness", "ui.markdown.parse", { buf = context.buf }, function()
          -- Node identities are only stable within one parse of the tree.
          sibling_position = {}
          local marks = base.parse(context)
          local ranges = layout_ranges[context.buf]
          if not ranges then return marks end
          local visible = {}
          local heading_width_delta = {}
          local annotation
          if ranges[#ranges] and ranges[#ranges].annotation then
            local root_row = context.root:start()
            for index = #ranges, 1, -1 do
              local range = ranges[index]
              if not range.annotation then break end
              if root_row >= range.first0 and root_row < range.after0 then annotation = range break end
            end
          end
          for _, source_mark in ipairs(marks) do
            for _, range in ipairs(ranges) do
              -- Incremental trees can retain deleted list items at a shortened region's boundary.
              -- A source fence interrupted by a card can produce a background mark for
              -- every intervening row. Only the card's own parse may paint those rows.
              if (annotation == range or not annotation and not range.annotation)
                and source_mark.start_row >= range.first0 and source_mark.start_row < range.after0 then
                local shift = math.max(0, (range.indent or 2) - 2)
                local padding = math.max(0, (range.indent or 2) - 2 - (range.source_indent or 0))
                local options = source_mark.opts
                local clipped = options.end_row and options.end_row >= range.after0
                local shifted = options.virt_text_win_col and shift or 0
                local padded = padding > 0 and options.virt_lines ~= nil
                local heading_icon = range.heading_icons and range.heading_icons[source_mark.start_row]
                local replace_icon = heading_icon and source_mark.conceal == "head_icon" and options.virt_text_pos == "inline"
                if replace_icon then
                  -- Keep the conceal range and adjust the heading box to fit the fold icon.
                  heading_width_delta[source_mark.start_row] =
                    vim.fn.strdisplaywidth(heading_icon) - vim.fn.strdisplaywidth(options.virt_text[1][1])
                elseif source_mark.conceal == "head_background" and options.virt_text_win_col then
                  shifted = shifted + (heading_width_delta[source_mark.start_row] or 0)
                end
                -- Most marks pass through unchanged, and only a mark that is rewritten needs its
                -- own copy; copying every mark of every parse dominated this handler.
                local mark = source_mark
                local framed = range.frame and (options.virt_text or options.virt_lines or options.hl_eol)
                local table_gutter = source_mark.table_gutter
                if clipped or shifted ~= 0 or padded or framed or replace_icon or table_gutter then
                  mark = vim.deepcopy(source_mark)
                  if clipped then mark.opts.end_row, mark.opts.end_col = range.after0, 0 end
                  if replace_icon then
                    -- Anchor at the visible title so the icon inherits its background and selection.
                    visible[#visible + 1] = {
                      conceal = mark.conceal, modes = mark.modes,
                      start_row = mark.start_row, start_col = mark.opts.end_col,
                      opts = { virt_text = { { heading_icon } }, virt_text_pos = "inline",
                        hl_mode = "combine", priority = mark.opts.priority },
                    }
                    mark.opts.virt_text, mark.opts.virt_text_pos = nil, nil
                  end
                  if shifted ~= 0 then mark.opts.virt_text_win_col = mark.opts.virt_text_win_col + shifted end
                  if framed then fit_frame_mark(context.buf, mark, range.frame) end
                  if padded then
                    for _, line in ipairs(mark.opts.virt_lines) do
                      table.insert(line, 1, { string.rep(" ", padding), "Normal" })
                    end
                  end
                  if table_gutter then draw_table_gutter(context.buf, mark) end
                end
                visible[#visible + 1] = mark
                break
              end
            end
          end
          return visible
        end)
      end }
    end
    if not cursor_attached[buf] then
      cursor_attached[buf] = true
      vim.api.nvim_create_autocmd({ "CursorMoved", "CursorMovedI", "ModeChanged", "BufEnter" }, {
        buffer = buf,
        callback = function(event)
          if not layout_ranges[buf] or vim.api.nvim_get_current_buf() ~= buf then return end
          require("render-markdown.core.ui").update(buf, vim.api.nvim_get_current_win(), event.event, false)
        end,
      })
      vim.api.nvim_create_autocmd("BufWipeout", {
        buffer = buf,
        once = true,
        callback = function() cursor_attached[buf] = nil end,
      })
    end
    if not layout_handlers then
      install_final_replacement_anchor(replacements)
      install_linear_sibling_count()
      install_complete_table_rows()
      install_table_gutter_tags()
      install_cursor_independent_rows()
      install_scroll_margin()
      local state = require("render-markdown.state")
      -- A handler the editor configured wins; otherwise `markdown_math` converts math when the
      -- editor provides it, and render-markdown's built-in handler renders it unconverted.
      local math_handler = require("forge.integrations.markdown_math").module("display_handler")
      local math_handler_by_language = math_handler and { markdown = math_handler, latex = math_handler.latex } or {}
      for _, language in ipairs({ "markdown", "markdown_inline", "latex" }) do
        state.custom_handlers[language] = handler(state.custom_handlers[language]
          or math_handler_by_language[language]
          or require("render-markdown.handler." .. language))
      end
      vim.api.nvim_create_autocmd("BufWipeout", { callback = function(event)
        layout_ranges[event.buf] = nil
        renderer_configured[event.buf] = nil
        local pending = render_pending[event.buf]
        if pending then finish_render(event.buf, pending.epoch, false) end
        render_pending[event.buf] = nil
      end })
      layout_handlers = true
    end
    renderer_configured[buf] = true
    local render_ok, render_error = pcall(perf.trace, "harness", "ui.markdown.render", { buf = buf }, function()
      return render_markdown.render({
        buf = buf,
        win = win,
        config = {
          enabled = true,
          render_modes = true,
          debounce = 0,
          -- The transcript is read, not edited, so the cursor row stays rendered like every other row.
          anti_conceal = { enabled = false },
          completions = { lsp = { enabled = false } },
          sign = { enabled = false },
          pipe_table = vim.bo[buf].filetype == "ForgeHarness" and { head = "RenderMarkdownTableRow" } or nil,
          win_options = {
            conceallevel = { default = conceallevel, rendered = 3 },
            concealcursor = { default = concealcursor, rendered = "nvic" },
          },
          on = { render = function() prune_extmarks(buf, layout_ranges[buf] or {}) end },
        },
      })
    end)
    if render_ok then
      prune_extmarks(buf, range_list)
    elseif not failed then
      failed = true
      vim.notify("Harness markdown rendering failed: " .. tostring(render_error), vim.log.levels.WARN, { title = "ForgeHarness" })
    end
    if not render_ok then finish_render(buf, epoch, false) end
  end
  parser:parse(true, function(parse_error)
    if parse_error then
      if not failed then
        failed = true
        vim.notify("Harness markdown parsing failed: " .. tostring(parse_error), vim.log.levels.WARN, { title = "ForgeHarness" })
      end
      finish_render(buf, epoch, false)
      return
    end
    after_parse()
  end)
end

return M
