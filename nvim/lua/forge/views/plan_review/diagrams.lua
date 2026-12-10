local M = {}
local terminal = require("forge.render.terminal_image")
---@alias ForgePlanDiagramRedraw fun(window: integer)
---@type table<integer, fun(window: integer): ForgePlanDiagramRedraw?>
local before_redraw = {}
---@type table<integer, ForgePlanDiagramRedraw>
local redraw_window = {}

vim.api.nvim_set_decoration_provider(vim.api.nvim_create_namespace("forge.plan_review.diagrams.redraw"), {
  on_win = function(_, window, buffer)
    local callback = before_redraw[buffer]
    if callback then redraw_window[window] = callback(window) end
    return false
  end,
  on_end = function()
    for window, callback in pairs(redraw_window) do
      redraw_window[window] = nil
      callback(window)
    end
  end,
})

---@class ForgePlanDiagramGrid
---@field cell_width integer Cell width in pixels
---@field cell_height integer Cell height in pixels
---@field max_columns integer Available text columns

---@class ForgePlanDiagram
---@field id string Flow heading's source block id
---@field source string Mermaid source
---@field title string Flow heading text
---@field browse_requested? boolean Open the image on successful render
---@field first? integer Opening fence row, zero-based
---@field last? integer Closing fence row, zero-based
---@field anchor? integer First diagram body row, zero-based
---@field anchor_column? integer Byte length of the first diagram body row
---@field last_column? integer Byte length of the closing fence row
---@field image? ForgeTerminalImage
---@field image_grid? ForgePlanDiagramGrid
---@field failed_grid? ForgePlanDiagramGrid
---@field browser_png? string Natural-size PNG for the browser
---@field columns? integer Columns reserved for the image
---@field rows? integer Rows reserved for the image
---@field placement table<integer, ForgeTerminalPlacement> Screen placements by window

local function viewport(window)
  local info = vim.fn.getwininfo(window)[1]
  local view = vim.api.nvim_win_call(window, vim.fn.winsaveview)
  return {
    row = info.winrow + (vim.wo[window].winbar ~= "" and 1 or 0),
    column = info.wincol + info.textoff + 1,
    rows = vim.api.nvim_win_get_height(window),
    columns = info.width - info.textoff - 2,
    top = view.topline - 1,
    bottom = info.botline - 1,
    fill = view.topfill,
    skip = view.skipcol,
    saved = view,
  }
end

local function placement(window, view, diagram)
  if diagram.anchor < view.top then return end
  local distance = view.fill
  if diagram.anchor > view.top then
    local height = vim.api.nvim_win_text_height(window, {
      start_row = view.top, start_vcol = view.skip, end_row = diagram.anchor, end_vcol = 0,
      max_height = view.rows + diagram.rows,
    })
    if height.end_row < diagram.anchor then return end
    distance = distance + height.all
  end
  local start = distance - diagram.rows
  local first, last = math.max(0, start), math.min(view.rows, distance)
  if first >= last then return end
  return { row = view.row + first, column = view.column, rows = diagram.rows, columns = diagram.columns,
    clip_above = first - start, visible_rows = last - first }
end

local function png_size(png)
  if png:sub(1, 8) ~= "\137PNG\r\n\26\n" or png:sub(13, 16) ~= "IHDR" or #png < 24 then return end
  local function dimension_at(offset)
    local first, second, third, fourth = png:byte(offset, offset + 3)
    return ((first * 256 + second) * 256 + third) * 256 + fourth
  end
  return dimension_at(17), dimension_at(21)
end

---@param diagram ForgePlanDiagram
---@param grid ForgePlanDiagramGrid
local function fits_grid(diagram, grid)
  local image, previous = diagram.image, diagram.image_grid
  if not (image and previous) or previous.cell_width ~= grid.cell_width or previous.cell_height ~= grid.cell_height then
    return false
  end
  local columns = image.width / grid.cell_width
  -- An image at the previous limit may have been fitted down and can grow in a wider window.
  return columns <= grid.max_columns and (grid.max_columns <= previous.max_columns or columns < previous.max_columns)
end

--- Find the Flows section's authored fences and map complete blocks into the review buffer.
local function project(source, projection, previous)
  local diagram_list, records = {}, {}
  for _, record in ipairs(projection.source_record_list) do records[record.source_index] = record.row end
  local first, heading
  for index, row in ipairs(source) do
    if not row.block:match("^plan:metadata:flows:%d+$") then
      first, heading = nil, nil
    elseif not first and row.text:match("^## ") then
      heading = row
    elseif not first and row.text:match("^```mermaid%s*$") then
      first = index
    elseif first and row.text:match("^```%s*$") then
      local lines = {}
      local first_row = records[first]
      local contiguous = first_row ~= nil and index > first + 1
      for body = first + 1, index - 1 do
        lines[#lines + 1] = source[body].text
        contiguous = contiguous and records[body] == first_row + body - first
      end
      contiguous = contiguous and records[index] == first_row + index - first
      local text = table.concat(lines, "\n")
      local id = heading and heading.block or source[first].block
      local diagram = previous[id]
      if not diagram or diagram.source ~= text then diagram = { id = id, source = text, placement = {} } end
      diagram.title = heading and heading.text:sub(4) or "Mermaid flow"
      diagram.first, diagram.last, diagram.anchor = nil, nil, nil
      if contiguous then
        diagram.first, diagram.last, diagram.anchor = first_row, records[index], records[first + 1]
        diagram.anchor_column = #projection.line_list[diagram.anchor + 1]
        diagram.last_column = #projection.line_list[diagram.last + 1]
      end
      diagram_list[id] = diagram
      first = nil
    end
  end
  return diagram_list
end

--- Own the presentation and renderer jobs for one PlanReview buffer.
---@param buffer integer PlanReview buffer
---@param notice? fun(message: string) View error reporting callback
---@return { update: fun(source: table[], projection: table), open: fun(fold_id: string), close: fun() }
function M.attach(buffer, notice)
  local namespace = vim.api.nvim_create_namespace("forge.plan_review.diagrams")
  local group = vim.api.nvim_create_augroup("ForgePlanDiagrams" .. buffer, { clear = true })
  local diagrams = {}
  local showing, supported, closed = true, nil, false
  local dirty, scheduled = false, false
  local cell_width, cell_height
  local active, probe_request, measurement
  ---@type ForgePlanDiagramGrid?
  local grid
  local queue_refresh
  local drawn_viewports = {}
  ---@type table<integer, integer>
  local cursor_row_by_window = {}

  local function browse(diagram)
    local failure = require("forge.views.plan_review.flow_browser").open(diagram.title, diagram.browser_png)
    if failure and notice then notice(failure) end
  end

  local function clear(diagram)
    if diagram.image then terminal.remove(diagram.image) end
    diagram.placement = {}
  end

  local function suspend_window(window)
    drawn_viewports[window] = nil
    for _, diagram in pairs(diagrams) do
      if diagram.placement[window] then
        terminal.remove(diagram.image, window)
        diagram.placement[window] = nil
      end
    end
  end

  local function paint_window(window, view)
    for _, diagram in pairs(diagrams) do
      local visible = diagram.rows and grid and fits_grid(diagram, grid) and placement(window, view, diagram)
        or nil
      local previous = diagram.placement[window]
      if not vim.deep_equal(previous, visible) then
        if previous then terminal.remove(diagram.image, window) end
        if visible then terminal.place(diagram.image, window, visible) end
        diagram.placement[window] = visible
      end
    end
    drawn_viewports[window] = view
    cursor_row_by_window[window] = cursor_row_by_window[window] or view.saved.lnum - 1
  end

  local function paint_redrawn_window(window)
    paint_window(window, viewport(window))
  end

  local function skip_concealed_rows()
    local window = vim.api.nvim_get_current_win()
    local cursor = vim.fn.getcurpos()
    local row = cursor[2] - 1
    local previous = cursor_row_by_window[window]
    cursor_row_by_window[window] = row
    if not (showing and supported and drawn_viewports[window] and vim.wo[window].conceallevel >= 2) then return end
    local mode = vim.fn.mode()
    if mode == "V" or mode == "\22" then mode = "v" end
    if not vim.wo[window].concealcursor:find(mode, 1, true) then return end

    for _, diagram in pairs(diagrams) do
      local first, last, anchor = diagram.first, diagram.last, diagram.anchor
      if diagram.rows and first and last and anchor and row >= first and row <= last and row ~= anchor then
        -- The body anchor is the visible row for this image. Enter it once, then leave the fence
        -- on the same side as the next movement. Keep it reachable when scrolling a tall image.
        local destination = anchor
        if previous == anchor then
          local outside = row < anchor and first - 1 or last + 1
          if outside >= 0 and outside < vim.api.nvim_buf_line_count(buffer) then destination = outside end
        end
        local column = math.max(1, vim.fn.virtcol2col(window, destination + 1, cursor[5]))
        vim.fn.cursor({ destination + 1, column, 0, cursor[5] })
        cursor_row_by_window[window] = destination
        return
      end
    end
  end

  ---@param diagram ForgePlanDiagram
  ---@param target? ForgePlanDiagramGrid Inline geometry, or nil for the browser
  local function render(diagram, target)
    local function complete(png, failure)
      active = nil
      if closed then return end
      if diagrams[diagram.id] ~= diagram or (target and target ~= grid) then queue_refresh() return end
      local width, height
      if png then width, height = png_size(png) end
      if not target then diagram.browse_requested = nil end
      if width and height and width > 0 and height > 0
        and (not target or (width % target.cell_width == 0 and height % target.cell_height == 0
          and width / target.cell_width <= target.max_columns)) then
        if target then
          clear(diagram)
          diagram.image = { png = png, width = width, height = height }
          diagram.image_grid = target
          dirty = true
        else
          diagram.browser_png = png
          browse(diagram)
        end
      else
        if target then diagram.failed_grid = target end
        local reason = width and "renderer returned an invalid diagram size" or "renderer did not return a PNG"
        if notice then notice("Mermaid diagram: " .. (failure and failure ~= "" and failure or reason)) end
      end
      queue_refresh()
    end
    local executable = require("forge.builder").binary_path()
    local command = { executable, "render-plan-flow" }
    if target then
      vim.list_extend(command, { "--cell-width", tostring(target.cell_width), "--cell-height", tostring(target.cell_height),
        "--max-columns", tostring(target.max_columns) })
    end
    local ok, process = pcall(vim.system, command, {
      stdin = diagram.source, stdout = true, stderr = true,
    }, function(result)
      vim.schedule(function() complete(result.code == 0 and result.stdout or nil, vim.trim(result.stderr or "")) end)
    end)
    if ok then active = process else complete(nil, tostring(process)) end
  end

  local function measure()
    if not supported then return end
    local request = {}
    measurement = request
    terminal.measure(function(width, height)
      if closed or measurement ~= request then return end
      measurement = nil
      width, height = width or cell_width or 8, height or cell_height or 16
      if width == cell_width and height == cell_height then return end
      cell_width, cell_height, dirty = width, height, true
      queue_refresh()
    end)
  end

  local function refresh()
    if closed or not vim.api.nvim_buf_is_valid(buffer) then return end
    if not active then
      for _, diagram in pairs(diagrams) do
        if diagram.browse_requested then render(diagram) break end
      end
    end
    if not showing or not next(diagrams) then
      for _, diagram in pairs(diagrams) do clear(diagram) end
      drawn_viewports = {}
      if dirty then vim.api.nvim_buf_clear_namespace(buffer, namespace, 0, -1) dirty = false end
      return
    end
    if supported == nil and not probe_request then
      local request = {}
      probe_request = request
      terminal.probe(function(available)
        if closed or probe_request ~= request then return end
        supported, probe_request = available, nil
        if supported then measure() queue_refresh() end
      end)
    end
    if not supported then
      if dirty then vim.api.nvim_buf_clear_namespace(buffer, namespace, 0, -1) dirty = false end
      return
    end

    local windows, columns = {}, math.huge
    for _, window in ipairs(vim.api.nvim_tabpage_list_wins(0)) do
      if vim.api.nvim_win_get_buf(window) == buffer and vim.api.nvim_win_get_config(window).relative == ""
        and vim.wo[window].conceallevel > 1 then
        local view = viewport(window)
        windows[window] = view
        columns = math.min(columns, view.columns)
      end
    end
    for window in pairs(drawn_viewports) do
      if not windows[window] then suspend_window(window) end
    end
    if not next(windows) or not cell_width or not cell_height then return end
    if not grid or grid.cell_width ~= cell_width or grid.cell_height ~= cell_height or grid.max_columns ~= columns then
      grid = { cell_width = cell_width, cell_height = cell_height, max_columns = columns }
    end
    local needed
    for _, diagram in pairs(diagrams) do
      local width, height
      if diagram.first and columns > 0 then
        if fits_grid(diagram, grid) then
          width = diagram.image.width / cell_width
          height = diagram.image.height / cell_height
        elseif diagram.failed_grid ~= grid then
          -- Keep the scroll position inside the virtual rows while their replacement renders.
          width, height = diagram.columns, diagram.rows
          if not active and (not needed or diagram.first < needed.first) then
            for _, view in pairs(windows) do
              if view.top <= diagram.last and view.bottom >= diagram.first then needed = diagram break end
            end
          end
        end
      end
      dirty = dirty or diagram.columns ~= width or diagram.rows ~= height
      diagram.columns, diagram.rows = width, height
    end

    if dirty then
      for window in pairs(drawn_viewports) do suspend_window(window) end
      vim.api.nvim_buf_clear_namespace(buffer, namespace, 0, -1)
      for _, diagram in pairs(diagrams) do
        if diagram.rows then
          local lines = {}
          for index = 1, diagram.rows do lines[index] = {} end
          -- Markdown can hide the delimiters, so keep the virtual rows on a body row.
          vim.api.nvim_buf_set_extmark(buffer, namespace, diagram.first, 0, { conceal_lines = "", priority = 200 })
          vim.api.nvim_buf_set_extmark(buffer, namespace, diagram.anchor + 1, 0, {
            end_row = diagram.last, end_col = diagram.last_column, conceal_lines = "", priority = 200,
          })
          vim.api.nvim_buf_set_extmark(buffer, namespace, diagram.anchor, 0, {
            end_col = diagram.anchor_column, conceal = "", virt_lines = lines, virt_lines_above = true, priority = 200,
          })
        end
      end
      dirty = false
      for window, view in pairs(windows) do
        vim.api.nvim_win_call(window, function() vim.fn.winrestview(view.saved) end)
      end
      -- Read geometry after Neovim has applied the new virtual lines.
      vim.cmd.redraw()
      for window in pairs(windows) do windows[window] = viewport(window) end
      if not needed and not active then queue_refresh() end
    end

    for window, view in pairs(windows) do paint_window(window, view) end
    if needed then render(needed, grid) end
  end

  queue_refresh = function()
    if closed or scheduled then return end
    scheduled = true
    vim.schedule(function()
      scheduled = false
      refresh()
    end)
  end

  local function close()
    if closed then return end
    closed = true
    before_redraw[buffer] = nil
    if active then pcall(active.kill, active, 15) end
    for _, diagram in pairs(diagrams) do clear(diagram) end
    vim.api.nvim_del_augroup_by_id(group)
    if vim.api.nvim_buf_is_valid(buffer) then
      vim.api.nvim_buf_clear_namespace(buffer, namespace, 0, -1)
      pcall(vim.api.nvim_buf_del_user_command, buffer, "ForgePlanDiagramSource")
    end
  end

  before_redraw[buffer] = function(window)
    local previous = drawn_viewports[window]
    if not previous then return end
    local current = viewport(window)
    local reflow = dirty or current.rows ~= previous.rows or current.columns ~= previous.columns
    if reflow or current.top ~= previous.top or current.fill ~= previous.fill or current.skip ~= previous.skip
      or current.row ~= previous.row or current.column ~= previous.column then
      -- WezTerm moves image cells during the redraw and deletes them at their original coordinates.
      suspend_window(window)
      if reflow then queue_refresh() else return paint_redrawn_window end
    end
  end

  vim.api.nvim_create_autocmd("CursorMoved", { group = group, buffer = buffer, callback = skip_concealed_rows })
  vim.api.nvim_create_autocmd("WinClosed", { group = group, callback = function(event)
    local window = tonumber(event.match)
    if window then cursor_row_by_window[window] = nil end
    queue_refresh()
  end })
  vim.api.nvim_create_autocmd({ "WinScrolled", "WinEnter", "TabEnter", "BufWinLeave", "BufWinEnter" }, {
    group = group, callback = queue_refresh,
  })
  vim.api.nvim_create_autocmd("VimResized", { group = group, callback = function() measure() queue_refresh() end })
  vim.api.nvim_create_autocmd({ "UIEnter", "UILeave" }, { group = group, callback = function()
    for _, diagram in pairs(diagrams) do clear(diagram) end
    supported, probe_request, measurement, grid, cell_width, cell_height, dirty = nil, nil, nil, nil, nil, nil, true
    queue_refresh()
  end })
  vim.api.nvim_create_autocmd("BufWipeout", { group = group, buffer = buffer, callback = close })
  vim.api.nvim_create_autocmd("VimLeavePre", { group = group, callback = close })
  vim.api.nvim_buf_create_user_command(buffer, "ForgePlanDiagramSource", function()
    showing, dirty = not showing, true
    if showing then
      for _, diagram in pairs(diagrams) do diagram.failed_grid = nil end
    end
    queue_refresh()
  end, { desc = "Toggle Mermaid source in PlanReview" })

  return {
    update = function(source, projection)
      local updated = project(source, projection, diagrams)
      for id, diagram in pairs(diagrams) do if updated[id] ~= diagram then clear(diagram) end end
      diagrams, dirty = updated, true
      queue_refresh()
    end,
    open = function(fold_id)
      local diagram = diagrams[fold_id]
      if not diagram then return end
      if diagram.browser_png then browse(diagram) else diagram.browse_requested = true queue_refresh() end
    end,
    close = close,
  }
end

return M
