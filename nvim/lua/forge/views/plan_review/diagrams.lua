local M = {}
local terminal = require("forge.render.terminal_image")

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
---@field failed? boolean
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
  local cell_width, cell_height = 8, 16
  local active, probe_request
  local queue_refresh

  local function browse(diagram)
    local failure = require("forge.views.plan_review.flow_browser").open(diagram.title, diagram.image.png)
    if failure and notice then notice(failure) end
  end

  local function clear(diagram)
    if diagram.image then terminal.remove(diagram.image) end
    diagram.placement = {}
  end

  local function render(diagram)
    local function complete(png, failure)
      active = nil
      if closed then return end
      if diagrams[diagram.id] ~= diagram then queue_refresh() return end
      local width, height
      if png then width, height = png_size(png) end
      if width and width > 0 and height > 0 then
        diagram.image = { png = png, width = width, height = height }
        dirty = true
        if diagram.browse_requested then browse(diagram) end
      else
        diagram.failed = true
        if notice then notice("Mermaid diagram: " .. (failure and failure ~= "" and failure or "renderer did not return a PNG")) end
      end
      diagram.browse_requested = nil
      queue_refresh()
    end
    local executable = require("forge.builder").binary_path()
    local ok, process = pcall(vim.system, { executable, "render-plan-flow" }, {
      stdin = diagram.source, stdout = true, stderr = true,
    }, function(result)
      vim.schedule(function() complete(result.code == 0 and result.stdout or nil, vim.trim(result.stderr or "")) end)
    end)
    if ok then active = process else complete(nil, tostring(process)) end
  end

  local function measure()
    if not supported then return end
    terminal.measure(function(width, height)
      if closed or not supported or (width == cell_width and height == cell_height) then return end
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
    if not next(windows) then
      for _, diagram in pairs(diagrams) do clear(diagram) end
      return
    end
    local needed
    for _, diagram in pairs(diagrams) do
      local image = diagram.image
      local width, height
      if diagram.first and columns > 0 then
        if image then
          width = math.min(columns, math.ceil(image.width / cell_width))
          height = math.ceil(width * cell_width * image.height / image.width / cell_height)
        elseif not (active or diagram.failed) and (not needed or diagram.first < needed.first) then
          for _, view in pairs(windows) do
            if view.top <= diagram.last and view.bottom >= diagram.first then needed = diagram break end
          end
        end
      end
      dirty = dirty or diagram.columns ~= width or diagram.rows ~= height
      diagram.columns, diagram.rows = width, height
    end

    if dirty then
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
    end

    for _, diagram in pairs(diagrams) do
      local painted = {}
      if diagram.rows then
        for window, view in pairs(windows) do
          local visible = placement(window, view, diagram)
          if visible then
            if not vim.deep_equal(diagram.placement[window], visible) then
              if diagram.placement[window] then terminal.remove(diagram.image, window) end
              terminal.place(diagram.image, window, visible)
            end
            painted[window] = visible
          end
        end
      end
      for window in pairs(diagram.placement) do
        if not painted[window] then terminal.remove(diagram.image, window) end
      end
      if not next(painted) then clear(diagram) else diagram.placement = painted end
    end
    if needed then render(needed) end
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
    if active then pcall(active.kill, active, 15) end
    for _, diagram in pairs(diagrams) do clear(diagram) end
    vim.api.nvim_del_augroup_by_id(group)
    if vim.api.nvim_buf_is_valid(buffer) then
      vim.api.nvim_buf_clear_namespace(buffer, namespace, 0, -1)
      pcall(vim.api.nvim_buf_del_user_command, buffer, "ForgePlanDiagramSource")
    end
  end

  vim.api.nvim_create_autocmd({ "WinScrolled", "WinClosed", "WinEnter", "TabEnter", "BufWinLeave", "BufWinEnter" }, {
    group = group, callback = queue_refresh,
  })
  vim.api.nvim_create_autocmd("VimResized", { group = group, callback = function() measure() queue_refresh() end })
  vim.api.nvim_create_autocmd({ "UIEnter", "UILeave" }, { group = group, callback = function()
    for _, diagram in pairs(diagrams) do clear(diagram) end
    supported, probe_request, dirty = nil, nil, true
    queue_refresh()
  end })
  vim.api.nvim_create_autocmd("BufWipeout", { group = group, buffer = buffer, callback = close })
  vim.api.nvim_create_autocmd("VimLeavePre", { group = group, callback = close })
  vim.api.nvim_buf_create_user_command(buffer, "ForgePlanDiagramSource", function()
    showing, dirty = not showing, true
    if showing then
      for _, diagram in pairs(diagrams) do diagram.failed = nil end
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
      if diagram.image then browse(diagram) else diagram.browse_requested = true queue_refresh() end
    end,
    close = close,
  }
end

return M
