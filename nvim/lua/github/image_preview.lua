local terminal = require("forge.render.terminal_image")
local M = {}
local namespace = vim.api.nvim_create_namespace("github.image_preview")

---@alias GithubPreviewLookup fun(text: string): GithubStagedImage[]
---@type table<integer, fun(lookup?: GithubPreviewLookup)>
local attached = {}

-- Only pass verified bytes to a decoder. A Markdown destination is never a filename.
local function converter(bytes)
  local format = bytes:sub(1, 3) == "\255\216\255" and "jpeg"
    or bytes:sub(1, 3) == "GIF" and "gif"
    or bytes:sub(9, 12) == "WEBP" and "webp"
  if not format then return end
  if vim.fn.executable("magick") == 1 then
    return { "magick", format .. ":-[0]", "-auto-orient", "png:-" }
  end
  if vim.fn.executable("ffmpeg") == 1 then
    return { "ffmpeg", "-v", "error", "-f", "image2pipe", "-i", "pipe:0", "-frames:v", "1",
      "-f", "image2pipe", "-vcodec", "png", "pipe:1" }
  end
end

---@param png string?
---@return ForgeTerminalImage?
local function decode(png)
  if not png or #png < 24 or png:sub(1, 8) ~= "\137PNG\r\n\26\n" or png:sub(13, 16) ~= "IHDR" then return end
  local function dimension(offset)
    local first, second, third, fourth = png:byte(offset, offset + 3)
    return ((first * 256 + second) * 256 + third) * 256 + fourth
  end
  local width, height = dimension(17), dimension(21)
  if width > 0 and height > 0 then return { png = png, width = width, height = height } end
end

---@param buffer integer
---@param lookup GithubPreviewLookup
local function references(buffer, lookup)
  local found, seen = {}, {}
  local function collect(row, source)
    for _, reference in ipairs(lookup(source)) do
      local key = row .. ":" .. reference.uri
      if not seen[key] then
        seen[key] = true
        found[#found + 1] = { row = row, reference = reference, key = key }
      end
    end
  end
  for index, line in ipairs(vim.api.nvim_buf_get_lines(buffer, 0, -1, false)) do
    if line:find("forge-image://", 1, true) or line:find("github.com/user-attachments/assets/", 1, true) then
      collect(index - 1, line)
    end
  end
  -- Rendered cards retain just the alt text and a URL mark in their owner's namespace.
  for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(buffer, -1, 0, -1, { details = true })) do
    local url = mark[4].url
    if url then collect(mark[2], url) end
  end
  return found
end

-- Continue the card's actual border chunks through the reserved image rows.
-- Plain descriptions and composer buffers have no frame.
local function frame(buffer, row, columns)
  local comments = vim.api.nvim_get_namespaces().ForgeDraftComments
  if comments then
    local left, right, edge
    for _, mark in ipairs(vim.api.nvim_buf_get_extmarks(buffer, comments, { row, 0 }, { row, -1 },
      { details = true, type = "virt_text" })) do
      local options = mark[4]
      if options.virt_text_pos == "inline" and mark[3] == 0 then left = options.virt_text[1] end
      if options.virt_text_win_col then right, edge = options.virt_text[1], options.virt_text_win_col end
    end
    if left and right then
      local indent = vim.fn.strdisplaywidth(left[1])
      if edge > indent and edge < columns then
        return { left, { string.rep(" ", edge - indent) }, right }, indent, math.max(1, edge - indent - 1)
      end
    end
  end
  return {}, 0, columns
end

local function paint(window, items)
  local info = vim.fn.getwininfo(window)[1]
  local view = vim.api.nvim_win_call(window, vim.fn.winsaveview)
  local top = view.topline - 1
  local height = vim.api.nvim_win_get_height(window)
  local origin = info.winrow + (vim.wo[window].winbar ~= "" and 1 or 0)
  for _, item in ipairs(items) do
    if item.row >= top - 1 and item.row < info.botline and vim.fn.foldclosed(item.row + 1) == -1 then
      local distance = view.topfill - item.total
      if item.row >= top then
        distance = view.topfill + vim.api.nvim_win_text_height(window, {
          start_row = top, start_vcol = view.skipcol, end_row = item.row,
        }).all
      end
      local start = distance + item.offset
      local first, last = math.max(0, start), math.min(height, start + item.rows)
      if first < last then
        terminal.place(item.image, window, {
          row = origin + first, column = info.wincol + info.textoff + item.indent, columns = item.columns,
          rows = item.rows, clip_above = first - start, visible_rows = last - first,
        })
      end
    end
  end
end

---@param buffer integer
function M.refresh(buffer)
  if attached[buffer] then attached[buffer]() end
end

---@param buffer integer
---@param lookup GithubPreviewLookup
function M.attach(buffer, lookup)
  if attached[buffer] then return attached[buffer](lookup) end
  local group = vim.api.nvim_create_augroup("GithubImagePreview" .. buffer, { clear = true })
  local cache, items, sources, images, painted, reserved = {}, {}, {}, {}, {}, {}
  local queued, dirty, closed, probing, supported = false, true, false, false, nil
  local cell_width, cell_height = 8, 16
  local active, process

  ---@param reference GithubStagedImage
  local function load(reference)
    active = reference
    local function finish(image, failure)
      if closed then return end
      active, process = nil, nil
      cache[reference.digest] = image or false
      if failure then require("forge.infra.notifications").error(failure, "Image preview") end
      M.refresh(buffer)
    end
    require("forge.lsp.source").read(reference.path, function(bytes, failure)
      if closed then return end
      if not bytes then return finish(nil, failure) end
      if vim.fn.sha256(bytes) ~= reference.digest then return finish(nil, "Attachment contents changed") end
      local image = decode(bytes)
      if image then return finish(image) end
      local command = converter(bytes)
      if not command then return finish(nil) end
      local ok, job = pcall(vim.system, command, { stdin = bytes, stdout = true, stderr = true },
        vim.schedule_wrap(function(result)
          finish(result.code == 0 and decode(result.stdout) or nil, result.code ~= 0 and result.stderr or nil)
        end))
      if ok then process = job else finish(nil, tostring(job)) end
    end)
  end

  local function clear()
    for _, image in pairs(images) do terminal.remove(image) end
    items, images, painted, reserved = {}, {}, {}, {}
  end

  local function update()
    queued = false
    if closed then return end
    if not vim.api.nvim_buf_is_loaded(buffer) then return clear() end
    -- Both the original Markdown and the projected card already show the alt text.
    if supported == false then return end
    local rebuild = dirty
    if dirty then
      sources, dirty = references(buffer, lookup), false
      local retained = {}
      for _, source in ipairs(sources) do
        local digest = source.reference.digest
        retained[digest] = cache[digest]
      end
      cache = retained
    end
    if #sources > 0 and supported == nil and not probing then
      probing = true
      terminal.probe(function(available)
        if closed then return end
        supported = available
        if not available then return end
        terminal.measure(function(width, height)
          cell_width, cell_height = width or 8, height or 16
          M.refresh(buffer)
        end)
      end)
    end
    local windows, columns, rows = {}, vim.o.columns, vim.o.lines
    for _, window in ipairs(vim.api.nvim_tabpage_list_wins(0)) do
      if vim.api.nvim_win_get_buf(window) == buffer then
        windows[window] = vim.api.nvim_win_call(window, vim.fn.winsaveview)
        columns = math.min(columns, vim.api.nvim_win_get_width(window) - vim.fn.getwininfo(window)[1].textoff)
        rows = math.min(rows, vim.api.nvim_win_get_height(window) - 1)
      end
    end
    if not supported or not next(windows) or columns < 1 or rows < 1 then
      if #items > 0 then
        clear()
        vim.api.nvim_buf_clear_namespace(buffer, namespace, 0, -1)
      end
      return
    end
    for _, item in ipairs(items) do
      for window in pairs(painted) do terminal.remove(item.image, window) end
    end
    local previous = images
    items, images, painted = {}, {}, windows
    local layout = {}
    for _, source in ipairs(sources) do
      local image = cache[source.reference.digest]
      if image then
        local line, indent, available = frame(buffer, source.row, columns)
        local scale = math.min(1, available * cell_width / image.width, rows * cell_height / image.height)
        local lines = layout[source.row] or {}
        layout[source.row] = lines
        local count = math.min(rows, math.ceil(scale * image.height / cell_height))
        local offset = #lines
        for _ = 1, count do lines[#lines + 1] = line end
        images[source.key] = previous[source.key] or { png = image.png, width = image.width, height = image.height }
        previous[source.key] = nil
        items[#items + 1] = { row = source.row, rows = count, offset = offset,
          indent = indent, columns = math.min(available, math.ceil(scale * image.width / cell_width)), image = images[source.key] }
      elseif image == nil and not active then
        load(source.reference)
      end
    end
    for _, image in pairs(previous) do terminal.remove(image) end
    for _, item in ipairs(items) do item.total = #layout[item.row] end
    if rebuild or not vim.deep_equal(layout, reserved) then
      reserved = layout
      vim.api.nvim_buf_clear_namespace(buffer, namespace, 0, -1)
      for row, lines in pairs(layout) do
        vim.api.nvim_buf_set_extmark(buffer, namespace, row, 0, { virt_lines = lines })
      end
    end
    for window, view in pairs(windows) do
      vim.api.nvim_win_call(window, function()
        vim.fn.winrestview(view)
        paint(window, items)
      end)
    end
  end

  local function queue()
    if not queued and not closed then
      queued = true
      vim.schedule(update)
    end
  end
  attached[buffer] = function(replacement)
    lookup, dirty = replacement or lookup, true
    queue()
  end
  vim.api.nvim_create_autocmd({ "TextChanged", "TextChangedI", "BufWinEnter" }, {
    group = group, buffer = buffer, callback = function() M.refresh(buffer) end,
  })
  vim.api.nvim_create_autocmd({ "WinScrolled", "WinResized", "WinClosed", "TabEnter", "BufWinLeave" }, {
    group = group, callback = function() if #sources > 0 then queue() end end,
  })
  vim.api.nvim_create_autocmd({ "BufWipeout", "VimLeavePre" }, {
    group = group, callback = function(event)
      if event.event == "BufWipeout" and event.buf ~= buffer then return end
      closed, attached[buffer] = true, nil
      if process then pcall(process.kill, process, 15) end
      clear()
      vim.api.nvim_del_augroup_by_id(group)
    end,
  })
  queue()
end

return M
