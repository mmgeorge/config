local M = {}

---Format an optional one-based source range as a name suffix.
---@param range? integer[]
---@return string
function M.line_suffix(range)
  if not range then return "" end
  local first, last = range[1], range[2]
  return ":" .. first .. (first ~= last and "-" .. last or "")
end

---Format the file and one-based line range shown on a diff card.
---@param path string
---@param range? integer[]
---@return string
function M.label(path, range)
  return vim.fs.basename(path) .. M.line_suffix(range)
end

---Format a selection in a rendered plan.
---@param first integer
---@param last integer
---@return string
function M.plan_label(first, last)
  if first == last then return "line " .. first end
  return ("lines %d-%d"):format(first, last)
end

---@class ForgeDiffExcerpt
---@field caption string
---@field excerpt string[]
---@field quote? string Selected text from a discussion rather than the source.

---@param metadata table
---@param offset integer
---@return integer? before
---@return integer? after
function M.coordinates(metadata, offset)
  local source = metadata.source_anchor
  if type(source) ~= "table" then return end
  local function line(range)
    return type(range) == "table" and math.min(range.start + offset, range["end"] - 1) or nil
  end
  return line(source.before), line(source.after)
end

---@param window integer
---@param visual boolean
---@return integer? first Zero-based physical row.
---@return integer? last
---@return string[]? fragments Characterwise or blockwise source fragments.
---@return string[]? discussion All selected text, including linewise selections.
function M.region(window, visual)
  if not visual then
    local row = vim.api.nvim_win_get_cursor(window)[1] - 1
    return row, row
  end
  local mode = vim.fn.mode()
  local start, finish = vim.fn.getpos("v"), vim.fn.getpos(".")
  local options = { type = mode }
  local positions = vim.fn.getregionpos(start, finish, options)
  if #positions == 0 then return end
  local lines = vim.fn.getregion(start, finish, options)
  return positions[1][1][2] - 1, positions[#positions][2][2] - 1, mode ~= "V" and lines or nil, lines
end

local function number_ranges(numbers, side)
  if #numbers == 0 then return end
  table.sort(numbers)
  local span, first, last = {}, numbers[1], numbers[1]
  for index = 2, #numbers do
    local number = numbers[index]
    if number > last + 1 then
      span[#span + 1] = first == last and tostring(first) or ("%d–%d"):format(first, last)
      first = number
    end
    last = number
  end
  span[#span + 1] = first == last and tostring(first) or ("%d–%d"):format(first, last)
  return ("%s %s %s"):format(side, #span == 1 and first == last and "line" or "lines", table.concat(span, ", "))
end

---@class ForgeDiffSelectionRow
---@field file string|integer
---@field path string
---@field origin? string
---@field comparison string
---@field heading? boolean
---@field before? integer
---@field after? integer
---@field text? string
---@field marker? string

---@generic T: ForgeDiffSelectionRow
---@param first integer
---@param last integer
---@param fragments string[]?
---@param lookup fun(row: integer): T?
---@return ForgeDiffExcerpt?
---@return string? location Full ranges across all files.
---@return T? anchor
---@return integer[]? line_range One-based endpoints on the anchor's side.
function M.capture(first, last, fragments, lookup)
  local anchor, change, files, by_file = nil, nil, {}, {}
  for row = first, last do
    local current = lookup(row)
    if current then
      if not anchor or current.before or current.after then anchor = current end
      if (current.before ~= nil) ~= (current.after ~= nil) then change = current end
      local file = by_file[current.file]
      if not file then
        file = { path = current.origin and ("%s -> %s"):format(current.origin, current.path) or current.path,
          comparison = current.comparison, before = {}, after = {}, lines = {} }
        by_file[current.file] = file
        files[#files + 1] = file
      end
      if not current.heading then
        local before, after = current.before, current.after
        local marker = current.marker or (not before and after and "+" or before and not after and "-" or " ")
        local coordinates = {}
        if before then
          coordinates[#coordinates + 1] = ("old:%d"):format(before + 1)
          file.before[#file.before + 1] = before + 1
        end
        if after then
          coordinates[#coordinates + 1] = ("new:%d"):format(after + 1)
          file.after[#file.after + 1] = after + 1
        end
        local text = fragments and fragments[row - first + 1] or current.text
        file.lines[#file.lines + 1] = ("%s %s | %s"):format(marker, table.concat(coordinates, " "), text)
      end
    end
  end
  if not anchor then return end
  local labels, excerpt = {}, {}
  for _, file in ipairs(files) do
    local old, new = number_ranges(file.before, "old"), number_ranges(file.after, "new")
    local ranges = old and new and old .. ", " .. new or old or new
    labels[#labels + 1] = file.path .. (ranges and " · " .. ranges or "")
    excerpt[#excerpt + 1] = ("File: %s (%s)"):format(file.path, file.comparison)
    vim.list_extend(excerpt, file.lines)
  end
  anchor = change and change.file == anchor.file and change or anchor
  local range
  local line = not anchor.heading and (anchor.after or anchor.before)
  if line then
    local file = by_file[anchor.file]
    local numbers = anchor.after and file.after or file.before
    range = #files == 1 and { numbers[1], numbers[#numbers] } or { line + 1, line + 1 }
  end
  return { caption = labels[1] .. (#labels > 1 and (" · +%d files"):format(#labels - 1) or ""), excerpt = excerpt },
    table.concat(labels, "; "), anchor, range
end

return M
