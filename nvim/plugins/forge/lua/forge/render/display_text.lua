local M = {}

---@class ForgeDisplayTextSplit
---@field prefix string
---@field remainder string

--- Extracts the longest substring prefix fitting within a maximum display column width.
--- Avoids breaking multibyte Unicode characters across display boundaries.
---@param value string Source text string to split.
---@param width integer Maximum allowable display width in columns.
---@param column? integer Starting display column for tab expansion.
---@return ForgeDisplayTextSplit split Structure containing `prefix` and `remainder`.
function M.take_prefix(value, width, column)
  if width <= 0 or value == "" then return { prefix = "", remainder = value } end
  local prefix = ""
  local character_count = vim.fn.strchars(value)
  for character_index = 0, character_count - 1 do
    local character = vim.fn.strcharpart(value, character_index, 1)
    if vim.fn.strdisplaywidth(prefix .. character, column or 0) > width then
      return { prefix = prefix, remainder = vim.fn.strcharpart(value, character_index) }
    end
    prefix = prefix .. character
  end
  return { prefix = prefix, remainder = "" }
end

---Fit one line to a display width, reserving an ellipsis only on overflow.
---@param text string
---@param width integer
---@return string
---@return integer retained_bytes Number of original bytes before any ellipsis.
function M.truncate_display_text(text, width)
  if vim.fn.strdisplaywidth(text) <= width then return text, #text end
  local available = width - vim.fn.strdisplaywidth("…")
  if available < 0 then return "", 0 end
  local prefix = M.take_prefix(text, available).prefix
  return prefix .. "…", #prefix
end

---Fit a path by retaining its longest whole-component suffix, then its filename tail.
---@param path string
---@param width integer
---@return string
function M.clip_path_tail(path, width)
  local cells = vim.fn.strdisplaywidth
  if cells(path) <= width then return path end
  local marker = "…"
  local marker_width = cells(marker)
  if marker_width > width then return "" end
  local filename = path
  for slash in path:gmatch("()/") do
    filename = path:sub(slash + 1)
    if cells("…/" .. filename) <= width then return "…/" .. filename end
  end
  if cells(filename) <= width then return filename end
  local tail = ""
  local count = vim.fn.strchars(filename, 1)
  for index = count - 1, 0, -1 do
    local candidate = vim.fn.strcharpart(filename, index, count - index, 1)
    if marker_width + cells(candidate) > width then break end
    tail = candidate
  end
  return marker .. tail
end

--- Wraps text into lines fitting within a column width budget.
--- Applies custom prefix strings to the initial and continuation lines.
---@param text string Source text to wrap.
---@param width integer? Optional column width limit (defaults to unlimited).
---@param first_prefix string? Optional indentation prefix for the first line.
---@param continuation_prefix string? Optional indentation prefix for wrapped continuation lines.
---@return string[] lines Array of wrapped text line strings.
function M.wrap(text, width, first_prefix, continuation_prefix)
  local maximum_width = width or math.huge
  local initial_prefix = first_prefix or ""
  local following_prefix = continuation_prefix or initial_prefix
  local line_list = {}
  local prefix = initial_prefix

  for _, paragraph in ipairs(vim.split(tostring(text or ""), "\n", { plain = true })) do
    if vim.trim(paragraph) == "" then
      line_list[#line_list + 1] = prefix
      prefix = following_prefix
    else
      local current = prefix
      for original_word in paragraph:gmatch("%S+") do
        local word = original_word
        local separator = current == prefix and "" or " "
        if current ~= prefix and vim.fn.strdisplaywidth(current .. separator .. word) > maximum_width then
          line_list[#line_list + 1] = current
          prefix = following_prefix
          current = prefix
          separator = ""
        end
        local available_width = math.max(1, maximum_width - vim.fn.strdisplaywidth(current .. separator))
        while vim.fn.strdisplaywidth(word) > available_width do
          local split = M.take_prefix(word, available_width)
          if split.prefix == "" then break end
          line_list[#line_list + 1] = current .. separator .. split.prefix
          prefix = following_prefix
          current = prefix
          separator = ""
          word = split.remainder
          available_width = math.max(1, maximum_width - vim.fn.strdisplaywidth(prefix))
        end
        current = current .. separator .. word
      end
      line_list[#line_list + 1] = current
      prefix = following_prefix
    end
  end

  if #line_list == 0 then line_list[1] = initial_prefix end
  return line_list
end

return M
