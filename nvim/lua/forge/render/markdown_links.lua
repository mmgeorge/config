local M = {}

---@class ForgeMarkdownLinkSpan
---@field first integer Inclusive byte offset.
---@field after integer Exclusive byte offset.
---@field destination string

local block_query, inline_query

---Project inline links to their labels before wrapping. Keep Markdown inside labels for styling.
---@param lines string[]
---@return string[], table<integer, ForgeMarkdownLinkSpan[]>
function M.labels(lines)
  local source = table.concat(lines, "\n")
  if not source:find("](", 1, true) then return lines, {} end
  if not vim.treesitter.language.add("markdown") or not vim.treesitter.language.add("markdown_inline") then
    return lines, {}
  end
  block_query = block_query or vim.treesitter.query.parse("markdown", "(inline) @inline")
  inline_query = inline_query or vim.treesitter.query.parse("markdown_inline", [[
    (inline_link (link_text) @label (link_destination) @destination) @link
  ]])
  local links = {}
  local tree = vim.treesitter.get_string_parser(source, "markdown"):parse()[1]
  for _, inline in block_query:iter_captures(tree:root(), source) do
    local _, _, base = inline:start()
    local excerpt = vim.treesitter.get_node_text(inline, source)
    local parsed = vim.treesitter.get_string_parser(excerpt, "markdown_inline"):parse()[1]
    for _, match in inline_query:iter_matches(parsed:root(), excerpt) do
      local label, destination, link
      for id, nodes in pairs(match) do
        local capture = inline_query.captures[id]
        if capture == "label" then label = nodes[1]
        elseif capture == "destination" then destination = nodes[1]
        else link = nodes[1] end
      end
      local _, _, first = link:start()
      local _, _, after = link:end_()
      local label_text = vim.treesitter.get_node_text(label, excerpt)
      local target = vim.treesitter.get_node_text(destination, excerpt):gsub("^<(.*)>$", "%1")
      if label_text ~= "" and not target:find("%c") then
        links[#links + 1] = {
          first = base + first, after = base + after, label = label_text, destination = target,
        }
      end
    end
  end
  if #links == 0 then return lines, {} end
  local chunks, spans, consumed, projected = {}, {}, 0, 0
  for _, link in ipairs(links) do
    local prefix = source:sub(consumed + 1, link.first)
    local first = projected + #prefix
    chunks[#chunks + 1], chunks[#chunks + 2] = prefix, link.label
    projected, consumed = first + #link.label, link.after
    spans[#spans + 1] = { first = first, after = projected, destination = link.destination }
  end
  chunks[#chunks + 1] = source:sub(consumed + 1)
  local projected_lines = vim.split(table.concat(chunks), "\n", { plain = true })
  local by_line, offset, next_link = {}, 0, 1
  for row, line in ipairs(projected_lines) do
    while spans[next_link] and spans[next_link].after <= offset do next_link = next_link + 1 end
    for index = next_link, #spans do
      local span = spans[index]
      if span.first >= offset + #line then break end
      by_line[row] = by_line[row] or {}
      by_line[row][#by_line[row] + 1] = {
        first = math.max(0, span.first - offset), after = math.min(#line, span.after - offset),
        destination = span.destination,
      }
    end
    offset = offset + #line + 1
  end
  return projected_lines, by_line
end

---Map link spans through a wrap that only splits words and normalizes intervening whitespace.
---@param line string
---@param wrapped string[]
---@param spans ForgeMarkdownLinkSpan[]
---@return table<integer, ForgeMarkdownLinkSpan[]>
function M.wrap_spans(line, wrapped, spans)
  local result, source_column = {}, 1
  for row, text in ipairs(wrapped) do
    local previous_span
    local function project(first, after)
      local source_first = assert(line:find(text:sub(first, after - 1), source_column, true))
      local source_after = source_first + after - first
      for _, span in ipairs(spans) do
        local overlap_first = math.max(source_first - 1, span.first)
        local overlap_after = math.min(source_after - 1, span.after)
        if overlap_first < overlap_after then
          local start = first - source_first + overlap_first
          local finish = first - source_first + overlap_after
          result[row] = result[row] or {}
          local previous = result[row][#result[row]]
          if previous and previous_span == span and previous.after == start - 1 then
            previous.after = finish
          else
            result[row][#result[row] + 1] = { first = start, after = finish, destination = span.destination }
          end
          previous_span = span
        end
      end
      source_column = source_after
    end
    for first, _, after in text:gmatch("()(%S+)()") do project(first, after) end
  end
  return result
end

return M
