---Compose the tabbed picker's top border in display cells.
local PageNavigation = {}

local display_text = require("forge.render.display_text")
local separator = " · "
local cells = vim.fn.strdisplaywidth

---@param text string
---@param width integer
---@param suffix? string Preserve a question's requirement when shortening its label.
---@return string
function PageNavigation.clip(text, width, suffix)
  if width <= 0 then return "" end
  if cells(text) <= width then return text end
  local ending = "…"
  if suffix and vim.endswith(text, suffix) and cells(ending .. suffix) <= width then
    ending = ending .. suffix
  end
  return display_text.take_prefix(text, width - cells(ending)).prefix .. ending
end

---Keep the selected label visible and indicate omitted neighbors when space allows.
---@param name string
---@param pages ForgePickerPage[]
---@param selected integer
---@param width integer Available border cells including the outer padding.
---@return table[] chunks
function PageNavigation.title(name, pages, selected, width)
  local labels, total = {}, 0
  for index, page in ipairs(pages) do
    local label = page.title or page.id or tostring(index)
    labels[index] = label
    total = total + cells(label)
  end
  local gap = cells(separator)
  total = total + (#pages - 1) * gap
  local available = width - 3
  local active = labels[selected]
  local chunks = {}
  if available > gap + cells(active) then
    name = PageNavigation.clip(name, available - gap - cells(active))
    chunks[#chunks + 1] = { "  " .. name, "ForgePickerSection" }
    chunks[#chunks + 1] = { separator, "ForgePickerHint" }
    available = available - cells(name) - gap
  elseif available > 0 then
    chunks[#chunks + 1] = { "  ", "ForgePickerHint" }
  else
    return { { PageNavigation.clip(active, width), "ForgePickerSelected" } }
  end

  local first, last = 1, #pages
  local function arrow_width()
    return (first > 1 and cells("‹ ") or 0) + (last < #pages and cells(" ›") or 0)
  end
  while first < last and total + arrow_width() > available do
    if selected - first > last - selected then
      total = total - cells(labels[first]) - gap
      first = first + 1
    else
      total = total - cells(labels[last]) - gap
      last = last - 1
    end
  end
  local arrows = total + arrow_width() <= available
  if arrows and first > 1 then chunks[#chunks + 1] = { "‹ ", "ForgePickerHint" } end
  for index = first, last do
    if index > first then chunks[#chunks + 1] = { separator, "ForgePickerHint" } end
    local label = labels[index]
    if index == selected then label = PageNavigation.clip(label, available, pages[index].header_title_suffix) end
    chunks[#chunks + 1] = { label, index == selected and "ForgePickerSelected" or "ForgePickerHint" }
  end
  if arrows and last < #pages then chunks[#chunks + 1] = { " ›", "ForgePickerHint" } end
  chunks[#chunks + 1] = { " ", "ForgePickerHint" }
  return chunks
end

return PageNavigation
