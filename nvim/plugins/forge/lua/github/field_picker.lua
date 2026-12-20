local InputPicker = require("forge.shared.input_picker")
local rpc = require("forge.rpc")
local M = {}

local fields = {
  title = { subtype = "text", title = "Edit title" },
  status = { subtype = "single_select", title = "Select status" },
  milestone = { subtype = "single_select", title = "Select milestone" },
  base = { subtype = "single_select", title = "Select base branch" },
  assignees = { subtype = "multi_select", title = "Select assignees", people = true },
  reviewers = { subtype = "multi_select", title = "Select reviewers", people = true },
  labels = { subtype = "multi_select", title = "Select labels" },
}

function M.supports(region)
  return fields[region] ~= nil
end

-- The host stores labels as comma-separated names with doubled quotes.
local function labels(value)
  local names, start, quoted = {}, 1, false
  for index = 1, #value + 1 do
    local char = value:sub(index, index)
    if char == '"' then quoted = not quoted end
    if char == "" or char == "," and not quoted then
      local name = vim.trim(value:sub(start, index - 1))
      if name:sub(1, 1) == '"' then name = name:sub(2, -2):gsub('""', '"') end
      if name ~= "" then names[#names + 1] = name end
      start = index + 1
    end
  end
  return names
end

local function encode(region, values)
  if fields[region].people then
    return table.concat(vim.tbl_map(function(login) return "@" .. login end, values), ", ")
  end
  if region ~= "labels" then return values[1] end
  return table.concat(vim.tbl_map(function(name)
    if name:find('[,"]') or vim.trim(name) ~= name then return '"' .. name:gsub('"', '""') .. '"' end
    return name
  end, values), ", ")
end

local function selection(region, value)
  if region == "labels" then return labels(value) end
  if not fields[region].people then return { value } end
  local names = {}
  for login in value:gmatch("[^@,%s]+") do names[#names + 1] = login end
  return names
end

local function choices(document, region, selected, values)
  local items, seen, names = {}, {}, {}
  local people = fields[region].people
  if people and document.repository then
    local repository = document.repository
    for _, user in ipairs(require("github.repo_cache").contributors(repository.owner .. "/" .. repository.name)) do
      if user.login and type(user.name) == "string" then names[user.login:lower()] = user.name end
    end
  end
  local function append(value)
    local key = people and value:lower() or value
    if seen[key] then return end
    seen[key] = true
    local label = people and "@" .. value or value
    if region == "milestone" and value == "" then label = "No milestone" end
    items[#items + 1] = { label = label, value = value, pin_id = key, detail = names[key],
      search_text = label .. " " .. (names[key] or "") }
  end
  for _, value in ipairs(selected) do append(value) end
  if region == "milestone" then append("") end
  if region == "reviewers" then
    local replica = document.replica
    local author = replica.projection and replica.projection.source.block["overview:Author"]
    if author then seen[author.text[1]:gsub("^@", ""):lower()] = true end
    if document.actor then seen[document.actor:lower()] = true end
  end
  for _, value in ipairs(values) do append(value) end
  return items
end

---@param document GithubFieldDocument
---@param region string
---@param position {row: integer, column: integer}
---@param value string
---@param apply fun(value: string)
function M.open(document, region, position, value, apply)
  local field = fields[region]
  local selected = selection(region, value)
  local repository = document.repository
  local scope = repository and table.concat({ repository.hostname, repository.owner, repository.name }, "/"):lower()
  local status = document.mode and { "Open", "Draft", "Closed" } or { "Open", "Closed" }
  local picker = InputPicker.open({
    subtype = field.subtype, title = field.title, position = position, selected = selected,
    pin_scope = "github/" .. (scope or "local") .. "/" .. region,
    pending = region ~= "status" and region ~= "title",
    items = choices(document, region, selected, region == "status" and status or {}),
    apply = function(values) apply(encode(region, values)) end,
  })
  if region == "status" or region == "title" then return end
  local function publish(values, failure)
    if not vim.api.nvim_win_is_valid(picker.window) or not document.active then return end
    if failure or type(values) ~= "table" then
      picker:set_items(picker.items, "Could not load choices")
      document.notice(failure or "Missing GitHub field choices")
      return
    end
    picker:set_items(choices(document, region, selected, values))
  end
  if not document.repository then return publish(nil, "Missing GitHub repository") end
  rpc.github.issue_document({ operation = "choices", repository = document.repository, field = region }, publish)
end

return M
