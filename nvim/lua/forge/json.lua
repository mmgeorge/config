---Decode external JSON without losing explicit nulls before schema validation.
local M = {}

---@param text string
---@param omit_object_nulls? boolean Use for payloads that need no presence checks.
---@return any value
---@return string? failure
function M.decode(text, omit_object_nulls)
  local options = omit_object_nulls and { luanil = { object = true } } or {}
  local ok, value = pcall(vim.json.decode, text, options)
  if not ok then return nil, tostring(value) end
  return value
end

---Require an object or array at the root.
---@param text string
---@param omit_object_nulls? boolean
---@return table?
---@return string?
function M.decode_table(text, omit_object_nulls)
  local value, failure = M.decode(text, omit_object_nulls)
  if type(value) ~= "table" then return nil, failure or "expected a JSON object or array" end
  return value
end

---Drop null object fields after validation while preserving array positions.
---@param object table
function M.normalize(object)
  for key, item in pairs(object) do
    if item == vim.NIL and type(key) ~= "number" then
      object[key] = nil
    elseif type(item) == "table" then
      M.normalize(item)
    end
  end
end

return M
