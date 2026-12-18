local function clean(cell)
  local value = cell:gsub("^%s+", "")
  value = value:gsub("%s+$", "")
  return value:gsub("%s+", " ")
end

return clean
