local function clean(cell)
  local value = cell:gsub("^%s+", "")
  return value:gsub("%s+", " ")
end

return clean
