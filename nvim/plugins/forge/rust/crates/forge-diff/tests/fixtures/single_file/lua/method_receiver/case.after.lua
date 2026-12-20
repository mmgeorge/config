local function save(writer, record)
  local bytes = writer.encode(record)
  writer:write(bytes)
  return writer:flush()
end

return save
