local function load_chunk(reader, decode)
  local chunk = reader:next()
  if not chunk then return nil, "empty" end
  local value, err = (decode(chunk))
  if err then return nil, err end
  return value
end

return load_chunk
