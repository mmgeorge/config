local function commit(stream, frame)
  stream:write(frame)
  stream:flush()
  stream:flush()
  return stream:position()
end

return commit
