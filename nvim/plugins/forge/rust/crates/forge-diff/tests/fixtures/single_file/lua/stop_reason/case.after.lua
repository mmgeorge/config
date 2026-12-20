local function pump(channel, consume)
  while true do
    local packet, err = channel:read()
    if err == "closed" then
      return true
    end
    if err then return nil, err end
    consume(packet)
  end
end

return pump
