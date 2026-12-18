local function pump(channel, consume)
  while true do
    local packet, err = channel:read()
    if err then return nil, err end
    consume(packet)
  end
end

return pump
