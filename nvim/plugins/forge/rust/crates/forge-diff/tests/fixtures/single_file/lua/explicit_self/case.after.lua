local function publish(channel, message)
  if channel.enabled then
    channel:send(message)
  end
  channel.audit(channel, message)
end

return publish
