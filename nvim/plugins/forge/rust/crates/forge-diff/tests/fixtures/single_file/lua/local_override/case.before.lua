local function resolve(options)
  local timeout = options.timeout or timeout
  if timeout < 0 then
    return { timeout = 0 }
  end
  return { timeout = timeout }
end

return resolve
