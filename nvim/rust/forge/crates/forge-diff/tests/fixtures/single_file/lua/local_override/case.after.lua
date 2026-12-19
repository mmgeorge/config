local function resolve(options)
  local delay = options.timeout or timeout
  if delay < 0 then
    return { timeout = 0 }
  end
  return { timeout = delay }
end

return resolve
