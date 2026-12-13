local private = {
  name = "hidden",
  run = function() end,
}

local M = {
  version = 1,
  run = function()
    return 1
  end,
}

--- Describe the method.
function M:move(value)
  return value
end

local function helper() end
function global() end
local empty
local callback = function() end
binding = "value"

return { module = M }
