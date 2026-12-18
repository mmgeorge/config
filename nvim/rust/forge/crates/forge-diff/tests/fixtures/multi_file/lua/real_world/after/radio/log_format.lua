---Station log exporters share a small set of field readers. Each preset
---chooses its own order and can introduce columns with a per-show callback.
local fields = {
  id = function(row) return row.id end,
  kind = function(row) return row.kind end,
  title = function(row) return row.label end,
  ["on-air"] = function(row, clock) return clock:at(row.start) end,
  ["off-air"] = function(row, clock) return clock:at(row.finish) end,
  elapsed = function(row) return tostring(row.elapsed) end,
  channel = function(row) return row.channel end,
}

local function quote(value)
  local text = tostring(value)
  if text:find('[,"\r\n]') then
    return '"' .. text:gsub('"', '""') .. '"'
  end
  return text
end

---@class LogFormat
---@field columns string[]
---@field readers table<string, function>
local Format = {}
Format.__index = Format

---Keep station overrides local to one format, even when names coincide.
---@generic T
---@param defaults table<string, T>
---@return table<string, T>
local function overlay(defaults)
  local overrides = {}
  return setmetatable({}, {
    __index = function(_, key)
      if overrides[key] ~= nil then
        return overrides[key]
      end
      return defaults[key]
    end,
    __newindex = function(_, key, value)
      assert(type(key) == "string" and #key > 0, "expected a field name")
      overrides[key] = value
    end,
  })
end

---@param ... string
---@return LogFormat
function Format.new(...)
  local columns, seen = {}, {}
  for index = 1, select("#", ...) do
    local key = select(index, ...)
    assert(type(key) == "string" and #key > 0, "invalid column")
    if seen[key] then goto continue end
    columns[#columns + 1] = key
    seen[key] = true
    ::continue::
  end
  assert(#columns > 0, "empty column selection")
  return setmetatable({
    columns = columns,
    readers = overlay(fields),
  }, Format)
end

function Format:column(key, reader)
  assert(type(reader) == "function", "expected a column reader")
  self.readers[key] = reader
  return self
end

function Format:header()
  local cells = {}
  for index, key in ipairs(self.columns) do
    cells[index] = quote(key)
  end
  return table.concat(cells, ",")
end

function Format:render(row, clock)
  local cells = {}
  for index, key in ipairs(self.columns) do
    local read = assert(self.readers[key], "unknown column " .. key)
    cells[index] = quote(read(row, clock))
  end
  return table.concat(cells, ",")
end

-- The preset namespace is separate from the shared format methods. Individual
-- stations may add their own presets without changing any existing format.
local presets = {}
do
  local _ENV = presets

  function traffic()
    return Format.new("id", "on-air", "off-air", "elapsed", "channel")
  end

  function music()
    return Format.new("on-air", "title", "elapsed", "kind", "off-air")
  end
end

return {
  new = Format.new,
  presets = presets,
  bind = function(format, clock, write)
    write(format:header())
    return function(row)
      write(format:render(row, clock))
    end
  end,
}
