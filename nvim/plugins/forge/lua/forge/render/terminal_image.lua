local M = {}

local sequence_id = bit.band(vim.fn.getpid(), 0xffff) * 32768 + 0x40000000

local function next_id()
  sequence_id = sequence_id + 1
  return sequence_id
end

local function sequence(control, payload)
  return "\027_G" .. control .. (payload and ";" .. payload or "") .. "\027\\"
end

--- Probe the terminal asynchronously. Ordinary text UIs do not need graphics.
---@param callback fun(supported: boolean)
function M.probe(callback)
  local ui = vim.iter(vim.api.nvim_list_uis()):find(function(candidate) return candidate.stdout_tty end)
  if not (ui and vim.tty and vim.tty.request and vim.api.nvim_ui_send)
    or vim.env.TERM_PROGRAM == "Apple_Terminal" then
    callback(false)
    return
  end
  local id = next_id()
  vim.tty.request(sequence(("a=q,i=%d,s=1,v=1,f=24,t=d"):format(id), "AAAA"), {
    chan = ui.chan,
    on_timeout = function() callback(false) end,
  }, function(response)
    local reply_id = response:match("^\027_G[^;]*i=(%d+)")
    if tonumber(reply_id) ~= id then return end
    callback(response:match(";OK$") ~= nil)
    return true
  end)
end

--- Request the host terminal's cell size in pixels.
---@param callback fun(width?: integer, height?: integer)
function M.measure(callback)
  vim.tty.request("\027]1337;ReportCellSize\027\\\027[16t\027[14t", {
    on_timeout = function() callback() end,
  }, function(response)
    local point_height, point_width, scale = response:match("^\027%]1337;ReportCellSize=([%d.]+);([%d.]+);?([%d.]*)$")
    local width, height
    if point_width then
      local factor = scale == "" and 1 or tonumber(scale)
      local horizontal, vertical = tonumber(point_width), tonumber(point_height)
      if not (factor and horizontal and vertical) then return end
      width, height = math.floor(horizontal * factor + 0.5), math.floor(vertical * factor + 0.5)
    else
      local cell_height, cell_width = response:match("^\027%[6;(%d+);(%d+)t$")
      width, height = tonumber(cell_width), tonumber(cell_height)
      if not width then
        local window_height, window_width = response:match("^\027%[4;(%d+);(%d+)t$")
        if not window_width then return end
        width = math.floor(tonumber(window_width) / vim.o.columns)
        height = math.floor(tonumber(window_height) / vim.o.lines)
      end
    end
    if width and height and width > 0 and height > 0 then
      callback(width, height)
      return true
    end
  end)
end

---@class ForgeTerminalImage
---@field png string PNG bytes
---@field width integer Source width in pixels
---@field height integer Source height in pixels
---@field id? integer Uploaded terminal image id

---@class ForgeTerminalPlacement
---@field row integer Screen row, one-based
---@field column integer Screen column, one-based
---@field columns integer Display width in cells
---@field rows integer Display height before clipping, in cells
---@field clip_above integer Image rows above the viewport
---@field visible_rows integer Image rows inside the viewport

--- Upload the image at first use and place the visible slice without resending its pixels.
---@param image ForgeTerminalImage
---@param placement integer Unique placement for this image, normally a window id
---@param area ForgeTerminalPlacement
function M.place(image, placement, area)
  if not image.id then
    image.id = next_id()
    local bytes = vim.base64.encode(image.png)
    for offset = 1, #bytes, 4096 do
      local more = offset + 4096 <= #bytes and "1" or "0"
      local control = offset == 1 and ("a=t,t=d,f=100,q=2,i=%d,m=%s"):format(image.id, more) or "m=" .. more
      vim.api.nvim_ui_send(sequence(control, bytes:sub(offset, offset + 4095)))
    end
  end
  local top = math.floor(area.clip_above * image.height / area.rows)
  local bottom = math.ceil((area.clip_above + area.visible_rows) * image.height / area.rows)
  -- WezTerm needs the complete source rectangle to crop a single axis.
  local control = ("a=p,i=%d,p=%d,c=%d,r=%d,x=0,y=%d,w=%d,h=%d,z=-1,C=1,q=2"):format(image.id, placement,
    area.columns, area.visible_rows, top, image.width, bottom - top)
  vim.api.nvim_ui_send(("\0277\027[%d;%dH%s\0278"):format(area.row, area.column, sequence(control)))
end

--- Remove one placement, or release the terminal's pixels and all placements for the image.
---@param image ForgeTerminalImage
---@param placement? integer Placement to remove while retaining uploaded pixels
function M.remove(image, placement)
  if not image.id then return end
  local selector = placement and ("d=i,p=%d"):format(placement) or "d=I"
  vim.api.nvim_ui_send(sequence(("a=d,i=%d,q=2,%s"):format(image.id, selector)))
  if not placement then image.id = nil end
end

return M
