local M = {}
local editable = require("forge.editable")
local snapshot_transfer = require("forge.snapshot")
local BlockSequence = require("forge.block_sequence")
local nodes = require("forge.nodes")
local node_contract = require("forge.node_contract")
local decorations = require("forge.decorations")
local buffer_view = require("forge.buffer_view")
local cooperative = require("forge.cooperative")
local MAX_COUNTER = 9007199254740991

local function counter(value)
  assert(type(value) == "number" and value >= 0 and value <= MAX_COUNTER and value == math.floor(value), "invalid counter")
  return value
end

local function identity(value)
  assert(type(value) == "string" and #value > 0 and not value:find("%c"), "invalid identity")
  return value
end

local function array(value)
  assert(type(value) == "table" and vim.tbl_count(value) == #value, "expected dense array")
  return value
end

local function rows(value)
  for _, row in ipairs(array(value)) do
    assert(type(row) == "string" and not row:find("[\n%z]"), "invalid text row")
    cooperative.checkpoint()
  end
  return value
end

local function before_or_equal(left, right)
  return left.row < right.row or (left.row == right.row and left.column <= right.column)
end

local function format_elapsed_seconds(seconds)
  if seconds < 60 then return ("%ds"):format(seconds) end
  local divisor, unit
  if seconds < 3600 then divisor, unit = 60, "m"
  elseif seconds < 86400 then divisor, unit = 3600, "h"
  else divisor, unit = 86400, "d" end
  local whole = math.floor(seconds / divisor)
  local tenth = math.floor(((seconds % divisor) * 10) / divisor)
  if tenth == 0 then return ("%d%s"):format(whole, unit) end
  return ("%d.%d%s"):format(whole, tenth, unit)
end

---Current wall-clock Unix milliseconds, respecting `datetime.now_override` in tests.
---@return integer
function M.clock_now_ms()
  local datetime = require("forge.integrations.datetime")
  if type(datetime.now_override) == "function" then
    local ok, value = pcall(datetime.now_override)
    if ok and type(value) == "number" then return math.floor(value * 1000) end
  end
  local sec, usec = vim.uv.gettimeofday()
  return sec * 1000 + math.floor(usec / 1000)
end

---Format a live elapsed-time or countdown clock at `now_ms`.
---@param clock table
---@param now_ms integer
---@return string
function M.format_clock(clock, now_ms)
  local label
  if clock.countdown_to_ms ~= nil then
    local remaining = math.max(0, clock.countdown_to_ms - now_ms)
    label = ("%ds"):format(math.ceil(remaining / 1000))
  else
    local elapsed = clock.base_elapsed_ms or 0
    if clock.started_at_ms ~= nil then
      elapsed = elapsed + math.max(0, now_ms - clock.started_at_ms)
    end
    label = format_elapsed_seconds(math.floor(elapsed / 1000))
  end
  if clock.width and clock.width > 0 and #label < clock.width then
    label = (" "):rep(clock.width - #label) .. label
  end
  return (clock.prefix or "") .. label .. (clock.suffix or "")
end

local validated_metadata = setmetatable({}, { __mode = "k" })

local function validate_metadata(entry, read_row, region_seen, validate_boundary)
  local meta = entry.metadata
  if meta.target == nil then meta.target = {} end
  if meta.decoration == nil then meta.decoration = {} end
  if meta.editable_region == nil then meta.editable_region = {} end
  local entry_text = entry.text
  if entry_text ~= nil and #meta.editable_region == 0 and validated_metadata[meta] == entry_text and #entry_text == entry.row_count then
    return
  end
  if meta.gaps then
    local seen = {}
    for _, gap in ipairs(array(meta.gaps)) do
      assert(counter(gap.row) < entry.row_count and counter(gap.remaining) > 0, "invalid diff gap extent")
      assert(type(gap.up) == "boolean" and type(gap.down) == "boolean" and (gap.up or gap.down), "invalid diff gap direction")
      assert(not seen[identity(gap.id)] and not seen[gap.row], "duplicate diff gap")
      seen[gap.id], seen[gap.row] = true, true
    end
  end
  local status = meta.status
  if status and status ~= vim.NIL then
    assert(type(status) == "table" and counter(status.row) < entry.row_count, "status requires a physical row")
    assert(type(status.animated) == "boolean", "invalid status animation")
    assert(status.hint == nil or status.hint == vim.NIL or status.hint == "working"
      or status.hint == "question" or status.hint == "review" or status.hint == "permission", "invalid status hint")
    assert(status.handoff == nil or type(status.handoff) == "boolean", "invalid status hand-off")
    assert(status.stopping == nil or type(status.stopping) == "boolean", "invalid status stop")
  end
  if meta.content_node and meta.content_node ~= vim.NIL then identity(meta.content_node) end
  local node = meta.node
  if node and node ~= vim.NIL then
    identity(node.id)
    if node.parent and node.parent ~= vim.NIL then identity(node.parent) end
    counter(node.generation)
    counter(node.content_revision)
    counter(node.loaded_rows)
    counter(node.loaded_bytes)
    counter(node.order)
    require("forge.event_contract").validate_node(node)
    assert(node.display == "heading" or node.display == "preview" or node.display == "full", "invalid node display")
    assert(node.expansion == nil or node.expansion == vim.NIL or type(node.expansion) == "boolean", "invalid node expansion")
  end
  local row_cache = {}
  local function cached_row(rel_row)
    local cached = row_cache[rel_row]
    if cached ~= nil then return cached end
    local text = entry_text and entry_text[rel_row + 1] or read_row(entry.start_row + rel_row)
    row_cache[rel_row] = text
    return text
  end
  local function validate_point(row, col)
    counter(row)
    counter(col)
    if row == entry.row_count then
      assert(col == 0, "invalid metadata end column")
    elseif validate_boundary then
      assert(validate_boundary(entry.start_row + row, col), "metadata splits UTF-8")
    else
      assert(row < entry.row_count, "metadata outside block")
      local text = cached_row(row)
      local byte = text:byte(col + 1)
      assert(col <= #text and (not byte or byte < 128 or byte >= 192),
        ("metadata splits UTF-8 at row %d column %d (row bytes %d)"):format(entry.start_row + row, col, #text))
    end
  end
  local function validate_coords(r0, c0, r1, c1)
    assert(r0 < r1 or (r0 == r1 and c0 <= c1), "reversed metadata range")
    validate_point(r0, c0)
    validate_point(r1, c1)
  end
  local function validate_range(range)
    assert(before_or_equal(range.start, range["end"]), "reversed metadata range")
    validate_point(range.start.row, range.start.column)
    validate_point(range["end"].row, range["end"].column)
  end
  local previous = { row = 0, column = 0 }
  for _, segment in ipairs(array(entry.metadata.markdown_segment or {})) do
    validate_range(segment.display)
    local first, last = segment.display.start, segment.display["end"]
    assert(before_or_equal(previous, first) and first.row == last.row
      and first.row < entry.row_count and first.column < last.column, "invalid Markdown display segment")
    local source = segment.source
    assert(counter(source.start) <= counter(source["end"]), "invalid Markdown source segment")
    if segment.cell ~= nil then counter(segment.cell) end
    assert(segment.join == nil or type(segment.join) == "string", "invalid Markdown wrap whitespace")
    previous = last
    cooperative.checkpoint()
  end
  for _, range in ipairs(array(entry.metadata.thought or {})) do validate_range(range) end
  for _, collapse in ipairs(array(entry.metadata.collapse or {})) do
    identity(collapse.id)
    assert(type(collapse.closed) == "boolean", "invalid collapse state")
    identity(collapse.opening.block)
    counter(collapse.opening.position.row)
    counter(collapse.opening.position.column)
  end
  for _, target in ipairs(array(entry.metadata.target)) do
    identity(target.id)
    validate_range(target.range)
  end
  local source_anchor = entry.metadata.source_anchor
  local exchange = entry.metadata.transcript_exchange
  if exchange and exchange ~= vim.NIL then identity(exchange) end
  if entry.metadata.exchange_opened_at_ms then counter(entry.metadata.exchange_opened_at_ms) end
  if source_anchor and source_anchor ~= vim.NIL then
    identity(source_anchor.owner)
    local located = false
    for _, side in ipairs({ "before", "after" }) do
      local range = source_anchor[side]
      if range and range ~= vim.NIL then
        assert(counter(range.start) < counter(range["end"]), "invalid source navigation bounds")
        located = true
      end
    end
    assert(located, "source navigation has no represented lines")
  end
  for _, list in ipairs({ meta.decoration, meta.source_highlight or {} }) do
    for _, decoration in ipairs(array(list)) do
      identity(decoration.capture)
      assert(counter(decoration.priority) <= 65535, "invalid decoration priority")
      validate_range(decoration.range)
    end
  end
  local capture_table = meta.capture_table
  if capture_table ~= nil then
    for _, cap in ipairs(array(capture_table)) do identity(cap) end
  end
  for _, decoration in ipairs(array(meta.visible_decoration or {})) do
    if type(decoration[1]) == "number" then
      assert(#decoration == 6, "invalid compact decoration")
      assert(capture_table and capture_table[decoration[5] + 1] ~= nil, "invalid compact decoration capture")
      assert(counter(decoration[6]) <= 65535, "invalid decoration priority")
      validate_coords(decoration[1], decoration[2], decoration[3], decoration[4])
    else
      identity(decoration.capture)
      assert(counter(decoration.priority) <= 65535, "invalid decoration priority")
      validate_range(decoration.range)
    end
  end
  if entry.metadata.layout then
    local layout = entry.metadata.layout
    assert(counter(layout.indent) >= 2, "invalid content indent")
    assert(counter(layout.source_indent or 0) <= layout.indent - 2, "invalid materialized content indent")
    if entry.metadata.marker_highlight then identity(entry.metadata.marker_highlight) end
    if layout.marker and layout.marker ~= vim.NIL then
      assert(type(layout.marker.text) == "string" and not layout.marker.text:find("[%c]")
        and vim.fn.strchars(layout.marker.text) == 1 and vim.fn.strdisplaywidth(layout.marker.text) <= 2,
        "invalid content marker")
      identity(layout.marker.capture)
    end
  end
  for _, gutter in ipairs(array(entry.metadata.gutter or {})) do
    validate_range({ start = gutter.position, ["end"] = gutter.position })
    assert(gutter.position.row < entry.row_count, "gutter requires a physical row")
    assert(counter(gutter.priority) <= 65535, "invalid gutter priority")
    for _, chunk in ipairs(array(gutter.chunk)) do
      assert(type(chunk.text) == "string" and not chunk.text:find("[\n%z]"), "invalid gutter text")
      identity(chunk.capture)
    end
  end
  for _, conceal in ipairs(array(entry.metadata.conceal or {})) do
    validate_range(conceal.range)
    assert(type(conceal.replacement) == "string" and not conceal.replacement:find("[%c]")
      and vim.fn.strchars(conceal.replacement) <= 1, "invalid conceal replacement")
    assert(type(conceal.line) == "boolean", "invalid conceal line flag")
    assert(counter(conceal.priority) <= 65535, "invalid conceal priority")
  end
  for _, overlay in ipairs(array(entry.metadata.source_overlay or {})) do
    validate_range(overlay.range)
    assert(overlay.range.start.row == overlay.range["end"].row
      and overlay.range.start.row < entry.row_count, "invalid source overlay range")
    assert(type(overlay.text) == "string" and #overlay.text > 0
      and not overlay.text:find("%c"), "invalid source overlay text")
    identity(overlay.capture)
    assert(counter(overlay.priority) <= 65535, "invalid source overlay priority")
  end
  for _, clock in ipairs(array(entry.metadata.clocks or {})) do
    local position = { row = counter(clock.row), column = counter(clock.column) }
    assert(position.row < entry.row_count, "live clock requires a physical row")
    validate_range({ start = position, ["end"] = position })
    assert(clock.started_at_ms == nil or type(clock.started_at_ms) == "number", "invalid live clock start")
    assert(clock.countdown_to_ms == nil or type(clock.countdown_to_ms) == "number", "invalid live clock deadline")
    assert(clock.started_at_ms ~= nil or clock.countdown_to_ms ~= nil, "live clock requires start or deadline")
    if clock.base_elapsed_ms ~= nil then counter(clock.base_elapsed_ms) end
    if clock.prefix ~= nil then assert(type(clock.prefix) == "string" and not clock.prefix:find("%c"), "invalid live clock prefix") end
    if clock.suffix ~= nil then assert(type(clock.suffix) == "string" and not clock.suffix:find("%c"), "invalid live clock suffix") end
    if clock.width ~= nil then assert(counter(clock.width) > 0 and clock.width <= 32, "invalid live clock width") end
    identity(clock.capture)
  end
  local previous = {}
  for _, region in ipairs(array(entry.metadata.editable_region)) do
    identity(region.id)
    assert(not region_seen[region.id], "duplicate editable region")
    region_seen[region.id] = region.revision
    counter(region.revision)
    counter(region.sequence or 0)
    validate_range(region.range)
    for _, earlier in ipairs(previous) do
      assert(before_or_equal(region.range["end"], earlier.start) or before_or_equal(earlier["end"], region.range.start), "overlapping editable regions")
    end
    previous[#previous + 1] = region.range
  end
  if entry_text ~= nil and #meta.editable_region == 0 and #entry_text == entry.row_count then
    validated_metadata[meta] = entry_text
  end
end

local function validate_order(order, block, row_count, read_row)
  local seen, region_seen, start = {}, {}, 0
  for _, id in ipairs(order) do
    identity(id)
    assert(not seen[id], "duplicate block identity")
    seen[id] = true
    local entry = assert(block[id], "missing block metadata")
    counter(entry.row_count)
    entry.start_row = start
    validate_metadata(entry, read_row, region_seen)
    start = start + entry.row_count
    cooperative.checkpoint()
  end
  assert(start == row_count, "block row coverage differs")
  return region_seen
end

--- Creates a native replica. before_commit runs immediately before view capture and mutation,
--- after preparation. after_commit runs after view restoration. Both callbacks run without yielding
--- inside the same publication and must not schedule work.
---@param document string
---@param options? {buffer?: integer, physical?: boolean, generated?: boolean, source_projected?: boolean, expected_changedtick?: integer, filetype?: string, preserve_view?: boolean, preserve_screen_row?: boolean, preserve_topline?: boolean, show_exchange_timestamps?: boolean, retain_removed_position?: boolean, before_commit?: fun(), after_commit?: fun(), editable?: table, recover?: fun(), notice?: fun(message: string)}
function M.open(document, options)
  options = options or {}
  identity(document)
  local physical = options.physical == true
  local generated = options.generated == true
  assert(not (physical and generated), "buffer ownership modes are exclusive")
  assert(not options.buffer or physical or generated, "existing buffers require explicit ownership")
  assert(not physical or options.buffer, "physical ownership requires an existing file buffer")
  assert(not generated or options.buffer, "generated adoption requires an existing buffer")
  if generated then counter(options.expected_changedtick) end
  assert(not physical or not options.editable, "physical editing retains file callback ownership")
  local buffer = options.buffer or vim.api.nvim_create_buf(false, true)
  assert(vim.api.nvim_buf_is_valid(buffer), "physical buffer is invalid")
  local previous_native = vim.b[buffer].forge_native_document
  vim.b[buffer].forge_native_document = true
  if not physical and not generated then
    vim.bo[buffer].buftype = "nofile"
    vim.bo[buffer].bufhidden = "hide"
    vim.bo[buffer].swapfile = false
    vim.bo[buffer].filetype = options.filetype or "forge"
    vim.bo[buffer].modifiable = false
  end
  local session = {
    source_projected = options.source_projected == true,
    physical = physical, generated = generated, previous_native = previous_native,
    preserve_view = options.preserve_view == true or options.preserve_screen_row == true,
    preserve_screen_row = options.preserve_screen_row,
    preserve_topline = options.preserve_topline == true,
    show_exchange_timestamps = options.show_exchange_timestamps ~= false,
    retain_removed_position = options.retain_removed_position == true,
    before_commit = options.before_commit,
    after_commit = options.after_commit,
    expected_changedtick = generated and options.expected_changedtick or nil,
    generated_filetype = options.filetype or "forge",
    document = document, buffer = buffer, namespace = vim.api.nvim_create_namespace(""),
    clock_namespace = vim.api.nvim_create_namespace(""),
    revision = nil, row_count = 0, sequence = BlockSequence.new(), block = {}, marks = {}, region_owner = {},
    clocks = {}, clock_marks = {},
    node_owner = {}, block_node = {},
    changedtick = vim.api.nvim_buf_get_changedtick(buffer), status = "Desynchronized",
    editable = editable.new(document), recover = options.recover, notice = options.notice,
    edit_options = options.editable,
    transfer = snapshot_transfer.new(document),
  }
  session.lifecycle_autocmd = vim.api.nvim_create_autocmd("BufWipeout", { buffer = buffer, once = true, callback = function()
    session.lifecycle_autocmd = nil
    M.invalidate(session)
  end })
  return session
end

function M.fail_apply(session, diagnostic)
  session.status = "Desynchronized"
  session.diagnostic = tostring(diagnostic)
  if session.stop_clocks then session.stop_clocks() session.stop_clocks = nil end
  session.clocks, session.clock_marks = {}, {}
  if vim.api.nvim_buf_is_valid(session.buffer) then
    pcall(vim.api.nvim_buf_clear_namespace, session.buffer, session.namespace, 0, -1)
    if session.clock_namespace then pcall(vim.api.nvim_buf_clear_namespace, session.buffer, session.clock_namespace, 0, -1) end
    if not session.physical then pcall(function() vim.bo[session.buffer].modifiable = false end) end
  end
  if session.notice then
    pcall(session.notice, session.diagnostic)
  end
  if session.recover then
    pcall(session.recover, session.document, session.diagnostic)
  end
  return { kind = "Desynchronized", diagnostic = session.diagnostic }
end

local function change_sequence(sequence, patch, entries)
  for _, edit in ipairs(patch.block_edit) do
    sequence:splice(edit.start_block, edit.removed_blocks, {})
  end
  local delta = 0
  for index = #patch.block_edit, 1, -1 do
    local edit = patch.block_edit[index]
    local inserted = {}
    for _, id in ipairs(edit.inserted) do
      inserted[#inserted + 1] = { id = id, entry = assert(entries[id], "missing inserted metadata") }
    end
    sequence:splice(edit.start_block + delta, 0, inserted)
    delta = delta + #inserted - edit.removed_blocks
  end
  for id, entry in pairs(entries) do
    assert(sequence.node[id], "metadata identity is not retained")
    sequence:update(id, entry)
  end
end

local function native_row_length(buffer, row)
  if row + 1 == vim.api.nvim_buf_line_count(buffer) and not vim.bo[buffer].endofline then
    return #vim.api.nvim_buf_get_lines(buffer, row, row + 1, true)[1]
  end
  return vim.api.nvim_buf_get_offset(buffer, row + 1) - vim.api.nvim_buf_get_offset(buffer, row) - 1
end

local function patched_row_source(patch, row)
  local delta = 0
  for index = #patch.text_edit, 1, -1 do
    local edit = patch.text_edit[index]
    local start = edit.start_row + delta
    if row < start then break end
    if row < start + #edit.text then return edit, row - start + 1, edit.start_row end
    delta = delta + #edit.text - edit.removed_rows
  end
  return nil, nil, row - delta
end

local function read_patched_row(patch, read_base_row, row)
  local edit, index, base_row = patched_row_source(patch, row)
  if not edit then return read_base_row(base_row) end
  if index == 1 and edit.append_column then return read_base_row(base_row) .. edit.text[1] end
  return edit.text[index]
end

function M.preflight(session, patch, options)
  assert(session.status == "Applied", "document requires snapshot recovery")
  if not session.fragment then
  assert(vim.api.nvim_buf_is_valid(session.buffer), "native buffer is invalid")
  assert(vim.api.nvim_buf_get_changedtick(session.buffer) == session.changedtick, "native changedtick differs")
  assert(session.sentinel and #vim.api.nvim_buf_get_extmark_by_id(session.buffer, session.namespace, session.sentinel, {}) == 2,
    "native document anchor is missing")
  end
  assert(patch.document == session.document and patch.base == session.revision, "patch base differs")
  assert(not session.physical or #array(patch.text_edit) == 0, "physical buffer only accepts metadata patches")
  assert(counter(patch.next) == counter(patch.base) + 1, "patch revision advance differs")
  assert(patch.base_rows == session.row_count and patch.base_blocks == session.sequence:count(), "patch base counts differ")
  counter(patch.next_rows)
  counter(patch.next_blocks)
  local previous, count = nil, patch.base_rows
  local touched = {}
  for _, edit in ipairs(array(patch.text_edit)) do
    local finish = counter(edit.start_row) + counter(edit.removed_rows)
    assert(finish <= patch.base_rows and (not previous or (finish <= previous and edit.start_row < previous)), "text edits overlap or are unordered")
    count = count + #rows(edit.text) - edit.removed_rows
    if edit.append_column ~= nil then
      assert(edit.removed_rows == 1 and #edit.text > 0, "row append must extend one existing row")
      local column = counter(edit.append_column)
      local line_length
      if session.fragment then
        local node = assert(session.sequence:locate(edit.start_row), "missing append row")
        local _, start = session.sequence:position(node.id)
        line_length = #node.entry.text[edit.start_row - start + 1]
      else
        line_length = native_row_length(session.buffer, edit.start_row)
      end
      assert(column == line_length, "row append byte column differs from base")
    end
    local first = session.sequence:locate(math.min(edit.start_row, patch.base_rows - 1))
    local last = session.sequence:locate(math.min(math.max(edit.start_row, finish - 1), patch.base_rows - 1))
    if first and last then
      local first_index, last_index = session.sequence:position(first.id), session.sequence:position(last.id)
      for index = first_index, last_index do touched[session.sequence:at(index).id] = true end
    end
    previous = edit.start_row
  end
  assert(count == patch.next_rows, "patch row count differs")
  local entries, inserted, removed = {}, {}, {}
  previous = nil
  local next_count = patch.base_blocks
  for _, edit in ipairs(array(patch.block_edit)) do
    local finish = counter(edit.start_block) + counter(edit.removed_blocks)
    assert(finish <= patch.base_blocks and (not previous or (finish <= previous and edit.start_block < previous)), "block edits overlap or are unordered")
    for _, id in ipairs(array(edit.inserted)) do
      identity(id)
      assert(not inserted[id], "duplicate inserted identity")
      inserted[id] = true
    end
    for index = edit.start_block, finish - 1 do removed[session.sequence:at(index).id] = true end
    next_count = next_count + #edit.inserted - edit.removed_blocks
    previous = edit.start_block
  end
  assert(next_count == patch.next_blocks, "patch block count differs")
  local changed, retired = {}, {}
  for _, edit in ipairs(array(patch.metadata_edit)) do
    identity(edit.block)
    assert(not changed[edit.block], "duplicate metadata identity")
    assert(type(edit.metadata) == "table", "invalid block metadata")
    changed[edit.block] = true
    entries[edit.block] = { row_count = counter(edit.row_count), metadata = edit.metadata, version = patch.next }
  end
  for _, id in ipairs(array(patch.removed_block)) do
    assert(removed[id] and not inserted[id] and not retired[id], "invalid retired identity")
    retired[id] = true
  end
  for id in pairs(removed) do
    assert(inserted[id] or retired[id], "missing retired identity")
  end
  for id in pairs(inserted) do
    assert(not session.block[id] or removed[id], "duplicate retained identity")
    assert(entries[id] or session.block[id], "missing inserted metadata")
    changed[id] = true
    if not entries[id] then
      local old = session.block[id]
      entries[id] = { row_count = old.row_count, metadata = old.metadata, version = patch.next }
    end
  end
  for id in pairs(touched) do
    if not retired[id] then
      changed[id] = true
      if not entries[id] then
        local old = session.block[id]
        entries[id] = { row_count = old.row_count, metadata = old.metadata, version = patch.next }
      end
    end
  end
  local base_row_cache = {}
  local function read_base_row(row)
    local cached = base_row_cache[row]
    if cached ~= nil then return cached end
    local line = assert(vim.api.nvim_buf_get_lines(session.buffer, row, row + 1, true)[1], "missing resulting row")
    base_row_cache[row] = line
    return line
  end
  local function read_row(row)
    if options and options.read_row then return options.read_row(row) end
    return read_patched_row(patch, read_base_row, row)
  end
  local function validate_boundary(row, column)
    if not session.fragment then
      local edit, index, base_row = patched_row_source(patch, row)
      if edit and index == 1 and edit.append_column then
        if column < edit.append_column then
          local byte = vim.api.nvim_buf_get_text(session.buffer, base_row, column, base_row, column + 1, {})[1]:byte()
          return byte < 128 or byte >= 192
        end
        local offset = column - edit.append_column
        local byte = edit.text[1]:byte(offset + 1)
        return offset <= #edit.text[1] and (not byte or byte < 128 or byte >= 192)
      end
    end
    local text = read_row(row)
    local byte = text:byte(column + 1)
    return column <= #text and (not byte or byte < 128 or byte >= 192)
  end
  local released_region, region_owner, region, position = {}, {}, {}, {}
  for _, set in ipairs({ changed, retired }) do
    for id in pairs(set) do
      for _, handle in ipairs(session.marks[id] or {}) do
        assert(#vim.api.nvim_buf_get_extmark_by_id(session.buffer, session.namespace, handle, {}) == 2,
          "native decoration handle is missing")
      end
      local old = session.block[id]
      if old then
        for _, editable_region in ipairs(old.metadata.editable_region) do released_region[editable_region.id] = true end
      end
    end
  end
  local keep_sequence = options and options.keep_sequence == true
  local captured_view
  local validation = cooperative.atomic(function()
    if options and options.capture_view then
      captured_view = options.capture_view(entries, retired)
    end
    session.sequence:begin()
    local valid, failure = pcall(function()
      change_sequence(session.sequence, patch, entries)
      assert(session.sequence:rows() == patch.next_rows, "block row coverage differs")
      for id in pairs(changed) do
        local entry = assert(entries[id])
        local _, start_row = session.sequence:position(id)
        position[id] = start_row
        local block_text = entry.text or (options and options.block_text and options.block_text[id] and options.block_text[id].text)
        local boundary_check = not session.fragment and not block_text and validate_boundary or nil
        validate_metadata({ row_count = entry.row_count, metadata = entry.metadata, start_row = start_row, text = block_text }, read_row, region,
          boundary_check)
        decorations.prepare_structure(entry)
        if not session.fragment then
          decorations.prepare_display(entry, function(row) return read_row(start_row + row) end)
        end
        for _, editable_region in ipairs(entry.metadata.editable_region) do
          assert(not session.region_owner[editable_region.id] or released_region[editable_region.id], "duplicate editable region")
          region_owner[editable_region.id] = id
        end
      end
      nodes.validate(session.sequence, changed, retired, session.fold, read_row, validate_boundary)
      node_contract.validate(session.sequence, changed, retired, session)
    end)
    if valid and keep_sequence then
      session.sequence:commit()
    else
      session.sequence:rollback()
    end
    return { valid = valid, failure = failure }
  end)
  if not validation.valid then error(validation.failure) end
  return { block = entries, position = position, region = region, changed = changed, retired = retired,
    released_region = released_region, region_owner = region_owner, retained_view = captured_view }
end

local function install_layout(session, id, entry, row, locate)
  if locate and session.project_source and not session.projection.mapping[id] then return {} end
  local marks = require("forge.content_layout").install(session.buffer, session.namespace,
    row, entry, locate, session.materialized_prefix)
  if session.timestamps then session.timestamps[id] = nil end
  local opened = entry.metadata.exchange_opened_at_ms
  if not opened then return marks end
  if locate then row = locate(row) end
  if not row then return marks end
  local timestamps = require("forge.timestamps")
  marks[#marks + 1] = timestamps.install(session, id, row, opened)
  return marks
end

local function clear_block_clocks(session, id)
  if not session.clock_marks then return end
  local marks = session.clock_marks[id]
  if marks then
    for _, item in ipairs(marks) do
      pcall(vim.api.nvim_buf_del_extmark, session.buffer, session.clock_namespace, item.handle)
    end
    session.clock_marks[id] = nil
  end
  if session.clocks then session.clocks[id] = nil end
end

local function install_block_clocks(session, id, entry, start_row, locate, now_ms)
  local clocks = entry.metadata.clocks
  if not clocks or #clocks == 0 then return end
  session.clocks = session.clocks or {}
  session.clock_marks = session.clock_marks or {}
  session.clocks[id] = clocks
  local marks = {}
  for _, clock in ipairs(clocks) do
    local row = start_row + clock.row
    if locate then row = locate(row) end
    if row then
      local line = vim.api.nvim_buf_get_lines(session.buffer, row, row + 1, false)[1] or ""
      if clock.column <= #line then
        local label = M.format_clock(clock, now_ms)
        local handle = vim.api.nvim_buf_set_extmark(session.buffer, session.clock_namespace, row, clock.column, {
          virt_text = { { label, clock.capture } },
          virt_text_pos = "inline",
          right_gravity = false,
        })
        marks[#marks + 1] = { handle = handle, clock = clock, label = label }
      end
    end
  end
  if #marks > 0 then session.clock_marks[id] = marks end
end

local function refresh_visible_clocks(session)
  if not session.clocks or not next(session.clocks) or not vim.api.nvim_buf_is_valid(session.buffer) then
    if session.stop_clocks then session.stop_clocks() session.stop_clocks = nil end
    return
  end
  if session.applying then return end
  local windows = vim.fn.win_findbuf(session.buffer)
  if #windows == 0 then return end
  local ranges = {}
  for _, window in ipairs(windows) do
    if vim.api.nvim_win_is_valid(window) then
      ranges[#ranges + 1] = { vim.fn.line("w0", window) - 1, vim.fn.line("w$", window) - 1 }
    end
  end
  if #ranges == 0 then return end
  local now = M.clock_now_ms()
  local changed = false
  for _, marks in pairs(session.clock_marks or {}) do
    for _, item in ipairs(marks) do
      local position = vim.api.nvim_buf_get_extmark_by_id(session.buffer, session.clock_namespace, item.handle, {})
      local row = position[1]
      if row then
        local visible = false
        for _, range in ipairs(ranges) do
          if row >= range[1] and row <= range[2] then visible = true break end
        end
        if visible then
          local label = M.format_clock(item.clock, now)
          if label ~= item.label then
            vim.api.nvim_buf_set_extmark(session.buffer, session.clock_namespace, row, position[2], {
              id = item.handle,
              virt_text = { { label, item.clock.capture } },
              virt_text_pos = "inline",
              right_gravity = false,
            })
            item.label = label
            changed = true
          end
        end
      end
    end
  end
  if changed then require("forge.infra.command_line_redraw").request() end
end

local function sync_clock_loop(session)
  if session.clocks and next(session.clocks) then
    if not session.stop_clocks then
      session.stop_clocks = require("forge.infra.render_loop").every(1000, function()
        refresh_visible_clocks(session)
      end)
    end
  elseif session.stop_clocks then
    session.stop_clocks()
    session.stop_clocks = nil
  end
end

local function install_metadata(session, prepared, replace_all)
  local physical_row = prepared.source_projected and session.physical_row or nil
  local layout_row = prepared.source_projected and session.source_layout_row or physical_row
  node_contract.update(session, prepared, replace_all)
  if replace_all then
    vim.api.nvim_buf_clear_namespace(session.buffer, session.namespace, 0, -1)
    if session.clock_namespace then vim.api.nvim_buf_clear_namespace(session.buffer, session.clock_namespace, 0, -1) end
    session.marks = {}
    session.layout_marks = {}
    session.clocks = {}
    session.clock_marks = {}
    if session.timestamps then session.timestamps = {} end
    session.sentinel = vim.api.nvim_buf_set_extmark(session.buffer, session.namespace, 0, 0, {})
  end
  for _, set in ipairs({ prepared.changed, prepared.retired }) do
    for id in pairs(set) do
      local mark = session.marks[id] or {}
      for _, handle in ipairs(mark) do
        vim.api.nvim_buf_del_extmark(session.buffer, session.namespace, handle)
      end
      session.marks[id] = nil
      clear_block_clocks(session, id)
      if session.timestamps then session.timestamps[id] = nil end
      if session.layout_marks then session.layout_marks[id] = nil end
    end
  end
  local clock_now
  for id in pairs(prepared.changed) do
      local entry, mark = prepared.block[id], {}
      local start_row = prepared.position[id]
      local layout_marks = install_layout(session, id, entry, start_row, layout_row)
      session.layout_marks = session.layout_marks or {}
      session.layout_marks[id] = layout_marks
      vim.list_extend(mark, layout_marks)
      if entry.metadata.clocks and #entry.metadata.clocks > 0 then
        clock_now = clock_now or M.clock_now_ms()
        install_block_clocks(session, id, entry, start_row, layout_row or physical_row, clock_now)
      end
      -- A source renderer that paints its visible rows owns their highlights and conceal marks.
      -- Hidden rows have no physical byte columns at which canonical marks could be installed.
      local row_marks = prepared.source_projected and session.projection_owns_row_marks and {} or entry.metadata
      local function install_range(range, options)
        local first, last = start_row + range.start.row, start_row + range["end"].row
        if physical_row then
          local map_layout_row = layout_row or physical_row
          first = map_layout_row(first)
          last = range["end"].column == 0 and physical_row(last) or map_layout_row(last)
          if not first or not last or last < first then return end
          local first_text = vim.api.nvim_buf_get_lines(session.buffer, first, first + 1, false)[1] or ""
          local last_text = vim.api.nvim_buf_get_lines(session.buffer, last, last + 1, false)[1] or ""
          if range.start.column > #first_text or range["end"].column > #last_text then return end
        end
        options.end_row, options.end_col = last, range["end"].column
        options.strict = true
        mark[#mark + 1] = vim.api.nvim_buf_set_extmark(session.buffer, session.namespace, first, range.start.column, options)
      end
      for _, decoration in ipairs(row_marks.decoration or {}) do
        local icon, before = decorations.code_icon(decoration.capture, decoration.priority)
        if icon then
          local anchor = before and decoration.range.start or decoration.range["end"]
          install_range({ start = anchor, ["end"] = anchor }, icon)
        else
          install_range(decoration.range, { hl_group = decoration.capture,
            hl_eol = decorations.full_width(decoration.capture), priority = decoration.priority })
          local padding = decorations.heading_padding(decoration.capture, decoration.priority)
          if padding then
            local anchor = decoration.range["end"]
            install_range({ start = anchor, ["end"] = anchor }, padding)
          end
        end
      end
      for _, conceal in ipairs(row_marks.conceal or {}) do
        install_range(conceal.range, { conceal = conceal.replacement, conceal_lines = conceal.line and "" or nil })
      end
      session.marks[id] = mark
      cooperative.checkpoint()
  end
  sync_clock_loop(session)
end

---Reanchor source layout and release row marks owned by the local projection.
---@param session table
---@param locate fun(row: integer): integer? Returns nil for hidden source rows.
function M.refresh_source_layout(session, locate)
  session.layout_marks = session.layout_marks or {}
  local clock_now
  for index = 0, session.sequence:count() - 1 do
    local node = session.sequence:at(index)
    local previous = {}
    for _, handle in ipairs(session.layout_marks[node.id] or {}) do
      previous[handle] = true
      vim.api.nvim_buf_del_extmark(session.buffer, session.namespace, handle)
    end
    local retained = {}
    for _, handle in ipairs(session.marks[node.id] or {}) do
      if not previous[handle] then
        if session.projection_owns_row_marks then
          vim.api.nvim_buf_del_extmark(session.buffer, session.namespace, handle)
        else
          retained[#retained + 1] = handle
        end
      end
    end
    local _, start = session.sequence:position(node.id)
    local marks = install_layout(session, node.id, node.entry, start, locate)
    session.layout_marks[node.id] = marks
    vim.list_extend(retained, marks)
    session.marks[node.id] = retained
    if node.entry.metadata.clocks and #node.entry.metadata.clocks > 0 then
      clear_block_clocks(session, node.id)
      clock_now = clock_now or M.clock_now_ms()
      install_block_clocks(session, node.id, node.entry, start, locate, clock_now)
    end
  end
  sync_clock_loop(session)
end

---Resolve a region against the committed document before any local edits.
---@param session table
---@param id string
---@return ForgeEditableAnchor?
function M.region_anchor(session, id)
  local owner = session.region_owner[id]
  if not owner then return nil end
  local _, start_row = session.sequence:position(owner)
  for _, region in ipairs(session.block[owner].metadata.editable_region) do
    if region.id == id then
      return {
        start = { row = start_row + region.range.start.row, column = region.range.start.column },
        finish = { row = start_row + region.range["end"].row, column = region.range["end"].column },
      }
    end
  end
  error("editable region metadata is missing")
end

local function attach_regions(session, prepared)
  if not session.edit_options then return end
  local anchor, region_state = {}, {}
  for id in pairs(prepared.changed) do
    local block = prepared.block[id]
    local start_row = prepared.position[id]
    for _, region in ipairs(block.metadata.editable_region) do
      session.editable.sequence = math.max(session.editable.sequence, region.sequence or 0)
      region_state[region.id] = { revision = region.revision }
      anchor[region.id] = {
        start = { row = start_row + region.range.start.row, column = region.range.start.column },
        finish = { row = start_row + region.range["end"].row, column = region.range["end"].column },
      }
    end
  end
  if session.editable.native then
    editable.update_regions(session.editable, anchor, region_state, prepared.released_region, function(id)
      return assert(M.region_anchor(session, id), "editable region has no block owner")
    end)
  else
    session.editable.region = region_state
    editable.attach(session.editable, session.buffer, anchor, vim.tbl_extend("force", session.edit_options, {
      restored = function() session.changedtick = vim.api.nvim_buf_get_changedtick(session.buffer) end,
    }))
  end
end

--- Writes one row run, keeping a one-row replacement on the cheaper in-row path.
---@param buffer integer
---@param start_row integer
---@param finish integer
---@param text string[]
local function write_rows(buffer, start_row, finish, text)
  if finish - start_row == 1 and #text == 1 then
    local previous = vim.api.nvim_buf_get_lines(buffer, start_row, finish, true)[1]
    if previous == text[1] then return end
    vim.api.nvim_buf_set_text(buffer, start_row, 0, start_row, #previous, text)
  else
    vim.api.nvim_buf_set_lines(buffer, start_row, finish, true, text)
  end
end

--- Applies descending edits while retaining untouched text and extmarks.
--- Exact patches write each edit range directly. Set `diff` for whole-buffer replacements
--- (such as editable-region restores) that must skip unchanged rows to preserve marks.
---@param buffer integer
---@param edits {start_row: integer, removed_rows: integer, text: string[], append_column: integer?}[]
---@param empty? boolean Whether the old document consists only of Neovim's placeholder line.
---@param diff? boolean Whether multi-row edits should diff against existing buffer lines.
function M.apply_text_edits(buffer, edits, empty, diff)
  for _, edit in ipairs(edits) do
    local finish = empty and 1 or edit.start_row + edit.removed_rows
    if edit.append_column then
      vim.api.nvim_buf_set_text(buffer, edit.start_row, edit.append_column, edit.start_row, edit.append_column, edit.text)
    elseif not diff or empty or edit.removed_rows < 2 or #edit.text < 2 then
      write_rows(buffer, edit.start_row, finish, edit.text)
    else
      local previous = vim.api.nvim_buf_get_lines(buffer, edit.start_row, finish, true)
      local hunk_list = vim.text.diff(table.concat(previous, "\n") .. "\n", table.concat(edit.text, "\n") .. "\n",
        { result_type = "indices" })
      ---@cast hunk_list integer[][]
      for index = #hunk_list, 1, -1 do
        local hunk = hunk_list[index]
        local removed_first, removed_count, inserted_first, inserted_count = hunk[1], hunk[2], hunk[3], hunk[4]
        -- An insertion names the row it follows; a replacement or deletion names its first row.
        local first = edit.start_row + (removed_count == 0 and removed_first or removed_first - 1)
        local text = {}
        for row = inserted_first, inserted_first + inserted_count - 1 do text[#text + 1] = edit.text[row] end
        write_rows(buffer, first, first + removed_count, text)
      end
    end
  end
end

local function commit_patch(session, patch)
  if editable.suspend_generated_text(session.editable) then
    return { kind = "Deferred", edit_sequence = session.editable.sequence }
  end
  local perf = require("forge.infra.perf")
  local outer_started = perf.timing_enabled() and perf.now() or nil
  local descriptor = type(patch) == "table" and patch or {}
  local timing = perf.enabled("harness") and { document = session.document, revision = descriptor.next,
    rows = descriptor.next_rows, text_edits = type(descriptor.text_edit) == "table" and #descriptor.text_edit or nil,
    metadata_edits = type(descriptor.metadata_edit) == "table" and #descriptor.metadata_edit or nil } or nil
  local started = timing and perf.now() or 0
  local previous = started
  local function checkpoint(phase)
    if not timing then return end
    local now = perf.now()
    timing[phase .. "_ms"] = (now - previous) / 1e6
    previous = now
  end
  local function finish(status)
    if outer_started and not timing then
      perf.diagnostic("ui.buffer.patch", { document = session.document, revision = descriptor.next,
        elapsed_ms = perf.elapsed_ms(outer_started), status = status })
    end
    if not timing then return end
    timing.status, timing.elapsed_ms = status, perf.elapsed_ms(started)
    perf.event("harness", "ui.buffer.patch", timing)
  end
  local ok, prepared = pcall(M.preflight, session, patch, {
    keep_sequence = true,
    capture_view = function(entries, retired)
      return buffer_view.capture(session, function(id)
        local entry = not retired[id] and (entries[id] or session.block[id])
        return entry ~= nil and entry ~= false and entry.row_count > 0
      end)
    end,
  })
  checkpoint("preflight")
  if not ok then finish("preflight_failed") return M.fail_apply(session, prepared) end
  return cooperative.atomic(function()
    if session.before_commit then session.before_commit() end
    local retained_view = prepared.retained_view
    checkpoint("view_capture")
    prepared.retain_folds = true
    for _, edit in ipairs(patch.text_edit) do
      if edit.removed_rows ~= 1 or #edit.text ~= 1 then prepared.retain_folds = false break end
    end
    local readonly = vim.bo[session.buffer].readonly
    ok, prepared.failure = pcall(function()
      assert(not vim.in_fast_event(), "buffer mutation requires the main loop")
      session.applying = true
      for id in pairs(prepared.retired) do session.block[id] = nil end
      for id, entry in pairs(prepared.block) do session.block[id] = entry end
      nodes.update(session, prepared, false)
      checkpoint("sequence_and_folds")
      editable.applying(session.editable, true)
      if not session.physical then
        vim.bo[session.buffer].readonly = false
        vim.bo[session.buffer].modifiable = true
      end
      if session.editable.native then session.editable.native.update_ns, session.editable.native.update_count = 0, 0 end
      local text_started = timing and perf.now()
      M.apply_text_edits(session.buffer, patch.text_edit, session.row_count == 0)
      if timing then
        timing.buffer_api_ms = perf.elapsed_ms(assert(text_started))
        timing.editable_callback_ms = (session.editable.native and session.editable.native.update_ns or 0) / 1e6
        timing.editable_callback_count = session.editable.native and session.editable.native.update_count or 0
      end
      checkpoint("text")
      if not session.physical then vim.bo[session.buffer].modifiable = false end
      install_metadata(session, prepared, false)
      checkpoint("metadata")
      assert(vim.api.nvim_buf_line_count(session.buffer) == math.max(1, patch.next_rows), "native result row count differs")
      if not session.physical then vim.bo[session.buffer].modifiable = false end
    end)
    session.applying = nil
    pcall(function() vim.bo[session.buffer].readonly = readonly end)
    editable.applying(session.editable, false)
    if not ok then finish("mutation_failed") return M.fail_apply(session, prepared.failure) end
    for id in pairs(prepared.released_region) do session.region_owner[id] = nil end
    for id, owner in pairs(prepared.region_owner) do session.region_owner[id] = owner end
    ok, prepared.failure = pcall(function()
      attach_regions(session, prepared)
    end)
    checkpoint("regions")
    if not ok then finish("regions_failed") return M.fail_apply(session, prepared.failure) end
    session.row_count, session.revision = patch.next_rows, patch.next
    session.changedtick = vim.api.nvim_buf_get_changedtick(session.buffer)
    ok, prepared.failure = pcall(function()
      decorations.attach(session)
      checkpoint("decorations")
      buffer_view.restore(session, retained_view)
      if session.show_first_timestamp then require("forge.timestamps").after_commit(session) end
      if session.after_commit then session.after_commit() end
      checkpoint("view_restore")
    end)
    if not ok then finish("presentation_failed") return M.fail_apply(session, prepared.failure) end
    finish("ok")
    return { kind = "Applied", revision = session.revision }
  end)
end

function M.apply_projected_patch(session, patch)
  if session.status == "Closed" then return { kind = "Closed" } end
  if session.local_projection then return { kind = "Deferred" } end
  if editable.suspend_generated_text(session.editable) then return { kind = "Deferred" } end
  return commit_patch(session, patch)
end

---Validate and index a projected snapshot without publishing it into the editor.
function M.prepare_projected_snapshot(session, snapshot)
    assert(vim.api.nvim_buf_is_valid(session.buffer), "native buffer is invalid")
    assert(session.status ~= "Closed", "document is closed")
    assert(snapshot.document == session.document, "snapshot document differs")
    counter(snapshot.revision)
    assert(not session.revision or snapshot.revision >= session.revision, "snapshot revision is stale")
    local order, block, text = {}, {}, {}
    for _, entry in ipairs(array(snapshot.block)) do
      identity(entry.id)
      assert(not block[entry.id], "duplicate snapshot block")
      order[#order + 1] = entry.id
      block[entry.id] = { row_count = #rows(entry.text), metadata = vim.deepcopy(entry.metadata), version = snapshot.revision }
      vim.list_extend(text, entry.text)
      cooperative.checkpoint()
    end
    local region = validate_order(order, block, #text, function(row) return text[row + 1] end)
    if session.physical then
      local native = vim.api.nvim_buf_get_lines(session.buffer, 0, -1, true)
      assert(vim.deep_equal(native, #text == 0 and { "" } or text), "physical buffer differs from projected source")
      assert(next(region) == nil, "physical buffer edits retain file ownership")
    end
    local entries, changed, position, region_owner = {}, {}, {}, {}
    for _, id in ipairs(order) do
      local entry = block[id]
      entries[#entries + 1] = { id = id, entry = entry }
      changed[id], position[id] = true, entry.start_row
      decorations.prepare_structure(entry)
      decorations.prepare_display(entry, function(row) return text[entry.start_row + row + 1] end)
      for _, editable_region in ipairs(entry.metadata.editable_region) do region_owner[editable_region.id] = id end
      cooperative.checkpoint()
    end
    local sequence = BlockSequence.from(entries, cooperative.checkpoint)
    nodes.validate(sequence, changed, {}, nil, function(row) return text[row + 1] end)
    node_contract.validate(sequence, changed, {})
    return { sequence = sequence, block = block, text = text, region = region, changed = changed,
      position = position, region_owner = region_owner, retired = {} }
end

---@param render_source? fun() Synchronously renders projected text after snapshot validation.
---@param mark_phase? fun(field: string) Record completed phases of a timed snapshot.
---@param displaced? fun(id: string, before: ForgeBlockSequence, after: ForgeBlockSequence): boolean Whether a retained block left its original section.
function M.apply_projected_snapshot(session, snapshot, render_source, mark_phase, displaced, candidate)
  assert(not render_source or session.source_projected, "source rendering requires a projected document")
  if session.status == "Closed" then return { kind = "Closed" } end
  if session.expected_changedtick ~= nil and vim.api.nvim_buf_is_valid(session.buffer)
    and vim.api.nvim_buf_get_changedtick(session.buffer) ~= session.expected_changedtick
  then
    return { kind = "SourceChanged", changedtick = vim.api.nvim_buf_get_changedtick(session.buffer) }
  end
  if editable.suspend_generated_text(session.editable) then
    return { kind = "Deferred", edit_sequence = session.editable.sequence }
  end
  local ok, prepared = true, candidate
  if not prepared then ok, prepared = pcall(M.prepare_projected_snapshot, session, snapshot) end
  if not ok then return M.fail_apply(session, prepared) end
  if mark_phase then mark_phase("preflight_ms") end
  return cooperative.atomic(function()
    if session.before_commit then session.before_commit() end
    local retained_view = buffer_view.capture(session, function(id)
      local survives = prepared.block[id] ~= nil and prepared.block[id].row_count > 0
      return survives, displaced and displaced(id, session.sequence, prepared.sequence)
    end)
    if mark_phase then mark_phase("view_capture_ms") end
    local readonly = vim.bo[session.buffer].readonly
    ok, prepared.failure = pcall(function()
      assert(not vim.in_fast_event(), "buffer mutation requires the main loop")
      editable.detach(session.editable)
      session.applying = true
      if session.generated and not session.generated_owned then
        vim.bo[session.buffer].buftype = "nofile"
        vim.bo[session.buffer].bufhidden = "hide"
        vim.bo[session.buffer].swapfile = false
        if vim.bo[session.buffer].filetype ~= session.generated_filetype then
          vim.bo[session.buffer].filetype = session.generated_filetype
        end
        session.generated_owned = true
      end
      if mark_phase then mark_phase("buffer_setup_ms") end
      session.sequence, session.block, session.region_owner = prepared.sequence, prepared.block, prepared.region_owner
      nodes.update(session, prepared, true)
      if mark_phase then mark_phase("sequence_and_folds_ms") end
      if not session.physical then
        vim.bo[session.buffer].readonly = false
        vim.bo[session.buffer].modifiable = true
        if render_source then render_source()
        elseif session.editable.policy then
          M.apply_text_edits(session.buffer, { { start_row = 0, removed_rows = vim.api.nvim_buf_line_count(session.buffer),
            text = prepared.text } }, false, true)
        else vim.api.nvim_buf_set_lines(session.buffer, 0, -1, true, prepared.text) end
        vim.bo[session.buffer].modifiable = false
      end
      prepared.source_projected = render_source ~= nil
      install_metadata(session, prepared, true)
      if prepared.collapsed_signs then
        local options = { sign_text = "▸", sign_hl_group = "Normal", priority = 200, right_gravity = true, strict = true }
        for row = 1, #prepared.text do
          local id = prepared.collapsed_signs[row]
          if id then
            local mark = vim.api.nvim_buf_set_extmark(session.buffer, session.namespace, row - 1, 0, options)
            session.marks[id], session.layout_marks[id] = { mark }, { mark }
          end
        end
      end
      if not session.physical then vim.bo[session.buffer].modifiable = false end
      attach_regions(session, prepared)
      if mark_phase then mark_phase("metadata_ms") end
    end)
    session.applying = nil
    pcall(function() vim.bo[session.buffer].readonly = readonly end)
    if not ok then return M.fail_apply(session, prepared.failure) end
    session.row_count, session.revision = #prepared.text, snapshot.revision
    session.changedtick = vim.api.nvim_buf_get_changedtick(session.buffer)
    session.status, session.diagnostic = "Applied", nil
    session.expected_changedtick = nil
    ok, prepared.failure = pcall(function()
      decorations.attach(session)
      buffer_view.restore(session, retained_view)
      if session.show_first_timestamp then require("forge.timestamps").after_commit(session) end
      if session.after_commit then session.after_commit() end
    end)
    if not ok then return M.fail_apply(session, prepared.failure) end
    return { kind = "Applied", revision = session.revision }
  end)
end

--- Prepares a generated update in bounded slices and commits it in one editor callback.
---@param session table
---@param update table Snapshot or patch for this document.
---@param alive fun(): boolean
---@param done fun(result: table)
function M.apply_async(session, update, alive, done)
  if session.status == "Closed" or not vim.api.nvim_buf_is_valid(session.buffer) then done({ kind = "Closed" }) return end
  if session.update_pending then done({ kind = "Deferred" }) return end
  if type(update) ~= "table" then done(M.fail_apply(session, "Native update requires a snapshot or patch object")) return end
  local token = {}
  local readonly = vim.bo[session.buffer].readonly
  local observed_tick = vim.api.nvim_buf_get_changedtick(session.buffer)
  session.update_pending = token
  -- Set when the caller's `alive` ends the work between slices. The owner withdrew the update, so
  -- the replica keeps its last applied state instead of being marked desynchronized.
  local withdrawn = false
  cooperative.run(function()
    if update.patch then
      array(update.patch)
      assert(#update.patch <= 64, "publication exceeds the native pending-patch limit")
      -- Each patch commits atomically and leaves a complete revision, so a backlog yields between
      -- patches instead of holding the main loop for the whole catch-up.
      local result = { kind = "Applied", revision = session.revision }
      for _, patch in ipairs(update.patch) do
        result = cooperative.atomic(function() return M.apply_patch(session, patch) end)
        if result.kind ~= "Applied" then return result end
        local touched_rows = 0
        for _, edit in ipairs(patch.text_edit or {}) do touched_rows = touched_rows + edit.removed_rows + #edit.text end
        cooperative.checkpoint(touched_rows + 1)
      end
      return result
    end
    if update.block then return M.apply_snapshot(session, update) end
    return M.apply_patch(session, update)
  end, function()
    if session.update_pending ~= token or session.status == "Closed"
      or not vim.api.nvim_buf_is_valid(session.buffer)
      or vim.api.nvim_buf_get_changedtick(session.buffer) ~= observed_tick then return false end
    if alive() then return true end
    withdrawn = true
    return false
  end, function(result, failure, timing)
    if session.update_pending ~= token then return end
    session.update_pending = nil
    session.applying = nil
    session.update_timing = { slices = timing.slices, maximum_ms = timing.maximum_ms,
      maximum_prepare_ms = timing.maximum_prepare_ms, maximum_commit_ms = timing.maximum_commit_ms }
    if failure then
      session.applying = nil
      if session.status ~= "Closed" and vim.api.nvim_buf_is_valid(session.buffer) then
        vim.bo[session.buffer].modifiable = false
        vim.bo[session.buffer].readonly = readonly
        result = withdrawn and { kind = "Cancelled" } or M.fail_apply(session, failure)
      else result = { kind = "Closed" } end
    end
    require("forge.infra.perf").event("harness", "ui.document.slices", {
      document = session.document, revision = update.revision or update.next,
      slices = timing.slices, maximum_ms = timing.maximum_ms,
      maximum_prepare_ms = timing.maximum_prepare_ms, maximum_commit_ms = timing.maximum_commit_ms,
      status = result and result.kind or "Failed",
    })
    done(result)
    -- A view applied while the user sits at a `:` prompt is otherwise drawn only when they leave it.
    require("forge.infra.command_line_redraw").request()
  end, function()
    if vim.api.nvim_buf_is_valid(session.buffer) then
      observed_tick = vim.api.nvim_buf_get_changedtick(session.buffer)
    end
  end)
end

local function release(session, preserve_buffer)
  if session.status == "Closed" then return end
  if session.stop_timestamps then session.stop_timestamps() end
  if session.stop_clocks then session.stop_clocks() session.stop_clocks = nil end
  session.clocks, session.clock_marks = {}, {}
  session.status = "Closed"
  if session.lifecycle_autocmd then
    pcall(vim.api.nvim_del_autocmd, session.lifecycle_autocmd)
    session.lifecycle_autocmd = nil
  end
  editable.detach(session.editable)
  nodes.detach(session)
  decorations.detach(session)
  if vim.api.nvim_buf_is_valid(session.buffer) then
    if preserve_buffer or session.physical or (session.generated and not session.generated_owned) then
      vim.api.nvim_buf_clear_namespace(session.buffer, session.namespace, 0, -1)
      if session.clock_namespace then vim.api.nvim_buf_clear_namespace(session.buffer, session.clock_namespace, 0, -1) end
      vim.b[session.buffer].forge_native_document = session.previous_native
    else
      vim.api.nvim_buf_delete(session.buffer, { force = true })
    end
  end
  session.transfer.active = nil
  session.local_patch, session.gutter_selection, session.edit_options = nil, nil, nil
  session.editable.region, session.editable.suspended = {}, false
  session.marks, session.block, session.region_owner = {}, {}, {}
  session.sequence = BlockSequence.new()
end

--- Releases a clean replica, optionally retaining its physical buffer. Drafts defer release.
---@param session table
---@param options? {preserve_buffer?: boolean}
function M.close(session, options)
  if session.status == "Closed" then return end
  if editable.suspend_generated_text(session.editable) then
    return { kind = "Deferred", edit_sequence = session.editable.sequence }
  end
  release(session, options and options.preserve_buffer)
end

--- Revokes a replica after its host generation has been collected.
--- Retained physical text and changedtick govern admission into the replacement generation.
---@param session table
function M.invalidate(session)
  release(session, true)
end

function M.apply_snapshot_part(session, part)
  if session.status == "Closed" then return { kind = "Closed" } end
  local snapshot, failure, status = snapshot_transfer.accept(session.transfer, part)
  if failure then return M.fail_apply(session, failure) end
  if not snapshot then return { kind = status } end
  return M.apply_snapshot(session, snapshot)
end

--- Select the first matching target in native metadata order at an exact source position.
---@param targets {id: string, range: {start: {row: integer, column: integer}, ["end"]: {row: integer, column: integer}}}[]
---@param position {row: integer, column: integer}
---@return string?
function M.target_at(targets, position)
  for _, target in ipairs(targets) do
    if before_or_equal(target.range.start, position) and not before_or_equal(target.range["end"], position) then
      return target.id
    end
  end
end

---@param session table
---@param row integer
---@param column integer
---@return {block: string, position: {row: integer, column: integer}, target: string?, display_indent?: integer}?
local function projected_location(session, row, column)
  local native = session.editable and session.editable.native
  if native then
    local low, high = 0, session.sequence:count() - 1
    local selected
    while low <= high do
      local index = math.floor((low + high) / 2)
      local candidate = session.sequence:at(index)
      local _, source_row = session.sequence:position(candidate.id)
      local physical = M.physical_row(session, source_row)
      if physical <= row then selected = candidate low = index + 1 else high = index - 1 end
    end
    if not selected then return nil end
    local _, source_row = session.sequence:position(selected.id)
    local offset = row - M.physical_row(session, source_row)
    local position = { row = offset, column = column }
    return { block = selected.id, position = position, target = M.target_at(selected.entry.metadata.target, position) }
  end
  local node = session.sequence:locate(row)
  if not node then return nil end
  local _, start_row = session.sequence:position(node.id)
  local position = { row = row - start_row, column = column }
  return { block = node.id, position = position, target = M.target_at(node.entry.metadata.target, position) }
end

---Resolve a position in the displayed block, never an action's source coordinates.
function M.display_location(session, row, column)
  if session.decoration_location then return session.decoration_location(row) end
  return projected_location(session, row, column)
end

---Resolve a command target, which may use unfiltered source coordinates.
function M.locate(session, row, column)
  if session.locate then return session.locate(row, column) end
  return projected_location(session, row, column)
end

---@param session table
---@param row integer Canonical generated source row.
---@return integer
function M.physical_row(session, row)
  if session.physical_row then return session.physical_row(row) end
  local native = session.editable.native
  if not native then return row end
  local delta, preceding = 0, -1
  for region, anchor in pairs(native.anchor) do
    local owner = session.region_owner[region]
    if owner then
      local _, start = session.sequence:position(owner)
      for _, metadata in ipairs(session.block[owner].metadata.editable_region) do
        local finish = start + metadata.range["end"].row
        if metadata.id == region and finish < row and finish > preceding then
          delta, preceding = anchor.finish.row - finish, finish
        end
      end
    end
  end
  return row + delta
end

---Map a canonical source column into its displayed row.
---@param session table
---@param row integer Canonical generated source row.
---@param column integer Canonical byte column.
---@return integer
function M.physical_column(session, row, column)
  return session.physical_column and session.physical_column(row, column) or column
end

---@class ForgeBufferFragment
---@field document string
---@field revision integer
---@field row_count integer
---@field sequence ForgeBlockSequence
---@field block table<string, table>
---@field fold table
---@field fragment true
---@field status string
---@field editable_source? boolean
---@field region_owner table<string, string>

---@param snapshot table
---@return ForgeBufferFragment
function M.fragment(snapshot, editable_source, previous)
  identity(snapshot.document)
  counter(snapshot.revision)
  local fragment = { document = snapshot.document, revision = snapshot.revision, fragment = true, editable_source = editable_source,
    status = "Applied", row_count = 0, block = {}, marks = {}, region_owner = {} }
  local order, entries, text, changed, position = {}, {}, {}, {}, {}
  for _, block in ipairs(array(snapshot.block)) do
    identity(block.id)
    assert(not fragment.block[block.id], "duplicate body block")
    local entry = previous and previous.block[block.id]
    if not entry or entry.text ~= block.text or entry.metadata ~= block.metadata then
      entry = { row_count = #rows(block.text), text = block.text, metadata = block.metadata }
      decorations.prepare_structure(entry)
    end
    fragment.block[block.id] = entry
    order[#order + 1], entries[#entries + 1] = block.id, { id = block.id, entry = entry }
    changed[block.id], position[block.id] = true, #text
    vim.list_extend(text, block.text)
  end
  local region = validate_order(order, fragment.block, #text, function(row) return text[row + 1] end)
  assert(editable_source or next(region) == nil, "status bodies cannot contain editable regions")
  for id, entry in pairs(fragment.block) do
    for _, field in ipairs(entry.metadata.editable_region) do fragment.region_owner[field.id] = id end
  end
  fragment.sequence, fragment.row_count = BlockSequence.from(entries), #text
  nodes.validate(fragment.sequence, changed, {}, nil, function(row) return text[row + 1] end)
  node_contract.validate(fragment.sequence, changed, {})
  node_contract.update(fragment, { block = fragment.block, changed = changed, retired = {} }, true)
  nodes.update(fragment, { block = fragment.block, changed = changed, retired = {} }, true)
  return fragment
end

---Prepare the visible review entries before any projected rows are measured or drawn.
---@param session table
---@return table snapshot
function M.prepare_source_view(session)
  local owner = session.projection
  local snapshot, mapping = require("forge.node_projection").render(owner)
  for _, block in ipairs(snapshot.block) do
    local entry = session.block[block.id]
    decorations.prepare_display(entry)
  end
  owner.mapping = mapping
  return snapshot
end

local function publish_projection(session)
  local projection = require("forge.node_projection")
  projection.committed_blocks(session)
  local snapshot, mapping = projection.render(session.projection)
  local owner = session.projection
  session.next_projection_mapping = mapping
  local result
  if session.render_folded then
    result = M.apply_projected_snapshot(session, snapshot, function() session.render_folded(snapshot) end)
  -- A full snapshot can introduce the first folds after a flat header.
  -- Until this projection has committed blocks there is no base for a patch.
  elseif session.revision == nil or session.status ~= "Applied" or #owner.blocks == 0 then
    result = M.apply_projected_snapshot(session, snapshot)
  else
    local patch = projection.patch(session, snapshot)
    patch.next = patch.base + 1
    result = M.apply_projected_patch(session, patch)
  end
  if result.kind == "Applied" then
    session.revision = owner.source.revision
    result.revision = session.revision
    owner.blocks, owner.mapping = snapshot.block, mapping
  end
  session.next_projection_mapping = nil
  return result
end

---@param render_source? fun() Synchronously renders a source-projected snapshot without replacing the full buffer.
---@param mark_phase? fun(field: string)
function M.apply_snapshot(session, snapshot, render_source, mark_phase)
  if session.physical or session.source_projected and not session.render_folded then return M.apply_projected_snapshot(session, snapshot, render_source, mark_phase) end
  if editable.suspend_generated_text(session.editable) then return {kind="Deferred"} end
  local nested = session.projection ~= nil
  for _, block in ipairs(snapshot.block) do nested = nested or block.metadata.import_row or block.metadata.type_row or #(block.metadata.fold or {}) > 0
    or session.diff_filter_controls and #(block.metadata.gutter or {}) > 0 end
  if not nested then return M.apply_projected_snapshot(session, snapshot) end
  local ok, source = pcall(M.fragment, snapshot, true, session.projection and session.projection.source)
  if not ok then return M.fail_apply(session, source) end
  source.editable_source = true
  local owner = session.projection or require("forge.node_projection").new(source)
  owner.inline_removals = session.inline_removals
  owner.source = source
  session.projection = owner
  local applied, result = pcall(publish_projection, session)
  if not applied then session.next_projection_mapping = nil return M.fail_apply(session, result) end
  return result
end

function M.apply_patch(session, patch)
  if session.physical or session.source_projected and not session.render_folded then return M.apply_projected_patch(session, patch) end
  if editable.suspend_generated_text(session.editable) then return {kind="Deferred"} end
  if not session.projection then
    local nested = false
    for _, edit in ipairs(patch.metadata_edit or {}) do nested = nested or edit.metadata.import_row or edit.metadata.type_row or #(edit.metadata.fold or {}) > 0
      or session.diff_filter_controls and #(edit.metadata.gutter or {}) > 0 end
    if not nested then return M.apply_projected_patch(session, patch) end
    local snapshot = {document=session.document,revision=session.revision,block={}}
    for index=0,session.sequence:count()-1 do
      local node=session.sequence:at(index)
      local _,start=session.sequence:position(node.id)
      snapshot.block[#snapshot.block+1]={id=node.id,metadata=node.entry.metadata,
        text=vim.api.nvim_buf_get_lines(session.buffer,start,start+node.entry.row_count,true)}
    end
    local source=M.fragment(snapshot,true)
    session.projection=require("forge.node_projection").new(source)
    session.projection.blocks=snapshot.block
  end
  local owner = session.projection
  if not owner then return M.fail_apply(session, "document projection requires a snapshot") end
  local ok, failure = pcall(function()
    local source = owner.source
    local prepared = M.prepare_fragment_patch(source, patch)
    M.apply_fragment_patch(source, patch, prepared)
  end)
  if not ok then return M.fail_apply(session, failure) end
  local applied, result = pcall(publish_projection, session)
  if not applied then session.next_projection_mapping = nil return M.fail_apply(session, result) end
  return result
end

local function publish_fold_choices(session, owner, previous)
  local preserve_view = session.preserve_view
  session.preserve_view = true
  local ok, result = pcall(function()
    if session.project_source then return session.project_source() end
    return publish_projection(session)
  end)
  session.preserve_view = preserve_view
  if not ok then result = M.fail_apply(session, result) end
  if result ~= true and (type(result) ~= "table" or result.kind ~= "Applied") then owner.choice = previous return false end
  return true
end

function M.toggle_diff_filter(session, category)
  local owner = session.projection
  if not owner then return end
  local previous = vim.tbl_extend("force", {}, owner.choice)
  if category == "imports" then require("forge.node_projection").toggle_imports(owner.choice)
  else owner.choice[category] = not owner.choice[category] end
  owner.choice.excluded_files = nil
  local applied = publish_fold_choices(session, owner, previous)
  if applied and session.filters_changed then session.filters_changed() end
  return applied
end

function M.set_file_exclusions(session, excluded)
  local owner = session.projection
  if not owner or vim.deep_equal(owner.choice.excluded_files or {}, excluded) then return end
  local previous = vim.tbl_extend("force", {}, owner.choice)
  owner.choice.excluded_files = excluded
  return publish_fold_choices(session, owner, previous)
end

function M.set_expansion(session, id, expanded)
  if not session.projection then return false end
  if session.expand_region then
    local applied = session.expand_region(id, expanded)
    if applied ~= nil then return applied end
  end
  local owner = session.projection
  local previous = vim.tbl_extend("force", {}, owner.choice)
  owner.choice[id] = not expanded
  local source = owner.source
  local record = source.fold.record[id]
  if not record then owner.choice = previous return false end
  local definition = record.fold
  if expanded and definition.expand_children or not expanded and definition.collapse_children then
    local _, start = source.sequence:position(record.owner)
    local _, finish = source.sequence:position(definition["end"].block)
    start, finish = start + definition.start.row, finish + definition["end"].position.row
    for child_id, child in pairs(source.fold.record) do
      local _, first = source.sequence:position(child.owner)
      local _, last = source.sequence:position(child.fold["end"].block)
      first, last = first + child.fold.start.row, last + child.fold["end"].position.row
      if child_id ~= id and first > start and last <= finish then owner.choice[child_id] = not expanded end
    end
  end
  return publish_fold_choices(session, owner, previous)
end

---@param fragment ForgeBufferFragment
---@return ForgeBufferFragment
function M.fork_fragment(fragment)
  local blocks = {}
  for index = 0, fragment.sequence:count() - 1 do
    local node = fragment.sequence:at(index)
    blocks[#blocks + 1] = { id = node.id, text = node.entry.text, metadata = node.entry.metadata }
  end
  return M.fragment({ document = fragment.document, revision = fragment.revision, block = blocks }, fragment.editable_source, fragment)
end

---@param fragment ForgeBufferFragment
---@param patch table
---@return table
function M.prepare_fragment_patch(fragment, patch)
  local read_base
  local function retained_row(row)
    read_base = read_base or fragment.sequence:base_reader()
    return read_base(row)
  end
  local function read_row(row)
    return read_patched_row(patch, retained_row, row)
  end
  local prepared = M.preflight(fragment, patch, { read_row = read_row })
  assert(fragment.editable_source or next(prepared.region) == nil, "status bodies cannot contain editable regions")
  for id, entry in pairs(prepared.block) do
    entry.text = {}
    for row = 0, entry.row_count - 1 do
      entry.text[row + 1] = read_row(prepared.position[id] + row)
      if row % 64 == 63 then cooperative.checkpoint(64) end
    end
  end
  return prepared
end

--- Adopts a validated source patch without changing its visible projection.
---@param fragment ForgeBufferFragment
---@param patch table
---@param prepared table
function M.apply_fragment_patch(fragment, patch, prepared)
  change_sequence(fragment.sequence, patch, prepared.block)
  for id in pairs(prepared.retired) do fragment.block[id] = nil end
  for id, entry in pairs(prepared.block) do fragment.block[id] = entry end
  node_contract.update(fragment, prepared, false)
  nodes.update(fragment, prepared, false)
  for id in pairs(prepared.released_region) do fragment.region_owner[id] = nil end
  for id, owner in pairs(prepared.region_owner) do fragment.region_owner[id] = owner end
  fragment.revision, fragment.row_count = patch.next, patch.next_rows
end

---@param session table
---@param prepared table Body metadata with positions resolved into the owning buffer.
function M.install_fragment_metadata(session, prepared)
  install_metadata(session, prepared, false)
end

---Publish the metadata for rows already rendered by the source owner.
function M.commit_source_patch(session, fragment, prepared)
  prepared.source_projected = true
  prepared.retain_folds = true
  nodes.update(session, prepared, false)
  install_metadata(session, prepared, false)
  session.changedtick = vim.api.nvim_buf_get_changedtick(session.buffer)
  session.status, session.diagnostic = "Applied", nil
  decorations.attach(session)
  session.revision = fragment.revision
end

return M
