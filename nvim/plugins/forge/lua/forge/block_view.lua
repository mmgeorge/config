local M = {}
local cooperative = require("forge.cooperative")

-- Visibility travels with document choices through incremental file updates.
local filters = require("forge.diff_filters")
M.toggle_imports = filters.toggle_imports

-- Source blocks remain outside Neovim. Visible blocks supply the buffer rows.
local function clipped(values, mapping, editable)
  local result = {}
  for _, value in ipairs(values or {}) do
    if type(value[1]) == "number" then
      local r0, c0, r1, c1 = value[1], value[2], value[3], value[4]
      for _, span in ipairs(mapping) do
        local first = math.max(r0, span.first)
        local last = math.min(r1, span.last)
        local last_column = r1 <= span.last and c1 or 0
        if first < last or first == last and last_column > 0 and first < span.last then
          result[#result + 1] = {
            span.offset + first - span.first,
            first == r0 and c0 or 0,
            span.offset + last - span.first,
            last_column,
            value[5],
            value[6],
          }
        end
      end
    else
      local range = value.range
      if range then
        for _, span in ipairs(mapping) do
          local first = math.max(range.start.row, span.first)
          local last = math.min(range["end"].row, span.last)
          local last_column = range["end"].row <= span.last and range["end"].column or 0
          -- A blank value still owns its insertion point on a visible row.
          local insertion = editable and range.start.row == range["end"].row and range.start.column == last_column
          if first < last or first == last and (last_column > 0 or insertion) and first < span.last then
            local copy = vim.tbl_extend("force", {}, value)
            copy.range = { start = { row = span.offset + first - span.first,
              column = first == range.start.row and range.start.column or 0 },
              ["end"] = { row = span.offset + last - span.first, column = last_column } }
            result[#result + 1] = copy
          end
        end
      end
    end
  end
  return result
end

local function mapped_row(mapping, row)
  for _, span in ipairs(mapping) do
    if row >= span.first and row < span.last then return span.offset + row - span.first end
  end
end

function M.source_position(session, block, position)
  local mapping = session.block_view and session.block_view.mapping[block]
  if not mapping then return position end
  for _, span in ipairs(mapping) do
    if position.row >= span.offset and position.row < span.offset + span.last - span.first then
      return { row = span.first + position.row - span.offset, column = position.column }
    end
  end
  return position
end

---Unlike cursor relocation, an annotation requires its exact source row.
function M.exact_position(mapping, block, row)
  local spans = mapping[block]
  if spans then return mapped_row(spans, row) end
end

function M.contains(owner, block, row)
  return M.exact_position(owner.mapping, block, row) ~= nil
end

function M.visible_position(mapping, block, row)
  local previous
  for _, span in ipairs(mapping[block] or {}) do
    if row >= span.first and row < span.last then return span.offset + row - span.first end
    if row < span.first then return previous or span.offset end
    previous = span.offset + span.last - span.first - 1
  end
  return previous
end

local function fold_rows(source, record)
  local _, start = source.sequence:position(record.owner)
  local finish = record.fold["end"]
  local _, last = source.sequence:position(finish.block)
  return start + record.fold.start.row, last + finish.position.row + (finish.position.column > 0 and 1 or 0)
end

---Open the ancestors of a hidden jump target. Render again when the choices changed.
---@param owner table
---@param block string
---@param offset integer
---@return boolean
function M.reveal(owner, block, offset)
  if M.contains(owner, block, offset) then return false end
  local _, start = owner.source.sequence:position(block)
  if not start then return false end
  local row = start + offset
  for id, record in pairs(owner.source.fold.record) do
    local first, last = fold_rows(owner.source, record)
    if first < row and row < last then owner.choice[id] = false end
  end
  return true
end

-- Choose outline separators after all visibility decisions, including folds and
-- import hiding. Raw source blanks can supply spacing instead of synthetic blocks.
local function compact_outline(source, semantic, visible, mapping)
  local result, previous, pending = {}, nil, nil
  for _, item in ipairs(visible) do
    local entry = item.entry
    local base, suffix = item.id:match("^(.*):(%a+)$")
    local layout = suffix == "spacing" or suffix == "omission" or suffix == "end"
    local target = layout and source.block[base]
    local anchor = (target or entry).metadata.source_anchor
    local scope = type(anchor) == "table" and semantic[anchor.owner] and anchor.owner or nil
    if scope and (target or type(entry.metadata.content_node) ~= "string" and entry.row_count == 1
      and not entry.text[1]:find("%S") and #(entry.metadata.gutter or {}) == 0) then
      mapping[item.id] = nil
      if previous == scope and suffix ~= "end" then
        if suffix ~= "omission" or not pending then pending = item end
      end
    else
      if pending and previous == scope then
        result[#result + 1] = pending
        mapping[pending.id] = pending.spans
      end
      result[#result + 1] = item
      previous, pending = scope, nil
    end
  end
  return result
end

local function render_blocks(owner)
  local source = owner.source
  local hidden, ranges, semantic = {}, {}, {}
  local compact = filters.collect(source, owner.choice, hidden)
  for id, record in pairs(source.fold.record) do
    local first, last = fold_rows(source, record)
    local meta = source.block[record.owner].metadata
    if (meta.section or {})[1] and type(meta.source_anchor) == "table" and meta.source_anchor.owner then
      semantic[meta.source_anchor.owner] = true
    end
    local state = meta.node
    local closed = state and state ~= vim.NIL and state.id == id and state.display == "heading"
    if not state or state == vim.NIL or state.id ~= id then
      closed = owner.choice[id]
      if closed == nil then closed = record.fold.closed end
    end
    ranges[id] = { first = first, last = last, closed = closed, record = record }
    if closed and first + 1 < last then hidden[#hidden + 1] = { first = first + 1, last = last } end
    cooperative.checkpoint()
  end
  table.sort(hidden, function(left, right) return left.first < right.first end)
  local merged = {}
  for _, range in ipairs(hidden) do
    local previous = merged[#merged]
    if previous and range.first <= previous.last then previous.last = math.max(previous.last, range.last)
    else merged[#merged + 1] = range end
  end
  local visible, mapping, hidden_index, index = {}, {}, 1, 0
  while index < source.sequence:count() do
    local node = source.sequence:at(index)
    local entry, spans, offset = node.entry, {}, 0
    local _, first = source.sequence:position(node.id)
    local last, cursor = first + entry.row_count, first
    while merged[hidden_index] and merged[hidden_index].last <= cursor do hidden_index = hidden_index + 1 end
    local current = hidden_index
    while cursor < last do
      local hidden_range = merged[current]
      if not hidden_range or hidden_range.first >= last then
        spans[#spans + 1] = { first = cursor - first, last = last - first, offset = offset }
        break
      end
      if cursor < hidden_range.first then
        spans[#spans + 1] = { first = cursor - first, last = hidden_range.first - first, offset = offset }
        offset = offset + hidden_range.first - cursor
      end
      cursor = math.max(cursor, hidden_range.last)
      current = current + 1
    end
    if #spans > 0 then
      mapping[node.id] = spans
      visible[#visible + 1] = { id = node.id, entry = entry, spans = spans, first = first, fold = {} }
    end
    local covering = merged[hidden_index]
    if covering and first >= covering.first and last < covering.last then
      local next_node = source.sequence:locate(covering.last)
      index = next_node and select(1, source.sequence:position(next_node.id)) or source.sequence:count()
    else index = index + 1 end
    cooperative.checkpoint()
  end
  if compact and next(semantic) then visible = compact_outline(source, semantic, visible, mapping) end
  local by_id = {}
  for _, item in ipairs(visible) do by_id[item.id] = item end
  local function anchor(source_row, forward, column)
    local low, high, found = 1, #visible, nil
    while low <= high do
      local middle = math.floor((low + high) / 2)
      if visible[middle].first <= source_row then found, low = visible[middle], middle + 1
      else high = middle - 1 end
    end
    if found then
      local relative = source_row - found.first
      local previous
      for _, span in ipairs(found.spans) do
        if relative < span.first then
          if forward then return { block = found.id, position = { row = span.offset, column = 0 } } end
          break
        elseif relative < span.last then
          return { block = found.id, position = { row = span.offset + relative - span.first, column = column or 0 } }
        end
        previous = span
      end
      if previous and not forward then
        return { block = found.id, position = { row = previous.offset + previous.last - previous.first - 1, column = 0 } }
      end
    end
    local neighbor = forward and visible[low] or not forward and visible[high - 1]
    if neighbor then
      local span = neighbor.spans[#neighbor.spans]
      return { block = neighbor.id, position = { row = forward and 0 or span.offset + span.last - span.first - 1, column = 0 } }
    end
  end
  for _, range in pairs(ranges) do
    local record = range.record
    local item = by_id[record.owner]
    local start = item and mapped_row(item.spans, record.fold.start.row)
    if start then
      local fold = vim.tbl_extend("force", {}, record.fold)
      fold.start = { row = start, column = record.fold.start.column }
      -- Anchor the exclusive end to the final included row. A fold must not
      -- depend on the identity of the next, unrelated section's first block.
      if range.closed then
        fold["end"] = { block = record.owner, position = { row = start + 1, column = 0 } }
      else
        local finish = anchor(range.last - 1)
        if finish then
          local last_span = by_id[finish.block].spans
          last_span = last_span[#last_span]
          finish.position.row = math.min(finish.position.row + 1, last_span.offset + last_span.last - last_span.first)
        end
        fold["end"] = finish
      end
      fold.closed = range.closed
      if fold.heading_start then
        local _, heading = source.sequence:position(fold.heading_start.block)
        -- A filtered heading prefix starts at the next visible row. An exclusive
        -- fold end instead follows the preceding visible row.
        fold.heading_start = anchor(heading + fold.heading_start.position.row, true, fold.heading_start.position.column)
      end
      item.fold[#item.fold + 1] = fold
    end
  end
  local function same_spans(left, right)
    if left == right then return true end
    if not left or not right or #left ~= #right then return false end
    for index = 1, #left do
      local a, b = left[index], right[index]
      if a.first ~= b.first or a.last ~= b.last or a.offset ~= b.offset then return false end
    end
    return true
  end
  local function same_folds(left, right)
    if left == right then return true end
    if not left or not right or #left ~= #right then return false end
    if #left == 0 then return true end
    return vim.deep_equal(left, right)
  end
  local function has_inline_removal(metadata)
    if not owner.inline_removals or not metadata.source_anchor then return false end
    for _, gutter in ipairs(metadata.gutter or {}) do
      local chunk = gutter.chunk and gutter.chunk[1]
      if chunk and chunk.capture == "ForgeInlineRemovedText" then return true end
    end
    return false
  end
  local blocks, next_cache = {}, {}
  for _, item in ipairs(visible) do
    if #item.fold > 1 then table.sort(item.fold, function(left, right) return left.id < right.id end) end
    local entry, spans, cached = item.entry, item.spans, owner.cache[item.id]
    local display_block
    if cached and cached.entry == entry and same_spans(cached.spans, spans) and same_folds(cached.fold, item.fold) then
      display_block = cached.block
    elseif #spans == 1 and spans[1].first == 0 and spans[1].last == entry.row_count and spans[1].offset == 0
      and not has_inline_removal(entry.metadata)
    then
      local text = entry.text
      local metadata = vim.tbl_extend("force", {}, entry.metadata)
      metadata.fold = item.fold
      if #item.fold > 0 then
        metadata.gutter = vim.list_slice(entry.metadata.gutter or {})
        for _, fold in ipairs(item.fold) do
          if fold.heading_marker then
            local heading = text[fold.start.row + 1] or ""
            metadata.gutter[#metadata.gutter + 1] = {
              position = { row = fold.start.row, column = #heading:match("^%s*") }, placement = "inline", priority = 200,
              chunk = { { text = (fold.closed and "▸" or "▾") .. " ", capture = "Normal" } },
            }
          end
          local marker = metadata.node_marker
          if marker then
            local marker_row = mapped_row(spans, marker.row)
            if marker_row then
              metadata.gutter[#metadata.gutter + 1] = {
                position = { row = marker_row, column = 0 }, placement = "sign", priority = 200,
                chunk = { { text = fold.closed and "▸" or "▾", capture = marker.capture } },
              }
            end
          end
          if fold.closed and fold.collapsed_suffix then
            if text == entry.text then text = vim.list_slice(text) end
            text[fold.start.row + 1] = text[fold.start.row + 1] .. fold.collapsed_suffix
          end
        end
      end
      display_block = { id = item.id, text = text, metadata = metadata }
    else
      local text
      if #spans == 1 and spans[1].first == 0 and spans[1].last == entry.row_count then text = entry.text
      else
        text = {}
        for _, span in ipairs(spans) do
          for source_row = span.first, span.last - 1 do text[#text + 1] = entry.text[source_row + 1] end
        end
      end
      local metadata = vim.tbl_extend("force", {}, entry.metadata)
      for _, name in ipairs({ "target", "decoration", "visible_decoration", "source_highlight", "conceal", "source_overlay", "editable_region" }) do
        metadata[name] = clipped(entry.metadata[name], spans, name == "editable_region")
      end
      if entry.metadata.markdown_segment then
        metadata.markdown_segment = {}
        for _, segment in ipairs(entry.metadata.markdown_segment) do
          local first, last = segment.display.start, segment.display["end"]
          local row = mapped_row(spans, first.row)
          if row then
            metadata.markdown_segment[#metadata.markdown_segment + 1] = vim.tbl_extend("force", segment, {
              display = { start = { row = row, column = first.column },
                ["end"] = { row = row, column = last.column } },
            })
          end
        end
      end
      metadata.gutter, metadata.fold = {}, item.fold
      if entry.metadata.gaps then
        metadata.gaps = {}
        for _, gap in ipairs(entry.metadata.gaps) do
          local row = mapped_row(spans, gap.row)
          if row then metadata.gaps[#metadata.gaps + 1] = vim.tbl_extend("force", gap, { row = row }) end
        end
      end
      for _, gutter in ipairs(entry.metadata.gutter or {}) do
        local target = mapped_row(spans, gutter.position.row)
        if target then
          local copy = vim.tbl_extend("force", {}, gutter)
          copy.position = { row = target, column = gutter.position.column }
          metadata.gutter[#metadata.gutter + 1] = copy
        end
      end
      for _, fold in ipairs(item.fold) do
        if fold.heading_marker then
          local heading = text[fold.start.row + 1] or ""
          metadata.gutter[#metadata.gutter + 1] = {
            position = { row = fold.start.row, column = #heading:match("^%s*") }, placement = "inline", priority = 200,
            chunk = { { text = (fold.closed and "▸" or "▾") .. " ", capture = "Normal" } },
          }
        end
        local marker = metadata.node_marker
        if marker then
          local marker_row = mapped_row(spans, marker.row)
          if marker_row then
            metadata.gutter[#metadata.gutter + 1] = {
              position = { row = marker_row, column = 0 }, placement = "sign", priority = 200,
              chunk = { { text = fold.closed and "▸" or "▾", capture = marker.capture } },
            }
          end
        end
        if fold.closed and fold.collapsed_suffix then
          if text == entry.text then text = vim.list_slice(text) end
          text[fold.start.row + 1] = text[fold.start.row + 1] .. fold.collapsed_suffix
        end
      end
      if owner.inline_removals and metadata.source_anchor then
        text = require("forge.inline_removals").insert_removed_text(text, metadata)
      end
      display_block = { id = item.id, text = text, metadata = metadata }
    end
    blocks[#blocks + 1] = display_block
    next_cache[item.id] = { entry = entry, spans = spans, fold = item.fold, block = display_block }
    cooperative.checkpoint()
  end
  owner.cache = next_cache
  return { document = source.document, revision = source.revision, block = blocks }, mapping
end

function M.new(source)
  return { source = source, choice = {}, mapping = {}, blocks = {}, cache = {} }
end

function M.render(owner)
  return render_blocks(owner)
end

---Flatten the rendered row index only for consumers that need a whole snapshot.
function M.rendered_blocks(session)
  local owner = session.block_view
  if owner.blocks then return owner.blocks end
  local blocks = {}
  session.sequence:visit_range(0, session.sequence:rows(), function(node)
    blocks[#blocks + 1] = owner.cache[node.id].block
  end)
  owner.blocks = blocks
  return blocks
end

-- Use unchanged identities as anchors, including those between disjoint edits.
function M.patch(session, snapshot)
  local blocks, before = snapshot.block, session.block_view.blocks
  local index_by_id, starts, present = {}, {}, {}
  local old_count, new_count = 0, 0
  for index, block in ipairs(before) do
    index_by_id[block.id], starts[index] = index, old_count
    old_count = old_count + #block.text
    if index % 64 == 0 then cooperative.checkpoint(64) end
  end
  starts[#before + 1] = old_count
  for index, block in ipairs(blocks) do
    present[block.id] = true
    new_count = new_count + #block.text
    if index % 64 == 0 then cooperative.checkpoint(64) end
  end
  local block_edits, text_edits, metadata, retired = {}, {}, {}, {}
  local old_end, new_end = #before + 1, #blocks + 1
  local function gap(old_anchor, new_anchor)
    local first, following = old_anchor + 1, new_anchor + 1
    if first < old_end or following < new_end then
      local inserted, text = {}, {}
      for i = first, old_end - 1 do
        if not present[before[i].id] then retired[#retired + 1] = before[i].id end
      end
      for i = following, new_end - 1 do
        local block = blocks[i]
        inserted[#inserted + 1] = block.id
        metadata[#metadata + 1] = { block = block.id, row_count = #block.text, metadata = block.metadata }
        vim.list_extend(text, block.text)
      end
      block_edits[#block_edits + 1] = { start_block = first - 1, removed_blocks = old_end - first, inserted = inserted }
      local removed = starts[old_end] - starts[first]
      if removed > 0 or #text > 0 then
        local later = text_edits[#text_edits]
        if later and starts[old_end] == later.start_row then
          later.start_row, later.removed_rows = starts[first], later.removed_rows + removed
          later.text = vim.list_extend(text, later.text)
        else
          text_edits[#text_edits + 1] = { start_row = starts[first], removed_rows = removed, text = text }
        end
      end
    end
    old_end, new_end = old_anchor, new_anchor
  end
  for index = #blocks, 1, -1 do
    local block = blocks[index]
    local old = index_by_id[block.id]
    if old and old < old_end and (before[old] == block or vim.deep_equal(before[old], block)) then
      gap(old, index)
    end
    if index % 64 == 0 then cooperative.checkpoint(64) end
  end
  gap(0, 0)
  return { document = snapshot.document, base = session.revision, next = snapshot.revision,
    base_rows = old_count, next_rows = new_count, base_blocks = #before, next_blocks = #blocks,
    text_edit = text_edits, block_edit = block_edits, metadata_edit = metadata, removed_block = retired }
end

return M
