local M = {}

local stash_sides = { "staged", "unstaged", "untracked" }

---Get the ordered source layers of a saved stash.
function M.stash_sides()
  return stash_sides
end

---Identify one immutable stash comparison independently of the active marker.
---@param entry ForgeStashEntry
---@param side string
function M.stash_comparison_key(entry, side)
  return entry.key .. ":" .. entry.target.object .. ":" .. entry.target.position .. ":" .. side
end

---Format a saved stash selector for display and confirmation.
---@param entry ForgeStashEntry
function M.stash_label(entry)
  return ("stash@{%d}  %s"):format(entry.target.position, entry.message)
end

---@class ForgeStatusCommitComparison
---@field document string
---@field oid string
---@field snapshot? table
---@field failure? string
---@field prefix string
---@field unsubscribe? fun()
---@field recovering? boolean
---@field stash? ForgeStashTarget
---@field side? string

---@param document string
---@param oid string
---@param stash? ForgeStashTarget
---@param side? string
---@return ForgeStatusCommitComparison
function M.new(document, oid, stash, side)
  return { document = document .. ":commit:" .. oid, oid = oid, prefix = "commit:" .. oid .. ":",
    stash = stash, side = side }
end

---@param owner ForgeStatusCommitComparison
---@param id integer
---@return string
function M.file_key(owner, id)
  return owner.prefix .. string.format("%.0f", id)
end

---@param session ForgeStatusReplica
---@param document string
---@return ForgeStatusCommitComparison?
function M.owner(session, document)
  for _, owner in pairs(session.commit) do
    if owner.document == document then return owner end
  end
end

local function metadata(owner, value)
  if type(value.replacement_target) == "string" then value.replacement_target = owner.prefix .. value.replacement_target end
  if type(value.extraction_target) == "table" then
    value.extraction_target.block = owner.prefix .. value.extraction_target.block
  end
  if type(value.content_node) == "string" then value.content_node = owner.prefix .. value.content_node end
  for _, section in ipairs(value.section or {}) do section.id = owner.prefix .. section.id end
  for _, target in ipairs(value.target or {}) do target.id = owner.prefix .. target.id end
  for _, fold in ipairs(value.fold or {}) do
    fold.id = owner.prefix .. fold.id
    fold["end"].block = owner.prefix .. fold["end"].block
    if type(fold.heading_start) == "table" then fold.heading_start.block = owner.prefix .. fold.heading_start.block end
  end
end

---@param session ForgeStatusReplica
---@param body_page table
---@return table
function M.namespace_body(session, body_page)
  if body_page.document == session.document then return body_page end
  local owner = M.owner(session, body_page.document)
  if not owner or not owner.snapshot then return body_page end
  local result = vim.deepcopy(body_page)
  result.document, result.file = session.document, M.file_key(owner, body_page.file)
  local body_document = "body:" .. result.file .. ":" .. string.format("%.0f", body_page.generation)
  if type(result.snapshot) == "table" then
    assert(result.snapshot.document == string.format("body:%.0f:%.0f", body_page.file, body_page.generation), "commit body identity differs")
    result.snapshot.document = body_document
    for _, block in ipairs(result.snapshot.block) do
      block.id = owner.prefix .. block.id
      metadata(owner, block.metadata)
    end
  end
  if type(result.patch) == "table" then
    local patch = result.patch
    assert(patch.document == string.format("body:%.0f:%.0f", body_page.file, body_page.generation), "commit patch identity differs")
    patch.document = body_document
    for _, edit in ipairs(patch.block_edit) do
      for index, id in ipairs(edit.inserted) do edit.inserted[index] = owner.prefix .. id end
    end
    for _, edit in ipairs(patch.metadata_edit) do
      edit.block = owner.prefix .. edit.block
      metadata(owner, edit.metadata)
    end
    for index, id in ipairs(patch.removed_block) do patch.removed_block[index] = owner.prefix .. id end
  end
  return result
end

---@param session ForgeStatusReplica
---@param captured ForgeStatusInput
---@return ForgeStatusInput
function M.input(session, captured)
  local location = captured.location
  local model = session.file[location.kind == "file" and location.id or location.file]
  if not model or not model.owner then return captured end
  local owner = model.owner
  local result = vim.deepcopy(captured)
  result.document, result.revision = owner.document, owner.snapshot.revision
  location = result.location
  if location.kind == "file" then location.id = model.record.id else
    location.file = model.record.id
    location.block = location.block:sub(#owner.prefix + 1)
    if location.target then location.target = location.target:sub(#owner.prefix + 1) end
  end
  return result
end

---@param session ForgeStatusReplica
---@param action table
---@return table
function M.rebase_action(session, action)
  if action.document == session.document then return action end
  local owner = M.owner(session, action.document)
  if not owner or not owner.snapshot or action.revision ~= owner.snapshot.revision then return action end
  ---@type table
  local result = vim.deepcopy(action)
  result.document, result.revision = session.document, session.revision
  if result.block then result.block = owner.prefix .. result.block end
  local location = result.location
  if location and location.kind == "file" then
    result.location = vim.tbl_extend("force", location, { id = M.file_key(owner, location.id) })
  elseif location and location.kind == "body" then
    result.location = vim.tbl_extend("force", location, { file = M.file_key(owner, location.file),
      block = owner.prefix .. location.block, target = location.target and owner.prefix .. location.target or nil })
  end
  return result
end

return M
