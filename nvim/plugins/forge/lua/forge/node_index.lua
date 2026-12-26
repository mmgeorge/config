local M = {}

---@param session table
---@param prepared table
---@param replace_all boolean
function M.update(session, prepared, replace_all)
  if replace_all then session.node_owner, session.block_node, session.node_parent = {}, {}, {} end
  for _, changed in ipairs({ prepared.changed, prepared.retired }) do
    for id in pairs(changed) do
      local node = session.block_node[id]
      if node then session.node_parent[node] = nil end
      if node and session.node_owner[node] == id then session.node_owner[node] = nil end
      session.block_node[id] = nil
    end
  end
  for id in pairs(prepared.changed) do
    local node = prepared.block[id].metadata.node
    if node then
      session.node_owner[node.id], session.block_node[id] = id, node.id
      if node.parent then session.node_parent[node.id] = node.parent end
    end
  end
end

return M
