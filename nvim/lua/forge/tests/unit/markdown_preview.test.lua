local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local mock_client = dofile("nvim/lua/forge/tests/support/mock_client.lua")
local eq = MiniTest.expect.equality
local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["late_markdown_preview_preserves_newer_draft"] = function()
  local preview = require("forge.markdown_preview")
  local requests = mock_client.record()
  local published = {}
  local id = "draft:1"
  local source = "**new** [label](https://example.test)"
  local function publish(result)
    published[#published + 1] = result
  end
  local function reply(request)
    return { generation = request.spec.params.generation, block = { id = id, text = { "new label" }, metadata = {} } }
  end

  preview.request(id, "old draft", { columns = 80, tabstop = 8 }, publish, publish)
  preview.request(id, source, { columns = 80, tabstop = 8 }, publish)
  preview.request(id, source, { columns = 40, tabstop = 8 }, publish, publish)
  requests[1].progress(reply(requests[1]))
  requests[2].callback(reply(requests[2]))
  eq(published, {})

  local current = requests[3]
  eq(current.spec.method, "markdown.preview")
  eq(current.spec.session_id, nil)
  eq(current.spec.params.source, source)
  eq(current.spec.params.width.columns, 40)
  current.progress(reply(current))
  eq(published, { reply(current) })

  preview.invalidate(id)
  current.callback(reply(current))
  eq(published, { reply(current) })

  preview.request(id, source, { columns = 40, tabstop = 8 }, publish)
  requests[4].callback(reply(requests[4]))
  eq(published, { reply(current), reply(requests[4]) })
end

return T
