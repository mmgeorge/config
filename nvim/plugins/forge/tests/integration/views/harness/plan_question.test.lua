local MiniTest = require("mini.test")
local eq = MiniTest.expect.equality
local isolation = dofile("nvim/plugins/forge/tests/support/isolation.lua")
local keymap = dofile("nvim/plugins/forge/tests/support/keymap.lua")

local T = MiniTest.new_set({ hooks = isolation.hooks() })

local function open_questions()
  require("forge").setup({ harness = { provider = "mock" } })
  local view = require("forge.views.harness.plan_question")
  local picker = require("forge.views.picker")
  local requests = {}
  local continued = 0
  local questions = { revision = 1, answer_revision = 0, answer = {}, current_index = 0,
    question_set = { id = "garden", questions = {
      { id = "bed", header = "Garden bed", question = "Use a raised bed?",
        options = { { label = "Raised bed", description = "Use a timber frame" } }, allow_freeform = true },
      { id = "soil", header = "Soil", question = "Mix in compost?",
        options = { { label = "Compost", description = "Add a layer of compost" } }, allow_freeform = true },
    } } }
  MiniTest.finally(function() pcall(view.close) end)
  view.open(questions, {
    transcript_win = vim.api.nvim_get_current_win(),
    answer = function(params, reply) requests[#requests + 1] = { params = params, reply = reply } end,
    continue = function() continued = continued + 1 end,
  })
  local function confirmed(count)
    local snapshot = vim.deepcopy(questions)
    snapshot.answer_revision, snapshot.current_index = count, count
    for index = 1, count do
      local answer = requests[index].params
      snapshot.answer[index] = { question_id = answer.question_id, response = answer.response }
    end
    return snapshot
  end
  return { picker = picker, requests = requests, confirmed = confirmed, continued = function() return continued end }
end

T["continue waits for both answers when replies arrive out of order"] = function()
  local scene = open_questions()
  keymap.invoke("<CR>")
  eq(scene.picker._state_for_test().state.page_index, 2)
  keymap.invoke("<CR>")
  eq(#scene.requests, 2)
  local footer = vim.api.nvim_win_get_config(scene.picker._state_for_test().win).footer[1][1]
  eq(footer:find("y Submit answers  n Revise answers", 1, true) ~= nil, true)
  keymap.invoke("y")
  eq({ scene.picker.is_open("plan_question"), scene.continued() }, { false, 0 })
  scene.requests[2].reply(scene.confirmed(2))
  eq(scene.continued(), 0)
  scene.requests[1].reply(scene.confirmed(1))
  eq(scene.continued(), 1)
  scene.requests[1].reply(scene.confirmed(1))
  eq(scene.continued(), 1)
end

T["an older answer reply keeps the current answer review"] = function()
  local scene = open_questions()
  keymap.invoke("<CR>")
  keymap.invoke("<CR>")
  scene.requests[2].reply(scene.confirmed(2))
  scene.requests[1].reply(scene.confirmed(1))
  local picker = scene.picker._state_for_test()
  eq(picker.spec.page_list[picker.state.page_index].id, "review")
end

return T
