-- Unit tests for `forge.views.harness.task` (views/harness/task.lua).
local MiniTest = require("mini.test")
local isolation = dofile("nvim/lua/forge/tests/support/isolation.lua")
local mock_client = dofile("nvim/lua/forge/tests/support/mock_client.lua")
local stub = dofile("nvim/lua/forge/tests/support/stub.lua")
local eq = MiniTest.expect.equality

local T = MiniTest.new_set({ hooks = isolation.hooks() })

T["review_phase_shows_only_after_the_submitting_turn_settles"] = function()
  local task = require("forge.views.harness.task")
  local reviewed = { kind = "plan", phase = "review", status = "waiting" }
  -- A turn may resubmit its plan several times, so a submission it made is not yet the one to review.
  eq(task.label(reviewed, true), "plan · draft")
  eq(task.label(reviewed, false), "plan · review")
  eq(task.label({ kind = "plan", phase = "draft", status = "running" }, true), "plan · draft")
  eq(task.label({ kind = "implement", phase = "implement", status = "paused" }, true), "implement · paused")
end

T["plan_actions_resume_matching_work_and_confirm_replacement"] = function()
  local task = require("forge.views.harness.task")
  mock_client.respond({
    ["session.plan.list"] = {
      { id = "accepted", title = "Accepted plan", state = "accepted", revision_count = 1, digest = "review" },
      { id = "cancelled", title = "Cancelled plan", state = "cancelled", revision_count = 0 },
    },
  })
  local frame
  stub(require("forge.views.picker"), "open", function(spec) frame = spec end)
  local function select(label)
    for _, option in ipairs(frame.page_list[1].option_list) do
      if option.label == label then
        frame.on_confirm({ option = option })
        return
      end
    end
    error("missing picker option " .. label)
  end
  local state = { session = { id = "session", active_task = {
    id = "implementation", revision = "1", kind = "implement", status = "paused", phase = "check",
    execution = { title = "Current implementation", record = { plan_id = "accepted" } },
  } } }
  local action
  local function open()
    task.plans(state, {}, false, function(selected) action = selected end)
  end

  open()
  select("Accepted plan")
  select("Resume task")
  eq(action, { action = "resume" })

  action = nil
  open()
  select("Cancelled plan")
  eq(#frame.page_list[1].option_list, 1)
  select("Reopen draft")
  eq(action, nil)
  select("Replace Current implementation")
  eq(action, { action = "fork", plan_id = "cancelled" })

  state.session.active_task = nil
  open()
  select("Accepted plan")
  select("Start implementation")
  eq(action, { action = "execute", plan_id = "accepted", digest = "review" })
end

return T
