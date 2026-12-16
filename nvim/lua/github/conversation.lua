local rpc = require("forge.rpc").github
local M = {}

---@class ForgeGithubConversationHead
---@field parent_node_id string
---@field latest_id? string
---@field latest_created_at? string

local function new_comment(previous, head)
  if not head.latest_id or head.latest_id == vim.NIL or head.latest_id == previous.latest_id then return false end
  -- Deleting the last comment can reveal an earlier one. Different comments
  -- created during the same second still need confirmation.
  return type(previous.latest_created_at) ~= "string" or head.latest_created_at >= previous.latest_created_at
end

---Read the current conversation independently of the cached, possibly paginated document.
local function read(repository, number, receive)
  rpc.issue_document({ operation = "conversation_head", repository = repository, number = number },
    function(result, failure)
      if failure then return receive(nil, failure) end
      if type(result) ~= "table" or type(result.parent_node_id) ~= "string" or result.parent_node_id == "" then
        return receive(nil, "GitHub did not identify this conversation.")
      end
      receive(result)
    end)
end

---Capture the opening head while the user types. Check again on submit, after a
---warning is accepted and after uploads. A choice only covers the head it named.
---@param document table
---@param publish fun(text: string, parent: string, done: function)
---@return function
function M.confirmation(document, publish)
  local repository, number = document.repository, document.number
  local replica, identity = document.replica, document.document
  local opening, waiting, failure
  read(repository, number, function(head, problem)
    opening, failure = head, problem
    if waiting then waiting() end
    waiting = nil
  end)
  return function(draft, done)
    local composer = vim.api.nvim_get_current_buf()
    local function current()
      return document.active and not document.host_lost and document.replica == replica
        and document.document == identity and document.repository == repository and document.number == number
        and vim.api.nvim_get_current_buf() == composer
    end
    local function check(accepted, prepared)
      read(repository, number, function(head, problem)
        if not current() then return done(nil, true) end
        if problem then return done(problem) end
        local baseline = accepted or opening
        if baseline and head.parent_node_id ~= baseline.parent_node_id then
          return done("The GitHub conversation changed. Reopen the document before posting.")
        end
        if not accepted or new_comment(accepted, head) then
          -- The choice popup restores Insert mode before invoking on_choice.
          -- Let it return to the draft, then lock only the text the user approved.
          local tick = vim.api.nvim_buf_get_changedtick(composer)
          vim.bo[composer].modifiable = true
          return require("forge.infra.choice_popup").open({
            relative = "editor", title = "Post comment?",
            details = { accepted and "A new comment arrived while you were writing."
              or "Could not check for new comments when you opened the draft." },
            options = { { key = "y", label = "Post anyway", value = true },
              { key = "n", label = "Keep editing", value = false } },
            cancel_label = "Keep editing",
            on_choice = function(yes)
              if not yes or not current() or vim.api.nvim_buf_get_changedtick(composer) ~= tick then
                return done(nil, true)
              end
              vim.bo[composer].modifiable = false
              check(head, prepared)
            end,
          })
        end
        if prepared then return publish(prepared, head.parent_node_id, done) end
        require("github.images").prepare(document, { draft.text }, function(texts, upload_failure)
          if not current() then return done(nil, true) end
          if not texts then return done(upload_failure) end
          if texts[1] ~= draft.text then return check(head, texts[1]) end
          publish(texts[1], head.parent_node_id, done)
        end)
      end)
    end
    if opening or failure then check(opening)
    else waiting = function() check(opening) end end
  end
end

return M
