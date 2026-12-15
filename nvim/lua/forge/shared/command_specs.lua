--- Declares the status/PR/review/diff command vocabulary: per-command metadata (id,
--- label, keymap group, modes, applicable views) and the hint-bar ordering per view.
--- Pure data shared by keymap setup, the hint bar, and command visibility checks.
---@class ForgeCommandSpecsModule
local M = {}

-- Descriptions shared by plan-check controls and the picker's effective-binding help.
M.plan_check_actions = {
  invocation = "Add or remove the displayed invocation from this plan",
  toggle = "Enable or disable this plan check",
  previous_scope = "Change tests between Planned and Whole suite for this plan",
  next_scope = "Change tests between Planned and Whole suite for this plan",
}

---@type ForgeStatusCommandSpec[]
local effort_specs = {
  { id = "effort_down", label = "effort-", desc = "Previous jumplist entry or lower thinking level",
    modes = { "n", "i" }, keymap = "harness", pinned = false },
  { id = "effort_up", label = "effort+", desc = "Next jumplist entry or higher thinking level",
    modes = { "n", "i" }, keymap = "harness", pinned = false },
}

---@type ForgeStatusCommandSpec[]
M.specs = {
  { id = "toggle_visibility", label = "visibility", desc = "Toggle All/Public diff visibility", modes = "n", keymap = "diff", pinned = false, views = { status = true, pr = true, diff = true, review = true } },
  { id = "toggle_presentation", label = "presentation", desc = "Toggle Full/Semantic diff presentation", modes = "n", keymap = "diff", pinned = false, views = { status = true, pr = true, diff = true, review = true } },
  { id = "toggle", label = "toggle", desc = "Toggle fold or reveal diff context upward", modes = "n", pinned = true, views = { status = true, pr = true, diff = true, review = true } },
  { id = "collapse_parent", label = "Collapse Parent", desc = "Collapse Parent", modes = "n", pinned = true, views = { status = true, pr = true, diff = true, review = true } },
  { id = "next_hunk", label = "next hunk", desc = "Jump to the next hunk", modes = "n", pinned = false, views = { status = true, diff = true } },
  { id = "previous_hunk", label = "previous hunk", desc = "Jump to the previous hunk", modes = "n", pinned = false, views = { status = true, diff = true } },
  { id = "visual_line_with_gutter", label = "select gutter", desc = "Start visual line selection including the diff gutter", modes = "n", pinned = false, views = { status = true, pr = true, diff = true, review = true } },
  { id = "stage", label = "stage", desc = "Stage hunk, file, or selected changed lines", modes = { "n", "x" }, visual = true, pinned = true, views = { status = true } },
  { id = "unstage", label = "unstage", desc = "Unstage hunk, file, or selected changed lines, or unignore file", modes = { "n", "x" }, visual = true, pinned = true, views = { status = true } },
  { id = "ignore", label = "ignore", desc = "Ignore file in Forge only", modes = { "n", "x" }, visual = true, pinned = true, views = { status = true } },
  { id = "stash_activate", label = "set active stash", desc = "Make the stash under the cursor active", modes = "n", views = { status = true } },
  { id = "stash_save", label = "stash", desc = "Move a file, hunk, or selected lines into the active stash", modes = { "n", "x" }, visual = true, views = { status = true } },
  { id = "stash_new", label = "new stash", desc = "Name a new active stash", modes = "n", views = { status = true } },
  { id = "stash_apply", label = "apply stash", desc = "Apply the stash under the cursor and keep it", modes = "n", views = { status = true } },
  { id = "stash_pop", label = "pop stash", desc = "Restore the stash under the cursor and remove it on success", modes = "n", views = { status = true } },
  { id = "stash_drop", label = "drop or archive", desc = "Archive the agent thread under the cursor or drop selected stashes", modes = { "n", "x" }, visual = true, views = { status = true } },
  { id = "stash_restore", label = "put back", desc = "Move selected changes from a stash back to the checkout", modes = { "n", "x" }, visual = true, views = { status = true } },
  { id = "discard", label = "discard", desc = "Discard changes or drop selected stash headings", modes = { "n", "x" }, visual = true, pinned = true, views = { status = true } },
  { id = "ask", label = "ask", desc = "Open a read-only discussion on the selected diff or card", modes = { "n", "x" }, visual = true, pinned = true, views = { status = true, pr = true, review = true } },
  { id = "request_changes", label = "changes", desc = "Ask the Harness session to make changes based on the diff or thread", modes = { "n", "x" }, visual = true, pinned = true, views = { status = true } },
  { id = "commit", label = "commit", desc = "Commit", modes = "n", pinned = true, views = { status = true } },
  { id = "commit_amend", label = "amend", desc = "Edit latest commit message", modes = "n", pinned = false, views = { status = true } },
  { id = "regenerate_about", label = "regenerate About", desc = "Regenerate the About commit message", modes = "n", pinned = false, views = { status = true } },
  { id = "push", label = "push", desc = "Push", modes = "n", pinned = true, views = { status = true } },
  { id = "pull", label = "pull", desc = "Pull", modes = "n", pinned = true, views = { status = true } },
  { id = "pr", label = "pr", desc = "Open pull request", modes = "n", pinned = true, views = { status = true } },
  { id = "branch_create", label = "branch", desc = "Create a branch", modes = "n", pinned = false, views = { status = true } },
  { id = "worktree_new", label = "new worktree", desc = "Create a branch and open its worktree in WezTerm", modes = "n", views = { status = true } },
  { id = "worktree_open", label = "open worktree", desc = "Open an existing worktree in WezTerm", modes = "n", views = { status = true } },
  { id = "walkthrough", label = "walkthrough", desc = "Review walkthrough", modes = "n", pinned = false, views = { status = true } },
  { id = "review", label = "review", desc = "Start PR review", modes = "n", pinned = true, views = { status = true, pr = true } },
  { id = "browse", label = "browse", desc = "Browse pull request", modes = { "n", "x" }, visual = true, pinned = true, views = { pr = true, review = true } },
  { id = "open", label = "open", desc = "Open an item, follow a file link, or reveal diff context downward", modes = "n", pinned = true },
  { id = "refresh", label = "refresh", desc = "Refresh Forge", modes = "n", pinned = true, views = { status = true, diff = true, review = true } },
  { id = "close", label = "close", desc = "Close Forge", modes = "n", pinned = true, views = { status = true, diff = true } },
  { id = "close", label = "close", desc = "Delete a completed reference ending under the cursor or close the view", modes = "n", pinned = true, views = { pr = true, review = true } },
  { id = "help", label = "help", desc = "Show help", modes = "n", pinned = true },
  { id = "viewed", label = "viewed", desc = "Mark file, hunk, or selected changes as viewed", modes = { "n", "x" }, keymap = "review", visual = true, pinned = true, views = { review = true } },
  { id = "unviewed", label = "unviewed", desc = "Mark file, hunk, or selected changes as unviewed", modes = { "n", "x" }, keymap = "review", visual = true, pinned = true, views = { review = true } },
  { id = "comment", label = "comment", desc = "Compose an inline comment or reply in the shared composer", modes = { "n", "x" }, keymap = "review", visual = true, pinned = true, views = { review = true } },
  { id = "reply", label = "reply", desc = "Reply in Review", modes = "n", pinned = true, views = { pr = true } },
  { id = "delete", label = "delete", desc = "Archive an agent thread or delete a published or draft comment", modes = "n", keymap = "review", pinned = true, views = { pr = true, review = true } },
  { id = "next_comment", label = "next", desc = "Jump to next draft comment", modes = "n", keymap = "review", pinned = true, views = { review = true } },
  { id = "prev_comment", label = "prev", desc = "Jump to previous draft comment", modes = "n", keymap = "review", pinned = true, views = { review = true } },
  { id = "walkthrough_generate", label = "walkthrough", desc = "Ask the active session to write a review walkthrough", modes = "n", keymap = "review", pinned = false, views = { pr = true, review = true } },
  { id = "walkthrough_next", label = "next walkthrough", desc = "Jump to the next walkthrough comment", modes = "n", keymap = "review", pinned = false, views = { pr = true, review = true } },
  { id = "walkthrough_previous", label = "previous walkthrough", desc = "Jump to the previous walkthrough comment", modes = "n", keymap = "review", pinned = false, views = { pr = true, review = true } },
  { id = "sync", label = "sync", desc = "Save summary or comment", modes = { "n", "i" }, keymap = "review", pinned = true, views = { pr = true, review = true } },
  { id = "submit", label = "submit", desc = "Submit review to GitHub", modes = "n", keymap = "review", pinned = true, views = { review = true } },
}

M.hint_command_ids_by_view = {
  status = {
    "toggle_visibility",
    "toggle_presentation",
    "stage",
    "unstage",
    "ignore",
    "discard",
    "ask",
    "request_changes",
    "commit",
    "open",
    "refresh",
    "close",
    "help",
  },
  pr = {
    "toggle_visibility",
    "toggle_presentation",
    "toggle",
    "browse",
    "ask",
    "review",
    "delete",
    "open",
    "reply",
    "close",
    "help",
  },
  review = {
    "toggle_visibility",
    "toggle_presentation",
    "toggle",
    "collapse_parent",
    "viewed",
    "unviewed",
    "ask",
    "comment",
    "delete",
    "sync",
    "submit",
    "open",
    "close",
    "help",
  },
  diff = {
    "toggle_visibility",
    "toggle_presentation",
    "open",
    "refresh",
    "close",
    "help",
  },
}

---@type table<string, ForgeStatusCommandSpec[]>
M.view_specs = {
  form = {
    { id = "save", label = "save", desc = "Save all form fields", modes = { "n", "i" }, pinned = true },
    { id = "previous_value", label = "previous value", desc = "Select the previous field value", modes = "n", pinned = false },
    { id = "next_value", label = "next value", desc = "Select the next field value", modes = "n", pinned = false },
    { id = "reload", label = "reload", desc = "Reload saved values and discard local edits", modes = "n", pinned = true },
    { id = "close", label = "close", desc = "Close the saved form", modes = "n", pinned = true },
    { id = "help", label = "help", desc = "Show form commands", modes = "n", pinned = true },
  },
  harness = {
    { id = "toggle_visibility", label = "visibility", desc = "Toggle All/Public diff visibility", modes = "n", keymap = "diff", pinned = false },
    { id = "toggle_presentation", label = "presentation", desc = "Toggle Full/Semantic diff presentation", modes = "n", keymap = "diff", pinned = false },
    { id = "visual_line_with_gutter", label = "select gutter", desc = "Start visual line selection including the diff gutter", modes = "n", pinned = false },
    { id = "ask", label = "ask", desc = "Quote the timeline selection in the prompt", modes = "x", visual = true, pinned = false },
    { id = "submit", label = "submit", desc = "Submit the composer", modes = { "n", "i" }, pinned = false,
      hints = { composer = function() return "submit" end } },
    { id = "queue", label = "queue", desc = "Queue the composer, or move the edited queued message back to the prompt", modes = { "n", "i" }, pinned = false,
      hints = { composer = function(state) return state.queue_edit and "unqueue" or "queue" end,
        queue_edit = function(state) if state.queue_edit then return "unqueue" end end } },
    { id = "steer", label = "steer", desc = "Send the composer into the active provider turn", modes = { "n", "i" }, pinned = false,
      hints = { composer = function(state) if require("forge.views.harness.activity").busy(state) and state.capability and state.capability.native_steer then return "steer" end end } },
    { id = "interrupt", label = "interrupt", desc = "Interrupt", modes = { "n", "i" }, pinned = false,
      hints = { working_status = function() return "interrupt" end } },
    { id = "retry_input", label = "retry input", desc = "Retry failed input or resume a paused queue", modes = { "n", "i" }, pinned = false,
      hints = { composer = function(state)
        for _, entry in ipairs(state.queue or {}) do if entry.error then return "retry input" end end
        if state.input and state.input.suspended and #(state.queue or {}) > 0 then return "resume queue" end
      end } },
    { id = "retry_saved", label = "try to take control", desc = "Try to take control or reload the saved transcript", modes = "n", pinned = false,
      hints = { saved_status = function() return "try to take control" end } },
    { id = "collapse_saved", label = "collapse", desc = "Collapse the saved transcript section", modes = "n", pinned = false },
    { id = "fork_saved", label = "fork", desc = "Fork this saved session", modes = "n", pinned = false },
    { id = "fork_saved_at", label = "fork at", desc = "Fork this saved session at a settled turn", modes = "n", pinned = false },
    { id = "usage_saved", label = "usage", desc = "Show recorded session usage", modes = "n", pinned = false },
    { id = "cancel", label = "cancel", desc = "Cancel", modes = { "n", "i" }, pinned = false,
      hints = { composer = function(state) if require("forge.views.harness.activity").busy(state) then return "cancel" end end,
        working_status = function() return "cancel" end,
        permission_status = function() return "cancel" end } },
    { id = "edit_queued", label = "edit queued", desc = "Edit queued prompts in place, moving backward through the queue", modes = { "n", "i" }, pinned = false,
      hints = { composer = function(state) if #(state.queue or {}) > 0 then return "edit queued" end end,
        queue_edit = function(state) if state.queue_edit then return "previous queued" end end } },
    { id = "next_queued", label = "next queued", desc = "Move forward through queued prompts without changing their order", modes = { "n", "i" }, pinned = false,
      hints = { composer = function(state) if state.queue_edit then return "next queued" end end,
        queue_edit = function(state) if state.queue_edit then return "next queued" end end } },
    { id = "toggle_write", label = "write", desc = "Toggle filesystem writing", modes = { "n", "i" }, pinned = false },
    { id = "previous_prompt", label = "previous", desc = "Jump to the previous user prompt", modes = "n", pinned = false },
    { id = "next_prompt", label = "next", desc = "Jump to the next user prompt", modes = "n", pinned = false },
    { id = "history_previous", label = "history-", desc = "Select the previous completion or browse history from an empty prompt", modes = { "n", "i" }, pinned = false },
    { id = "history_next", label = "history+", desc = "Select the next completion or move forward through prompt history", modes = { "n", "i" }, pinned = false },
    { id = "delete_completed_path", label = "delete path or character", desc = "Delete the completed @ path ending under the cursor or delete a character", modes = "n", pinned = false },
    { id = "toggle_activity", label = "activity", desc = "Toggle complete tool output or reveal diff context upward", modes = "n", pinned = false },
    { id = "open_active", label = "active session", desc = "Activate or deactivate the current Harness session", modes = "n", pinned = false },
    { id = "fork_at", label = "fork at", desc = "Fork the current session after a finished exchange", modes = "n", pinned = false },
    { id = "aside", label = "aside", desc = "Compose a /btw question about the current session", modes = "n", pinned = false },
    { id = "open_artifact", label = "artifacts", desc = "Open a session artifact", modes = "n", pinned = false,
      prompt_slash = "/artifacts", prompt_picker = "open_artifact_picker",
      hints = { review_status = function() return "open plan" end } },
    { id = "compact", label = "compact", desc = "Compact the current session's context", modes = "n", pinned = false },
    { id = "status_details", label = "status", desc = "Read the complete current Harness status", modes = "n", pinned = false },
    { id = "agent", label = "agents", desc = "Switch or start a child-agent timeline", modes = "n", pinned = false,
      prompt_slash = "/agents", prompt_picker = "open_agent_picker" },
    { id = "rename_session", label = "rename", desc = "Rename the current Harness session", modes = "n", pinned = false },
    { id = "sessions", label = "sessions", desc = "Search and preview durable Harness sessions", modes = "n", pinned = false,
      prompt_slash = "/sessions", prompt_picker = "open_session_picker" },
    { id = "last_session", label = "last session", desc = "Return to the previous Harness session in this workspace", modes = "n", pinned = false },
    { id = "info", label = "info", desc = "Show information about the current Harness session", modes = "n", pinned = false,
      prompt_slash = "/info", prompt_picker = "open_info_picker" },
    { id = "background", label = "terminals", desc = "Open running background terminals", modes = "n", pinned = false },
    { id = "open_timeline", gap_open = true, label = "open", desc = "Open the linked item or reveal diff context downward", modes = "n", pinned = false },
    { id = "timeline_back", label = "jump back", desc = "Return to the discussion or parent timeline, or jump back in Neovim", modes = "n", pinned = false },
    { id = "reopen_question", label = "feedback", desc = "Reopen pending Harness questions", modes = "n", pinned = false,
      prompt_slash = "/questions", prompt_picker = "reopen_question",
      hints = { question_status = function() return "open question" end,
        pending_question_status = function() return "answer questions" end,
        permission_status = function() return "review permission" end } },
    { id = "model", label = "model", desc = "Select the model at the next safe boundary", modes = "n", pinned = false,
      prompt_slash = "/model" },
    { id = "effort", label = "thinking", desc = "Select the thinking level for this prompt", modes = "n", pinned = false,
      prompt_slash = "/effort" },
    { id = "config", label = "config", desc = "Configure Harness settings", modes = "n", pinned = false,
      prompt_slash = "/config", prompt_picker = "open_config" },
    { id = "provider", label = "provider", desc = "Select a provider", modes = "n", pinned = false,
      prompt_slash = "/provider", prompt_picker = "select_provider" },
    { id = "skills", label = "skills", desc = "Browse and configure provider skills", modes = "n", pinned = false,
      prompt_slash = "/skills", prompt_picker = "open_skill_picker" },
    { id = "mcp", label = "mcp", desc = "Browse and configure MCP servers", modes = "n", pinned = false,
      prompt_slash = "/mcp", prompt_picker = "open_mcp_picker" },
    effort_specs[1],
    effort_specs[2],
    { id = "close", label = "exit", desc = "Exit Harness", modes = "n", pinned = false,
      hints = { composer = function() return "exit (normal)" end } },
    { id = "help", label = "help", desc = "Show Harness help", modes = "n", pinned = true,
      hints = { composer = function() return "help (normal)" end } },
  },
  plan_review = {
    { id = "checks", label = "checks", desc = "Enable or disable checks for this plan", modes = "n", pinned = false },
    { id = "walkthrough_next", label = "next walkthrough", desc = "Jump to the next authored walkthrough comment", modes = "n", pinned = false },
    { id = "walkthrough_previous", label = "previous walkthrough", desc = "Jump to the previous authored walkthrough comment", modes = "n", pinned = false },
    { id = "toggle_tests", label = "tests", desc = "Show or hide planned tests", modes = "n", pinned = false },
    { id = "toggle_imports", label = "imports", desc = "Show or hide imports", modes = "n", pinned = false },
    { id = "rename_entity", label = "rename", desc = "Rename a symbol introduced by the plan and its uses", modes = "n", pinned = false },
    { id = "references", label = "references", desc = "Find symbol usages in this plan snapshot", modes = "n", pinned = false },
    { id = "visual_line_with_gutter", label = "select gutter", desc = "Start visual line selection including the diff gutter", modes = "n", pinned = false },
    { id = "jump_entity", label = "definition", desc = "Jump to the selected declaration, call, or property definition", modes = "n", pinned = false },
    { id = "entity_info", label = "info", desc = "Show the selected entity's captured definition", modes = "n", pinned = false },
    { id = "schema", label = "schema", desc = "Show the canonical plan document as JSON", modes = "n", pinned = false },
    { id = "toggle_visibility", label = "visibility", desc = "Toggle All/Public diff visibility", modes = "n", keymap = "diff", pinned = false },
    { id = "toggle", label = "fold", desc = "Toggle a fold or reveal diff context upward", modes = "n", pinned = false },
    { id = "browse_flow", label = "browse flow", desc = "Open the current flow diagram in the default browser", modes = "n", pinned = false },
    { id = "open", gap_open = true, label = "open", desc = "Jump to a definition, open source, or reveal diff context downward", modes = "n", pinned = false },
    { id = "comment", label = "comment", desc = "Comment on the plan selection or follow up in a comment card", modes = { "n", "x" }, visual = true, pinned = false },
    { id = "question", label = "ask", desc = "Ask about the plan selection or follow up in a comment card", modes = { "n", "x" }, visual = true, pinned = false },
    { id = "save", label = "save", desc = "Save plan feedback", modes = { "n", "i" }, pinned = false },
    { id = "delete", label = "delete", desc = "Archive an agent thread or delete the plan comment under the cursor", modes = "n", pinned = false },
    { id = "delete_tests", label = "delete tests/checks", desc = "Delete selected planned tests or disable selected checks", modes = "x", visual = true, pinned = false },
    { id = "accept", label = "accept", desc = "Approve the exact saved declaration design with an optional comment", modes = "n", pinned = false },
    { id = "request_changes", label = "changes", desc = "Request a semantic revision from review comments", modes = "n", pinned = false },
    { id = "abort_plan", label = "abort plan", desc = "Abort this active plan and exit Plan mode", modes = "n", pinned = false },
    { id = "close", label = "close", desc = "Return to Harness without deciding", modes = "n", pinned = false },
    { id = "help", label = "help", desc = "Show PlanReview help", modes = "n", pinned = true },
  },
  report_review = {
    { id = "accept", keymap = "plan_review", label = "submit", desc = "Save the reviewed Forge report", modes = "n", pinned = true },
    { id = "request_changes", keymap = "plan_review", label = "abort", desc = "Reject this Forge report draft", modes = "n", pinned = true },
    { id = "close", keymap = "plan_review", label = "close", desc = "Close the review and return to the conversation", modes = "n", pinned = true },
    { id = "help", keymap = "plan_review", label = "help", desc = "Show report review help", modes = "n", pinned = true },
  },
  picker = {
    { id = "add_before", label = "add before", desc = "Add before selected entry", modes = "n", pinned = false },
    { id = "add_after", label = "add after", desc = "Add after selected entry", modes = "n", pinned = false },
    { id = "delete_entry", label = "delete", desc = "Delete selected entry", modes = "n", pinned = false },
    { id = "toggle_pin", label = "pin", desc = "Pin or unpin selected entry", modes = "n", pinned = false },
    { id = "archive_entry", label = "archive", desc = "Archive or restore selected entry", modes = "n", pinned = false },
    { id = "show_archived", label = "archived", desc = "Toggle archived entries", modes = { "n", "i" }, pinned = false },
    { id = "switch_scope", label = "scope", desc = "Switch picker scope", modes = { "n", "i" }, pinned = false },
    { id = "help", label = "help", desc = "Show picker help", modes = "n", pinned = true },
    { id = "search", label = "search", desc = "Search picker options", modes = "n", pinned = false },
    { id = "previous", label = "previous", desc = "Highlight the previous option", modes = "n", pinned = false },
    { id = "next", label = "next", desc = "Highlight the next option", modes = "n", pinned = false },
    { id = "select", label = "select", desc = "Select the highlighted option", modes = "n", pinned = false },
    { id = "select_tab", label = "new tab", desc = "Open selected session in a new tab", modes = { "n", "i" }, pinned = false },
    { id = "feedback", label = "feedback", desc = "Select with additional feedback", modes = "n", pinned = false },
    { id = "comment_answer", label = "comment", desc = "Answer with additional instructions", modes = "n", pinned = false },
    { id = "ask_option", label = "ask", desc = "Ask about the highlighted option without answering", modes = "n", pinned = false },
    { id = "page_previous", label = "previous page", desc = "Show the previous picker page", modes = "n", pinned = false },
    { id = "page_next", label = "next page", desc = "Show the next picker page", modes = "n", pinned = false },
    { id = "scroll_previous", label = "scroll up", desc = "Scroll picker content up", modes = { "n", "i" }, pinned = false },
    { id = "scroll_next", label = "scroll down", desc = "Scroll picker content down", modes = { "n", "i" }, pinned = false },
    { id = "next_field", label = "next field", desc = "Focus the next field in this row", modes = "n", pinned = false },
    { id = "previous_field", label = "previous field", desc = "Focus the previous field in this row", modes = "n", pinned = false },
    { id = "previous_value", label = "previous value", desc = "Change the focused field to its previous value", modes = "n", pinned = false },
    { id = "next_value", label = "next value", desc = "Change the focused field to its next value", modes = "n", pinned = false },
    { id = "toggle_field", label = "toggle", desc = "Toggle the focused boolean field", modes = "n", pinned = false },
    { id = "focus_input", label = "edit", desc = "Switch between Harness options and feedback input", modes = "n", pinned = false },
    { id = "submit_input", label = "submit", desc = "Submit Harness option input", modes = { "n", "i" }, pinned = false },
    { id = "close", label = "close", desc = "Close the active picker", modes = "n", pinned = false },
  },
}

M.prompt_specs = vim.tbl_filter(function(spec) return spec.prompt_slash ~= nil end, M.view_specs.harness)

for _, spec in ipairs(effort_specs) do
  table.insert(M.specs, vim.tbl_extend("force", spec, { modes = "n", views = { status = true } }))
  table.insert(M.view_specs.plan_review, vim.tbl_extend("force", spec, { modes = "n" }))
end

-- Plan and pull-request review share the file actions and their configured review bindings.
for _, spec in ipairs(M.specs) do
  if spec.id == "viewed" or spec.id == "unviewed" then
    table.insert(M.view_specs.plan_review, vim.tbl_extend("force", spec, { pinned = false }))
  end
end

M.view_spec_by_id = {}
for group, spec_list in pairs(M.view_specs) do
  M.view_spec_by_id[group] = {}
  for _, spec in ipairs(spec_list) do M.view_spec_by_id[group][spec.id] = spec end
end

---@type table<string, ForgeStatusCommandSpec>
M.by_id = {}
for _, spec in ipairs(M.specs) do
  M.by_id[spec.id] = spec
end

return M
