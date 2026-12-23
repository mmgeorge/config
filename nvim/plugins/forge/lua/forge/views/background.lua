local control_keys = require("forge.shared.keymaps").controls
local rpc = require("forge.rpc")
local M = { views = {} }
local generation = require("forge.integrations.generation")
local notifications = require("forge.infra.notifications")

--- Open a provider-free inspection view of a durable Background conversation.
---@param session_id? string
---@param workspace? string
function M.open(session_id, workspace)
  workspace = workspace or vim.fn.getcwd()
  generation.config(function(generation, failure)
    if not generation then notifications.error(failure or "Background configuration unavailable", "Background timeline") return end
    local function request(extra, callback)
      rpc.background_session_document(vim.tbl_extend("force", {
        workspace = workspace, data_root = generation.data_root, session_id = session_id,
      }, extra), callback)
    end
    request({}, function(snapshot, request_failure)
      if request_failure then notifications.error(request_failure, "Background timeline") return end
      if not snapshot.session or snapshot.session == vim.NIL then
        vim.notify("No Background session for this workspace yet", vim.log.levels.INFO)
        return
      end
      session_id = snapshot.session.id
      local existing = M.views[session_id]
      if existing and vim.api.nvim_win_is_valid(existing) then vim.api.nvim_set_current_win(existing) return end
      vim.cmd.tabnew()
      local window = vim.api.nvim_get_current_win()
      local buffer = vim.api.nvim_get_current_buf()
      M.views[session_id] = window
      local composer = vim.api.nvim_create_buf(false, true)
      vim.bo[buffer].filetype = "Harness"
      vim.bo[buffer].buftype = "nofile"
      vim.bo[buffer].bufhidden = "wipe"
      vim.bo[buffer].swapfile = false
      vim.api.nvim_buf_set_name(buffer, "Background://" .. session_id)
      vim.wo[window].winbar = "Background · " .. snapshot.session.model .. " · c config · H history · q close"
      local owner
      ---@type uv.uv_timer_t?
      local timer = assert(vim.uv.new_timer())
      local function alive() return vim.api.nvim_buf_is_valid(buffer) and vim.api.nvim_win_is_valid(window) end
      local function notice(message) notifications.error(message, "Background timeline") end
      local function close()
        M.views[session_id] = nil
        if timer then timer:stop() timer:close() timer = nil end
        if owner then owner.close() owner = nil end
      end
      require("forge.views.harness.presentation").open({
        read_only = true, session_id = session_id, transcript_buffer = buffer, transcript_window = window, composer_buffer = composer,
        is_alive = alive, notice = notice,
        request = function(params, callback)
          request({ presentation = params }, function(result, failure)
            if result then snapshot = result end
            callback(result and result.result, failure)
          end)
        end,
      }, function(presentation, failure)
        if failure then close() notice(failure) return end
        owner = presentation
        if not timer then return end
        timer:start(750, 750, vim.schedule_wrap(function()
          if alive() and owner and vim.api.nvim_get_current_tabpage() == vim.api.nvim_win_get_tabpage(window) then owner.sync() end
        end))
      end)
      vim.keymap.set("n", control_keys.close, function() close() if vim.api.nvim_win_is_valid(window) then vim.api.nvim_win_close(window, true) end end, { buffer = buffer, desc = "Close background session" })
      vim.keymap.set("n", control_keys.toggle, function() if owner then owner.toggle_heading(window) end end, { buffer = buffer, desc = "Toggle heading" })
      vim.keymap.set("n", control_keys.refresh, function() if owner then owner.sync() end end, { buffer = buffer, desc = "Refresh session" })
      vim.keymap.set("n", control_keys.history, function()
        vim.ui.select(snapshot.sessions, { prompt = "Background history", format_item = function(item)
          return item.model .. " · " .. item.id
        end }, function(selected)
          if selected then
            close()
            if vim.api.nvim_win_is_valid(window) then vim.api.nvim_win_close(window, true) end
            M.open(selected.id, workspace)
          end
        end)
      end, { buffer = buffer, desc = "Session history" })
      vim.keymap.set("n", control_keys.configure, function()
        local policy = vim.deepcopy(snapshot.settings.desired.auto_compaction ~= vim.NIL and snapshot.settings.desired.auto_compaction
          or snapshot.session.auto_compaction)
        vim.ui.select({ "Auto compact: " .. (policy.enabled and "On" or "Off"), "Compact at tokens: " .. policy.threshold_tokens }, { prompt = "Background /config" }, function(choice, selected_index)
          if not choice then return end
          local function save()
            request({ auto_compaction = policy, expected_revision = snapshot.settings.revision }, function(result, failure)
              if failure then notice(failure) elseif alive() then snapshot = result end
            end)
          end
          if selected_index == 1 then policy.enabled = not policy.enabled save()
          else vim.ui.input({ prompt = "Compact at tokens: ", default = tostring(policy.threshold_tokens) }, function(value)
            if not value then return end
            local amount = tonumber(value)
            if not amount or amount <= 0 or amount % 1 ~= 0 then notice("Enter a positive whole token count") return end
            policy.threshold_tokens = amount save()
          end) end
        end)
      end, { buffer = buffer, desc = "Configure compaction" })
      vim.api.nvim_create_autocmd("BufWipeout", { buffer = buffer, once = true, callback = close })
    end)
  end)
end

return M
