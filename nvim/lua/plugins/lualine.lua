local last_message = nil
local last_message_start = nil

local function forge_status(component)
  local session = require("forge.session")
  local active = session.active_session_status()
  if not active then return "" end
  local state = session.harness_by_id[active.id]
  local status = state and not state.host_error and not state.switching_provider and state.status
  local model = active.model_status:gsub("%%", "%%%%")
  if status and status.kind == "working" then
    local capture = require("forge.infra.highlights").progress_marker(vim.uv.now())
    return "%#" .. capture .. "#◉" .. component:get_default_hl() .. " " .. model
  end
  return model
end

return {
  {
    'nvim-lualine/lualine.nvim',
    dependencies = {
      'nvim-tree/nvim-web-devicons'
    },
    config = function()
      local colors = {
        red = "#ef3573",
        green = "#5bff94",
        yellow = "#ffe18e",
        gray = "#696969",
        white = "#e9e9e9",
        light_blue = "#3ec5ff",
        light_gray = "#b4b4b4",
        teal = "#9dffe7"
      }

      local black = "#000000"

      local function getColors(color)
        return {
          a = { bg = color, fg = black },
          b = { bg = black, fg = color },
          c = { bg = black, fg = color }
        }
      end

      local theme = {
        normal = getColors(colors.white),
        insert = getColors(colors.white),
        visual = getColors(colors.white),
        command = getColors(colors.white),
        replace = getColors(colors.white),
        terminal = getColors(colors.white),
        inactive = getColors(colors.gray),

      }

      require('lualine').setup({
        options = {
          icons_enabled = true,
          theme = theme,
          section_separators = '',
          component_separators = '',
          disabled_filetypes = {
            winbar = {
              "snacks_picker_input",
              "snacks_picker_list",
              "snacks_layout_box",
              "NeogitStatus",
              "ForgeHarnessInput",
            },
            statusline = {
            },
          },
          ignore_focus = {},
          always_divide_middle = false,
          always_show_tabline = false,
          globalstatus = true,
          refresh = {
            statusline = 50,
            tabline = 100,
            winbar = 100,
          }
        },
        extensions = {},
        sections = {
          lualine_a = {
          },
          lualine_b = {
            {
              'mode',
              cond = function()
                return vim.api.nvim_get_mode().mode ~= 'n'
              end
            },
            {
              function()
                local message = require("noice").api.status.message.get()
                local message_length = #message

                -- Trim the message to a single line
                if message then
                  local newline_pos = string.find(message, "\n")
                  local cutoff = 100
                  if newline_pos and newline_pos - 1 < cutoff then
                    cutoff = newline_pos - 1
                  end
                  if #message > cutoff then
                    message = string.sub(message, 1, cutoff)
                  end
                end

                if message:sub(#message, #message) == ":" then
                  message = message:sub(1, #message - 1)
                end

                if #message ~= message_length then
                  message = message .. "..."
                end

                -- Apply color for errors
                if message:find("E:") or message:find("Error") then
                  message = "%#StatusLineError#" .. message .. "%*"
                end

                -- Remove the message after some timeout
                if message ~= last_message then
                  last_message = message
                  last_message_start = vim.loop.now()
                  -- Neogit plays an animated message that should be killed as soon as it ends
                elseif message:find("git") and (vim.loop.now() - last_message_start > 100) then
                  return ""
                elseif (vim.loop.now() - last_message_start > 2000) then
                  return ""
                end



                return message
              end,
              cond = require("noice").api.status.message.has,
            },
          },

          lualine_c = {
            {
              'diagnostics',
              sections = { 'error', 'warn' }
            }
          },
          lualine_x = {
            forge_status,
            {
              "overseer",
              label = "",         -- Prefix for task counts
              colored = true,     -- Color the task icons and counts
              unique = false,     -- Unique-ify non-running task count by name
              name = nil,         -- List of task names to search for
              name_not = false,   -- When true, invert the name search
              status = nil,       -- List of task statuses to display
              status_not = false, -- When true, invert the status search
            },
          },
          lualine_y = { 'progress' },
          lualine_z = { 'location' }
        },
        inactive_sections = {
          lualine_a = {},
          lualine_b = {},
          lualine_c = {
          },
          lualine_x = {},
          lualine_y = {},
          lualine_z = {}
        },
        winbar = {},
        inactive_winbar = {}
      })
    end
  }
}
