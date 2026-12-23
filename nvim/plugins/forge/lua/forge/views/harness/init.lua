local commands = require("forge.views.harness.commands")
local navigation = require("forge.views.harness.session_navigation")
local open_view = require("forge.views.harness.open_view")

navigation.setup_bindings(commands.bind, commands.bind_pending_composer)
require("forge.shared.inline_thread").open_discussions_with(require("forge.views.harness.timeline_actions").open_discussion)

return open_view
