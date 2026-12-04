# Forge `/skills`: managed and provider-native skills

**Status: parked.** The open question is whether Forge should add its managed skills to the provider's normal selection instead of treating the managed selection as an allowlist. Changing what the picker displays and changing what the provider can invoke are separate decisions.

## What happens today

For all four providers, Forge's `/skills` picker shows the user-invocable entries in its configured catalog: global and workspace `.rulesync/skills/` bundles and explicitly imported skills. Forge passes enabled, provider-targeted bundles to the CLI process it launches. It does not install them for separately launched CLI sessions. Starting a provider does not change the picker's source: the [catalog handler](../nvim/rust/forge/crates/forge-harness/src/service.rs) prefers Forge's configured list over a native query.

The adapters differ in what they can discover and disable:

- **Copilot:** Forge supplies a private skill directory. It calls `session.skills.list`, disables enabled names outside Forge's selection with `session.skills.disable`, and queries again to verify the selection. A repository skill can therefore be missing from the picker **and** disabled in the session.
- **Codex:** Forge registers its private skill directory with `skills/extraRoots/set`. The app server exposes `skills/list`. Forge disables discovered paths in the session configuration and enables the selected managed paths.
- **Claude Code:** Forge supplies enabled skills in a `forge-managed` plugin. Claude reports skills in its turn-start metadata, but the adapter returns Forge's selection. Omitting a skill from the plugin does not disable a separately discovered native skill. Claude supports [`skillOverrides`](https://code.claude.com/docs/en/skills#override-skill-visibility-from-settings) by name, including `"off"`. Forge does not currently set native overrides.
- **Antigravity (`agy`):** Forge stages enabled `SKILL.md` files in a private profile. ACP advertises [slash commands](https://agentclientprotocol.com/protocol/v1/slash-commands), not a typed skill inventory, so the adapter returns Forge's selection. Managed toggles apply on the next session open. [Manifest exclusions](https://antigravity.google/docs/customization-discovery#which-customization-wins) can hide workspace skills, but not skills from `~/.gemini/antigravity-cli/skills/` or `~/.gemini/skills/`.

## Direction to revisit

Use the provider's inventory for `/skills` where available, while retaining disabled managed rows so users can re-enable them. Offer a toggle only when the adapter can enforce it, and distinguish a future-session preference from a live change.

Before changing the picker, decide the default for a native skill that Forge did not configure. If the intent is “native skills plus Rulesync skills, minus explicit exclusions,” Copilot and Codex need changes at session open as well as in the picker. Listing a disabled skill does not make it usable.
