# Add a built-in `/report` slash command to Forge

## Use case

When a user encounters a Forge bug or thinks of a feature while working in a session, they want to capture it without leaving the conversation. A user-installed reporting skill can help, but users must install and discover it first. A built-in command would make the same workflow available from the Forge prompt in any project.

## Requested interface

Register `/report` in Forge's slash-command menu and prompt autocomplete. Users invoke it directly from the prompt, with no skill installation or activation. This request is for a user-facing slash command, not a model-callable tool.

Proposed prompt syntax:

```text
/report
/report bug The session picker stays open after I select a session
/report feat Let me pin frequently used sessions in the picker
```

With no arguments, `/report` prompts for **Bug report** or **Feature request** and a short description. With a report type and description, it opens a draft directly. Both paths let the user review and edit the Markdown before saving.

## Expected behavior

Feature drafts capture the use case, the requested interface, and the expected behavior. Bug drafts separate steps to reproduce, observed behavior, and expected behavior. For a bug tied to the current session, users can opt in to adding a relevant, redacted diagnostic excerpt and review it before saving. Raw logs and private project content are not included by default.

Forge saves the confirmed draft locally under `reports/feat/` or `reports/bug/` relative to the configured dotfiles root, using a descriptive `snake_case.md` filename. It shows the resulting path and never overwrites an existing report without confirmation. Canceling writes nothing. The command does not publish or upload the report.
