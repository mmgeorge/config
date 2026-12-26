# Harness permissions

The Neovim client passes the global `permissions.toml` path during initialization. Policy reads and edits share the host’s permission store, which applies each edit under a file lock.

The provider reports an operation, Harness evaluates it against the invoking session's authority, and Neovim presents any unresolved decision. The host owns the decision even when several editors share the same permission document.

## Access and approval

Filesystem access bounds what a session can read and write. Approval mode controls how Harness handles undecided requests. Ask prompts the user, Deny rejects the request and Allow grants it once. Changing approval mode leaves filesystem scope intact.

Harness keeps read scope, write scope and approval mode in the session record. Session settings hold the check-editing and TUI-test gates and the sandbox override. The editor uses the confirmed policy to populate `/permissions`. It derives the YOLO indicator from full reads, full writes, Allow and sandbox off.

The configuration files supply directory grants, timeouts, Windows isolation mode, tool availability and default sandbox enablement. Clearing the sandbox override makes the session follow that default again. On same-workspace resume, Harness combines the saved session choices with current inherited settings. Forks and workspace moves resolve permissions for the destination and discard the source session's permission choices.

Planning restricts writes to the active authoring directory. Implementation adds the workspace and designated amendment and report locations within the user's write authority.

### Native child callbacks

The provider applies its native role and sandbox policy. It can approve or reject operations locally. A forwarded approval follows the ordinary host decision flow even if the provider omits the child's identity. A decision applies to the original request. Cancelling it does not imply that the child has stopped.

[Main-only tool isolation](child-agents.md#provider-boundaries) depends on how the provider exposes and attributes tool calls. For an identified child, the [host dispatcher](../../rust/crates/forge-harness/src/session/provider/turn_callbacks.rs) validates the live parent link and allows only eligible LSP operations, repository inspection, plan status and file capture. A request for a Main-only tool fails before execution regardless of approval mode. Shared endpoints without caller attribution cannot provide this guarantee.

The parent executor serializes child plan operations with Main so a capture cannot race a submission through those tools. Both use the current task permit. Capture checks the source read and proposal write under the requesting child's identity before saving the original and preparing the proposal.

## Evaluation order

Harness evaluates saved rules, checks canonical paths against the invocation's directory policy and resolves remaining decisions through the approval coordinator. Explicit denials, protected targets and disabled writes take precedence over automatic approval. A tool grant alone cannot authorize an inaccessible file.

A Harness tool that reads or writes workspace files, such as plan capture or an LSP rename, asks for those files through the same [invocation authority](../../rust/crates/forge-harness/src/session/approvals/provider.rs) that answers native provider edits. All four providers therefore share its rules, approval modes and prompt.

For shell commands, Harness parses the submitted source and rejects syntax it cannot analyze before asking the user. It does not look up command names, so a mistyped name reaches the prompt and fails when the shell runs it.

Harness recognizes built-in tools through the catalog bound to the invocation. Their default tool approval leaves resource checks and explicit saved rules in force. Providers can also impose their own restrictions. These decisions cover reported operations. Operating-system isolation depends on the provider's sandbox.

## Shell command analysis

Harness parses PowerShell, Bash, Zsh and Nushell before execution. Each command in a compound expression requires authorization, including nested commands in supported callbacks. Unsupported syntax fails closed because approving a visible prefix could authorize an unexamined operation.

## CLI adapters for command rules

An exact rule compares the complete token sequence. Prefix rules can also match through a command-specific adapter. For example, the Git adapter recognizes separate `-C` directory arguments and `--no-pager` before a subcommand. A rule that specifies those options retains its constraints. An unfamiliar option disables the adapted match, leaving literal matching available. The original command remains intact for review and execution.

## Approval decisions

The coordinator associates a pending decision with its session, invocation and deadline. Cancellation or expiry invalidates the request. A late answer cannot authorize a replacement invocation.

Several editors can update the same permission file. Before applying an approval, Harness rechecks the current rules under the writer lock. A new denial wins. A saved grant merges with unrelated changes, while a one-time decision leaves the document unchanged.

## Check editing

The session's check-editing switch controls whether a tool can propose changes to [project checks](project-checks.md). It defaults to off. With editing enabled, Harness authorizes the configuration and helper paths. Ask requires explicit review of the proposed changes, Deny rejects publication and Allow skips the review. The configuration revision must still match at publication.
