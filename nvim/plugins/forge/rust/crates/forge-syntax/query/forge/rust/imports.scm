(use_declaration
  (visibility_modifier)? @import.visibility
  argument: (_) @import.tree
  (#set! qualified)
  (#set! summary.ignore)
  (#set! projection.group)
  (#set! contract.public_only)
  (#set! group_self "self")) @import

(use_declaration
  argument: [(identifier) (scoped_identifier) (crate) (self) (super) (metavariable)] @import.name)

(use_list
  [(identifier) (scoped_identifier) (crate) (self) (super) (metavariable)] @import.name)

(scoped_use_list path: (_)? @import.path list: (use_list) @import.group)

(use_as_clause
  path: (_) @import.name
  alias: (identifier) @import.alias) @import.leaf

(use_wildcard) @import.name @import.glob

(extern_crate_declaration
  (visibility_modifier)? @import.visibility
  name: (identifier) @import.name @import.position
  alias: (identifier)? @import.alias
  (#set! index.namespace)
  (#set! contract.ignore) (#set! projection.group)) @import @import.leaf

(mod_item name: (identifier) @module.name body: (_)? @module.body) @module

