(import_statement source: (_)? @import.source
  (#set! summary.ignore) (#set! contract.ignore) (#set! projection.group)) @import
(export_statement source: (_)? @import.source
  (#set! export)) @import

(export_statement source: (string) @import.source
  !declaration
  (#set! glob_if_empty)) @import

(import_specifier name: (_) @import.name @import.position alias: (_)? @import.alias) @import.leaf
(export_specifier name: (_) @import.name @import.position alias: (_)? @import.alias) @import.leaf

(import_clause (identifier) @import.alias @import.leaf
  (#set! name "default"))

(namespace_import (identifier) @import.alias) @import.namespace
(namespace_export (identifier) @import.alias) @import.namespace

(export_statement "default" declaration: (_ name: (_) @import.name)
  (#set! alias "default"))
(export_statement "default" value: (identifier) @import.name
  (#set! alias "default"))

