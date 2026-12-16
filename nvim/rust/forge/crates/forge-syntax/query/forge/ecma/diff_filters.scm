(import_statement) @filter.import
(program [
  (lexical_declaration . (variable_declarator value: (call_expression function: (identifier) @_callee arguments: (arguments . (string) .))) .)
  (variable_declaration . (variable_declarator value: (call_expression function: (identifier) @_callee arguments: (arguments . (string) .))) .)
] @filter.import
  (#eq? @_callee "require"))
