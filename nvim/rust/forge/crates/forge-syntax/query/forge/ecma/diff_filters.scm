( (program) @diff.policy
  (#set! diff.indentation.trivia)
  (#set! diff.signature.suffix ";"))
(class_body (method_definition) @diff.movable_method)
(import_statement) @filter.import
(program [
  (lexical_declaration . (variable_declarator value: (call_expression function: (identifier) @_callee arguments: (arguments . (string) .))) .)
  (variable_declaration . (variable_declarator value: (call_expression function: (identifier) @_callee arguments: (arguments . (string) .))) .)
] @filter.import
  (#eq? @_callee "require"))
