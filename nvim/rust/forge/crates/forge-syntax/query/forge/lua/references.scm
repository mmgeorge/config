((chunk) @index (#set! qualified_bindings))
(chunk (return_statement (expression_list (identifier) @index.export_name)))
(chunk (variable_declaration
  (assignment_statement (variable_list (identifier) @index.local_name))))

(function_declaration name: (_) @symbol.name
  (#set! role "function") (#set! value_namespace) (#set! qualified_name) (#set! owner_reference)
  (#set! opaque_after_symbol)) @symbol
((function_declaration "local") @index (#set! index.visibility "private"))

(assignment_statement (variable_list
  [(identifier) (dot_index_expression)] @symbol.name @symbol
  (#set! qualified_name) (#set! value_namespace) (#set! assignment_binding) (#set! opaque_after_symbol)))

(return_statement (expression_list (identifier) @reference.value))
((return_statement) @index (#set! only_references))
