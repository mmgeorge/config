(chunk [
  (variable_declaration (assignment_statement (variable_list . (_) .)
    (expression_list . (function_call name: (identifier) @_callee arguments: (arguments . (string) .)) .)))
  (assignment_statement (variable_list . (_) .)
    (expression_list . (function_call name: (identifier) @_callee arguments: (arguments . (string) .)) .))
] @filter.import
  (#eq? @_callee "require"))
