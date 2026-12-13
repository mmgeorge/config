(function_declaration body: (_) @design.body) @design.callable
(generator_function_declaration body: (_) @design.body) @design.callable
(function_expression body: (_) @design.body) @design.callable
(arrow_function body: (_) @design.body) @design.callable
(method_definition body: (_)? @design.body) @design.callable
(variable_declarator value: (_)? @design.initializer) @design.value
(public_field_definition value: (_)? @design.initializer) @design.value
(enum_assignment value: (_) @design.initializer) @design.value
([
 (variable_declarator value: [(arrow_function body: (_) @design.body)
                              (function_expression body: (_) @design.body)])
 (public_field_definition value: [(arrow_function body: (_) @design.body)
                                  (function_expression body: (_) @design.body)])
] @design.value)
