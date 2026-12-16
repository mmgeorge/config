; Later patterns override properties on the same declaration.

([(function_declaration) (variable_declaration) (assignment_statement)
  (field)] @annotate (#set! diff.outline))

(function_declaration
  name: (_) @declaration.name
  body: (_)? @declaration.body
  (#set! role "function")
  (#set! callable)) @declaration

(variable_declaration
  (assignment_statement
    (variable_list . (_) @declaration.name)
    (expression_list . (_) @declaration.value))
  (#set! role "binding")
  (#set! visibility "private")) @declaration

(variable_declaration
  (variable_list . (_) @declaration.name)
  (#set! role "binding")
  (#set! visibility "private")) @declaration

((assignment_statement
  (variable_list . (_) @declaration.name)
  (expression_list . (_) @declaration.value)
  (#set! role "binding")) @declaration
  (#not-has-parent? @declaration variable_declaration))

(field
  name: (_) @declaration.name
  value: (_) @declaration.value
  (#set! role "field")
  (#set! nested_binding)
  (#set! visibility "inherit")) @declaration

; A binding whose value is a function is callable, and its signature ends at that body.
(variable_declaration
  (assignment_statement
    (expression_list . (function_definition body: (_)? @declaration.body)))
  (#set! callable)) @annotate

((function_declaration name: (identifier)) @annotate
  (#set! visibility "public"))

((function_declaration "local") @annotate
  (#set! visibility "private"))

(chunk
  (return_statement
    (expression_list (identifier) @module.export)))

(chunk
  (return_statement
    (expression_list
      (table_constructor
        (field name: (_) value: (identifier) @module.export)))))

(assignment_statement
  (expression_list . (function_definition body: (_)? @declaration.body))
  (#set! callable)) @annotate

(field
  value: (function_definition body: (_)? @declaration.body)
  (#set! callable)) @annotate

(variable_declaration
  (assignment_statement
    (expression_list . (function_definition !body "end" @declaration.body)))
  (#set! callable)) @annotate

(assignment_statement
  (expression_list . (function_definition !body "end" @declaration.body))
  (#set! callable)) @annotate

(field
  value: (function_definition !body "end" @declaration.body)
  (#set! callable)) @annotate

([(function_declaration) (variable_declaration) (assignment_statement) (field)] @inspect
  (#set! inspection.known))
([(variable_declaration) (function_declaration "local")] @inspect
  (#set! inspection.restricted))

(variable_declaration (assignment_statement (variable_list (identifier) @inspection.binding))) @inspect
(variable_declaration (variable_list (identifier) @inspection.binding)) @inspect
(return_statement (expression_list . (identifier) @inspection.export .))
((comment) @inspect (#set! trivia))

((table_constructor) @structure (#set! summary.separators))

((function_declaration) @structure
  (#set! contract.role "function") (#set! contract.signature_display))
([(variable_declaration) (assignment_statement) (return_statement)] @structure
  (#set! contract.unnamed))

(function_declaration name: (_) @callable.name @callable.position
  parameters: (_) @callable.parameters body: (_)? @callable.body) @structure
(function_definition
  parameters: (_) @callable.parameters body: (_)? @callable.body
  (#set! callable.receiver_boundary)) @structure
(field name: (_) @callable.name value: (function_definition) @structure)
(assignment_statement
  (variable_list) @callable.name
  (expression_list (function_definition) @structure))
(field name: (_) @callable.container value: (table_constructor) @structure
  (#set! callable.unquote))
(assignment_statement
  (variable_list) @callable.container
  (expression_list (table_constructor) @structure))
(parameters (identifier) @structure @parameter.name @parameter.position)

([
  (function_declaration) (variable_declaration) (assignment_statement)
  (function_call) (return_statement)
] @structure (#set! projection.root))
((return_statement) @structure (#set! projection.return))
((function_call) @structure (#set! projection.invocation))
(function_declaration parameters: (_) @projection.parameters
  (#set! projection.callable)) @structure

(variable_declaration (assignment_statement) @projection.assignment) @structure
(assignment_statement) @projection.assignment @structure
(assignment_statement (expression_list . (function_definition parameters: (_) @projection.parameters)))
  @structure
(assignment_statement (expression_list . (table_constructor) @projection.table)) @structure

(field name: (identifier) @projection.field_name) @structure
(field value: (table_constructor) @projection.table) @structure
(field value: (function_definition parameters: (_) @projection.parameters)
  (#set! projection.callable)) @structure
