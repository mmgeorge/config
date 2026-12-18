(function_declaration name: (_) @unit.name body: (_) @unit.body) @unit.function
(variable_declaration) @unit.binding
(assignment_statement) @unit.assignment
(function_call name: (_) @unit.target) @unit.call
(return_statement) @unit.return
(table_constructor) @unit.object
(field) @unit.field
(comment) @unit.comment
