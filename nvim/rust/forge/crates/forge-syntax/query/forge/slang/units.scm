(function_definition declarator: (_) @unit.name body: (_) @unit.body) @unit.function
(struct_specifier name: (_) @unit.name body: (_) @unit.body) @unit.type
(declaration declarator: (_) @unit.name) @unit.binding
(assignment_expression left: (_) @unit.target right: (_) @unit.value) @unit.assignment
(call_expression function: (_) @unit.target arguments: (_) @unit.arguments) @unit.call
(return_statement) @unit.return
(comment) @unit.comment
