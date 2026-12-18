(function_declaration name: (_) @unit.name body: (_) @unit.body) @unit.function
(method_definition name: (_) @unit.name body: (_) @unit.body) @unit.function
(variable_declarator name: (_) @unit.name value: (_) @unit.value) @unit.binding
(assignment_expression left: (_) @unit.target right: (_) @unit.value) @unit.assignment
(call_expression function: (_) @unit.target arguments: (_) @unit.arguments) @unit.call
(return_statement) @unit.return
(object) @unit.object
(pair key: (_) @unit.key value: (_) @unit.value) @unit.field
(array) @unit.sequence
(binary_expression) @unit.expression
(if_statement condition: (_) @unit.condition) @unit.control
(comment) @unit.comment
