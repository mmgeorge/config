(function_item name: (_) @unit.name body: (_) @unit.body) @unit.function
(let_declaration pattern: (_) @unit.name value: (_) @unit.value) @unit.binding
(assignment_expression left: (_) @unit.target right: (_) @unit.value) @unit.assignment
(call_expression function: (_) @unit.target arguments: (_) @unit.arguments) @unit.call
(return_expression) @unit.return
(struct_expression) @unit.object
(field_initializer field: (_) @unit.key value: (_) @unit.value) @unit.field
(array_expression) @unit.sequence
(binary_expression) @unit.expression
(if_expression condition: (_) @unit.condition) @unit.control
[(line_comment) (block_comment)] @unit.comment
((line_comment) @text.rustdoc (#match? @text.rustdoc "^//(!|/([^/]|$))"))
