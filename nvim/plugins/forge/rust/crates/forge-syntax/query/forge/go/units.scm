(function_declaration name: (_) @unit.name body: (_) @unit.body) @unit.function
(method_declaration name: (_) @unit.name body: (_) @unit.body) @unit.function
(short_var_declaration left: (_) @unit.name right: (_) @unit.value) @unit.binding
(call_expression function: (_) @unit.target arguments: (_) @unit.arguments) @unit.call
(return_statement) @unit.return
(comment) @unit.comment
