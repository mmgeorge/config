(class_declaration name: (_) @unit.name body: (_) @unit.body) @unit.type
(method_declaration name: (_) @unit.name body: (_) @unit.body) @unit.function
(variable_declarator name: (_) @unit.name) @unit.binding
(method_invocation name: (_) @unit.target arguments: (_) @unit.arguments) @unit.call
(return_statement) @unit.return
[(line_comment) (block_comment)] @unit.comment
