(function_declaration name: (_) @unit.name body: (_) @unit.body) @unit.function
(struct_declaration name: (_) @unit.name) @unit.type
(struct_member) @unit.field
(variable_statement) @unit.binding
(return_statement) @unit.return
[(block_comment) (line_comment)] @unit.comment
