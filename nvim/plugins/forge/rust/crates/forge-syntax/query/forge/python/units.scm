(function_definition name: (_) @unit.name body: (_) @unit.body) @unit.function
(class_definition name: (_) @unit.name body: (_) @unit.body) @unit.type
(assignment left: (_) @unit.target right: (_) @unit.value) @unit.assignment
(call function: (_) @unit.target arguments: (_) @unit.arguments) @unit.call
(return_statement) @unit.return
(comment) @unit.comment
