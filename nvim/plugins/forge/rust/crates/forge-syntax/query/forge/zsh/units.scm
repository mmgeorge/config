(function_definition name: (_) @unit.name body: (_) @unit.body) @unit.function
(variable_assignment name: (_) @unit.name value: (_) @unit.value) @unit.binding
(command name: (_) @unit.target) @unit.call
(if_statement condition: (_) @unit.condition) @unit.control
(comment) @unit.comment
