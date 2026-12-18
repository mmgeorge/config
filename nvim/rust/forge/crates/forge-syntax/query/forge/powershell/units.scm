(function_statement (function_name) @unit.name (script_block) @unit.body) @unit.function
(assignment_expression value: (_) @unit.value) @unit.assignment
(command) @unit.call
(if_statement condition: (_) @unit.condition) @unit.control
(comment) @unit.comment
