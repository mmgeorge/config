(binary_operator lhs: (_) @unit.name operator: ["<-" "="] rhs: (_) @unit.value) @unit.binding
(function_definition body: (_) @unit.body) @unit.function
(call function: (_) @unit.target arguments: (_) @unit.arguments) @unit.call
(comment) @unit.comment
