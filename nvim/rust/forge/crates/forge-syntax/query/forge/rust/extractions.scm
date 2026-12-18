(impl_item !trait type: (_) @container.name) @container
(impl_item trait: (_)) @boundary
(function_item name: (identifier) @function.name) @function
(closure_expression) @boundary
(let_declaration pattern: (identifier) @binding.name value: (_) @binding.value) @binding
(call_expression function: (identifier) @call.name) @call
(call_expression function: (field_expression value: (self) field: (field_identifier) @call.name)) @call.receiver
((call_expression function: (scoped_identifier path: (_) @_scope name: (identifier) @call.name)) @call.member
 (#eq? @_scope "Self"))
(self_parameter) @receiver.parameter
