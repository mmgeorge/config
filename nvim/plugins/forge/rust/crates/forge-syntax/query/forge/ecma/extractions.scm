[(class_declaration name: (_) @container.name) (class name: (_) @container.name)] @container
[(method_definition name: (_) @function.name) (function_declaration name: (_) @function.name)] @function
[(arrow_function) (function_expression)] @boundary
[(lexical_declaration . (variable_declarator name: (identifier) @binding.name value: (_) @binding.value) .)
 (variable_declaration . (variable_declarator name: (identifier) @binding.name value: (_) @binding.value) .)] @binding
(call_expression function: (identifier) @call.name) @call
(call_expression function: (member_expression object: (this) property: (property_identifier) @call.name)) @call.member
