[(comment) (decorator)] @context.leading

(formal_parameters) @context.parameters

(function_declaration
  name: (identifier) @scope.name) @scope

(class_declaration
  name: (identifier) @scope.name) @scope

(method_definition
  name: (property_identifier) @scope.name) @scope

; Bindings with an arrow function or object initializer
(lexical_declaration
  (variable_declarator
    name: (identifier) @scope.name
    value: [(arrow_function) (object)])) @scope
