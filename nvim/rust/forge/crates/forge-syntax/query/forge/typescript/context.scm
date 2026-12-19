[(comment) (decorator)] @context.leading

(formal_parameters) @context.parameters

(function_declaration
  name: (identifier) @scope.name) @scope

(generator_function_declaration
  name: (identifier) @scope.name) @scope

(class_declaration
  name: (type_identifier) @scope.name) @scope

(abstract_class_declaration
  name: (type_identifier) @scope.name) @scope

(method_definition
  name: (property_identifier) @scope.name) @scope

(interface_declaration
  name: (type_identifier) @scope.name) @scope

(type_alias_declaration
  name: (type_identifier) @scope.name) @scope

(enum_declaration
  name: (identifier) @scope.name) @scope

; Bindings with an arrow function or object initializer
(lexical_declaration
  (variable_declarator
    name: (identifier) @scope.name
    value: [(arrow_function) (object)])) @scope

; Module/namespace
(internal_module
  name: (_) @scope.name) @scope
