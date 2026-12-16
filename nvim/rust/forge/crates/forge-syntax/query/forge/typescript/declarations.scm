; inherits: ecma
; Later patterns override inherited properties.

([(abstract_class_declaration) (interface_declaration) (type_alias_declaration)
  (enum_declaration) (internal_module) (function_signature)
  (abstract_method_signature) (public_field_definition)] @annotate (#set! diff.outline))

(abstract_class_declaration name: (_) @declaration.name body: (_) @declaration.body
  (#set! role "type") (#set! members "public") (#set! fold "open")) @declaration

(interface_declaration name: (_) @declaration.name body: (_) @declaration.body
  (#set! role "interface") (#set! members "public") (#set! fold "open")
  (#set! diff.outline "closed")) @declaration

(type_alias_declaration name: (_) @declaration.name
  (#set! role "type")) @declaration

(enum_declaration name: (_) @declaration.name body: (_) @declaration.body
  (#set! role "type") (#set! members "public") (#set! fold "open")) @declaration

(method_signature name: (_) @declaration.name
  (#set! role "method") (#set! callable)) @declaration

(abstract_method_signature name: (_) @declaration.name
  (#set! role "method") (#set! callable) (#set! review)) @declaration

(public_field_definition name: (_) @declaration.name value: (_)? @declaration.value
  (#set! role "field")) @declaration

(public_field_definition
  value: [(arrow_function body: (_) @declaration.body)
          (function_expression body: (_) @declaration.body)]
  (#set! callable)) @annotate

(property_signature name: (_) @declaration.name
  (#set! role "field")) @declaration

(internal_module name: (_) @declaration.name body: (_)? @declaration.body
  (#set! role "module") (#set! container) (#set! fold "open")) @declaration

(function_signature name: (_) @declaration.name
  (#set! role "function") (#set! callable) (#set! plan)) @declaration

(enum_assignment name: (_) @declaration.name
  (#set! role "variant") (#set! plan)) @declaration

(enum_body name: (property_identifier) @declaration.name @declaration
  (#set! role "variant") (#set! plan))

(([
  (method_definition (accessibility_modifier) @_access)
  (public_field_definition (accessibility_modifier) @_access)
  (abstract_method_signature (accessibility_modifier) @_access)
] @annotate)
  (#eq? @_access "private")
  (#set! visibility "private"))

(([
  (method_definition (accessibility_modifier) @_access)
  (public_field_definition (accessibility_modifier) @_access)
  (abstract_method_signature (accessibility_modifier) @_access)
] @annotate)
  (#eq? @_access "protected")
  (#set! visibility "internal"))

((public_field_definition name: (private_property_identifier)) @annotate
  (#set! visibility "private"))

([
  (abstract_class_declaration) (interface_declaration) (type_alias_declaration)
  (enum_declaration) (method_signature) (abstract_method_signature)
  (public_field_definition) (property_signature)
] @inspect (#set! inspection.known))

([
  (abstract_class_declaration body: (_) @inspection.body)
  (interface_declaration body: (_) @inspection.body)
  (type_alias_declaration value: (object_type) @inspection.body)
  (enum_declaration body: (_) @inspection.body)
] @inspect (#set! inspection.members "inherit"))

((_ (accessibility_modifier) @_access) @inspect
  (#any-of? @_access "private" "protected")
  (#set! inspection.restricted))

([(enum_body) (interface_body) (object_type)] @structure
  (#set! summary.separators))
(enum_body name: (_) @structure (#set! summary.identity "enum_member"))
((enum_assignment) @structure (#set! summary.identity "enum_member"))

((function_signature) @structure (#set! contract.role "function"))
([(abstract_class_declaration) (interface_declaration)] @structure
  (#set! contract.container) (#set! contract.public_members))
((internal_module) @structure (#set! contract.container))

(function_signature name: (_) @callable.name @callable.position
  parameters: (_) @callable.parameters
  return_type: (_)? @declaration.return) @structure
(method_signature name: (_) @callable.name @callable.position
  parameters: (_) @callable.parameters
  return_type: (_)? @declaration.return) @structure
([ (function_declaration return_type: (_) @declaration.return)
   (method_definition return_type: (_) @declaration.return)
   (arrow_function return_type: (_) @declaration.return)
   (function_expression return_type: (_) @declaration.return) ] @structure)
([
  (abstract_class_declaration name: (_) @callable.container)
  (interface_declaration name: (_) @callable.container)
] @structure (#set! declaration.receiver))
(internal_module name: (_) @callable.container) @structure
([
  (required_parameter pattern: (_) @parameter.name type: (_)? @parameter.type)
  (optional_parameter pattern: (_) @parameter.name type: (_)? @parameter.type)
] @structure)

([
  (function_signature) (abstract_class_declaration) (interface_declaration) (enum_declaration)
  (type_alias_declaration) (internal_module) (ambient_declaration)
] @structure (#set! projection.root))
([(enum_assignment) (property_signature) (public_field_definition)] @structure (#set! projection.field))
((enum_body) @structure (#set! projection.group ","))
((object_type) @structure (#set! projection.group ";"))
([
  (required_parameter pattern: (identifier) @parameter.position)
  (optional_parameter pattern: (identifier) @parameter.position)
] @structure)
((public_field_definition name: (private_property_identifier)) @inspect
  (#set! inspection.restricted))
