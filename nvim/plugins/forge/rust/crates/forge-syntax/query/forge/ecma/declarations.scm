; Later patterns override properties on the same declaration.

([(function_declaration) (generator_function_declaration) (class_declaration)
  (method_definition) (variable_declarator)] @annotate (#set! diff.outline))

(function_declaration name: (_) @declaration.name body: (_) @declaration.body
  (#set! role "function") (#set! callable)) @declaration

(generator_function_declaration name: (_) @declaration.name body: (_) @declaration.body
  (#set! role "function") (#set! callable) (#set! review)) @declaration

(class_declaration name: (_) @declaration.name body: (_) @declaration.body
  (#set! role "type") (#set! members "public") (#set! fold "open")) @declaration

(method_definition name: (_) @declaration.name body: (_) @declaration.body
  (#set! role "method") (#set! callable)) @declaration

(variable_declarator name: (_) @declaration.name value: (_)? @declaration.value
  (#set! role "binding")) @declaration

(variable_declarator
  value: [(arrow_function body: (_) @declaration.body)
          (function_expression body: (_) @declaration.body)]
  (#set! callable)) @annotate

(lexical_declaration (variable_declarator) @annotate) @declaration.prefix
(variable_declaration (variable_declarator) @annotate) @declaration.prefix

(lexical_declaration . (variable_declarator) @annotate .) @declaration.owner
(variable_declaration . (variable_declarator) @annotate .) @declaration.owner

(export_statement declaration: (_) @annotate
  (#set! visibility "public")) @declaration.owner

(export_statement
  declaration: [(lexical_declaration (variable_declarator) @annotate)
                (variable_declaration (variable_declarator) @annotate)]
  (#set! visibility "public"))

(export_statement
  declaration: [(lexical_declaration . (variable_declarator) @annotate .)
                (variable_declaration . (variable_declarator) @annotate .)]) @declaration.owner

((method_definition name: (private_property_identifier)) @annotate
  (#set! visibility "private"))

([
  (function_declaration) (class_declaration) (export_statement)
  (lexical_declaration) (variable_declaration) (method_definition)
] @inspect (#set! inspection.known))

(export_statement declaration: (_) @inspection.wrapper) @inspect
((export_statement) @inspect (#set! inspection.visible))
((class_declaration body: (_) @inspection.body) @inspect
  (#set! inspection.members "inherit"))
((method_definition name: (private_property_identifier)) @inspect
  (#set! inspection.restricted))
((comment) @inspect (#set! trivia))

((class_body) @structure (#set! summary.separators))

((function_declaration) @structure (#set! contract.role "function"))
([(function_declaration) (method_definition)] @structure (#set! contract.signature_display))
((class_declaration) @structure (#set! contract.container) (#set! contract.public_members))
([(lexical_declaration) (variable_declaration)] @structure (#set! contract.unnamed))

(function_declaration name: (_) @callable.name @callable.position
  parameters: (_) @callable.parameters
  body: (_) @callable.body
  (#set! callable.receiver_boundary)) @structure
(method_definition name: (_) @callable.name @callable.position
  parameters: (_) @callable.parameters
  body: (_)? @callable.body
  (#set! callable.this)) @structure
(class_declaration name: (_) @callable.container (#set! declaration.receiver)) @structure
(variable_declarator name: (_) @callable.name
  value: [(arrow_function) (function_expression)] @structure)
(pair key: (_) @callable.name
  value: [(arrow_function) (function_expression)] @structure)
(arrow_function
  parameters: (_)? @callable.parameters
  body: (_) @callable.body
  (#set! callable.this)) @structure
(function_expression
  parameters: (_) @callable.parameters
  body: (_) @callable.body
  (#set! callable.receiver_boundary)) @structure

([
  (function_declaration) (generator_function_declaration) (class_declaration)
  (lexical_declaration) (variable_declaration) (export_statement)
] @structure (#set! projection.root))
([(class_static_block) (expression_statement)] @structure (#set! projection.drop))
((class_body) @structure (#set! projection.group ";"))
((statement_block) @structure (#set! projection.group))
(export_statement
  value: [(arrow_function body: (_) @projection.body)
          (function_expression body: (_) @projection.body)]) @structure
(export_statement value: (_) (#set! projection.default_value)) @structure
(export_statement value: [(class) (identifier) (function_expression)]
  (#set! projection.literal_export)) @structure
