((program) @index (#set! global_file))
((comment) @index @index.header
  (#match? @index "^///") (#set! path_reference))
([(comment) (decorator)] @index (#set! opaque))
((statement_block) @index
  (#not-has-parent? @index internal_module module ambient_declaration)
  (#set! opaque))
((ambient_declaration) @scope
  (#match? @scope "^declare[[:space:]]+global") (#set! global_wrapper))

([
 (class_declaration) (abstract_class_declaration) (interface_declaration)
 (type_alias_declaration) (enum_declaration) (internal_module)
] @index (#set! type_namespace))
([
 (class_declaration) (abstract_class_declaration) (enum_declaration) (internal_module)
 (function_declaration) (function_signature) (method_definition) (method_signature)
 (public_field_definition) (property_signature) (variable_declarator)
] @index (#set! value_namespace))
((internal_module) @scope (#set! namespace_scope))
((ambient_declaration) @scope (#set! ambient_scope))
((module name: (_) @symbol.name) @symbol
  (#set! role "module") (#set! namespace_scope) (#set! value_namespace))

([
 (class_declaration) (abstract_class_declaration) (interface_declaration)
 (type_alias_declaration) (enum_declaration) (internal_module) (function_declaration)
 (function_signature) (method_definition) (method_signature) (property_signature)
 (public_field_definition) (variable_declarator)
] @scope (#set! named_scope))

([
 (abstract_method_signature) (generator_function_declaration) (function_expression)
] @index (#set! ignore_declaration))
((enum_assignment) @index (#set! ignore_declaration))
(enum_body name: (property_identifier) @symbol.name @symbol
  (#set! enum_member))
(enum_body (enum_assignment name: (_) @symbol.name) @symbol
  (#set! enum_member))
((enum_body (string) @symbol.name @symbol) (#set! enum_member))

(type_parameter name: (_) @symbol.name
  (#set! role "binding") (#set! parameter) (#set! type_namespace)) @symbol
(mapped_type_clause name: (_) @symbol.name
  (#set! role "binding") (#set! parameter) (#set! type_namespace)) @symbol
(infer_type (type_identifier) @symbol.name
  (#set! role "binding") (#set! parameter) (#set! type_namespace)
  (#set! opaque_after_symbol) (#set! index.visibility "private")) @symbol

([(method_definition) (method_signature) (public_field_definition) (property_signature)] @index
  (#set! index.member_visibility))
((interface_declaration) @scope (#set! external_owner "always"))
((method_definition) @scope (#set! boundary))
([
 (function_type) (constructor_type) (conditional_type) (index_signature)
] @scope (#set! synthetic_kind))
(conditional_type alternative: (_) @index.outer_scope) @scope
([
 (variable_declarator value: (_) @index.omit)
 (public_field_definition value: (_) @index.omit)
] @index)

((export_statement) @index (#set! external_module) (#set! export))
((import_statement) @index (#set! external_module))
((export_statement) @index (#match? @index "^export[[:space:]]*=") (#set! incomplete))
((import_statement (import_require_clause)) @index (#set! incomplete))
(export_statement declaration: (_) @index.exported) @index
([(import_clause) (export_clause) (namespace_export) (string) (identifier)] @index
  (#set! inline_import_syntax))

(class_declaration) @member
(abstract_class_declaration) @member
(interface_declaration) @member
(type_alias_declaration) @member
(type_alias_declaration value: (_) @reference.base) @member
((object_type) @index (#set! inline_base))
(type_alias_declaration !value (#set! incomplete)) @member
(interface_declaration (extends_type_clause (_) @reference.base)) @member
([
 (class_declaration (class_heritage (extends_clause value: (_) @reference.base)))
 (abstract_class_declaration (class_heritage (extends_clause value: (_) @reference.base)))
] @member)

([(identifier) (type_identifier) (nested_type_identifier) (member_expression)] @index.path)
(generic_type name: (_) @index.base_name) @index

([(nested_type_identifier) (predefined_type) (type_identifier)] @reference.type)
(extends_clause (identifier) @reference.value)
(type_query . [(identifier) (member_expression)] @index.reference_value) @index
((type_query) @index (#set! explicit_reference))
