; A later pattern overrides an earlier pattern's properties on the same node.

([(function_item) (function_signature_item) (struct_item) (enum_item) (enum_variant)
  (trait_item) (impl_item) (mod_item) (type_item) (const_item) (static_item)
  (field_declaration) (macro_definition)] @annotate (#set! diff.outline))

(function_item
  name: (identifier) @declaration.name
  body: (block) @declaration.body
  (#set! role "function")
  (#set! callable)) @declaration

(function_signature_item
  name: (identifier) @declaration.name
  (#set! role "function")
  (#set! callable)) @declaration

(struct_item
  name: (type_identifier) @declaration.name
  body: (_)? @declaration.body
  (#set! role "type")
  (#set! fold "open")) @declaration

(enum_item
  name: (type_identifier) @declaration.name
  body: (enum_variant_list) @declaration.body
  (#set! role "type")
  (#set! members "inherit")
  (#set! fold "closed")) @declaration

(enum_variant
  name: (identifier) @declaration.name
  body: (_)? @declaration.body
  (#set! role "variant")) @declaration

(trait_item
  name: (type_identifier) @declaration.name
  body: (declaration_list) @declaration.body
  (#set! role "interface")
  (#set! members "inherit")
  (#set! fold "open")) @declaration

(impl_item
  type: (_) @declaration.name
  body: (declaration_list)? @declaration.body
  (#set! role "implementation")
  (#set! container)
  (#set! visibility "structural")
  (#set! identity "signature")
  (#set! fold "open")) @declaration

(mod_item
  name: (identifier) @declaration.name
  body: (declaration_list)? @declaration.body
  (#set! role "module")
  (#set! fold "open")
  (#set! container)) @declaration

(type_item
  name: (type_identifier) @declaration.name
  (#set! role "type")) @declaration

(const_item
  name: (identifier) @declaration.name
  (#set! role "constant")) @declaration

(static_item
  name: (identifier) @declaration.name
  (#set! role "constant")) @declaration

(field_declaration
  name: (field_identifier) @declaration.name
  (#set! role "field")) @declaration

(macro_definition
  name: (identifier) @declaration.name
  (#set! role "macro")) @declaration

; A member of a trait implementation has no visibility of its own.
(impl_item
  trait: (_)
  body: (declaration_list (_) @annotate)
  (#set! visibility "unknown"))

; The Public filter shows an implementation when its type is visible.
(impl_item
  type: [(type_identifier) @visibility.of
         (generic_type type: (type_identifier) @visibility.of)]) @annotate

; Explicit modifiers come last so they win.
((_ (visibility_modifier) @_modifier) @annotate
  (#eq? @_modifier "pub")
  (#set! visibility "public"))

((_ (visibility_modifier) @_modifier) @annotate
  (#eq? @_modifier "pub(self)")
  (#set! visibility "private"))

((_ (visibility_modifier) @_modifier) @annotate
  (#not-any-of? @_modifier "pub" "pub(self)")
  (#set! visibility "internal"))

((function_item name: (identifier) @_name) @annotate
  (#eq? @_name "main")
  (#has-parent? @annotate source_file)
  (#set! entry))

(associated_type name: (_) @declaration.name
  (#set! role "type") (#set! plan)) @declaration

((attribute_item) @_attribute
  . (_) @annotate
  (#match? @_attribute "^#\\[cfg\\(test\\)\\]$")
  (#set! test))

; Row classification includes wrappers and tuple types with no standalone declaration.
([
  (function_item) (function_signature_item) (struct_item) (enum_item)
  (enum_variant) (trait_item) (impl_item) (mod_item) (type_item)
  (const_item) (static_item) (field_declaration)
] @inspect (#set! inspection.known))

((_ (visibility_modifier)) @inspect
  (#set! inspection.visible))

([
  (struct_item body: (_) @inspection.body)
  (enum_item body: (_) @inspection.body)
  (enum_variant body: (_) @inspection.body)
  (trait_item body: (_) @inspection.body)
  (mod_item body: (_) @inspection.body)
  (function_item body: (_) @inspection.body)
  (impl_item body: (_) @inspection.body)
] @inspect)

((function_item) @inspect (#set! inspection.source_whole))
((impl_item type: (_) @inspection.type) @inspect (#set! inspection.require_members))
(impl_item trait: (_) @inspection.trait) @inspect
([(trait_item) (enum_item) (enum_variant)] @inspect
  (#set! inspection.members "inherit"))
((struct_item) @inspect (#set! inspection.collapse_empty))
((struct_item body: (ordered_field_declaration_list)) @inspect
  (#set! inspection.members "tuple"))
((enum_variant body: (ordered_field_declaration_list)) @inspect
  (#set! inspection.members "inherit"))

((ordered_field_declaration_list
  (visibility_modifier) @_access . type: (_) @inspect)
  (#eq? @_access "pub")
  (#set! inspection.visible))

([(struct_item) (enum_item) (trait_item) (type_item)] @inspect
  (#set! inspection.owner_type))
([(attribute_item) (inner_attribute_item) (line_comment) (block_comment)] @inspect
  (#set! trivia))
((attribute_item) @inspect
  (#match? @inspect "^#\\[ *(cfg *\\( *test *\\)|([^:\\]\\( ]+::)*(test|rstest) *[\\]\\(])")
  (#set! inspection.test))
((inner_attribute_item) @inspect
  (#match? @inspect "^#!\\[ *cfg *\\( *test *\\) *\\]$")
  (#set! inspection.file_test))

(impl_item "impl" @summary.signature_start) @structure
([(field_declaration_list) (enum_variant_list)] @structure
  (#set! summary.separators))
((attribute_item (attribute . (identifier) @_name)) @structure
  (#eq? @_name "doc")
  (#set! summary.ignore))
((associated_type) @structure (#set! summary.identity "type_item"))

([(function_item) (function_signature_item)] @structure (#set! contract.role "function"))
((function_item) @structure (#set! contract.signature_display))
([(impl_item) (trait_item) (mod_item) (foreign_mod_item)] @structure (#set! contract.container))
([(impl_item) (foreign_mod_item)] @structure (#set! contract.unnamed))
([(trait_item) (foreign_mod_item)] @structure (#set! contract.public_members))
([(attribute_item) (inner_attribute_item)] @structure (#set! contract.attribute))

(function_item name: (_) @callable.name @callable.position
  parameters: (_) @callable.parameters
  return_type: (_)? @declaration.return
  body: (_) @callable.body
  (#set! callable.receiver_boundary)) @structure
(function_signature_item name: (_) @callable.name @callable.position
  parameters: (_) @callable.parameters
  return_type: (_)? @declaration.return) @structure
(impl_item type: (_) @callable.container
  (#set! declaration.receiver) (#set! callable.base_type)) @structure
(trait_item name: (_) @callable.container (#set! declaration.receiver)) @structure
(mod_item name: (_) @callable.container) @structure
(parameter pattern: (_) @parameter.name type: (_)? @parameter.type) @structure
(parameter pattern: (identifier) @parameter.position) @structure
(self_parameter (self) @parameter.position) @structure
((inner_attribute_item) @structure (#set! callable.ignore_trivia))

([
  (function_item) (function_signature_item) (struct_item) (union_item) (enum_item)
  (trait_item) (impl_item) (mod_item) (type_item) (const_item) (static_item) (foreign_mod_item)
] @structure (#set! projection.root))
([(macro_invocation) (macro_definition) (expression_statement)] @structure (#set! projection.drop))
((attribute_item) @structure (#set! projection.attribute))
([(field_declaration) (enum_variant)] @structure (#set! projection.field))
((ordered_field_declaration_list) @structure (#set! projection.tuple))
([(field_declaration_list) (enum_variant_list)] @structure (#set! projection.group ","))
((declaration_list) @structure (#set! projection.group))
