; Declaration identity comes from declarations.scm. These annotations describe index namespaces.
([
 (struct_item) (enum_item) (trait_item) (type_item) (mod_item) (associated_type)
] @index (#set! type_namespace))

([
 (struct_item) (enum_item) (mod_item) (associated_type) (function_item)
 (function_signature_item) (const_item) (static_item) (field_declaration) (enum_variant)
] @index (#set! value_namespace))
((mod_item) @index (#set! macro_namespace))

([
 (struct_item) (enum_item) (trait_item) (function_item) (function_signature_item)
 (mod_item) (type_item) (field_declaration) (enum_variant)
] @scope (#set! named_scope))

(type_parameter name: (type_identifier) @symbol.name
  (#set! role "binding") (#set! parameter) (#set! type_namespace)) @symbol

; Imports, declarations without bodies, and source trivia retain their original visitation order.
([(block) (line_comment) (block_comment) (inner_attribute_item)] @index (#set! opaque))
((attribute_item) @index (#set! attribute))
((macro_invocation) @index (#set! incomplete) (#set! opaque))

((attribute_item (attribute . (identifier) @_cfg)) @index
  (#eq? @_cfg "cfg") (#set! conditional))
((attribute_item) @index
  (#match? @index "^#\\[ *(bench|proc_macro|proc_macro_attribute|proc_macro_derive|([^:\\]\\( ]+::)*test) *[\\]\\(]")
  (#set! external_entry))
((inner_attribute_item) @index @index.header
  (#eq? @index "#![no_implicit_prelude]") (#set! no_implicit_prelude))

((function_item) @index
  (#match? @index "^pub[[:space:]]+macro[[:space:]]")
  (#set! public_macro))
([(function_item) (function_signature_item)] @scope (#set! boundary))
((trait_item) @scope (#set! external_owner "always") (#set! self_binding))
(impl_item type: (_) @index.owner
  (#set! synthetic "impl") (#set! self_binding) (#set! external_owner "never")) @scope
(impl_item trait: (_) (#set! external_owner "always")) @scope

([
 (const_item value: (_) @index.omit)
 (static_item value: (_) @index.omit)
 (enum_variant value: (_) @index.omit)
] @index)
((enum_variant) @index (#set! index.visibility "public"))

((_ (visibility_modifier) @_modifier) @index
  (#set! index.visibility "crate"))
((_ (visibility_modifier) @_modifier) @index
  (#eq? @_modifier "pub") (#set! index.visibility "public"))
((_ (visibility_modifier) @_modifier) @index
  (#eq? @_modifier "pub(self)") (#set! index.visibility "private"))
((_ (visibility_modifier) @_modifier) @index
  (#eq? @_modifier "pub(super)") (#set! index.visibility "parent"))

(type_item type: (_) @reference.base) @member
((type_item !type) @member (#set! incomplete))
(identifier) @index.path
([(type_identifier) (scoped_identifier) (scoped_type_identifier)] @index.path)
(generic_type type: (_) @index.base_name) @index
(generic_type_with_turbofish type: (_) @index.base_name) @index

([(scoped_type_identifier) (primitive_type) (type_identifier)] @reference.type)
(scoped_identifier) @reference.value

([(macro_definition) (impl_item)] @index (#set! ignore_declaration))
