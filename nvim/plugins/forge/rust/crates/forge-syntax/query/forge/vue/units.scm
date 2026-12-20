(element (start_tag (tag_name) @unit.name)) @unit.object
(attribute (attribute_name) @unit.key) @unit.field
(comment) @unit.comment
(interpolation) @unit.expression
[(script_element) (style_element) (template_element)] @unit.object
