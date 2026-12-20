; Group every direct require in a statement for display. Only single literal calls can resolve.
((function_call name: (identifier) @_require) @import
  (#eq? @_require "require")
  (#has-parent? @import chunk block))
((function_call name: (identifier) @_require
  arguments: (arguments . (string) @import.source .)) @import
  (#eq? @_require "require")
  (#has-parent? @import chunk block))

((function_call name: (identifier) @_require
  arguments: (arguments "(" . (string) @import.source . ")")) @import
  (#eq? @_require "require")
  (#has-parent? @import chunk block)
  (#set! index.literal))

((variable_declaration
  (assignment_statement (expression_list
    (function_call name: (identifier) @_require) @import.require) @import.expressions))
  @import
  (#eq? @_require "require"))
((assignment_statement
  (expression_list (function_call name: (identifier) @_require) @import.require) @import.expressions)
  @import
  (#eq? @_require "require")
  (#not-has-parent? @import variable_declaration))

((variable_declaration
  (assignment_statement
    (variable_list . (identifier)? @import.alias)
    (expression_list . (function_call name: (identifier) @_require
      arguments: (arguments . (string) @import.source .)) .)))
  @import
  (#eq? @_require "require"))
((assignment_statement
  (variable_list . (identifier)? @import.alias)
  (expression_list . (function_call name: (identifier) @_require
    arguments: (arguments . (string) @import.source .)) .))
  @import
  (#eq? @_require "require")
  (#not-has-parent? @import variable_declaration))

((variable_declaration
  (assignment_statement
    (variable_list . (identifier)? @import.alias)
    (expression_list . (function_call name: (identifier) @_require
      arguments: (arguments "(" . (string) @import.source . ")")) .)))
  @import
  (#eq? @_require "require")
  (#set! index.literal))
((assignment_statement
  (variable_list . (identifier)? @import.alias)
  (expression_list . (function_call name: (identifier) @_require
    arguments: (arguments "(" . (string) @import.source . ")")) .))
  @import
  (#eq? @_require "require")
  (#not-has-parent? @import variable_declaration)
  (#set! index.literal))

