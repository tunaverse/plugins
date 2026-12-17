(comment) @comment

[
  (bare)
  (line_value)
  (string)
  (fence_string)
  (multiline_string)
] @string

(escape_sequence) @string.escape

([(bare) (line_value)] @number
  (#match? @number "^-?(0|[1-9][0-9]*)([.][0-9]+)?([eE][+-]?[0-9]+)?$"))

([(bare) (line_value)] @boolean
  (#any-of? @boolean "true" "false"))

([(bare) (line_value)] @constant.builtin
  (#eq? @constant.builtin "null"))

(member key: (_) @property)
(block_object key: (_) @property)
(compact_object key: (_) @property)
(tag name: (_) @property)

(prefix) @tag
"!" @boolean

["{" "}" "[" "]" "<" ">"] @punctuation.bracket
"," @punctuation.delimiter
