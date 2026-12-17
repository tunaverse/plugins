(comment) @comment

(local) @variable

; Inserting a form before the head can invalidate definition faces beyond the edit.
(invocation "(" @_open . (comment)* . [(local) (bare)] @function.call)

((invocation "(" . (comment)* . (local) @keyword)
  (#any-of? @keyword
    "and" "cond" "do" "each" "export" "for" "if" "import" "let" "or" "pack"
    "query" "schemas/match" "tail!" "transact" "when" "when-not"
    "fn" "loop" "def" "defn" "defmacro" "defschema" "defquery" "defmutation"
    "defreactor" "defcron" "defblackhole" "defroute" "defpage" "defcommand"
    "events/defevent" "events/defworker"))

((bare) @number
  (#match? @number "^-?(0|[1-9][0-9]*)([.][0-9]+)?([eE][+-]?[0-9]+)?$"))

((bare) @boolean
  (#any-of? @boolean "false" "true"))

((bare) @constant.builtin
  (#eq? @constant.builtin "null"))

[(string) (fence_string) (multiline_string) (quoted_template)] @string
(escape_sequence) @string.escape

((invocation "("
  . (comment)* . (local) @_head
  . (comment)* . (local) @function)
  (#any-of? @_head
    "fn" "loop" "defn" "defmacro" "defquery" "defmutation" "defreactor"
    "defcron" "defblackhole" "defroute" "defpage" "defcommand"))

((invocation "("
  . (comment)* . (local) @_head
  . (comment)* . (local)
  . (comment)* . [(string) (fence_string) (multiline_string)] @string.documentation)
  (#any-of? @_head "defn" "defmacro" "defreactor" "defcron" "defblackhole"))

((invocation "("
  . (comment)* . (local) @_head
  . (comment)* . (local) @variable.definition)
  (#any-of? @_head "def" "defschema" "events/defevent"))

((invocation "("
  . (comment)* . (local) @_head
  . (comment)* . (local) @variable.definition
  . (comment)* . (_) @_operand
  . (comment)* . (_) @_operand . (comment)* . ")" @_close)
  (#eq? @_head "events/defworker")
  (#not-any-kind-eq? @_operand "comment")
  (#not-any-match? @_operand "^(\\\\|#mute[[:space:]])"))

; Each name needs its own match: a muted operand breaks the pair count only for later names.
((invocation "("
  . (comment)* . (local) @_head
  . ((comment)* . (local) . (comment)* . [
      (bare) (local) (invocation) (pointer) (reader_form) (tagged_element) (tag_group)
      (compact_object) (block_object) (compact_array) (block_array)
      (string) (fence_string) (multiline_string) (quoted_template)
    ] @_value)+
  . (comment)* . (local) @variable.definition)
  (#eq? @_head "def")
  (#not-any-match? @_value "^(\\\\|#mute[[:space:]])"))

(name_group name: (local) @property)
(member key: (_) @property)
(compact_object key: (_) @property)
(tag name: (_) @property)
"!" @boolean

(pointer_text) @property
((pointer_text) @number
  (#match? @number "^(0|-?[1-9][0-9]*)$"))
(pointer (pointer_embed) . (pointer_text) @property)
(pointer (pointer_text) @property . (pointer_embed))

["(" ")" "{" "}" "[" "]" "<" ">"] @punctuation.bracket
["," "/" (pointer_separator)] @punctuation.delimiter

((reader_prefix) @punctuation.special
  (#not-eq? @punctuation.special "\\"))
((reader_form (reader_prefix) @_mute) @comment
  (#eq? @_mute "\\"))

((prefix) @tag
  (#not-eq? @tag "#mute"))
((tagged_element (prefix) @_mute) @comment
  (#eq? @_mute "#mute"))
