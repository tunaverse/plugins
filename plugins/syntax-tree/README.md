# syntax-tree

What the syntax tree of a buffer is, for any language: nodes with a kind, a range and children, read as a branch is needed. Sources, entries of `syntax-tree:sources`, supply the top-level form at a position, as a tree-sitter grammar or a language server does; a viewer asks one source and finds the path to the cursor. The plugin has no interface of its own.
