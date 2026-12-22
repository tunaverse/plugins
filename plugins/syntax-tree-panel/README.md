# syntax-tree-panel

The syntax tree of the code around the cursor, in a side panel that follows it: the top-level form, with only the branch that leads to the cursor open. The trees come from `syntax-tree:sources`, such as a tree-sitter grammar through `treesit`.

| Key | Command | Does |
|---|---|---|
| `RET`, click | `syntax-tree-panel:go-to-node` | goes to the node in the code |
| `SPC` | `syntax-tree-panel:show-node` | the same, staying in the panel |
| `v` | `syntax-tree-panel:select-node` | selects the node's text |
| `w` | `syntax-tree-panel:copy-node` | copies the node and all below it as a tree-sitter query pattern |
| `a` | `syntax-tree-panel:toggle-minor-nodes` | shows or hides brackets, commas and other tokens |
| `s` | `syntax-tree-panel:switch-source` | shows the buffer's next tree, when it has several |
| `g` | `syntax-tree-panel:refresh` | asks for the tree again |

`TAB`, `n`, `p`, `^` and the arrows open, close and move as in every tree. Moving in the panel lights each node in the code. For a sidebar:

```scheme
(sidebar:add! "Syntax tree" 'list-tree syntax-tree-panel:buffer)
```
