# ui

Components for drawn buffers. Buttons and links are node kinds whose keymap binds a click and `RET` to their command; a list is a node whose shown rows are atoms, the selected row being the one at a view's point. Labels and rows are HTML. The stylesheet styles plain elements and the components from the design tokens, so a plugin built from them writes no CSS.

An element that shows an icon carries `data-icon="NAME"` and draws its plain character inside, or nothing where there is none. An icon set, such as `codicons` or `lucide`, registers a stylesheet under the name `icons` that draws the glyph for each name and hides the plain character; with none loaded the characters show. The names: `close` (a tab's close button), `file` (a tab's icon, unless its view names one), `chevron-right` and `chevron-down` (a section heading's fold mark), `git-branch` (the status line's branch).
