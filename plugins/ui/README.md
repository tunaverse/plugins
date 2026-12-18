# ui

Components for drawn buffers. Buttons and links are node kinds whose keymap binds a click and `RET` to their command; a list is a node whose shown rows are atoms, the selected row being the one at a view's point. Labels, rows, marked buttons and button rows are HTML; a marked button carries its own keymap, for a button drawn where the buffer has no node, such as above a line. The stylesheet styles plain elements and the components from the design tokens, so a plugin built from them writes no CSS.
