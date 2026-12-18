# icons

Icons by name. A set of icons is a plugin that draws names, with a stylesheet and a font or with a folder of SVG pictures; `icons:icon` gives the HTML of a name, drawn by the lowest-ranked loaded set that has it, or the plain text it is given when none has. A set's stylesheet scopes its rules to its own `data-icon-set`, so sets loaded together do not collide; `icons:ranks` decides which draws a name two sets have, and the user's entries there win over any plugin's.

A picture for light parts, a set's `light` suffix, follows the part's `color-scheme` where the browser takes `light-dark()` over images (Chrome 153, Firefox 159 and WebKit 26.6 were checked); elsewhere the default picture shows on every part.
