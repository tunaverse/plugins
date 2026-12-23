# icons

Icons by name. A set of icons is a plugin with a folder of SVG files, each an icon named by its file. A set is for the interface or for files. `icons:icon` gives the HTML of an interface icon, or the plain text it is given when no loaded set has the name; `icons:file-icon` gives a file icon's, or `#f`. Neither kind stands in for the other. Within a kind, `icons:ranks` decides which set draws a name two sets have, and the user's entries there win over any plugin's. A set marked `monochrome` is drawn in the colour of the text around it; any other keeps its pictures' colours.

When a set of interface icons is loaded and none has a name a plugin asks for, the name is warned of once.

A picture for light parts, a set's `light` suffix, follows the part's `color-scheme` where the browser takes `light-dark()` over images (Chrome 153, Firefox 159 and WebKit 26.6 were checked); elsewhere the default picture shows on every part.
