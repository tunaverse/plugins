# header-line

Lines above each view of a buffer, built from segments that plugins place, which stay put as the view scrolls down. A segment moves with the view sideways, as column names above a list do, or stays in place, as a bar of buttons or the names of columns that stay. What moves follows through a CSS animation driven by the scroll, or in Firefox through anchor positioning, which needs Chrome 131, Firefox 147 or Safari 26, or later; in an older browser it is drawn and does not follow.
