# status-bar

One row across the bottom of the page for what is about Tuna as a whole rather than one view: the echo area, and segments that any plugin defines and a configuration places in `status-bar:segments`, with `(status-bar:left n)` or `(status-bar:right n)`; numbers run from left to right on both sides. A segment's show procedure is given the client whose page it draws. A message longer than the row has the width of the page above the segments, and on a narrow page the segments nearest the middle go first, until the echo area has half the row.
