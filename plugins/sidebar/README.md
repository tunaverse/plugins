# sidebar

VS Code's activity bar: a sidebar of icons, one per registered panel, listed from the start. `sidebar:add!` registers a panel's title and icon with its buffer, or with several, which the panel stacks under headers that collapse them. A click on an icon opens its panel, a second click collapses the sidebar, and `sidebar:toggle` and `sidebar:focus` collapse it and move to it.
