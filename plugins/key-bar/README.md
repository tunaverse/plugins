# key-bar

A row of keys above the keyboard on a phone's screen, there only while that keyboard is open: Esc, Tab, Ctrl, Meta and Super. Its keys are segments, which any plugin defines, mostly with `ui:key`, and a configuration places in `key-bar:segments` by number, the lowest first. The arrow keys, `key-bar:left`, `key-bar:down`, `key-bar:up` and `key-bar:right`, are defined and not placed. `key-bar:toggle` is a button for `status-bar:segments` that opens and closes the keyboard, shown only on a touch device.
