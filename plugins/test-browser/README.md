# test-browser

A pretend user at a real browser page: opens pages of the Chromium on the `PATH` at Tuna's `web`, each a client, presses keys, types, clicks and drags in them, and waits until a page has applied what Tuna sent it, so a test reads the page's DOM and computed styles through chez-cdp. Tests import it; no plugin does.

`open` takes chez-cdp's page options and, optionally, a script that every document of the page runs before its own, as a test stands for a slow machine.
