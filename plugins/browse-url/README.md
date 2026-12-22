# browse-url

Opens an `http`, `https` or `mailto` address in a new tab of the browser whose click or key asked for it, and warns with the address when the browser blocks the tab. In an app that opens links, it opens the address through the app instead. It opens what `web:publish!` serves the same way. A plugin opens the addresses of a scheme itself by an entry in `browse-url:handlers`, which also makes that scheme open.
