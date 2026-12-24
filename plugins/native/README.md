# native

Knows, for each client, whether its page is in an app of Tuna's, what that app can do for it, its system, and where its window buttons lie over the page, sends the app messages, and tells of the files the user opens with it (`native:open-files`). The page talks to the app through the object `window.tunaApp`; a page without it is in a browser.
