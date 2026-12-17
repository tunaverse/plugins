# web

Connects browser tabs to Tuna over HTTP: serves the page and Tuna's page module, runs each tab's input in the order the tab sent it, hands each upload to its handler on a server thread, and streams each tab's screen as Datastar morphs. A client's page can also be Scheme code, which receives the same screens and calls as procedure calls. Its pages need Chrome 123, Firefox 125 or Safari 17.5, or later. Three things need newer ones: the region shows from Firefox 140; a header line follows its view sideways from Chrome 131, Firefox 147 or Safari 26; and where a view was scrolled to by hand is told to Tuna as the scroll ends from Safari 26.2, and at the next key, press or resize before it.

`src/web/page/datastar-rocket.js` is Datastar's `bundles/datastar-rocket.js`, Datastar with Rocket, copied unmodified from https://github.com/starfederation/datastar at tag `v1.0.5`, commit `fb03989a5fbb5584d15198e1a4bac151a848ef08`.
