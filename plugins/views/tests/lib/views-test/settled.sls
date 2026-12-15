#!tuna
(import (tuna))

;; A check made while the page's facts are on their way would see a
;; screen not yet drawn for them, and a check after a time would pass or
;; fail by how fast the screen came. Every ask brings the page a screen
;; whose scroller counts it, so the page is settled once no facts went in
;; two frames and the screen after its last ask is applied.
(define install-js
  (string-append
    "(() => { if (window.__settled) return true;"
    " const counts = new Map(); const asked = new Map(); const plain = window.fetch;"
    " const scroller = (view) => document.getElementById('view-' + view + '-scroller');"
    " window.fetch = (url, options) => {"
    "   if (String(url).endsWith('/input') && options?.body) {"
    "     try { const event = JSON.parse(options.body).report;"
    "       if (event?.type === 'view') {"
    "         counts.set(event.id, (counts.get(event.id) ?? 0) + 1);"
    "         if (event.ask) asked.set(event.id, scroller(event.id)?.getAttribute('asks')); } }"
    "     catch (e) {} }"
    "   return plain(url, options); };"
    " const frame = () => new Promise((done) => requestAnimationFrame(done));"
    " const screen = () => new Promise((done) => document.addEventListener('datastar-fetch', function f(e) {"
    "   if (e.detail?.type === 'datastar-patch-elements') { document.removeEventListener('datastar-fetch', f); done(); } }));"
    " window.__reportsSent = (view) => counts.get(view) ?? 0;"
    " window.__settled = async (view) => {"
    "   for (let i = 0; i < 1000; i++) {"
    "     const before = counts.get(view) ?? 0;"
    "     await frame(); await frame();"
    "     if ((counts.get(view) ?? 0) !== before) continue;"
    "     const want = asked.get(view);"
    "     if (want === undefined || scroller(view)?.getAttribute('asks') !== want) return true;"
    "     await screen(); }"
    "   throw new Error('the asks were never answered'); };"
    " return true; })()"))
