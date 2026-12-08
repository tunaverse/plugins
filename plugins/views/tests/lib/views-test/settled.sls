#!tuna
(import (tuna))

;; A check made while a report is on its way would see a screen not yet
;; drawn for it, and a check after a time would pass or fail by how fast
;; the screen came. Two frames after a screen the page has measured it
;; and decided what it makes it do.
(define install-js
  (string-append
    "(() => { if (window.__settled) return true;"
    " const sent = new Map(); const counts = new Map(); const plain = window.fetch;"
    " window.fetch = (url, options) => {"
    "   if (String(url).endsWith('/input') && options?.body) {"
    "     try { const item = JSON.parse(options.body);"
    "       if (item.type === 'scroll') { sent.set(item.view, item.report); counts.set(item.view, (counts.get(item.view) ?? 0) + 1); } }"
    "     catch (e) {} }"
    "   return plain(url, options); };"
    " const frame = () => new Promise((done) => requestAnimationFrame(done));"
    " const screen = () => new Promise((done) => document.addEventListener('datastar-fetch', function f(e) {"
    "   if (e.detail?.type === 'datastar-patch-elements') { document.removeEventListener('datastar-fetch', f); done(); } }));"
    " window.__reportsSent = (view) => counts.get(view) ?? 0;"
    " window.__settled = async (view) => {"
    "   for (let i = 0; i < 1000; i++) {"
    "     await frame(); await frame();"
    "     const v = document.getElementById('view-' + view);"
    "     const last = sent.get(view);"
    "     if (last === undefined || (v !== null && Number(v.dataset.reported) >= last)) return true;"
    "     await screen(); }"
    "   throw new Error('the reports never came back'); };"
    " return true; })()"))
