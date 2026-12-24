#!tuna
(plugin (web-test relay))
(import (tuna))

;; A page's posts and its stream cross the network, which a test cannot
;; reach, so this script, run before the page's own, wraps the fetch the
;; page sends both with. A post the pattern matches is held until the
;; test sends or drops it, so the test chooses what arrives, in which
;; order and how often; the stream's chunks are held and handed on as
;; one, or the stream is cut as a lost connection cuts it.
(define script
  (string-append
    "(() => {"
    " const plain = window.fetch;"
    " const relay = window.__relay = { pattern: null, held: [], log: [], holding: false, chunks: [], streams: 0 };"
    " window.fetch = (url, options) => {"
    "   if (String(url).endsWith('/input') && typeof options?.body === 'string') {"
    "     relay.log.push(options.body);"
    "     if (relay.pattern !== null && relay.pattern.test(options.body)) {"
    "       return new Promise((resolve, reject) => relay.held.push({ body: options.body,"
    "         send: () => { const sent = plain(url, options); sent.then(resolve, reject); return sent; },"
    "         drop: () => reject(new TypeError('dropped')) })); } }"
    "   if (!String(url).includes('/screen')) return plain(url, options);"
    "   return plain(url, options).then((response) => {"
    "     const reader = response.body.getReader();"
    "     const body = new ReadableStream({"
    "       start(controller) {"
    "         relay.streams++; relay.controller = controller; relay.reader = reader;"
    "         const pump = () => reader.read().then(({ done, value }) => {"
    "           if (done) { try { controller.close(); } catch (e) {} return; }"
    "           if (relay.holding) relay.chunks.push(value); else controller.enqueue(value);"
    "           return pump(); }, (e) => { try { controller.error(e); } catch (x) {} });"
    "         pump(); },"
    "       cancel(reason) { return reader.cancel(reason); } });"
    "     return new Response(body, { status: response.status, statusText: response.statusText, headers: response.headers }); }); };"
    " relay.hold = (source) => { relay.pattern = source === null ? null : new RegExp(source); return true; };"
    " relay.bodies = () => relay.held.map((h) => h.body);"
    " relay.send = (i) => relay.held.splice(i, 1)[0].send().then(() => true);"
    " relay.drop = (i) => { relay.held.splice(i, 1)[0].drop(); return true; };"
    " relay.repeat = (body) => plain('/input', { method: 'POST', headers: { 'Content-Type': 'application/json' }, body }).then(() => true);"
    " relay.holdStream = () => { relay.holding = true; return true; };"
    " relay.sendStream = () => {"
    "   relay.holding = false;"
    "   const joined = new Uint8Array(relay.chunks.reduce((n, c) => n + c.length, 0));"
    "   let at = 0; for (const c of relay.chunks) { joined.set(c, at); at += c.length; }"
    "   const count = relay.chunks.length; relay.chunks = [];"
    "   if (joined.length > 0) relay.controller.enqueue(joined);"
    "   return count; };"
    " relay.cutStream = () => {"
    "   relay.holding = false; relay.chunks = [];"
    "   relay.reader.cancel(); relay.controller.error(new TypeError('cut')); return true; };"
    " })()"))
