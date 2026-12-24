import { rocket } from "datastar";
import { upload } from "tuna";

// An idle page is probed as often as web writes to every page's stream, so
// a link that drops without a word is found within this and the patience.
const period = 15000;
// What is typed behind a trip this long is not being answered.
const patience = 5000;
// What is sent into a dead link must not wait out the period to be noticed.
const worry = 2000;
// The longest web's stream waits before it tries again.
const retryWait = 5000;
// The median of five is moved by three trips, never by one or two, so one
// slow trip does not show and a lasting change shows within three.
const kept = 5;
const recent = 5 * period;
const span = 5 * 60000;
// Every key waits for a trip, and past a tenth of a second no key answers
// at once. The lower limit keeps a link at the upper one from flickering.
const slowAbove = 100;
const fineBelow = 80;

const median = (values) => {
  const sorted = [...values].sort((a, b) => a - b);
  const half = sorted.length >> 1;
  return sorted.length % 2 ? sorted[half] : (sorted[half - 1] + sorted[half]) / 2;
};

const milliseconds = (ms) => (ms < 1 ? "<1" : String(Math.round(ms)));

const clock = (milliseconds) => {
  const s = Math.floor(milliseconds / 1000);
  const two = (n) => String(n).padStart(2, "0");
  return s < 3600
    ? `${Math.floor(s / 60)}:${two(s % 60)}`
    : `${Math.floor(s / 3600)}:${two(Math.floor(s / 60) % 60)}:${two(s % 60)}`;
};

rocket("tuna-connection", {
  mode: "light",
  // The server draws the children once; what their bindings show from then
  // on is the page's, and a morph must not put back what was drawn.
  ignoredByMorph: "children",
  setup({ $$, effect, cleanup, host }) {
    let trips = [];
    let answeredAt = -Infinity;
    // Not every browser times every page's requests, and where none is
    // timed an answer to what is typed is not seen.
    let timed = false;
    let probing = null;
    let misses = 0;
    let failedAt = 0;
    let next = 0;
    let watch = 0;
    let ticking = 0;
    let wasLost = false;
    let wasSlow = false;

    // Writing null to a signal removes it, so none here is -1 or 0.
    $$.trip = -1;
    $$.slow = false;
    $$.streamDown = false;
    $$.unanswered = false;
    $$.lostSince = 0;
    $$.now = 0;
    $$.title = "";
    $$.announced = "";
    $$.lost = () => $$.streamDown || $$.unanswered;
    $$.state = () => ($$.lost ? "lost" : $$.trip < 0 ? "unknown" : $$.slow ? "slow" : "ok");
    $$.value = () => ($$.trip < 0 ? "" : milliseconds($$.trip));
    $$.elapsed = () => ($$.lostSince ? clock($$.now - $$.lostSince) : "");

    effect(() => {
      const lost = $$.lost;
      const slow = $$.slow;
      if (lost !== wasLost) {
        const now = Date.now();
        clearInterval(ticking);
        if (lost) ticking = setInterval(() => ($$.now = Date.now()), 1000);
        $$.now = now;
        $$.lostSince = lost ? now : 0;
        $$.announced = lost ? "Connection to Tuna lost" : "Connected to Tuna again";
      } else if (!lost && slow !== wasSlow) {
        $$.announced = slow ? "Connection to Tuna is slow" : "Connection to Tuna is no longer slow";
      }
      wasLost = lost;
      wasSlow = slow;
    });

    const current = () => {
      const now = performance.now();
      const latest = trips.slice(-kept).filter((t) => now - t.at <= recent);
      return latest.length ? median(latest.map((t) => t.ms)) : null;
    };

    // A trip grows old with no signal changing, so this is called whenever
    // the page has reason to look.
    const measure = () => {
      const trip = current();
      if (trip !== null) $$.slow = trip > ($$.slow ? fineBelow : slowAbove);
      $$.trip = trip ?? -1;
    };

    const describe = () => {
      if ($$.lostSince) {
        return `This page has had no connection to Tuna for ${clock(Date.now() - $$.lostSince)}, and what you type now may be lost.`;
      }
      const trip = current();
      if (trip === null) return "The trip from this page to Tuna and back has not been measured yet.";
      const now = performance.now();
      // Old trips are dropped only as new ones come.
      const all = trips.filter((t) => now - t.at <= span).map((t) => t.ms);
      return `A trip from this page to Tuna and back takes ${milliseconds(trip)} ms; in the last 5 minutes it was usually ${milliseconds(median(all))} ms and at worst ${milliseconds(Math.max(...all))} ms.`;
    };
    const titled = () => ($$.title = describe());

    const schedule = () => {
      clearTimeout(next);
      if (!document.hidden) next = setTimeout(probe, $$.lost ? worry : period);
    };

    const drop = () => {
      const pending = probing;
      probing = null;
      pending?.abort();
    };

    const probe = () => {
      if (probing || document.hidden) return;
      const controller = new AbortController();
      const sent = Date.now();
      const limit = setTimeout(() => controller.abort(), patience);
      const settle = (answered) => {
        clearTimeout(limit);
        if (probing !== controller) return;
        probing = null;
        const waited = Date.now() - sent;
        if (answered) {
          misses = 0;
          answeredAt = performance.now();
          // Looked at while still lost, so a return is announced as that
          // alone, and not overtaken by a change to slow.
          measure();
          $$.unanswered = false;
          // A stream that opens with nothing new to show brings no event,
          // but each try that fails brings one: past the longest wait with
          // none, and Tuna answering, the last try has opened it.
          if (performance.now() - failedAt > retryWait + worry) $$.streamDown = false;
        } else if (waited < 2 * patience) {
          // A connection can be closed under one request as it is sent, so
          // one quick failure is asked again before it counts. A limit that
          // fired far too late was slept through and says nothing.
          misses += 1;
          $$.unanswered = waited >= patience || misses > 1;
        }
        measure();
        if (!answered && !$$.unanswered) probe();
        else schedule();
      };
      probing = controller;
      upload("connection", new Uint8Array(), { signal: controller.signal }).then(
        (answer) => settle(answer.status === 204),
        () => settle(false),
      );
    };

    // The browser's own timing of a request leaves out what it queued or
    // connected first, and Tuna answers both kinds on receipt, on a server
    // thread, so what is left is the trip alone.
    const observer = new PerformanceObserver((list) => {
      let answered = false;
      for (const entry of list.getEntries()) {
        const path = new URL(entry.name).pathname;
        if (path !== "/input" && path !== "/upload/connection") continue;
        // A proxy answers for a Tuna that is gone, and sooner than Tuna
        // would. Datastar aborts a post once its 204 is in, so Chromium
        // gives such a post status 0, and WebKit gives no status at all;
        // no trip is kept while lost.
        if (entry.responseStatus && entry.responseStatus !== 204) continue;
        if (!(entry.requestStart > 0 && entry.responseStart > 0)) continue;
        answered = true;
        timed = true;
        answeredAt = performance.now();
        if ($$.lost) continue;
        trips.push({ at: answeredAt, ms: entry.responseStart - entry.requestStart });
      }
      // A page fetches other things, which say nothing of the link and must
      // not put off the next probe.
      if (!answered) return;
      while (trips.length && performance.now() - trips[0].at > span) trips.shift();
      measure();
      // While lost the next probe is already set, and what is typed must
      // not put it off.
      if (!$$.lost) schedule();
    });
    observer.observe({ type: "resource" });

    const fetched = (event) => {
      const { type, el, argsRaw } = event.detail;
      if (type === "started" && !watch && timed) {
        const sent = performance.now();
        watch = setTimeout(() => {
          watch = 0;
          if (answeredAt < sent) probe();
        }, worry);
      }
      if (el !== document.body) return;
      // Only the screen's stream is retried, and only its events come to
      // the body, so these say whether it is open. A screen is morphed in;
      // what is appended may be the script that reloads a page Tuna no
      // longer knows, which is not a page connected again.
      if (type === "retrying") {
        failedAt = performance.now();
        $$.streamDown = true;
      } else if (type === "datastar-patch-elements" && !argsRaw.mode && $$.lost) {
        measure();
        $$.streamDown = false;
        $$.unanswered = false;
        misses = 0;
        // One sent before the loss may never be answered, and would tell of
        // a loss that is over.
        drop();
        probe();
      }
    };

    const visibility = () => {
      clearTimeout(next);
      clearTimeout(watch);
      watch = 0;
      if (document.hidden) {
        drop();
      } else {
        measure();
        probe();
      }
    };

    const restored = (event) => {
      if (event.persisted) probe();
    };

    const listening = [
      [document, "datastar-fetch", fetched],
      [document, "visibilitychange", visibility],
      [window, "pageshow", restored],
      // Neither says whether Tuna can be reached, which may be this very
      // computer, so each only asks.
      [window, "online", probe],
      [window, "offline", probe],
      [host, "pointerenter", titled],
    ];
    for (const [target, name, listener] of listening) target.addEventListener(name, listener);
    cleanup(() => {
      for (const [target, name, listener] of listening) target.removeEventListener(name, listener);
      observer.disconnect();
      clearTimeout(next);
      clearTimeout(watch);
      clearInterval(ticking);
      drop();
    });
    probe();
  },
});
