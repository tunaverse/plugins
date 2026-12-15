import { action } from "datastar";
import { report } from "tuna";

// With noopener, window.open returns null whether or not it opened a
// tab, so the opener is cut afterwards instead.
action({
  name: "tunaOpen",
  apply(ctx, url) {
    const opened = window.open(url, "_blank");
    if (opened === null) return report(ctx, { type: "browse-url", url });
    opened.opener = null;
  },
});
