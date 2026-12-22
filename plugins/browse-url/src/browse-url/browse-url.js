import { action } from "datastar";
import { report } from "tuna";
import { tell } from "native";

// With noopener, window.open returns null whether or not it opened a
// tab, so the opener is cut afterwards instead.
function open(url) {
  const opened = window.open(url, "_blank");
  if (opened === null) return report({ type: "browse-url", url });
  opened.opener = null;
}

action({ name: "tunaOpen", apply: (ctx, url) => open(url) });

action({
  name: "tunaOpenPublished",
  apply(ctx, { path, app }) {
    const url = new URL(path, location.origin).href;
    if (app) tell({ type: "open-url", url });
    else open(url);
  },
});
