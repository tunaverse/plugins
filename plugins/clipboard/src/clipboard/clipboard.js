import { action } from "datastar";
import { event, report } from "tuna";

action({
  name: "tunaCopy",
  apply(ctx, text) {
    const clipboard = navigator.clipboard;
    if (clipboard === undefined) return report(ctx, { type: "clipboard", outcome: "unavailable" });
    return clipboard.writeText(text).catch((error) => {
      const name = error?.name;
      return report(ctx, {
        type: "clipboard",
        outcome: "refused",
        reason: typeof name === "string" && /^[A-Za-z]{1,64}$/.test(name) ? name : "Error",
      });
    });
  },
});

action({
  name: "tunaPaste",
  apply(ctx, e) {
    const text = e.clipboardData?.getData("text/plain") ?? "";
    if (text !== "") return event(ctx, { type: "paste", text });
  },
});
