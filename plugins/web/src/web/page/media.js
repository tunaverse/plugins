import { rocket } from "datastar";

// Datastar's own media attribute is in Pro only. The first answer is told
// once Datastar has applied the host's attributes, or no listener the
// server drew on it would hear it.
rocket("tuna-media", {
  mode: "light",
  props: ({ string }) => ({ query: string }),
  onFirstRender({ host, props, cleanup }) {
    const list = matchMedia(props.query);
    const tell = () => host.dispatchEvent(new CustomEvent("tuna-media", { detail: { matches: list.matches } }));
    list.addEventListener("change", tell);
    cleanup(() => list.removeEventListener("change", tell));
    tell();
  },
});
