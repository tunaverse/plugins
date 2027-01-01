// A pointer's place is the window's, and a fixed element here is placed in
// layout's screen, which need not start at the window's corner.
customElements.define("layout-float-window-place", class extends HTMLElement {
  static observedAttributes = ["style"];

  connectedCallback() {
    this.#measure();
  }

  attributeChangedCallback() {
    this.#measure();
  }

  #measure() {
    const screen = this.closest(".layout-page-screen")?.getBoundingClientRect();
    if (!screen) return;
    document.documentElement.style.setProperty("--layout-float-screen-left", `${screen.left}px`);
    document.documentElement.style.setProperty("--layout-float-screen-top", `${screen.top}px`);
  }
});
