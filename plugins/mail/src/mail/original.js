// The page alone knows how wide a design is. What a sender hides can
// depend on the room there is, and text hidden is not in the buffer, so
// Tuna is told of a width at which it may be another. Two pages can show
// one buffer at two widths: each asks once for its own, so they do not
// go on asking against each other.
customElements.define('tuna-mail-width', class extends HTMLElement {
  static observedAttributes = ['data-name', 'data-narrowest', 'data-widest']
  #sizes = new ResizeObserver(() => this.#measure())
  #design = null
  #asked = 0
  #waiting = false

  connectedCallback() {
    this.#sizes.observe(this)
    this.#measureLater()
  }

  disconnectedCallback() {
    this.#sizes.disconnect()
    this.#design = null
  }

  // A screen changes the attributes one by one.
  attributeChangedCallback() {
    this.#measureLater()
  }

  #measureLater() {
    if (this.#waiting) return
    this.#waiting = true
    requestAnimationFrame(() => {
      this.#waiting = false
      if (this.isConnected) this.#measure()
    })
  }

  #measure() {
    const design = this.parentElement.querySelector('mailhtml')
    if (design !== this.#design) {
      if (this.#design !== null) this.#sizes.unobserve(this.#design)
      if (design !== null) this.#sizes.observe(design)
      this.#design = design
    }
    const { width } = this.getBoundingClientRect()
    if (width === 0 || design === null) return
    // A box can be placed any distance to the side.
    const wide = `${Math.min(design.scrollWidth, 10000)}px`
    const { style } = this.parentElement
    if (style.getPropertyValue('--mail-original-inline-size') !== wide) style.setProperty('--mail-original-inline-size', wide)
    const { name, narrowest, widest } = this.dataset
    if (width === this.#asked || (width >= Number(narrowest) && (widest === undefined || width <= Number(widest)))) return
    // The element's listener, drawn with it, cancels what it posts. In a
    // page that has only just opened there is none yet.
    if (this.dispatchEvent(new CustomEvent('tuna-mail-width', { cancelable: true, detail: { name, width } }))) this.#measureLater()
    else this.#asked = width
  }
})
