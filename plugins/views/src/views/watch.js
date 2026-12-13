import { rocket } from 'datastar'

// For each new N, one event that lists which of the elements the server
// marked inside the element IN show at all, every box that clips them
// counted. It says so once, complete, so the server knows the answer has
// come whatever shows.
rocket('tuna-watch', {
  mode: 'light',
  props: ({ number, string }) => ({ n: number, in: string }),
  setup({ host, props, observeProps, cleanup }) {
    let observer = null
    let done = 0
    function look() {
      if (props.n === done) return
      done = props.n
      observer?.disconnect()
      const n = props.n
      const marks = document.getElementById(props.in)?.querySelectorAll('[data-tuna-watch]') ?? []
      const seen = []
      const tell = () => host.dispatchEvent(new CustomEvent('tuna-seen', { detail: { watch: n, seen } }))
      if (marks.length === 0) return tell()
      let left = marks.length
      // An observer's first word of an element comes once the screen is
      // laid out, and says how much of the element shows.
      observer = new IntersectionObserver((entries) => {
        for (const entry of entries) {
          if (entry.intersectionRatio > 0) seen.push(entry.target.getAttribute('data-tuna-watch'))
          left--
        }
        if (left > 0) return
        observer.disconnect()
        tell()
      })
      for (const mark of marks) observer.observe(mark)
    }
    // The props change before the rest of the screen is morphed.
    const arrived = () => queueMicrotask(look)
    observeProps(arrived)
    arrived()
    cleanup(() => observer?.disconnect())
  },
})
