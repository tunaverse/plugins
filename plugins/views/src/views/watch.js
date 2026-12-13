import { rocket } from 'datastar'

// An element laid out with no box of its own, as display: contents
// gives, shows where an element inside it shows.
function boxesOf(el) {
  if (getComputedStyle(el).display !== 'contents') return [el]
  return [...el.children].flatMap(boxesOf)
}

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
      const seen = new Set()
      const markOf = new Map()
      for (const mark of marks) for (const box of boxesOf(mark)) markOf.set(box, mark)
      const tell = () => host.dispatchEvent(new CustomEvent('tuna-seen', { detail: { watch: n, seen: [...seen] } }))
      if (markOf.size === 0) return tell()
      let left = markOf.size
      // An observer's first word of an element comes once the screen is
      // laid out, and says how much of the element shows.
      observer = new IntersectionObserver((entries) => {
        for (const entry of entries) {
          if (entry.intersectionRatio > 0) seen.add(markOf.get(entry.target).getAttribute('data-tuna-watch'))
          left--
        }
        if (left > 0) return
        observer.disconnect()
        tell()
      })
      for (const box of markOf.keys()) observer.observe(box)
    }
    // The props change before the rest of the screen is morphed.
    const arrived = () => queueMicrotask(look)
    observeProps(arrived)
    arrived()
    cleanup(() => observer?.disconnect())
  },
})
