import { action } from 'datastar'
import { report } from 'tuna'

// Whether the subagents' rows show is the stylesheet's to say, by the
// room their view has, so a command that turns it over asks here.
action({
  name: 'tunaSubagentsShown',
  apply(ctx, { q, view }) {
    const rows = document.querySelector(`#view-${view} .chat-subagents > .node + .node > *`)
    return report({ type: 'chat-subagents', q, shown: rows !== null && rows.checkVisibility() })
  },
})
