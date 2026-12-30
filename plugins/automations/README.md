# automations

Prompts to Pi and commands of `M-x` that run at set times while Tuna runs, saved and kept across restarts.

`(automations:add! "Mail summary" "weekdays 9:00" '(prompt "Summarize my unread mail" "~/"))` makes one. When is one of `weekdays 9:00`, `daily 9:00`, `mon,thu 14:30`, `every 30 minutes`, `every 2 hours`, or, to run once, `in 30 minutes`, `tomorrow 9:00` or `2027-01-12 9:00`, in the computer's time zone. A time the clocks skip runs just after; one they repeat runs once. A command is `'(command NAME ARGUMENT …)`. Settings follow the action: `'(missed skip)` runs none of the times that pass while Tuna is closed or the computer asleep, where the default runs once; `'(overlap run-both)` runs beside a run still going, where the default skips the time. `automations:edit!`, `automations:pause!`, `automations:resume!`, `automations:run-now!` and `automations:remove!` take the id that `add!` returns.

Each run of a prompt is a new Pi chat in its folder, named after the automation. It can only read, unless the action ends in `full`. `(automations prompt)` enters this action, and `automation-list`, which lists the automations, loads it; another plugin enters its own in `automations:actions`.

A run is written to `automations/runs.sqlite` in Tuna's data folder before it starts, so none runs twice, and one that Tuna stopped during is recorded as interrupted. The last 50 runs of each automation are kept.
