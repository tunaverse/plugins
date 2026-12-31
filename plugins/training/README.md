# training

What recorded workouts say about training over time. `M-x training:show` opens a page with fitness, fatigue, form and load over months or years, the weeks and their workouts, the thresholds and what loads are made from. `?` there lists the keys; `t` sets a threshold from a date in a form, `e` says how hard the workout at point felt and `RET` opens a week or a workout.

A load is worked out from power, else heart rate, else pace, else the effort given; 100 is an hour at threshold. Where no threshold is set, one is estimated from the workouts of the year before. `training/model:workouts`, `days`, `weeks`, `thresholds` and `set-threshold!` give the same figures to a script or an agent.

The page adds `page.css`, whose classes start with `training-`; `--training-fitness-color`, `--training-fatigue-color` and `--training-form-color` colour the lines.
