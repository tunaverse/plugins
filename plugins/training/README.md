# training

What recorded workouts say about training over time. `M-x training:show` lists fitness, fatigue and form, the thresholds, the last weeks and the latest workouts, each with its load and what made it. `t` sets a threshold from a date, `T` removes one, `e` says how hard the workout at point felt and `RET` shows it.

A load is worked out from power, else heart rate, else pace, else the effort given; 100 is an hour at threshold. Where no threshold is set, one is estimated from the workouts of the year before. `training/model:workouts`, `days`, `weeks`, `thresholds` and `set-threshold!` give the same figures to a script or an agent.
