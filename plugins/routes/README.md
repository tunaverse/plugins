# routes

Plans a route to hike, run or ride. `M-x routes:plan` opens the planner: press the map or search to add points (Shift for a straight line), drag a point or the line to change it, and read distance, climb, time, surface and the profile as you go. `M-x routes:show` lists the saved routes. `?` shows every key. Clearing a route (`C-c C-k`) and deleting a saved one ask first; so does whatever would replace a planned route that is not saved: planning a new one, changing a saved one and importing a file.

Ways are worked out on this computer by [brouter](../brouter), which asks before it downloads anything; straight lines need no download. Routes are kept in Tuna's data folder, and go in and out as GPX. A program or an agent plans the same way from Scheme:

```scheme
(routes/model:plan! '("Girona" "41.974, 2.9085" "Girona") 'gravel '((avoid main-roads)))
(routes/model:fetch!)   ; after a yes to the downloads the summary lists
(routes/model:wait)
(routes/model:summary)
(routes/model:save-as! "Els Angels")
(routes/model:export-gpx! "/tmp/els-angels.gpx")
```

What outside services see: [Photon](https://photon.komoot.io) what you search for, and only when you search; [OpenFreeMap](https://openfreemap.org), and Esri for aerial imagery, the area you look at; the [terrain tiles on AWS](https://registry.opendata.aws/terrain-tiles/), which shade the map and give straight stretches and imported lines their heights, the areas looked at or crossed; [brouter.de](https://brouter.de) which map areas you download.

Units follow `activities/text:units`, `metric` or `imperial`. Other options: `routes/model:speeds`, `routes/model:gpx-as`, `routes/search:address`, `routes/terrain:address`, `brouter:tiles-address` and `brouter:server-address`.
