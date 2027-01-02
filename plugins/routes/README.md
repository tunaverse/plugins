# routes

Plans a route to hike, run or ride. `M-x routes:plan` opens the planner: press the map or search for a place, and choose from its menu what to do with it, or press with Alt, or turn on "Add with one click" (`A`), to add the point at once (Shift for a straight line). A press on a point, on the map or in the list, opens the menu that names, moves or deletes it. Drag a point or the line to change the route, and drag the rows of the list into another order (by the grip with a finger; `M-<up>` and `M-<down>` by key). Distance, climb, time, surface and the profile follow as you go. `M-x routes:show` lists the saved routes. `?` shows every key. Clearing a route (`C-c C-k`) and deleting a saved one ask first; so does whatever would replace a planned route that is not saved: planning a new one, changing a saved one and importing a file.

Ways are worked out on this computer by [brouter](../brouter), which asks before it downloads anything; straight lines need no download. Routes are kept in Tuna's data folder, and go in and out as GPX; a file written here comes back with its points, names, notes and straight stretches, unless another program has changed its line. A program or an agent plans the same way from Scheme:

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
