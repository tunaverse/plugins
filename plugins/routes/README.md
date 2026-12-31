# routes

The model of a route planner: points and the stretches between them, along mapped ways by [brouter](../brouter) or straight, with distance, climb, time, surface and warnings, undo, saved routes, GPX and place search. It has no screens yet; a program or an agent plans from Scheme.

```scheme
(routes:plan! '("Girona" "41.974, 2.9085" "Girona") 'gravel '((avoid main-roads)))
(routes:fetch!)   ; after a yes to the downloads the summary lists
(routes:wait)
(routes:summary)
(routes:save-as! "Els Angels")
(routes:export-gpx! "/tmp/els-angels.gpx")
```

Routes are kept in Tuna's data folder, and ways are worked out on this computer. [Photon](https://photon.komoot.io) sees what you search for, and only when you search; the [terrain tiles on AWS](https://registry.opendata.aws/terrain-tiles/), which give straight stretches and imported lines their heights, see which areas those cross; [brouter.de](https://brouter.de) sees which map areas you download. Both addresses of the services are options.
