# brouter

Finds the way between two points along mapped roads and trails, with [BRouter](https://github.com/abrensch/brouter) running on this computer. It asks for nothing until `brouter:needs` is answered yes: BRouter from GitHub, a Java runtime from Adoptium where the `PATH` has none of 11 or newer, and the 5-degree map areas a way crosses, with those within 0.05 degrees of it, from [brouter.de](https://brouter.de), which volunteers run. After that, ways in those areas need no network. Unpacking needs `unzip`, and `tar` for the Java runtime.

```scheme
(brouter:needs '((-105.2797 . 40.015) (-105.293 . 40.03)))
(brouter:route '(-105.2797 . 40.015) '(-105.293 . 40.03) 'gravel '((avoid main-roads)))
(brouter:areas)
(brouter:update-areas!)
(brouter:remove-area! "W110_N40")
```

brouter.de sees which areas are downloaded. The places asked for stay here: the server listens on `127.0.0.1` only. Map data is © OpenStreetMap contributors (ODbL), with elevation from SRTM (CGIAR-CSI) and, north of 60°, Sonny's lidar models.

`brouter/profiles/` holds BRouter's own profiles, under their MIT licence in `LICENSE`, and `running.brf`, made from `hiking-mountain.brf`.
