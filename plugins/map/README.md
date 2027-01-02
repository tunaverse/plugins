# map

A map in any buffer: tracks, lines, points, a marker and layers of shapes, over OpenFreeMap's streets, Esri's World Imagery or a background of your own. Each service sees which area is looked at, as does the server of the heights once shading or contours are on. Paths and tracks are dashed from zoom 11; below zoom 13, where OpenFreeMap's tiles hold hardly any, they are read from the zoom-13 tiles, 4 or 16 requests for each tile of the map. `+`, `-` and `0` zoom in, zoom out and fit with point at the map; `v` changes the ground, `l` shows or hides a layer, `h` shading, `c` contours, and `.` finds the device.

`(map:make buffer)` makes a map and `(map:atom m)` is its content. A place is a `(longitude . latitude)`.

## Lines and points

| Procedure | |
|---|---|
| `(map:set-tracks! m tracks)` | Recorded tracks, each `(map:track stretches)`, a list of lists of places |
| `(map:set-stretches! m stretches)` | Lines, each `(map:stretch from to kind places)`: `from` and `to` are the keys of the points it joins, or `#f`; `kind` is a kind's name, `'waiting` (dashed), `'failed` (red), `'tail` (a thin dashed line that joins a mark to what it is off, and takes no press) or `#f`. `(map:dashed-stretch from to kind places)` draws the line dashed |
| `(map:set-kinds! m kinds)` | The hue of each kind, such as `'(("Gravel" . amber) ("Unknown" . none))` |
| `(map:bring-out! m kind)` | Dims the stretches of every other kind; `#f` none |
| `(map:set-line-details! m details)` | A list of `arrows` and `distances` |
| `(map:set-points! m points)` | Each `(longitude latitude text)`, `(longitude latitude text key)` or `(map:pin longitude latitude text key name look mark)`, a pin called `text`; `name` (or `#f`), `look` (`first`, `way`, `last`, `both` or `failed`) and `mark`, the place the pin is drawn at where that is not its own, may be left out |
| `(map:select-point! m key)` | `#f` none |
| `(map:set-marker! m place)` | `#f` none |

A map fits everything when first drawn, and again as its lines or points change until the user moves it, unless `(map:set-follows! m #f)`; `(map:refit! m)` fits everything and `(map:fit-places! m places)` some places. Selecting a point moves nothing; `(map:pan-to! m place)` brings a place into view, without zooming, where it is outside it.

`(map:camera m)` is the view a page last told, `(longitude latitude zoom)` as a vector or `#f`; `(map:set-camera! m longitude latitude zoom)` sets one, and `map:moved` runs when a page tells of its own.

A page's own component draws another order of the points, as a drag of a list makes, with `reorder` of `map/map.js`; it moves the marker with `mark` of `map/map.js`, and hears `map-pointer` with the index of the place under the pointer, counting the places of the tracks and then of the stretches; `shade` and `highlight` colour tracks alone.

A point without a key and without room for its label is a dot. An element of the page whose `data-map-point` is a point's key outlines it while the pointer is over it.

## Presses and drags

`(map:set-gestures! m gestures)` takes a list of `press` (a press on the ground or a line is told), `drag` (points with keys are moved, and a line gives a new point out of it, by mouse or finger), `scroll` (the wheel and one finger move the map, for a page that does not scroll) and `menu` (a right press, or a finger held still, is told).

| Hook | Arguments |
|---|---|
| `map:point-pressed` | map, key, posn |
| `map:ground-pressed` | map, place, modifiers (a list of `control`, `alt`, `shift`, `super`), posn, the name the background shows there or `#f` |
| `map:line-pressed` | map, from, to, place, modifiers, posn |
| `map:menu-asked` | map, what was pressed (`(point KEY)`, `(line FROM TO)` or `(ground)`), place, posn, the name the background shows there or `#f` |
| `map:point-dragged` | map, key, place |
| `map:line-dragged` | map, from, to, place |
| `map:located` | map, place, accuracy in metres; `#f` and `#f` when the place could not be had |
| `map:switched` | map, after a button or key changed its ground, terrain or layers |

A posn is a press's position, as `transient:call-at` takes to open a menu at the pointer.

A dragged point goes back to where the map has it unless the hook's plugin sets the points and lines again. One let go off the map, on what floats over it, or where it was taken hold of goes back, and so does what is in hand when the points change; the map then raises `map-points` on its element.

## Ground and terrain

`(map:set-ground! m ground)` is `'streets`, `'aerial`, `#f` for none, or the name of a background, which a line in `init.ss` adds:

```scheme
(tables:set! map:backgrounds 'topo
  (map:background "OpenTopoMap" "https://a.tile.opentopomap.org/{z}/{x}/{y}.png" "OpenTopoMap, CC-BY-SA"))
```

`(map:set-terrain! m shown)` takes a list of `shading` (over streets only), `contours` and `peaks`; `(map:terrain m)` returns it. The heights are read from `map:terrain-address`. `map:units` (`metric` or `imperial`) sets the scale, the distance marks, the contours and the heights.

`(map:set-layers! m layers)`, with `map:layer` and `map:paint`, adds layers of shapes and buttons for them and the ground; `map:show-layers!` and `map:shown-layers` say which are on.

## Buttons and space

`(map:set-buttons! m buttons)` draws a list of `ground`, `shading`, `contours`, `zoom`, `fit` and `locate` over the map. `(map:locate! m)`, from a command, asks the page where its device is and shows it; `(map:ask-location! m)` asks and leaves the map where it is. A browser says only to a page served over HTTPS or from localhost.

To fill its place, draw the map's node inside an element of class `map-place`. An element of class `map-controls` beside it holds the plugin's own buttons at the top left.

## Colours

A theme sets `--map-track-color`, `--map-casing-color`, `--map-failed-color`, `--map-kind-HUE-color`, `--map-contour-color`, `--map-path`, `--map-here-color` and a layer's `--map-layer-NAME-HUE-color`.

## Vendored code

The page draws with MapLibre GL JS, BSD-3-Clause (`src/map/vendor/LICENSE.txt`). Its `dist/maplibre-gl.mjs`, `maplibre-gl-worker.mjs`, `maplibre-gl.css` and licence are copied unmodified from the npm package `maplibre-gl` 6.23.1, built from `github.com/maplibre/maplibre-gl-js`, tag `v6.23.1`, commit `4598385389ccba024dff049ff39e7925ae555e29`.

Contour lines and the shading's tiles come from maplibre-contour, BSD-3-Clause (`src/map/vendor/maplibre-contour-LICENSE.txt`). `maplibre-contour.mjs` is the `dist/index.mjs` of the npm package `maplibre-contour` 0.2.0, copied unmodified, built from `github.com/onthegomap/maplibre-contour`, commit `5aa0468700be5e0a4a745fcdbdec338e1cdbc131`; the repository has no tag for that version.
