# map

A map in any buffer: tracks, points, a marker and layers of shapes, over OpenFreeMap's streets or Esri's World Imagery, which see which area is looked at. `+`, `-` and `0` zoom in, zoom out and fit with point at the map.

A point without room for its label is a dot. A plugin gives a point a key to have `map:point-pressed` say when it is pressed, to select it with `map:select-point!`, and to have an element of the page whose `data-map-point` is the key outline it while the pointer is over it. A map given layers with `map:set-layers!`, an empty list included, has buttons for them and for its ground, and `map:switched` says when they are pressed. With point at such a map `v` switches between streets and aerial photos and `l` shows or hides a layer. A theme colours a layer's paint with `--map-layer-NAME-HUE-color`, such as `--map-layer-flood-blue-color`.

The page draws it with MapLibre GL JS, BSD-3-Clause (`src/map/vendor/LICENSE.txt`). Its `dist/maplibre-gl.mjs`, `maplibre-gl-worker.mjs`, `maplibre-gl.css` and licence are copied unmodified from the npm package `maplibre-gl` 6.23.1, built from `github.com/maplibre/maplibre-gl-js`, tag `v6.23.1`, commit `4598385389ccba024dff049ff39e7925ae555e29`.
