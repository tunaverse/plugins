import { action, rocket } from "datastar";
import { spotUnder } from "views-spot";
import { event as send, report } from "tuna";

const streets = "https://tiles.openfreemap.org/styles/positron";
const imagery = {
  tiles: ["https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/{z}/{y}/{x}"],
  attribution: "Esri, Vantor, Earthstar Geographics, GIS User Community",
};
const grounds = [["streets", "Streets"], ["aerial", "Aerial"]];
// A press that moves further is the map's own drag, not a click.
const clickDistance = 3;
const pointerReach = 24;
const scaleNeeds = 420;
// How near a finger or a mouse must be to take hold of a line, and how far
// it must move for the press to be a drag. A finger covers what it aims at
// and wobbles.
const reach = { mouse: 8, pen: 12, touch: 18 };
const dragAfter = { mouse: 3, pen: 6, touch: 8 };
// Contour steps in the units of the heights, by zoom level.
const contourSteps = {
  metric: { 11: [200, 1000], 12: [100, 500], 13: [50, 250], 14: [20, 100] },
  imperial: { 11: [500, 2500], 12: [200, 1000], 13: [100, 500], 14: [40, 200] },
};
const feetPerMetre = 3.28084;
const unitLength = { metric: 1000, imperial: 1609.344 };

// Every module of web:scripts loads with every page, and MapLibre is over
// a megabyte, so it loads when the first map is drawn.
let library = null;

function loadMapLibre() {
  library ??= import("./vendor/maplibre-gl.mjs").then((loaded) => {
    // MapLibre finds its own worker only on http and https, and an app's
    // page has a scheme of its own.
    loaded.setWorkerUrl(new URL("./vendor/maplibre-gl-worker.mjs", import.meta.url).href);
    return loaded;
  });
  return library;
}

let contourLibrary = null;
const terrains = new Map();

// maplibre-contour registers its tiles' protocols with MapLibre as a whole,
// so there is one source of heights for each address on a page.
function loadTerrain(lib, address) {
  contourLibrary ??= import("./vendor/maplibre-contour.mjs");
  return contourLibrary.then(({ default: contour }) => {
    let terrain = terrains.get(address);
    if (!terrain) {
      // Its worker is made of a blob, which resolves no address of its own.
      const url = address.startsWith("/") ? location.origin + address : address;
      terrain = new contour.DemSource({ url, id: `map-dem-${terrains.size}`, encoding: "terrarium", maxzoom: 13, worker: true });
      terrain.setupMaplibre(lib);
      terrains.set(address, terrain);
    }
    return terrain;
  });
}

const loadStreets = () =>
  fetch(streets).then((answer) => {
    if (!answer.ok) throw new Error(`${answer.status}`);
    return answer.json();
  });

// Given with each camera move the component makes, since MapLibre leaves a
// hand's event off a zoom of one wheel notch.
const notByHand = { byComponent: true };

// What a page asked of a map holds until it asks otherwise, though the
// map's element is drawn later, or again.
const asked = new Map();
const followers = new Map();

function ask(id, change) {
  const now = { ...asked.get(id), ...change };
  if (Object.values(now).some((v) => v != null)) asked.set(id, now);
  else asked.delete(id);
  followers.get(id)?.(Object.keys(change));
}

const numberOf = (host) => Number(host.id.split("-").at(-1));

document.addEventListener("map-point-press", (e) => send({ type: "map-point", map: numberOf(e.target), ...e.detail }));
for (const name of ["map-switch", "map-press", "map-drag", "map-menu"]) {
  document.addEventListener(name, (e) => send({ type: name, map: numberOf(e.target), ...e.detail }));
}

// A browser gives its place only to a page served over HTTPS or from
// localhost.
action({
  name: "mapLocate",
  apply: (ctx, number) => {
    const tell = (what) => send({ type: "map-located", map: number, ...what });
    if (!window.isSecureContext || !navigator.geolocation) return tell({ error: "insecure" });
    navigator.geolocation.getCurrentPosition(
      ({ coords }) => tell({ place: [coords.longitude, coords.latitude], accuracy: coords.accuracy }),
      (error) => tell({ error: ["", "denied", "unavailable", "timeout"][error.code] ?? "unavailable" }),
      { enableHighAccuracy: true, timeout: 15000 },
    );
  },
});

const spotAt = (event) => spotUnder(event.target, event.clientX, event.clientY)?.spot;

const held = (event) =>
  [["control", event.ctrlKey], ["alt", event.altKey], ["shift", event.shiftKey], ["super", event.metaKey]]
    .filter(([, on]) => on)
    .map(([name]) => name);

// SURE is false for a place that is only the last one known.
export function mark(id, place, sure = true) {
  ask(id, { place, unsure: place && !sure ? true : null });
}

// SHARES has a number from 0 to 1, or null, for each point of the tracks,
// which colours the line that goes on from it.
export function shade(id, shares) {
  ask(id, { shares });
}

export function highlight(id, from, to) {
  ask(id, { stretch: from == null ? null : [from, to] });
}

const tone = (hue, light, dark) => {
  const from = (lch) => `oklch(from var(--tuna-${hue}-9) ${lch.join(" ")})`;
  return `light-dark(${from(light)}, ${from(dark)})`;
};

const land = tone("gray", [0.972, 0.004, 100], [0.225, 0.005, 260]);

const tokens = {
  // Quieter than the scales' own steps, which are strong enough to carry
  // text on and here fill the map, so that a track stands out on it.
  land: ["--map-land", land],
  water: ["--map-water", tone("blue", [0.87, 0.03, 235], [0.29, 0.035, 245])],
  green: ["--map-green", tone("green", [0.935, 0.03, 140], [0.265, 0.018, 150])],
  wood: ["--map-wood", tone("green", [0.92, 0.035, 140], [0.275, 0.022, 150])],
  built: ["--map-built", tone("gray", [0.94, 0.004, 80], [0.26, 0.005, 260])],
  road: ["--map-road", tone("gray", [1, 0, 0], [0.305, 0.006, 260])],
  edge: ["--map-edge", tone("gray", [0.87, 0.005, 260], [0.36, 0.008, 260])],
  path: ["--map-path", tone("stone", [0.52, 0.075, 50], [0.68, 0.06, 65])],
  text: ["--map-text", "var(--tuna-text)"],
  quiet: ["--map-quiet", "var(--tuna-text-muted)"],
  // Light on a dark halo in both themes, since imagery is neither.
  aerialText: ["--map-aerial-text", "oklch(from var(--tuna-gray-9) 0.99 0 0)"],
  aerialHalo: ["--map-aerial-halo", "oklch(from var(--tuna-gray-9) 0.2 0 0 / 0.75)"],
  halo: ["--map-halo", `var(--map-land, ${land})`],
  track: ["--map-track-color", "var(--tuna-accent)"],
  casing: ["--map-casing-color", "var(--tuna-surface)"],
  failed: ["--map-failed-color", tone("red", [0.55, 0.22, "h"], [0.68, 0.2, "h"])],
  contour: ["--map-contour-color", tone("stone", [0.6, 0.05, 55], [0.55, 0.04, 60])],
  shadow: ["--map-shadow-color", "light-dark(oklch(from var(--tuna-gray-9) 0.35 0.02 260 / 0.55), oklch(from var(--tuna-gray-9) 0.08 0 0 / 0.75))"],
  sun: ["--map-sun-color", "light-dark(oklch(from var(--tuna-gray-9) 1 0 0 / 0.6), oklch(from var(--tuna-gray-9) 0.6 0.01 80 / 0.3))"],
};

// The lightness and chroma of each hue of a line, light and dark, so that
// its kinds are told apart over the ground; a hue not here is the scale's.
const hues = {
  green: [[0.62, 0.16], [0.72, 0.16]],
  lime: [[0.76, 0.17], [0.84, 0.17]],
  yellow: [[0.8, 0.15], [0.87, 0.14]],
  amber: [[0.77, 0.16], [0.82, 0.15]],
  orange: [[0.66, 0.19], [0.73, 0.17]],
  red: [[0.56, 0.21], [0.65, 0.2]],
  purple: [[0.42, 0.19], [0.62, 0.2]],
  brown: [[0.52, 0.09], [0.63, 0.09]],
  cyan: [[0.66, 0.12], [0.78, 0.12]],
  teal: [[0.6, 0.11], [0.74, 0.12]],
  blue: [[0.58, 0.18], [0.7, 0.15]],
};

function hueColour(hue) {
  let fallback = `var(--tuna-${hue}-9)`;
  if (hues[hue]) fallback = tone(hue, [...hues[hue][0], "h"], [...hues[hue][1], "h"]);
  if (hue === "gray") fallback = tone("gray", [0.42, 0.01, 260], [0.72, 0.01, 260]);
  if (hue === "none") fallback = tone("gray", [0.72, 0, 0], [0.5, 0, 0]);
  return `var(--map-kind-${hue}-color, ${fallback})`;
}

// A track coloured by shares goes from the first of these to the last, in
// steps few enough that a long one is some hundred lines, not thousands.
const ramp = ["blue", "teal", "green", "amber", "red"].map((hue, i) => `var(--map-ramp-${i + 1}, var(--tuna-${hue}-9))`);
const shades = 12;

function shadeOf(step) {
  const at = (step / (shades - 1)) * (ramp.length - 1);
  const low = Math.min(ramp.length - 2, Math.floor(at));
  return `color-mix(in oklch, ${ramp[low + 1]} ${Math.round((at - low) * 100)}%, ${ramp[low]})`;
}

// A layer's colour is categorical, so a theme sets it apart by layer.
const layerColour = (layer, hue) => `var(--map-layer-${layer}-${hue}-color, var(--tuna-${hue}-9))`;

// MapLibre reads neither oklch() nor light-dark(), which the tokens
// compute to, so a probe resolves each and a pixel gives it in sRGB.
function colourReader(host) {
  const probe = document.createElement("span");
  probe.hidden = true;
  host.append(probe);
  const pixel = document.createElement("canvas").getContext("2d", { willReadFrequently: true });
  pixel.canvas.width = 1;
  pixel.canvas.height = 1;
  const resolved = (colour) => {
    probe.style.color = colour;
    pixel.clearRect(0, 0, 1, 1);
    pixel.fillStyle = getComputedStyle(probe).color;
    pixel.fillRect(0, 0, 1, 1);
    const [r, g, b, a] = pixel.getImageData(0, 0, 1, 1).data;
    return `rgba(${r}, ${g}, ${b}, ${(a / 255).toFixed(3)})`;
  };
  return () => ({
    ...Object.fromEntries(Object.entries(tokens).map(([name, [token, fallback]]) => [name, resolved(`var(${token}, ${fallback})`)])),
    shades: Array.from({ length: shades }, (_, step) => resolved(shadeOf(step))),
    layer: (name, hue) => resolved(layerColour(name, hue)),
    hue: (hue) => resolved(hueColour(hue)),
  });
}

function colourOf(layer, c) {
  const id = layer.id;
  if (id === "road_area_pier" || id === "road_pier" || /dashline/.test(id) || /residential/.test(id)) return c.land;
  if (layer.type === "symbol") return /water|path|minor|other/.test(id) ? c.quiet : c.text;
  if (/^water/.test(id)) return c.water;
  if (id === "park") return c.green;
  if (/wood/.test(id)) return c.wood;
  if (/ice|glacier/.test(id)) return c.halo;
  if (/building|aeroway-area/.test(id)) return c.built;
  if (/path/.test(id)) return c.path;
  if (/casing|railway(?!.*dash)|boundary/.test(id)) return c.edge;
  return c.road;
}

// A road shield is a picture in one theme's colours, which recolouring
// does not reach.
function recoloured(layers, c) {
  return layers
    .filter((layer) => layer.type !== "background" && !/shield|highway_path/.test(layer.id))
    .map((layer) => {
      const paint = { ...layer.paint };
      const colour = colourOf(layer, c);
      if (layer.type === "fill") {
        paint["fill-color"] = colour;
        delete paint["fill-pattern"];
        if (paint["fill-outline-color"]) paint["fill-outline-color"] = c.edge;
      } else if (layer.type === "line") {
        paint["line-color"] = colour;
      } else if (layer.type === "symbol") {
        paint["text-color"] = colour;
        paint["text-halo-color"] = c.halo;
        paint["text-halo-width"] = 1.25;
      }
      return { ...layer, paint };
    });
}

const feature = (type, coordinates, properties = {}) => ({ type: "Feature", properties, geometry: { type, coordinates } });
const collection = (features) => ({ type: "FeatureCollection", features });
const width = (k) => ["interpolate", ["linear"], ["zoom"], 9, 2 * k, 13, 3 * k, 17, 5.5 * k];
const round = { "line-cap": "round", "line-join": "round" };

const empty = { runs: [], joins: collection([]), ends: collection([]), corners: [] };

// A break where next to no ground was covered, as a pause is, has no
// dashes to show it, so it has a small circle.
const shortJoin = 15;

function metresBetween([west, south], [east, north]) {
  const metres = 111195;
  return metres * Math.hypot((east - west) * Math.cos((south * Math.PI) / 180), north - south);
}

function dataOf(tracks) {
  const joins = [];
  const ends = [];
  const corners = [];
  const runs = [];
  for (const track of tracks) {
    const stretches = track.geometry.coordinates.filter((stretch) => stretch.length > 0);
    runs.push(...stretches);
    if (stretches.length === 0) continue;
    for (let i = 1; i < stretches.length; i++) {
      joins.push(feature("LineString", [stretches[i - 1].at(-1), stretches[i][0]]));
      if (metresBetween(stretches[i - 1].at(-1), stretches[i][0]) < shortJoin) ends.push(feature("Point", stretches[i][0], { end: 2 }));
    }
    corners.push(stretches[0][0], stretches.at(-1).at(-1));
    ends.push(feature("Point", stretches.at(-1).at(-1), { end: 1 }), feature("Point", stretches[0][0], { end: 0 }));
  }
  return { runs, joins: collection(joins), ends: collection(ends), corners };
}

// A line has one colour, so each stretch of one shade is a line of its own.
function linesOf(runs, from, to, shares, colours) {
  const lines = [];
  let first = 0;
  for (const run of runs) {
    let line = [];
    let colour = null;
    const end = () => {
      if (line.length > 1) lines.push(feature("LineString", line, colour ? { colour } : {}));
    };
    run.forEach((place, i) => {
      const at = first + i;
      if (at < from || at > to) return;
      const share = shares?.[at];
      const next = share == null ? null : colours.shades[Math.round(Math.min(1, Math.max(0, share)) * (shades - 1))];
      line.push(place);
      if (next !== colour) {
        end();
        line = [place];
        colour = next;
      }
    });
    end();
    first += run.length;
  }
  return collection(lines);
}

// What VALUE says of the paint a feature's property is among the values of,
// else of the paint that takes the rest.
function byProperty(layer, value, none) {
  const rest = layer.paints.find((paint) => paint.values === null);
  const cases = layer.paints.filter((paint) => paint.values !== null).flatMap((paint) => [paint.values, value(paint)]);
  const other = rest ? value(rest) : none;
  return cases.length ? ["match", ["get", layer.property], ...cases, other] : other;
}

// Stretches that go on from one another's end are one line, for the casing
// under them and the arrows along it.
function joined(features) {
  const lines = [];
  for (const { geometry } of features) {
    const last = lines.at(-1);
    const [first, ...rest] = geometry.coordinates;
    if (last && last.at(-1)[0] === first[0] && last.at(-1)[1] === first[1]) last.push(...rest);
    else lines.push([...geometry.coordinates]);
  }
  return lines;
}

const pathLayer = (colour) => ({
  id: "map-paths",
  type: "line",
  source: "openmaptiles",
  "source-layer": "transportation",
  filter: ["all", ["==", ["geometry-type"], "LineString"], ["match", ["get", "class"], ["path", "track"], true, false]],
  paint: {
    "line-color": colour,
    "line-width": ["interpolate", ["linear"], ["zoom"], 11, 0.7, 14, 1.4, 18, 3],
    "line-dasharray": [3, 1.2],
  },
});

function contourLayers(c, colour, halo) {
  return [
    {
      id: "map-contours",
      type: "line",
      source: "map-contours",
      "source-layer": "contours",
      paint: { "line-color": colour, "line-opacity": ["match", ["get", "level"], 1, 0.6, 0.3], "line-width": ["match", ["get", "level"], 1, 0.9, 0.6] },
    },
    {
      id: "map-contour-heights",
      type: "symbol",
      source: "map-contours",
      "source-layer": "contours",
      minzoom: 12,
      filter: [">", ["get", "level"], 0],
      layout: { "symbol-placement": "line", "symbol-spacing": 420, "text-size": 9.5, "text-field": ["number-format", ["get", "ele"], {}], "text-font": ["Noto Sans Regular"] },
      paint: { "text-color": colour, "text-halo-color": halo, "text-halo-width": 1 },
    },
  ];
}

const peakLayer = (colour, halo, units) => ({
  id: "map-peaks",
  type: "symbol",
  source: "openmaptiles",
  "source-layer": "mountain_peak",
  minzoom: 10.5,
  layout: {
    "text-field": ["concat", "▲\n", ["get", "name"], "\n", ["to-string", ["get", units === "imperial" ? "ele_ft" : "ele"]]],
    "text-font": ["Noto Sans Regular"],
    "text-size": 10,
    "text-line-height": 1.1,
    "symbol-sort-key": ["get", "rank"],
  },
  paint: { "text-color": colour, "text-halo-color": halo, "text-halo-width": 1.25 },
});

const lineLayers = (c) => [
  { id: "map-line-casing", type: "line", source: "map-whole", layout: round, paint: { "line-color": c.casing, "line-width": width(1.9) } },
  {
    id: "map-line",
    type: "line",
    source: "map-stretches",
    filter: ["==", ["get", "state"], "done"],
    layout: { "line-join": "round", "line-cap": "butt" },
    paint: { "line-color": ["coalesce", ["get", "colour"], c.track], "line-width": width(1.15), "line-opacity": ["case", ["get", "dimmed"], 0.22, 1] },
  },
  { id: "map-waiting", type: "line", source: "map-stretches", filter: ["==", ["get", "state"], "waiting"], paint: { "line-color": c.track, "line-width": width(0.9), "line-dasharray": [1.5, 1.2] } },
  { id: "map-failed-casing", type: "line", source: "map-stretches", filter: ["==", ["get", "state"], "failed"], paint: { "line-color": c.casing, "line-width": width(1.7) } },
  { id: "map-failed", type: "line", source: "map-stretches", filter: ["==", ["get", "state"], "failed"], paint: { "line-color": c.failed, "line-width": width(0.9) } },
];

const arrowLayer = {
  id: "map-arrows",
  type: "symbol",
  source: "map-arrowed",
  layout: {
    "symbol-placement": "line",
    "symbol-spacing": 110,
    "icon-image": "map-arrow",
    "icon-rotation-alignment": "map",
    "icon-allow-overlap": true,
    "icon-ignore-placement": true,
  },
};

// An arrow along the line it lies on, of a picture rather than a letter, so
// that it needs no fonts from the background.
function arrowImage(c) {
  const canvas = new OffscreenCanvas(20, 20);
  const pen = canvas.getContext("2d", { willReadFrequently: true });
  pen.beginPath();
  pen.moveTo(6, 4);
  pen.lineTo(16, 10);
  pen.lineTo(6, 16);
  pen.closePath();
  pen.strokeStyle = c.casing;
  pen.lineWidth = 4;
  pen.lineJoin = "round";
  pen.stroke();
  pen.fillStyle = c.text;
  pen.fill();
  return pen.getImageData(0, 0, 20, 20);
}

const shapeOf = (layer, c) => ({
  id: `map-layer-${layer.name}`,
  type: "fill",
  source: `map-layer-${layer.name}`,
  paint: {
    "fill-color": byProperty(layer, (paint) => c.layer(layer.name, paint.hue), "rgba(0, 0, 0, 0)"),
    "fill-opacity": byProperty(layer, (paint) => paint.opacity, 0),
  },
});

// GROUND is "", "streets", "aerial" or one of the backgrounds; DRAWN holds
// the stretches, TERRAIN the source of heights once it is wanted and here.
function styleOf({ background, data, c, asked: { shares, stretch } = {}, ground = "", backgrounds = [], layers = [], stretches = [], preview = [], terrain = null, shown = [], units = "metric", arrows = false }) {
  const colour = ["coalesce", ["get", "colour"], c.track];
  const clear = stretch ? 0.5 : 1;
  const source = (geojson) => ({ type: "geojson", data: geojson });
  const aerial = ground === "aerial";
  const tiled = backgrounds.find((other) => other.name === ground);
  const streetsShown = background && !aerial && !tiled;
  const picture = aerial || Boolean(tiled);
  // A background of tiles has its own names and paths.
  const under = background && !tiled ? recoloured(background.layers, c) : [];
  const names = under.filter((layer) => layer.type === "symbol");
  const fills = under.filter((layer) => layer.type !== "symbol");
  const firstRoad = fills.findIndex((layer) => layer["source-layer"] === "transportation");
  const split = firstRoad < 0 ? fills.length : firstRoad;
  const openmaptiles = !tiled && background?.sources.openmaptiles;
  const shading = terrain && shown.includes("shading") && !picture;
  const contours = terrain && shown.includes("contours") && background?.glyphs;
  const contourColour = picture ? c.aerialText : c.contour;
  const halo = picture ? c.aerialHalo : c.land;
  const whole = joined(stretches.filter((stretched) => stretched.properties.state === "done"));
  return {
    version: 8,
    ...(background?.glyphs ? { glyphs: background.glyphs } : {}),
    ...(background?.sprite ? { sprite: background.sprite } : {}),
    sources: {
      ...background?.sources,
      ...(aerial ? { "map-imagery": { type: "raster", tileSize: 256, maxzoom: 19, ...imagery } } : {}),
      ...(tiled ? { "map-imagery": { type: "raster", tileSize: 256, maxzoom: 19, tiles: [tiled.address], attribution: tiled.credit } } : {}),
      // MapLibre's worker resolves no relative address.
      ...Object.fromEntries(layers.map((layer) => [`map-layer-${layer.name}`, { ...source(new URL(layer.address, location.href).href), attribution: layer.credit }])),
      ...(shading ? { "map-heights": { type: "raster-dem", encoding: "terrarium", tileSize: 256, maxzoom: 13, tiles: [terrain.sharedDemProtocolUrl], attribution: '<a href="https://github.com/tilezen/joerd/blob/master/docs/attribution.md" target="_blank">Terrain Tiles</a>' } } : {}),
      ...(contours
        ? {
            "map-contours": {
              type: "vector",
              maxzoom: 15,
              attribution: '<a href="https://github.com/tilezen/joerd/blob/master/docs/attribution.md" target="_blank">Terrain Tiles</a>',
              tiles: [terrain.contourProtocolUrl({ multiplier: units === "imperial" ? feetPerMetre : 1, thresholds: contourSteps[units], contourLayer: "contours", elevationKey: "ele", levelKey: "level" })],
            },
          }
        : {}),
      "map-lines": source(linesOf(data.runs, 0, Infinity, shares, c)),
      "map-stretch": source(stretch ? linesOf(data.runs, ...stretch, shares, c) : collection([])),
      "map-joins": source(data.joins),
      "map-ends": source(data.ends),
      "map-stretches": source(collection(stretches)),
      "map-whole": source(collection(whole.map((line) => feature("LineString", line)))),
      "map-arrowed": source(collection((whole.length ? whole : data.runs.filter((run) => run.length > 1)).map((line) => feature("LineString", line)))),
      "map-drag": source(collection(preview)),
    },
    layers: [
      { id: "map-land", type: "background", paint: { "background-color": c.land } },
      ...(picture ? [{ id: "map-imagery", type: "raster", source: "map-imagery" }] : fills.slice(0, split)),
      ...(shading ? [{ id: "map-shading", type: "hillshade", source: "map-heights", paint: { "hillshade-shadow-color": c.shadow, "hillshade-highlight-color": c.sun, "hillshade-accent-color": c.shadow, "hillshade-exaggeration": 0.35 } }] : []),
      ...(contours ? contourLayers(c, contourColour, halo).slice(0, 1) : []),
      ...(picture ? [] : fills.slice(split)),
      ...(openmaptiles ? [pathLayer(aerial ? c.aerialText : c.path)] : []),
      ...layers.map((layer) => shapeOf(layer, c)),
      ...(contours ? contourLayers(c, contourColour, halo).slice(1) : []),
      ...(aerial ? names.map((layer) => ({ ...layer, paint: { ...layer.paint, "text-color": c.aerialText, "text-halo-color": c.aerialHalo } })) : names),
      ...(openmaptiles && shown.includes("peaks") ? [peakLayer(aerial ? c.aerialText : c.quiet, halo, units)] : []),
      { id: "map-casing", type: "line", source: "map-lines", layout: round, paint: { "line-color": c.casing, "line-width": width(2.1), "line-opacity": clear } },
      { id: "map-joins", type: "line", source: "map-joins", paint: { "line-color": c.track, "line-width": width(0.6), "line-dasharray": [1.5, 2] } },
      { id: "map-track", type: "line", source: "map-lines", layout: round, paint: { "line-color": colour, "line-width": width(1.15), "line-opacity": clear } },
      { id: "map-stretch", type: "line", source: "map-stretch", layout: round, paint: { "line-color": colour, "line-width": width(2) } },
      {
        id: "map-ends",
        type: "circle",
        source: "map-ends",
        paint: {
          "circle-radius": ["match", ["get", "end"], 0, 5, 1, 4, 3],
          "circle-color": ["match", ["get", "end"], 0, c.track, c.casing],
          "circle-stroke-color": ["match", ["get", "end"], 0, c.casing, c.track],
          "circle-stroke-width": ["match", ["get", "end"], 0, 2, 1, 3, 1.5],
        },
      },
      ...(stretches.length ? lineLayers(c) : []),
      ...(arrows ? [arrowLayer] : []),
      { id: "map-drag", type: "line", source: "map-drag", paint: { "line-color": c.track, "line-width": width(0.9), "line-dasharray": [1.5, 1.2] } },
    ],
  };
}

// MapLibre 6 draws with WebGL 2 only.
function hasWebGL() {
  const context = document.createElement("canvas").getContext("webgl2");
  context?.getExtension("WEBGL_lose_context")?.loseContext();
  return context !== null;
}

const element = (className, text = "") => Object.assign(document.createElement("div"), { className, textContent: text });

rocket("tuna-map", {
  mode: "light",
  ignoredByMorph: "children",
  renderOnPropChange: false,
  // Rocket reads "null" as {}, so what there is none of is [].
  props: ({ json, string }) => ({
    tracks: json.default(() => []),
    bounds: json.default(() => []),
    points: json.default(() => []),
    selected: json.default(() => []),
    marker: json.default(() => []),
    camera: json.default(() => ({ n: 0, by: null, fit: true })),
    follows: string.default(""),
    stretches: string.default(""),
    kinds: json.default(() => ({})),
    out: string.default(""),
    here: json.default(() => []),
    backgrounds: json.default(() => []),
    gestures: json.default(() => []),
    details: json.default(() => []),
    terrain: json.default(() => []),
    heights: string.default(""),
    buttons: json.default(() => []),
    drags: string.default("0"),
    ground: string.default(""),
    switches: string.default(""),
    layers: json.default(() => []),
    shown: json.default(() => []),
    titles: json.default(() => ({})),
    units: string.default("metric"),
  }),
  render: ({ html }) => html`<div class="map-canvas"></div><div class="map-switches" hidden></div><div class="map-note" role="status" hidden></div>`,
  onFirstRender: ({ host, props, observeProps, cleanup }) => {
    const canvas = host.querySelector(".map-canvas");
    const note = host.querySelector(".map-note");
    const switches = host.querySelector(".map-switches");
    const number = numberOf(host);
    // Not randomUUID, which a page served over plain HTTP lacks.
    const me = `${Date.now().toString(36)}-${Math.random().toString(36).slice(2)}`;
    const read = colourReader(host);
    let lib = null;
    let map = null;
    let disposed = false;
    let styleReady = false;
    let colours = read();
    let data = empty;
    let tracksAsked = null;
    let trackFailed = false;
    let fetched = new Map();
    let stretchesAsked = "";
    let stretchesFailed = false;
    // The features of the stretches as they came, and as the kinds and what
    // is brought out draw them.
    let given = [];
    let drawn = [];
    // Each stretch drawn, with its places on the unit square of the world.
    let pieces = [];
    let terrain = null;
    let terrainAsked = "";
    let terrainFailed = false;
    // The dashed lines of a drag in progress, which a paint keeps.
    let preview = [];
    let press = null;
    // Set where a press has been dealt with, so the click that follows it
    // is nobody's.
    let swallow = false;
    let marks = [];
    let marksDrawn = null;
    let handle = null;
    let here = null;
    let dragsDrawn = null;
    // A camera of Tuna's waits for a size to fit in.
    let pendingBox = null;
    let fitted = false;
    // The point of each track coordinate on the unit square of the world,
    // so the one under the pointer is found without projecting each.
    let flat = new Float64Array();
    let points = [];
    let pointsDrawn = null;
    let dot = null;
    let camera = null;
    let bounds = null;
    let background = null;
    let backgroundState = "off";
    let attribution = null;
    let scale = null;
    let reported = "";
    let pointed = null;
    // Not isMoving, which is true while a camera of Tuna's is eased to,
    // and the next one would be passed over.
    let handMoving = false;

    const say = () => {
      note.textContent = trackFailed
        ? "The track could not be loaded"
        : stretchesFailed
          ? "The lines could not be loaded"
          : backgroundState === "failed"
            ? "No background map"
            : terrainFailed
              ? "No terrain"
              : "";
      note.hidden = note.textContent === "";
    };

    const has = (gesture) => props.gestures.includes(gesture);

    // A name no background has is drawn as streets.
    const ground = () => {
      const name = props.ground;
      return !name || name === "aerial" || props.backgrounds.some((other) => other.name === name) ? name : "streets";
    };

    const wanted = () => asked.get(host.id) ?? {};

    const shownLayers = () => props.layers.filter((layer) => props.shown.includes(layer.name));

    const paint = () => {
      if (!styleReady) return;
      map.setStyle(
        styleOf({
          background,
          data,
          c: colours,
          asked: wanted(),
          ground: ground(),
          backgrounds: props.backgrounds,
          layers: shownLayers(),
          stretches: drawn,
          preview,
          terrain,
          shown: props.terrain,
          units: props.units,
          arrows: props.details.includes("arrows"),
        }),
        { diff: true },
      );
    };

    // A narrow map has room for its background's credits and no more.
    const followScale = () => {
      const units = background && canvas.clientWidth > scaleNeeds ? props.units : null;
      if ((scale?.units ?? null) === units) return;
      if (scale) map.removeControl(scale.control);
      scale = units && { units, control: new lib.ScaleControl({ unit: units, maxWidth: 90 }) };
      if (scale) map.addControl(scale.control, "bottom-left");
    };

    const attribute = () => {
      const credited = background || props.ground === "aerial" || props.backgrounds.some((other) => other.name === props.ground) || shownLayers().length > 0 || (terrain && props.terrain.some((name) => name !== "peaks"));
      if (credited && !attribution) {
        attribution = new lib.AttributionControl({ compact: false });
        map.addControl(attribution, "bottom-right");
      } else if (!credited && attribution) {
        map.removeControl(attribution);
        attribution = null;
      }
      followScale();
    };

    const failBackground = () => {
      backgroundState = "failed";
      background = null;
      paint();
      attribute();
      say();
    };

    // Either ground takes the streets' style, for the names over the
    // imagery too.
    const followGround = () => {
      if (!map) return;
      if (!props.ground) {
        backgroundState = "off";
        background = null;
        paint();
        attribute();
        say();
        return;
      }
      paint();
      attribute();
      if (backgroundState !== "off") return;
      backgroundState = "loading";
      loadStreets().then(
        (style) => {
          if (disposed || !props.ground || backgroundState !== "loading") return;
          backgroundState = "shown";
          background = style;
          paint();
          attribute();
          say();
        },
        () => {
          if (!disposed && props.ground && backgroundState === "loading") failBackground();
        },
      );
    };

    const onSquare = (coordinates) => {
      const out = new Float64Array(coordinates.length * 2);
      coordinates.forEach((coordinate, i) => {
        const at = lib.MercatorCoordinate.fromLngLat(coordinate);
        out[2 * i] = at.x;
        out[2 * i + 1] = at.y;
      });
      return out;
    };

    const flatten = () => {
      flat = onSquare([...data.runs.flat(), ...given.flatMap((feature) => feature.geometry.coordinates)]);
      pieces = given.map((feature) => ({ feature, xy: onSquare(feature.geometry.coordinates) }));
    };

    // The stretch nearest to AT, a place on the canvas, within FAR pixels,
    // with the place on it, or null.
    const hitLine = (at, far) => {
      const pointer = lib.MercatorCoordinate.fromLngLat(map.unproject(at));
      const world = 512 * 2 ** map.getZoom();
      let best = null;
      let least = (far / world) ** 2;
      for (const { feature, xy } of pieces) {
        for (let i = 0; i + 3 < xy.length; i += 2) {
          let ax = xy[i] - pointer.x;
          ax -= Math.round(ax);
          const ay = xy[i + 1] - pointer.y;
          const dx = xy[i + 2] - xy[i];
          const dy = xy[i + 3] - xy[i + 1];
          const length = dx * dx + dy * dy;
          const along = length ? Math.min(1, Math.max(0, -(ax * dx + ay * dy) / length)) : 0;
          const nx = ax + along * dx;
          const ny = ay + along * dy;
          const distance = nx * nx + ny * ny;
          if (distance < least) {
            least = distance;
            best = { feature, x: pointer.x + nx, y: pointer.y + ny };
          }
        }
      }
      if (!best) return null;
      const place = new lib.MercatorCoordinate(best.x, best.y).toLngLat().wrap();
      return { from: best.feature.properties.from, to: best.feature.properties.to, place: [place.lng, place.lat] };
    };

    const colourStretches = () => {
      const kinds = props.kinds;
      const hueOf = new Map();
      drawn = given.map((one) => {
        const { from, to, kind, state } = one.properties;
        const hue = kind === null ? null : (kinds[kind] ?? "none");
        if (hue && !hueOf.has(hue)) hueOf.set(hue, colours.hue(hue));
        return {
          ...one,
          properties: {
            from,
            to,
            state: state ?? "done",
            dimmed: props.out !== "" && kind !== props.out,
            ...(hue ? { colour: hueOf.get(hue) } : {}),
          },
        };
      });
    };

    const nearest = (at) => {
      const pointer = lib.MercatorCoordinate.fromLngLat(map.unproject(at));
      const world = 512 * 2 ** map.getZoom();
      let best = null;
      let least = (pointerReach / world) ** 2;
      for (let i = 0; i < flat.length; i += 2) {
        let dx = flat[i] - pointer.x;
        dx -= Math.round(dx);
        const dy = flat[i + 1] - pointer.y;
        const distance = dx * dx + dy * dy;
        if (distance < least) {
          least = distance;
          best = i / 2;
        }
      }
      return best;
    };

    const point = (index) => {
      if (index === pointed) return;
      pointed = index;
      host.dispatchEvent(new CustomEvent("map-pointer", { bubbles: true, detail: index }));
    };

    const followTracks = () => {
      const paths = props.tracks;
      const asked = JSON.stringify(paths);
      if (asked === tracksAsked) return;
      tracksAsked = asked;
      // A published path's bytes never change, so each is fetched once.
      fetched = new Map(
        paths.map((path) => [
          path,
          fetched.get(path) ??
            fetch(path).then((answer) => {
              if (!answer.ok) throw new Error(`${answer.status}`);
              return answer.json();
            }),
        ]),
      );
      Promise.all(fetched.values()).then(
        (tracks) => {
          if (disposed || asked !== tracksAsked) return;
          data = dataOf(tracks);
          flatten();
          thin();
          followMarks();
          trackFailed = false;
          paint();
          say();
        },
        () => {
          if (disposed || asked !== tracksAsked) return;
          fetched = new Map();
          tracksAsked = null;
          trackFailed = true;
          data = empty;
          flatten();
          paint();
          say();
        },
      );
    };

    const linesCame = (features) => {
      given = features;
      colourStretches();
      flatten();
      followMarks();
      paint();
      say();
    };

    const followStretches = () => {
      const path = props.stretches;
      if (path === stretchesAsked) return;
      stretchesAsked = path;
      stretchesFailed = false;
      if (!path) return linesCame([]);
      fetch(path)
        .then((answer) => {
          if (!answer.ok) throw new Error(`${answer.status}`);
          return answer.json();
        })
        .then(
          (lines) => {
            if (!disposed && path === stretchesAsked) linesCame(lines.features);
          },
          () => {
            if (disposed || path !== stretchesAsked) return;
            stretchesAsked = null;
            stretchesFailed = true;
            linesCame([]);
          },
        );
    };

    let coloured = "";
    const followKinds = () => {
      const now = JSON.stringify([props.kinds, props.out]);
      if (now === coloured) return;
      coloured = now;
      colourStretches();
      paint();
    };

    let detailed = "";
    const followDetails = () => {
      const now = JSON.stringify([props.details, props.units, props.terrain]);
      if (now === detailed) return;
      detailed = now;
      followMarks();
      paint();
      attribute();
    };

    const followTerrain = () => {
      const wantsHeights = props.terrain.includes("shading") || props.terrain.includes("contours");
      const address = wantsHeights ? props.heights : "";
      if (address === terrainAsked) return;
      terrainAsked = address;
      terrainFailed = false;
      terrain = null;
      paint();
      attribute();
      say();
      if (!address) return;
      loadTerrain(lib, address).then(
        (loaded) => {
          if (disposed || address !== terrainAsked) return;
          terrain = loaded;
          paint();
          attribute();
        },
        () => {
          if (disposed || address !== terrainAsked) return;
          terrainAsked = "";
          terrainFailed = true;
          say();
        },
      );
    };

    // Marks at round distances along the lines, left out where a stretch is
    // not worked out, since no distance past it is known.
    const followMarks = () => {
      for (const mark of marks) mark.remove();
      marks = [];
      if (!props.details.includes("distances") || given.some((one) => one.properties.state !== null)) return;
      const lines = given.length ? joined(given) : data.runs;
      const lengths = lines.map((line) => line.reduce((sum, place, i) => (i ? sum + metresBetween(line[i - 1], place) : 0), 0));
      const unit = unitLength[props.units];
      const total = lengths.reduce((sum, length) => sum + length, 0) / unit;
      const every = [1, 2, 5, 10, 20, 50, 100].find((step) => total / step <= 12) ?? 200;
      let next = every;
      let along = 0;
      for (const line of lines) {
        for (let i = 1; i < line.length; i++) {
          const step = metresBetween(line[i - 1], line[i]) / unit;
          while (along + step >= next && next < total - 0.2) {
            const share = step ? (next - along) / step : 0;
            const place = [line[i - 1][0] + (line[i][0] - line[i - 1][0]) * share, line[i - 1][1] + (line[i][1] - line[i - 1][1]) * share];
            marks.push(new lib.Marker({ element: element("map-distance", String(next)) }).setLngLat(place).addTo(map));
            next += every;
          }
          along += step;
        }
      }
    };

    let switched = null;
    const followSwitches = () => {
      const layers = props.layers;
      const drawnAs = JSON.stringify([props.switches, layers, props.shown, props.ground, props.titles, props.buttons, props.terrain, props.backgrounds]);
      if (drawnAs === switched) return;
      switched = drawnAs;
      const grounded = props.switches || props.buttons.includes("ground");
      const terrains = [["shading", "Shading"], ["contours", "Contours"]].filter(([name]) => props.buttons.includes(name));
      switches.hidden = !props.switches && !grounded && !terrains.length;
      switches.toggleAttribute("data-end", props.buttons.length > 0);
      const button = (data, label, name, pressed) => {
        const b = Object.assign(document.createElement("button"), { type: "button", tabIndex: -1, textContent: label, title: props.titles[name] ?? label });
        b.setAttribute("aria-pressed", String(pressed));
        Object.assign(b.dataset, data);
        return b;
      };
      const group = (...children) => {
        const box = element("map-switch-group");
        box.append(...children);
        return box;
      };
      const entries = shownLayers()
        .flatMap((layer) => layer.paints.filter((paint) => paint.legend !== null).map((paint) => [layer.name, paint]))
        .map(([name, paint]) => {
          const entry = element("map-legend-entry", paint.legend);
          const swatch = element("map-swatch");
          swatch.style.setProperty("--map-swatch-color", layerColour(name, paint.hue));
          entry.prepend(swatch);
          return entry;
        });
      const choices = [...grounds, ...props.backgrounds.map((other) => [other.name, other.label])];
      const terrainButtons = terrains.map(([name, label]) => {
        const b = button({ terrain: name }, label, name, props.terrain.includes(name));
        // Shading is drawn over the streets alone.
        if (name === "shading" && ground() !== "streets") {
          b.disabled = true;
          b.setAttribute("aria-pressed", "false");
          b.title = "Shading is drawn over streets only";
        }
        return b;
      });
      // A narrow map with tools of its own shows its switches once asked.
      const more = Object.assign(document.createElement("button"), { type: "button", tabIndex: -1, className: "map-more", textContent: "Map", title: "The ground, the terrain and the layers" });
      switches.replaceChildren(
        ...(props.buttons.length ? [group(more)] : []),
        ...(grounded ? [group(...choices.map(([name, label]) => button({ ground: name }, label, name, ground() === name)))] : []),
        ...(terrainButtons.length ? [group(...terrainButtons)] : []),
        ...(layers.length ? [group(...layers.map((layer) => button({ layer: layer.name }, layer.label, layer.name, props.shown.includes(layer.name))))] : []),
        ...(entries.length ? [group(...entries)] : []),
      );
    };
    switches.addEventListener("click", (event) => {
      const b = event.target.closest("button");
      if (b?.classList.contains("map-more")) return void switches.toggleAttribute("data-open");
      if (b) host.dispatchEvent(new CustomEvent("map-switch", { bubbles: true, detail: { ...b.dataset } }));
    });

    let selected = null;
    const followSelected = () => {
      const key = props.selected[0];
      let chosen = null;
      for (const marker of points) {
        const current = key !== undefined && marker.key === key;
        marker.getElement().toggleAttribute("data-current", current);
        if (current) chosen = marker;
      }
      thin();
      if (chosen && key !== selected && !map.getBounds().contains(chosen.getLngLat())) map.easeTo({ center: chosen.getLngLat(), duration: 250 }, notByHand);
      selected = key;
    };

    // Rows elsewhere on the page name a point by data-map-point, so that
    // one pointed at is outlined with its point, with no round trip to Tuna
    // and nothing set on what the server drew.
    const outlines = document.createElement("style");
    host.append(outlines);
    let outlined = null;
    const outline = (key) => {
      if (key === outlined) return;
      outlined = key;
      for (const marker of points) marker.getElement().toggleAttribute("data-pointed", key !== null && String(marker.key) === key);
      outlines.textContent = key === null ? "" : `[data-map-point="${CSS.escape(key)}"]:not(.map-point, [aria-current]) { background-color: var(--map-pointed-background, color-mix(in oklab, var(--tuna-text) 9%, transparent)); }`;
    };
    const over = (event) => {
      const key = (event.target instanceof Element && event.target.closest("[data-map-point]")?.dataset.mapPoint) || null;
      outline(points.some((m) => String(m.key) === key) ? key : null);
    };
    document.addEventListener("mouseover", over);

    const followPoints = () => {
      const drawn = JSON.stringify(props.points);
      if (drawn === pointsDrawn) return;
      pointsDrawn = drawn;
      const old = Map.groupBy(points, (marker) => marker.point);
      points = props.points.map((given) => {
        const point = JSON.stringify(given);
        const same = old.get(point)?.pop();
        if (same) return same;
        const [longitude, latitude, text, key, name, look] = given;
        const pinned = given.length > 4;
        const label = element(pinned ? "map-point map-pin" : "map-point", text);
        if (key !== undefined) label.dataset.mapPoint = key;
        if (look) label.dataset.look = look;
        if (name) label.append(element("map-pin-name", name));
        const marker = new lib.Marker({ element: label }).setLngLat([longitude, latitude]).addTo(map);
        marker.point = point;
        marker.key = key;
        marker.pinned = pinned;
        marker.given = [longitude, latitude];
        return marker;
      });
      for (const markers of old.values()) for (const marker of markers) marker.remove();
      thin();
    };

    // Labels would lie over each other, so one without room at this zoom,
    // beside a track's ends and the labels before it, is drawn as a dot. The
    // selected point's label comes first and always shows.
    // A pin is never a dot; its name shows where there is room for it.
    const nameThem = () => {
      const pins = points.filter((marker) => marker.pinned);
      const kept = pins.map((marker) => ({ box: marker.getElement().getBoundingClientRect() }));
      const named = pins.filter((marker) => marker.getElement().querySelector(".map-pin-name"));
      // A name that would run off the map's end stands at the pin's start.
      const right = canvas.getBoundingClientRect().right;
      for (const marker of named) {
        const box = marker.getElement();
        box.removeAttribute("data-unnamed");
        box.removeAttribute("data-before");
      }
      for (const marker of named) {
        const box = marker.getElement();
        box.toggleAttribute("data-before", box.querySelector(".map-pin-name").getBoundingClientRect().right > right);
      }
      const boxes = new Map(named.map((marker) => [marker, marker.getElement().querySelector(".map-pin-name").getBoundingClientRect()]));
      named.sort((a, b) => Number(b.getElement().hasAttribute("data-current")) - Number(a.getElement().hasAttribute("data-current")));
      for (const marker of named) {
        const mine = boxes.get(marker);
        const free = kept.every(({ box }) => box.right <= mine.left || box.left >= mine.right || box.bottom <= mine.top || box.top >= mine.bottom);
        marker.getElement().toggleAttribute("data-unnamed", !free);
        if (free) kept.push({ box: mine });
      }
    };

    const thin = () => {
      nameThem();
      const kept = data.corners.map((corner) => ({ at: map.project(corner), half: 5, high: 5 }));
      const boxes = points.filter((marker) => !marker.pinned).map((marker) => marker.getElement());
      const labels = points.filter((marker) => !marker.pinned);
      // Every size is read before any label is made a dot, as a read after a
      // write lays the page out again.
      for (const box of boxes) box.removeAttribute("data-dot");
      const sizes = boxes.map((box) => [box.offsetWidth / 2, box.offsetHeight / 2]);
      const current = boxes.findIndex((box) => box.hasAttribute("data-current"));
      const order = [...boxes.keys()];
      if (current > 0) order.unshift(...order.splice(current, 1));
      for (const i of order) {
        const at = map.project(labels[i].getLngLat());
        const [half, high] = sizes[i];
        const free = i === current || kept.every((other) => Math.abs(other.at.x - at.x) > other.half + half + 2 || Math.abs(other.at.y - at.y) > other.high + high + 2);
        boxes[i].toggleAttribute("data-dot", !free);
        if (free) kept.push({ at, half, high });
      }
    };

    const followMarker = () => {
      const { place, unsure } = wanted();
      const at = place ?? (props.marker.length ? props.marker : null);
      dot.getElement().toggleAttribute("data-unsure", Boolean(unsure));
      if (at) dot.setLngLat(at).addTo(map);
      else dot.remove();
    };

    const followHere = () => {
      const at = props.here;
      if (!at.length) return void here.remove();
      here.setLngLat(at).addTo(map);
    };

    // Fits BOX, and says whether the canvas had a size to fit it in.
    const fitBox = (box, duration) => {
      if (canvas.clientWidth === 0 || canvas.clientHeight === 0) return false;
      const [west, south, east, north] = box;
      // Room for the buttons over the map.
      const padding = props.buttons.length
        ? { top: 72, bottom: 44, left: Math.min(56, canvas.clientWidth / 11), right: Math.min(56, canvas.clientWidth / 11) }
        : Math.min(56, canvas.clientWidth / 9, canvas.clientHeight / 9);
      map.fitBounds([[west, south], [east, north]], { padding, maxZoom: 16, duration }, notByHand);
      return true;
    };

    const fit = (duration) => {
      const box = props.bounds;
      // Once something has been shown, a map emptied of it stays where it is.
      if (!box.length) return void (fitted || map.easeTo({ center: [0, 0], zoom: 0, duration: 0 }, notByHand));
      if (fitBox(box, duration)) fitted = true;
    };

    // A camera of the page's own, which came back, is where the hand left
    // the map already; a hand that is moving it wins over one from Tuna.
    const followCamera = () => {
      const next = props.camera;
      const box = JSON.stringify(props.bounds);
      if (next.n !== camera) {
        const first = camera === null;
        camera = next.n;
        bounds = box;
        if (!first && (next.by === me || handMoving)) return;
        pendingBox = null;
        if (next.fit) fit(first ? 0 : 200);
        else if (next.box) pendingBox = fitBox(next.box, first ? 0 : 200) ? null : next.box;
        else map.easeTo({ center: next.center, zoom: next.zoom, duration: first ? 0 : 200 }, notByHand);
      } else if (box !== bounds) {
        bounds = box;
        if (next.fit && (props.follows || !fitted)) fit(0);
      }
    };

    const tell = (hand) => {
      const centre = map.getCenter().wrap();
      const at = [centre.lng, Math.max(-90, Math.min(90, centre.lat))];
      const zoom = map.getZoom();
      const text = JSON.stringify([at, zoom]);
      // A move that ends where the last one did is nobody's, whatever it says:
      // MapLibre jumps, as a hand would, to a style's own camera when it loads
      // a style while the camera was never set, which moves nothing and would
      // keep a map emptied of bounds from fitting what comes.
      if (text === reported) return;
      reported = text;
      report({ type: "map-camera", map: number, center: at, zoom, by: me, hand });
    };

    const followGestures = () => {
      if (has("scroll")) map.cooperativeGestures.disable();
      else map.cooperativeGestures.enable();
      // A double click would be two presses at once, so it is one.
      if (has("press")) map.doubleClickZoom.disable();
      else map.doubleClickZoom.enable();
      canvas.toggleAttribute("data-drag", has("drag"));
      // On the map alone, so a finger held on a switch is no right press.
      canvas.toggleAttribute("data-finger-holds", has("menu"));
      if (!has("drag")) {
        cancelPress();
        handle.remove();
        canvas.removeAttribute("data-grab");
      }
    };

    // What a drag moved goes back to where Tuna has it, which the screen
    // after a drag may have changed or not.
    const followDrags = () => {
      if (props.drags === dragsDrawn) return;
      dragsDrawn = props.drags;
      for (const marker of points) marker.setLngLat(marker.given);
      if (preview.length) {
        preview = [];
        handle.remove();
        paint();
      }
    };

    const follow = () => {
      if (!map) return;
      followTracks();
      followStretches();
      followKinds();
      followPoints();
      followDrags();
      followMarker();
      followHere();
      followGround();
      followTerrain();
      followDetails();
      followSwitches();
      followScale();
      followGestures();
      followCamera();
      followSelected();
    };

    let queued = false;
    // An observer runs inside the morph, between one attribute and the
    // next.
    observeProps(
      () => {
        if (queued) return;
        queued = true;
        queueMicrotask(() => {
          queued = false;
          if (!disposed) follow();
        });
      },
      "tracks",
      "stretches",
      "kinds",
      "out",
      "here",
      "follows",
      "backgrounds",
      "gestures",
      "details",
      "terrain",
      "heights",
      "buttons",
      "drags",
      "bounds",
      "points",
      "selected",
      "marker",
      "camera",
      "ground",
      "switches",
      "layers",
      "shown",
      "titles",
      "units",
    );

    followers.set(host.id, (changed) => {
      if (!map) return;
      if (changed.includes("place")) followMarker();
      else paint();
    });

    const recolour = () => {
      colours = read();
      colourStretches();
      if (map?.hasImage("map-arrow")) map.updateImage("map-arrow", arrowImage(colours));
      paint();
    };
    // Tokens follow the system's light or dark setting through
    // light-dark(), which tells no component.
    const scheme = matchMedia("(prefers-color-scheme: dark)");
    scheme.addEventListener("change", recolour);
    // A theme or user.css changes tokens when its stylesheet has loaded,
    // which is after the screen that names it.
    const loaded = (event) => {
      if (event.target instanceof HTMLLinkElement) recolour();
    };
    document.addEventListener("load", loaded, true);
    const online = () => {
      if (backgroundState === "failed") {
        backgroundState = "off";
        say();
        followGround();
      } else if (backgroundState === "shown") {
        // MapLibre does not ask again for a tile that failed while it stays
        // in view, and its refreshTiles leaves a failed vector tile waiting
        // for ever, so the sources are taken out and put back.
        const shown = background;
        background = null;
        paint();
        background = shown;
        paint();
      }
      if (trackFailed && map) followTracks();
      if (stretchesFailed && map) followStretches();
      if (terrainFailed) {
        terrainAsked = "";
        followTerrain();
      }
    };
    window.addEventListener("online", online);

    // The page draws a drag itself and tells Tuna of its end alone, so that
    // none waits on a round trip.
    const pointerAt = (event) => {
      const box = canvas.getBoundingClientRect();
      return [event.clientX - box.left, event.clientY - box.top];
    };

    const markerOf = (key) => points.find((marker) => marker.key === key);

    const neighbours = ({ marker, hit }) => {
      const endOf = (key, end) => markerOf(key)?.given ?? end;
      if (hit) {
        const run = given.filter((one) => one.properties.from === hit.from && one.properties.to === hit.to);
        if (!run.length) return [];
        return [endOf(hit.from, run[0].geometry.coordinates[0]), endOf(hit.to, run.at(-1).geometry.coordinates.at(-1))];
      }
      const found = new Map();
      for (const { geometry, properties } of given) {
        const { from, to } = properties;
        if (from === marker.key && to !== null) found.set(to, endOf(to, geometry.coordinates.at(-1)));
        if (to === marker.key && from !== null && !found.has(from)) found.set(from, endOf(from, geometry.coordinates[0]));
      }
      return [...found.values()];
    };

    const showPreview = () => {
      map.getSource("map-drag")?.setData(collection(preview));
    };

    const endPress = () => {
      press = null;
      window.removeEventListener("pointermove", dragged, true);
      window.removeEventListener("pointerup", released, true);
      window.removeEventListener("pointercancel", cancelPress, true);
    };

    function cancelPress() {
      if (!press) return;
      if (press.dragging) {
        press.marker?.setLngLat(press.marker.given);
        handle.remove();
        preview = [];
        showPreview();
      }
      endPress();
    }

    function dragged(event) {
      if (!press || event.pointerId !== press.id) return;
      if (!press.dragging && Math.hypot(event.clientX - press.x, event.clientY - press.y) <= dragAfter[press.pointer]) return;
      press.dragging = true;
      // A release outside the window sends no pointerup.
      if (press.pointer === "mouse" && event.buttons === 0) return cancelPress();
      const at = map.unproject(pointerAt(event)).wrap();
      press.place = [at.lng, at.lat];
      // A screen may have drawn the point's marker anew.
      if (press.marker) (markerOf(press.marker.key) ?? press.marker).setLngLat(at);
      else handle.setLngLat(at).addTo(map);
      preview = neighbours(press).map((from) => feature("LineString", [from, press.place]));
      showPreview();
    }

    // The click a press stands for: a plain one for the buffer, which selects
    // the view and puts point at the map.
    const clickBuffer = (event, plain) => {
      const { clientX, clientY, screenX, screenY } = event;
      const keys = plain ? {} : { ctrlKey: event.ctrlKey, altKey: event.altKey, shiftKey: event.shiftKey, metaKey: event.metaKey };
      const pressed = { bubbles: true, cancelable: true, composed: true, view: window, detail: 1, button: 0, clientX, clientY, screenX, screenY, ...keys };
      host.dispatchEvent(new MouseEvent("mousedown", { ...pressed, buttons: 1 }));
      host.dispatchEvent(new MouseEvent("mouseup", { ...pressed, buttons: 0 }));
    };

    const tellOf = (name, detail) => host.dispatchEvent(new CustomEvent(name, { bubbles: true, detail }));

    const pressPoint = (event, key) => {
      if (has("press")) clickBuffer(event, true);
      tellOf("map-point-press", { key, spot: spotAt(event) });
    };

    const pressLine = (event, hit) => {
      clickBuffer(event, has("press"));
      if (has("press")) tellOf("map-press", { line: true, from: hit.from, to: hit.to, place: hit.place, mods: held(event), spot: spotAt(event) });
    };

    function released(event) {
      if (!press || event.pointerId !== press.id) return;
      const done = press;
      endPress();
      swallow = true;
      if (!done.dragging) return done.marker ? pressPoint(event, done.marker.key) : pressLine(event, done.hit);
      tellOf("map-drag", done.marker ? { key: done.marker.key, place: done.place } : { line: true, from: done.hit.from, to: done.hit.to, place: done.place });
    }

    const pressable = (target) => !target.closest("a, button, summary, .map-switches, .maplibregl-ctrl");

    host.addEventListener(
      "pointerdown",
      (event) => {
        swallow = false;
        // A second finger makes it the map's own pinch.
        if (press) return cancelPress();
        if (!map || !has("drag") || event.button !== 0 || !event.isPrimary || !pressable(event.target)) return;
        const label = event.target.closest(".map-point[data-map-point]");
        const marker = label && points.find((one) => one.getElement() === label);
        const hit = !marker && hitLine(pointerAt(event), reach[event.pointerType] ?? reach.mouse);
        if (!marker && !hit) return;
        press = { id: event.pointerId, pointer: event.pointerType in reach ? event.pointerType : "mouse", x: event.clientX, y: event.clientY, marker, hit, dragging: false };
        window.addEventListener("pointermove", dragged, true);
        window.addEventListener("pointerup", released, true);
        window.addEventListener("pointercancel", cancelPress, true);
      },
      true,
    );

    // What takes hold of a point or a line is neither the map's drag, the
    // page's scroll nor the buffer's press.
    const claim = (event) => {
      if (!press || !event.isTrusted) return;
      event.stopPropagation();
      event.preventDefault();
    };
    for (const type of ["mousedown", "touchstart", "touchmove"]) host.addEventListener(type, claim, { capture: true, passive: false });

    // views takes every press that reaches the window and cancels what the
    // browser does with it, so a drag of the map would move the buffer's
    // point. The host keeps the left button's press, after MapLibre has had
    // it, and a click is passed on whole. MapLibre has no use for the other
    // buttons, but on a link theirs is the browser's.
    let down = null;
    host.addEventListener("pointerdown", (event) => {
      down = event.button === 0 ? [event.clientX, event.clientY] : null;
    }, true);
    host.addEventListener("mousedown", (event) => {
      if (!event.isTrusted) return;
      const asksMenu = event.button === 2 && has("menu") && pressable(event.target);
      if (event.button !== 0 && !asksMenu && !event.target.closest("a, button, summary")) return;
      event.stopPropagation();
      event.preventDefault();
    });
    // A right press, or a finger held still, which views makes this event of.
    // Android raises its own for the finger too.
    host.addEventListener("contextmenu", (event) => {
      if (!map || !has("menu")) return;
      const onMap = pressable(event.target);
      if (!onMap && event.isTrusted) return;
      event.preventDefault();
      event.stopPropagation();
      if (!onMap || (event.isTrusted && event.pointerType === "touch") || press?.dragging) return;
      cancelPress();
      const label = event.target.closest(".map-point[data-map-point]");
      const marker = label && points.find((one) => one.getElement() === label);
      const hit = !marker && hitLine(pointerAt(event), event.isTrusted ? reach.mouse : reach.touch);
      const at = map.unproject(pointerAt(event)).wrap();
      const what = marker ? { key: marker.key } : hit ? { line: true, from: hit.from, to: hit.to } : {};
      tellOf("map-menu", { ...what, place: hit ? hit.place : [at.lng, at.lat], spot: spotAt(event) });
    });
    // The wheel moves a map that takes it, and is not the view's to scroll.
    host.addEventListener("wheel", (event) => {
      if (has("scroll")) event.stopPropagation();
    });
    host.addEventListener("click", (event) => {
      if (swallow) return void (swallow = false);
      if (!event.isTrusted || event.detail !== 1 || !down) return;
      if (Math.hypot(event.clientX - down[0], event.clientY - down[1]) > clickDistance) return;
      if (!pressable(event.target)) return;
      const label = event.target.closest(".map-point[data-map-point]");
      if (label) return pressPoint(event, points.find((marker) => marker.getElement() === label)?.key);
      if (!has("press")) return clickBuffer(event, false);
      const hit = hitLine(pointerAt(event), reach[event.pointerType] ?? reach.mouse);
      if (hit) return pressLine(event, hit);
      clickBuffer(event, true);
      const at = map.unproject(pointerAt(event)).wrap();
      tellOf("map-press", { place: [at.lng, at.lat], mods: held(event), spot: spotAt(event) });
    });

    cleanup(() => {
      disposed = true;
      scheme.removeEventListener("change", recolour);
      document.removeEventListener("load", loaded, true);
      window.removeEventListener("online", online);
      document.removeEventListener("mouseover", over);
      followers.delete(host.id);
      cancelPress();
      map?.remove();
    });

    const fail = (text) => {
      note.textContent = text;
      note.hidden = false;
    };

    if (!hasWebGL()) return fail("This browser has no WebGL, so the map cannot be drawn");

    loadMapLibre().then(
      (loadedLibrary) => {
        if (disposed) return;
        lib = loadedLibrary;
        colours = read();
        map = new lib.Map({
          container: canvas,
          style: styleOf({ background: null, data, c: colours, asked: wanted() }),
          center: [0, 0],
          zoom: 0,
          // A map lower than the world goes below it, where Tuna's camera
          // does not.
          minZoom: 0,
          attributionControl: false,
          maplibreLogo: false,
          cooperativeGestures: true,
          keyboard: false,
          dragRotate: false,
          // A Shift click is the buffer's, which extends the region by it.
          boxZoom: false,
          pitchWithRotate: false,
          touchPitch: false,
        });
        map.touchZoomRotate.disableRotation();
        // Every key is Tuna's.
        map.getCanvas().tabIndex = -1;
        dot = new lib.Marker({ element: element("map-marker") });
        handle = new lib.Marker({ element: element("map-handle") });
        here = new lib.Marker({ element: element("map-here") });
        map.on("style.load", () => {
          if (!map.hasImage("map-arrow")) map.addImage("map-arrow", arrowImage(colours), { pixelRatio: 2 });
        });
        map.once("style.load", () => {
          styleReady = true;
          paint();
        });
        // A source of the background whose description cannot be had has
        // no tile; a tile missing alone is no loss of the background.
        map.on("error", (event) => {
          if (event.sourceId && !event.tile && background?.sources[event.sourceId]) failBackground();
          else {
            if (event.sourceId === "map-heights" || event.sourceId === "map-contours") {
              terrainFailed = true;
              say();
            }
            console.warn(event.error);
          }
        });
        map.on("data", (event) => {
          if (terrainFailed && event.sourceId === "map-heights" && event.tile) {
            terrainFailed = false;
            say();
          }
        });
        map.on("movestart", (event) => {
          if (!event.byComponent) handMoving = true;
        });
        map.on("moveend", (event) => {
          // A hand cuts the component's own move off, whose end is not the
          // end of the hand's.
          if (event.byComponent) return void tell(false);
          tell(handMoving);
          handMoving = false;
        });
        map.on("resize", () => {
          // MapLibre announces a resize outside a movement as a move too,
          // which no hand makes.
          if (!map.isMoving()) handMoving = false;
          if (!handMoving) {
            if (props.camera.fit && (props.follows || !fitted)) fit(0);
            else if (pendingBox && fitBox(pendingBox, 0)) pendingBox = null;
          }
          followScale();
          thin();
        });
        map.on("zoomend", thin);
        map.on("mousemove", (event) => {
          point(nearest(event.point));
          if (press || !has("drag")) return;
          const onPoint = event.originalEvent.target.closest(".map-point");
          const hit = onPoint ? null : hitLine([event.point.x, event.point.y], reach.mouse);
          canvas.toggleAttribute("data-grab", Boolean(hit));
          if (hit) handle.setLngLat(hit.place).addTo(map);
          else handle.remove();
        });
        map.on("click", (event) => point(nearest(event.point)));
        map.on("mouseout", () => {
          point(null);
          if (!press) handle.remove();
        });
        follow();
        tell(false);
      },
      () => {
        library = null;
        if (!disposed) fail("The map could not be loaded");
      },
    );
  },
});
