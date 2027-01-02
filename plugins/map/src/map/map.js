import { action, rocket } from "datastar";
import { spotUnder } from "views-spot";
import { event as send, report } from "tuna";
import { trailSource, trailTile, trailZoom } from "./trails.js";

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
const reach = { mouse: 12, pen: 12, touch: 18 };
const dragAfter = { mouse: 3, pen: 6, touch: 8 };
// A map this narrow is a phone's, where the credits would cover its width.
const narrowMap = 640;
// On the screen, in pixels: the least between two distance marks along the
// line and between two chevrons in it, and under which two points stand so
// close that they are drawn small.
const distanceSpacing = 200;
const chevronSpacing = 130;
const crowded = 20;
// A run of one colour under this share of the route is too short to be told
// from its neighbours, and only speckles the line.
const speck = 0.006;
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
    loaded.addProtocol("map-trails", trailTile);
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

// A press on a narrow map beside the buttons unfolded over it only folds
// them, so the whole gesture is kept from what is under it.
let folding = false;
const unfoldedOver = (target) => {
  const host = target instanceof Element ? target.closest("tuna-map") : null;
  if (host === null || target.closest(".map-switches") !== null) return null;
  const unfold = host.parentElement.querySelector(":scope > .map-unfold");
  const narrow = unfold !== null && getComputedStyle(unfold).display !== "none";
  return narrow && host.querySelector(".map-switches[data-open]") !== null ? host : null;
};
const keep = (event) => {
  event.preventDefault();
  event.stopImmediatePropagation();
};
window.addEventListener("pointerdown", (event) => {
  const host = event.isPrimary && event.button === 0 ? unfoldedOver(event.target) : null;
  folding = host !== null;
  if (!folding) return;
  keep(event);
  send({ type: "map-fold", map: numberOf(host) });
}, { capture: true });
for (const type of ["pointerup", "mousedown", "mouseup", "click", "touchstart", "touchend"]) {
  window.addEventListener(type, (event) => {
    if (folding && event.isTrusted) keep(event);
  }, { capture: true, passive: false });
}

document.addEventListener("map-point-press", (e) => send({ type: "map-point", map: numberOf(e.target), ...e.detail }));
for (const name of ["map-switch", "map-press", "map-drag", "map-menu"]) {
  document.addEventListener(name, (e) => send({ type: name, map: numberOf(e.target), ...e.detail }));
}

// A browser gives its place only to a page served over HTTPS or from
// localhost.
action({
  name: "mapLocate",
  apply: (ctx, { map: number, stays }) => {
    const tell = (what) => send({ type: "map-located", map: number, stays, ...what });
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

// ORDER has the keys of the points in the order that a drag of a list of them
// would leave, and HELD is the one dragged: dashed lines join the points that
// would newly follow each other. With no order the map is as it was.
export function reorder(id, order, held) {
  ask(id, { order, held: order ? held : null });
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
// A line given as stretches is wide enough for its colour to be read and for
// a chevron to sit in.
const stretchWidth = (k) => ["interpolate", ["linear"], ["zoom"], 9, 3 * k, 13, 5 * k, 17, 8 * k];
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

const samePlace = (a, b) => a[0] === b[0] && a[1] === b[1];

// Stretches that go on from one another's end are one line, for the casing
// under them and the marks along it.
function joined(features) {
  const lines = [];
  for (const { geometry } of features) {
    const last = lines.at(-1);
    const [first, ...rest] = geometry.coordinates;
    if (last && samePlace(last.at(-1), first)) last.push(...rest);
    else lines.push([...geometry.coordinates]);
  }
  return lines;
}

const metresAlong = (line) => line.reduce((sum, place, i) => (i ? sum + metresBetween(line[i - 1], place) : 0), 0);

// The stretches of one colour that go on from one another, each as one line,
// which bends without a break. With SPECKS, a stretch too short to be told
// apart is drawn as the one beside it.
function runsOf(features, specks, changed) {
  const done = features.filter((one) => one.properties.state === "done");
  const lengths = done.map((one) => metresAlong(one.geometry.coordinates));
  const least = specks ? speck * lengths.reduce((sum, length) => sum + length, 0) : 0;
  const goesOn = (a, b) => samePlace(a.geometry.coordinates.at(-1), b.geometry.coordinates[0]);
  const looks = done.map((one) => one.properties);
  for (let i = 0; i < done.length; i++) {
    if (lengths[i] >= least) continue;
    if (i > 0 && goesOn(done[i - 1], done[i])) looks[i] = looks[i - 1];
    else {
      let j = i;
      while (lengths[j] < least && j + 1 < done.length && goesOn(done[j], done[j + 1])) j++;
      looks[i] = done[j].properties;
    }
  }
  const runs = [];
  done.forEach((one, i) => {
    const { colour, dimmed } = looks[i];
    const { dashed } = one.properties;
    const faded = changed(one.properties);
    const last = runs.at(-1);
    if (last && last.properties.colour === colour && last.properties.dimmed === dimmed && last.properties.faded === faded && last.properties.dashed === dashed && goesOn(last, one)) {
      last.geometry.coordinates.push(...one.geometry.coordinates.slice(1));
    } else runs.push(feature("LineString", [...one.geometry.coordinates], { ...(colour ? { colour } : {}), dimmed, faded, dashed }));
  });
  return collection(runs);
}

// The background's tiles serve from trailZoom up, and those of trails below.
const pathLayers = (colour) =>
  [
    ["map-paths-low", "map-trails", { maxzoom: trailZoom }],
    ["map-paths", "openmaptiles", { minzoom: trailZoom }],
  ].map(([id, source, zooms]) => ({
    id,
    type: "line",
    source,
    "source-layer": "transportation",
    ...zooms,
    filter: ["all", ["==", ["geometry-type"], "LineString"], ["match", ["get", "class"], ["path", "track"], true, false]],
    paint: {
      "line-color": colour,
      "line-width": ["interpolate", ["linear"], ["zoom"], 11, 0.7, 14, 1.4, 18, 3],
      "line-dasharray": [3, 1.2],
    },
  }));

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

const runPaint = (c) => ({ "line-color": ["coalesce", ["get", "colour"], c.track], "line-width": stretchWidth(1), "line-opacity": ["case", ["get", "dimmed"], 0.22, ["get", "faded"], 0.3, 1] });

// While a drag is drawn FADED, the legs it would change stand back. Round
// ends would lie over each other there and show as beads.
const lineLayers = (c, faded, dimming) => [
  { id: "map-line-casing", type: "line", source: "map-whole", layout: round, paint: { "line-color": c.casing, "line-width": stretchWidth(1.8), "line-opacity": ["case", ["get", "faded"], 0.5, 1] } },
  {
    id: "map-line",
    type: "line",
    source: "map-runs",
    filter: ["!", ["get", "dashed"]],
    layout: { "line-join": "round", "line-cap": faded || dimming ? "butt" : "round" },
    paint: runPaint(c),
  },
  { id: "map-line-dashed", type: "line", source: "map-runs", filter: ["get", "dashed"], layout: { "line-join": "round" }, paint: { ...runPaint(c), "line-dasharray": [1.6, 1.1] } },
  { id: "map-tail", type: "line", source: "map-stretches", filter: ["==", ["get", "state"], "tail"], paint: { "line-color": c.track, "line-width": width(0.6), "line-dasharray": [2, 1.5] } },
  { id: "map-waiting", type: "line", source: "map-stretches", filter: ["==", ["get", "state"], "waiting"], paint: { "line-color": c.track, "line-width": stretchWidth(0.75), "line-dasharray": [1.5, 1.2] } },
  { id: "map-failed-casing", type: "line", source: "map-stretches", filter: ["==", ["get", "state"], "failed"], paint: { "line-color": c.casing, "line-width": stretchWidth(1.5) } },
  { id: "map-failed", type: "line", source: "map-stretches", filter: ["==", ["get", "state"], "failed"], paint: { "line-color": c.failed, "line-width": stretchWidth(0.75) } },
];

const arrowLayer = {
  id: "map-arrows",
  type: "symbol",
  source: "map-arrowed",
  layout: {
    "icon-image": "map-arrow",
    "icon-rotate": ["get", "turn"],
    "icon-rotation-alignment": "map",
    "icon-allow-overlap": true,
    "icon-ignore-placement": true,
  },
};

// A picture rather than a letter, so that it needs no fonts from the
// background.
function arrowImage(c) {
  const scale = 4;
  const size = 16;
  const canvas = new OffscreenCanvas(size * scale, size * scale);
  const pen = canvas.getContext("2d", { willReadFrequently: true });
  pen.scale(scale, scale);
  pen.lineCap = "round";
  pen.lineJoin = "round";
  for (const [wide, colour] of [[5, c.casing], [2, c.text]]) {
    pen.beginPath();
    pen.moveTo(5.75, 4);
    pen.lineTo(9.75, 8);
    pen.lineTo(5.75, 12);
    pen.lineWidth = wide;
    pen.strokeStyle = colour;
    pen.stroke();
  }
  return pen.getImageData(0, 0, size * scale, size * scale);
}

const boxAt = (at, w, h = w) => ({ x: at.x - w / 2, y: at.y - h / 2, w, h });

const overlaps = (a, b, gap = 0) => a.x - gap < b.x + b.w && a.x + a.w + gap > b.x && a.y - gap < b.y + b.h && a.y + a.h + gap > b.y;

function traced(points) {
  const along = [0];
  for (let i = 1; i < points.length; i++) along.push(along[i - 1] + Math.hypot(points[i].x - points[i - 1].x, points[i].y - points[i - 1].y));
  const length = along.at(-1);
  const at = (d) => {
    let low = 1;
    let high = points.length - 1;
    while (low < high) {
      const middle = (low + high) >> 1;
      if (along[middle] < d) low = middle + 1;
      else high = middle;
    }
    const a = points[low - 1];
    const b = points[low] ?? a;
    const share = Math.min(1, Math.max(0, (d - along[low - 1]) / (along[low] - along[low - 1] || 1)));
    return { x: a.x + (b.x - a.x) * share, y: a.y + (b.y - a.y) * share };
  };
  const heading = (d, span) => {
    const a = at(Math.max(0, d - span));
    const b = at(Math.min(length, d + span));
    return Math.atan2(b.y - a.y, b.x - a.x);
  };
  return { points, along, length, at, heading };
}

function samplesOf(traces, wide, high) {
  const samples = [];
  for (const { points, along } of traces) {
    for (let i = 1; i < points.length; i++) {
      const a = points[i - 1];
      const b = points[i];
      if (Math.max(a.x, b.x) < 0 || Math.min(a.x, b.x) > wide || Math.max(a.y, b.y) < 0 || Math.min(a.y, b.y) > high) continue;
      const count = Math.max(1, Math.ceil((along[i] - along[i - 1]) / 4));
      for (let j = 0; j < count; j++) {
        samples.push({ x: a.x + ((b.x - a.x) * j) / count, y: a.y + ((b.y - a.y) * j) / count, d: along[i - 1] + ((along[i] - along[i - 1]) * j) / count });
      }
    }
  }
  return samples;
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
function styleOf({ background, data, c, asked: { shares, stretch } = {}, ground = "", backgrounds = [], layers = [], stretches = [], brought = "", preview = [], changed = () => false, terrain = null, shown = [], units = "metric", arrows = null }) {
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
  // The faded casing goes first, under the casing of what stays.
  const done = stretches.filter((stretched) => stretched.properties.state === "done");
  // A casing under a dashed line would fill its gaps.
  const solid = done.filter((one) => !one.properties.dashed);
  const whole = [true, false].flatMap((faded) => joined(solid.filter((one) => changed(one.properties) === faded)).map((line) => feature("LineString", line, { faded })));
  return {
    version: 8,
    ...(background?.glyphs ? { glyphs: background.glyphs } : {}),
    ...(background?.sprite ? { sprite: background.sprite } : {}),
    sources: {
      ...background?.sources,
      ...(openmaptiles ? { "map-trails": trailSource(openmaptiles.url ?? openmaptiles.tiles[0]) } : {}),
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
      "map-whole": source(collection(whole)),
      "map-runs": source(runsOf(stretches, brought === "", changed)),
      "map-arrowed": source(collection(arrows ?? [])),
      "map-drag": source(collection(preview)),
    },
    layers: [
      { id: "map-land", type: "background", paint: { "background-color": c.land } },
      ...(picture ? [{ id: "map-imagery", type: "raster", source: "map-imagery" }] : fills.slice(0, split)),
      ...(shading ? [{ id: "map-shading", type: "hillshade", source: "map-heights", paint: { "hillshade-shadow-color": c.shadow, "hillshade-highlight-color": c.sun, "hillshade-accent-color": c.shadow, "hillshade-exaggeration": 0.35 } }] : []),
      ...(contours ? contourLayers(c, contourColour, halo).slice(0, 1) : []),
      ...(picture ? [] : fills.slice(split)),
      ...(openmaptiles ? pathLayers(aerial ? c.aerialText : c.path) : []),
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
      ...(stretches.length ? lineLayers(c, preview.length > 0, brought !== "") : []),
      ...(arrows ? [arrowLayer] : []),
      { id: "map-drag-casing", type: "line", source: "map-drag", layout: round, paint: { "line-color": c.casing, "line-width": 5 } },
      { id: "map-drag", type: "line", source: "map-drag", paint: { "line-color": c.track, "line-width": 2.5, "line-dasharray": [2.4, 1.6] } },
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
    pan: json.default(() => []),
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
    unfolded: string.default(""),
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
    let changing;
    // Whether the dashed lines are those of another order of the points.
    let ordered = false;
    // The credits fill in as the sources load, after the names were placed.
    const creditsSized = new ResizeObserver(() => thin());
    let press = null;
    // Set where a press has been dealt with, so the click that follows it
    // is nobody's.
    let swallow = false;
    let touched = false;
    let undrawn = false;
    let marks = [];
    let chevrons = [];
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
    let pointsPlaced = null;
    let dot = null;
    let camera = null;
    let panned = null;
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
          brought: props.out,
          preview,
          changed: changing,
          terrain,
          shown: props.terrain,
          units: props.units,
          arrows: props.details.includes("arrows") ? chevrons : null,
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
      const compact = canvas.clientWidth <= narrowMap;
      if (attribution && (!credited || attribution.options.compact !== compact)) {
        map.removeControl(attribution);
        attribution = null;
      }
      if (credited && !attribution) {
        attribution = new lib.AttributionControl({ compact });
        map.addControl(attribution, "bottom-right");
        // MapLibre opens compact credits when it first makes them compact,
        // which it leaves alone where they are already.
        if (compact) {
          const credits = canvas.querySelector(".maplibregl-ctrl-attrib");
          credits.classList.add("maplibregl-compact");
          credits.classList.remove("maplibregl-compact-show");
          credits.removeAttribute("open");
        }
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
      // A tail is no line to press or to pull a point out of.
      pieces = given.filter((feature) => feature.properties.state !== "tail").map((feature) => ({ feature, xy: onSquare(feature.geometry.coordinates) }));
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
            dashed: one.properties.dashed === true,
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
      undrawn = true;
      thin();
      paint();
      say();
      map.triggerRepaint();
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
      thin();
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

    const controls = () => {
      const from = canvas.getBoundingClientRect();
      const around = host.closest(".map-place") ?? host.parentElement;
      return [...around.querySelectorAll(".map-switch-group, .map-group, .map-controls > *, .maplibregl-ctrl")]
        .map((control) => control.getBoundingClientRect())
        .filter((box) => box.width)
        .map((box) => ({ x: box.x - from.x, y: box.y - from.y, w: box.width, h: box.height }));
    };

    const inside = (at, margin) => at.x >= margin && at.y >= margin && at.x <= canvas.clientWidth - margin && at.y <= canvas.clientHeight - margin;

    const covered = (samples, box) => samples.filter((p) => p.x > box.x - 2 && p.x < box.x + box.w + 2 && p.y > box.y - 1 && p.y < box.y + box.h + 1).length;

    // Of eight places round a point, the first that covers least of the line
    // and nothing else. Returns the box taken, or null where the name has no
    // room and NEEDED is false.
    const placeName = (marker, samples, taken, needed) => {
      const pin = marker.getElement();
      const name = pin.querySelector(".map-pin-name");
      const at = map.project(marker.getLngLat());
      const { offsetWidth: w, offsetHeight: h } = name;
      const half = pin.offsetWidth / 2;
      const off = half + 5;
      const places = [[off, -h / 2], [-off - w, -h / 2], [-w / 2, -off - h], [-w / 2, off], [half - w, -off - h], [half - w, off], [-half, -off - h], [-half, off]];
      const best = places
        .map(([x, y], i) => {
          const box = { x: at.x + x, y: at.y + y, w, h };
          const out = box.x < 6 || box.y < 6 || box.x + w > canvas.clientWidth - 6 || box.y + h > canvas.clientHeight - 6;
          const clash = out || taken.some((other) => overlaps(box, other, 2));
          // A name that must show overlaps something rather than leave the map.
          return { x, y, box, clash, cost: i * 1.5 + covered(samples, box) * 2 + (clash ? 999 : 0) + (out ? 999 : 0) };
        })
        .sort((a, b) => a.cost - b.cost)[0];
      name.style.setProperty("--map-name-x", `${Math.round(best.x)}px`);
      name.style.setProperty("--map-name-y", `${Math.round(best.y)}px`);
      const shown = needed || !best.clash;
      pin.toggleAttribute("data-unnamed", !shown);
      return shown ? best.box : null;
    };

    const markDistance = (place, trace, d, text, samples, taken) => {
      const at = trace.at(d);
      if (!inside(at, 8) || taken.some((other) => overlaps(boxAt(at, 12), other, 3))) return;
      const figure = element("map-distance", text);
      canvas.append(figure);
      const { offsetWidth: w, offsetHeight: h } = figure;
      figure.remove();
      const turn = trace.heading(d, 10);
      const best = [1, -1]
        .map((side) => {
          const nx = -Math.sin(turn) * side;
          const ny = Math.cos(turn) * side;
          const off = 10 + (Math.abs(nx) * w) / 2 + (Math.abs(ny) * h) / 2;
          const box = boxAt({ x: at.x + nx * off, y: at.y + ny * off }, w, h);
          const cost = covered(samples, box) * 2 + (taken.some((other) => overlaps(box, other, 2)) ? 999 : 0);
          return { box, cost, off: [Math.round(nx * off), Math.round(ny * off)], tick: [nx * 6, ny * 6] };
        })
        .sort((a, b) => a.cost - b.cost)[0];
      if (best.cost > 20) return;
      const tick = new lib.Marker({ element: element("map-tick"), offset: best.tick, rotation: (turn * 180) / Math.PI });
      marks.push(tick.setLngLat(place).addTo(map), new lib.Marker({ element: figure, offset: best.off }).setLngLat(place).addTo(map));
      taken.push(best.box, boxAt(at, 14));
    };

    // Round distances along the lines, left out where a stretch is not worked
    // out, since no distance past it is known.
    const markDistances = (lines, traces, samples, taken) => {
      const unit = unitLength[props.units];
      const total = lines.reduce((sum, line) => sum + metresAlong(line), 0) / unit;
      const pixels = traces.reduce((sum, trace) => sum + trace.length, 0);
      const every = [1, 2, 5, 10, 20, 50, 100, 200].find((step) => (step * pixels) / total >= distanceSpacing) ?? 500;
      let next = every;
      let along = 0;
      lines.forEach((line, n) => {
        const trace = traces[n];
        for (let i = 1; i < line.length; i++) {
          const step = metresBetween(line[i - 1], line[i]) / unit;
          while (along + step >= next && next < total - 0.2) {
            const share = step ? (next - along) / step : 0;
            const place = [line[i - 1][0] + (line[i][0] - line[i - 1][0]) * share, line[i - 1][1] + (line[i][1] - line[i - 1][1]) * share];
            const d = trace.along[i - 1] + (trace.along[i] - trace.along[i - 1]) * share;
            markDistance(place, trace, d, `${next} ${props.units === "imperial" ? "mi" : "km"}`, samples, taken);
            next += every;
          }
          along += step;
        }
      });
    };

    // Chevrons in the line where it runs straight, so that none points off it
    // at a bend, and not where it lies on itself, which would point two ways.
    const chevronsOf = (traces, samples, taken) => {
      const found = [];
      const spots = [];
      for (const trace of traces) {
        for (let d = 48; d < trace.length - 24; ) {
          const at = trace.at(d);
          const turn = inside(at, 0) && trace.heading(d, 12);
          const fits =
            turn !== false &&
            [-12, -9, -6, -3, 3, 6, 9, 12].every((k) => {
              const near = trace.at(Math.max(0, d + k));
              return Math.abs((near.y - at.y) * Math.cos(turn) - (near.x - at.x) * Math.sin(turn)) < 1.25;
            }) &&
            !taken.some((other) => overlaps(boxAt(at, 14), other, 4)) &&
            !spots.some((other) => Math.hypot(other.x - at.x, other.y - at.y) < 40) &&
            !samples.some((other) => Math.abs(other.d - d) >= 30 && Math.hypot(other.x - at.x, other.y - at.y) < 6);
          if (!fits) {
            d += 6;
            continue;
          }
          spots.push(at);
          found.push(feature("Point", map.unproject([at.x, at.y]).toArray(), { turn: (turn * 180) / Math.PI }));
          d += chevronSpacing;
        }
      }
      return found;
    };

    // The names first, then the distances, then the chevrons, each keeping
    // off what came before. The point pointed at says more, placed last, so
    // that pointing moves nothing else.
    const arrange = () => {
      for (const mark of marks) mark.remove();
      marks = [];
      const pins = points.filter((marker) => marker.pinned);
      // A distance shown before its line would point at nothing.
      const done = !undrawn && given.every((one) => one.properties.state === null || one.properties.state === "tail");
      const lines = (given.length ? joined(given.filter((one) => one.properties.state === null)) : data.runs).filter((line) => line.length > 1);
      const traces = lines.map((line) => traced(line.map((place) => map.project(place))));
      const samples = samplesOf(traces, canvas.clientWidth, canvas.clientHeight);
      const taken = [...controls(), ...pins.map((marker) => boxAt(map.project(marker.getLngLat()), marker.getElement().offsetWidth, marker.getElement().offsetHeight))];
      const chosen = (marker) => marker.getElement().hasAttribute("data-current");
      const names = new Map();
      for (const marker of [...pins].sort((a, b) => Number(chosen(b)) - Number(chosen(a)))) {
        const name = marker.getElement().querySelector(".map-pin-name");
        name.textContent = marker.name ?? "";
        if (!marker.name) {
          marker.getElement().setAttribute("data-unnamed", "");
          continue;
        }
        const box = placeName(marker, samples, taken, chosen(marker));
        if (box) {
          names.set(marker, box);
          taken.push(box);
        }
      }
      // While a point or the line is in hand, what would change says nothing.
      const still = !press?.dragging && !ordered;
      if (still && done && props.details.includes("distances")) markDistances(lines, traces, samples, taken);
      chevrons = still && props.details.includes("arrows") ? chevronsOf(traces, samples, taken) : [];
      map.getSource("map-arrowed")?.setData(collection(chevrons));
      const pointedAt = pins.find((marker) => marker.getElement().hasAttribute("data-pointed"));
      if (pointedAt && still && pointedAt.key !== undefined && (!pointedAt.name || has("drag"))) {
        const name = pointedAt.getElement().querySelector(".map-pin-name");
        name.textContent = pointedAt.name ?? pointedAt.text;
        if (has("drag")) name.append(Object.assign(document.createElement("small"), { textContent: "drag to move" }));
        placeName(pointedAt, samples, taken.filter((box) => box !== names.get(pointedAt)), true);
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
      switches.replaceChildren(
        ...(grounded ? [group(...choices.map(([name, label]) => button({ ground: name }, label, name, ground() === name)))] : []),
        ...(terrainButtons.length ? [group(...terrainButtons)] : []),
        ...(layers.length ? [group(...layers.map((layer) => button({ layer: layer.name }, layer.label, layer.name, props.shown.includes(layer.name))))] : []),
        ...(entries.length ? [group(...entries)] : []),
      );
    };
    switches.addEventListener("click", (event) => {
      const b = event.target.closest("button");
      if (b) host.dispatchEvent(new CustomEvent("map-switch", { bubbles: true, detail: { ...b.dataset } }));
    });

    const followSelected = () => {
      const key = props.selected[0];
      for (const marker of points) marker.getElement().toggleAttribute("data-current", key !== undefined && marker.key === key);
      thin();
    };

    // Rows elsewhere on the page name a point by data-map-point, so that
    // one pointed at is outlined with its point, with no round trip to Tuna
    // and nothing set on what the server drew.
    const outlines = document.createElement("style");
    host.append(outlines);
    let outlined = null;
    const markPointed = () => {
      for (const marker of points) marker.getElement().toggleAttribute("data-pointed", outlined !== null && String(marker.key) === outlined);
    };
    const outline = (key) => {
      if (key === outlined) return;
      outlined = key;
      markPointed();
      if (points.some((marker) => marker.pinned)) arrange();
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
      // A drag in hand names points by their keys, which may now mean others.
      const placed = JSON.stringify(props.points.map(([longitude, latitude, , key, , , ...place]) => [key, ...(place.length ? place : [longitude, latitude])]));
      if (placed !== pointsPlaced) {
        pointsPlaced = placed;
        cancelPress();
        host.dispatchEvent(new CustomEvent("map-points", { bubbles: true }));
      }
      if (ordered) {
        ordered = false;
        preview = [];
        changing = undefined;
        const page = asked.get(host.id);
        delete page?.order;
        delete page?.held;
        paint();
      }
      const old = Map.groupBy(points, (marker) => marker.point);
      points = props.points.map((given) => {
        const point = JSON.stringify(given);
        const same = old.get(point)?.pop();
        if (same) return same;
        const [longitude, latitude, text, key, name, look] = given;
        const pinned = given.length > 4;
        const label = element(pinned ? "map-point map-pin" : "map-point", pinned ? "" : text);
        if (key !== undefined) label.dataset.mapPoint = key;
        if (pinned) {
          label.dataset.look = look;
          // A mark is a shape, so its text is only what it is called.
          label.setAttribute("role", "img");
          label.setAttribute("aria-label", text);
          label.append(element("map-reach"), element("map-pin-name"));
        }
        const marker = new lib.Marker({ element: label }).setLngLat([longitude, latitude]).addTo(map);
        marker.point = point;
        marker.key = key;
        marker.pinned = pinned;
        marker.name = name;
        marker.text = text;
        marker.look = look;
        marker.given = [longitude, latitude];
        return marker;
      });
      for (const markers of old.values()) for (const marker of markers) marker.remove();
      markPointed();
      thin();
    };

    // Labels would lie over each other, so one without room at this zoom,
    // beside a track's ends and the labels before it, is drawn as a dot. The
    // selected point's label comes first and always shows.
    const thin = () => {
      const pins = points.filter((marker) => marker.pinned);
      const stood = pins.map((marker) => map.project(marker.getLngLat()));
      pins.forEach((marker, i) => {
        const near = stood.some((other, j) => j !== i && Math.hypot(other.x - stood[i].x, other.y - stood[i].y) < crowded);
        marker.getElement().toggleAttribute("data-small", near && marker.look === "way");
      });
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
      arrange();
    };

    const followMarker = () => {
      const { place, unsure } = wanted();
      const at = place ?? (props.marker.length ? props.marker : null);
      dot.getElement().toggleAttribute("data-unsure", Boolean(unsure));
      dot.getElement().toggleAttribute("data-passing", Boolean(place));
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
      const side = Math.min(56, canvas.clientWidth / 11);
      const padding = props.buttons.length
        ? { top: 72, bottom: 44, left: side, right: canvas.clientWidth <= narrowMap ? 70 : side }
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

    // The page may have resized the map, as it does drawing what is under
    // it, before MapLibre has looked.
    const measure = () => {
      const drawn = map.getCanvas();
      if (drawn.clientWidth !== canvas.clientWidth || drawn.clientHeight !== canvas.clientHeight) map.resize();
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
        // A fit to the map's old size is not redone.
        measure();
        if (next.fit) fit(first ? 0 : 200);
        else if (next.box) pendingBox = fitBox(next.box, first ? 0 : 200) ? null : next.box;
        else map.easeTo({ center: next.center, zoom: next.zoom, duration: first ? 0 : 200 }, notByHand);
      } else if (box !== bounds) {
        bounds = box;
        if (next.fit && (props.follows || !fitted)) fit(0);
      }
    };

    // A page that has just drawn the map has not seen what the pan was for.
    const followPan = () => {
      const [n = 0, ...place] = props.pan;
      if (n === panned) return;
      const first = panned === null;
      panned = n;
      if (first || !n || handMoving) return;
      measure();
      if (!map.getBounds().contains(place)) map.easeTo({ center: place, duration: 250 }, { ...notByHand, pan: true });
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
        changing = undefined;
        handle.remove();
        paint();
        thin();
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
      switches.toggleAttribute("data-open", props.unfolded === "yes");
      followScale();
      followGestures();
      followCamera();
      followPan();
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
      "unfolded",
      "bounds",
      "points",
      "selected",
      "marker",
      "camera",
      "pan",
      "ground",
      "switches",
      "layers",
      "shown",
      "titles",
      "units",
    );

    const followOrder = () => {
      const { order, held } = asked.get(host.id) ?? {};
      for (const marker of points) marker.getElement().toggleAttribute("data-dragged", Boolean(order) && marker.key === held);
      preview = [];
      changing = undefined;
      ordered = Boolean(order);
      if (order) {
        // A loop ends where it starts, at a point with no mark of its own.
        const placeOf = (key) => (markerOf(key) ?? markerOf(order[0]))?.given;
        const legs = order.slice(1).map((to, i) => [order[i], to]);
        const joins = new Set(given.map(({ properties: { from, to } }) => `${from} ${to}`));
        const stays = ([from, to]) => joins.has(`${from} ${to}`) && (markerOf(to) || order[0] === 0);
        preview = legs.filter((leg) => !stays(leg)).map(([from, to]) => feature("LineString", [placeOf(from), placeOf(to)]));
        const kept = new Set(legs.filter(stays).map(([from, to]) => `${from} ${to}`));
        changing = ({ from, to }) => !kept.has(`${from} ${to}`);
      }
      paint();
      thin();
    };

    followers.set(host.id, (changed) => {
      if (!map) return;
      if (changed.includes("order")) followOrder();
      else if (changed.includes("place")) followMarker();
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
        // A loop ends where it starts, at a point with no mark of its own.
        const closes = marker.look === "both" && to !== null && !markerOf(to);
        if ((to === marker.key || closes) && from !== null && !found.has(from)) found.set(from, endOf(from, geometry.coordinates[0]));
      }
      return [...found.values()];
    };

    // The dashed lines stand in for these legs alone; the rest stays as it is.
    const changedBy = ({ marker, hit }) => ({ from, to }) =>
      hit ? from === hit.from && to === hit.to : from === marker.key || to === marker.key || (marker.look === "both" && to !== null && !markerOf(to));

    const showPreview = () => {
      map.getSource("map-drag")?.setData(collection(preview));
    };

    const endPress = () => {
      press = null;
      window.removeEventListener("pointermove", dragged, true);
      window.removeEventListener("pointerup", released, true);
      window.removeEventListener("pointercancel", cancelPress, true);
      window.removeEventListener("pointerdown", pressedElsewhere, true);
      window.removeEventListener("keydown", abandoned, true);
      canvas.removeAttribute("data-dragging");
      for (const marker of points) marker.getElement().removeAttribute("data-dragged");
      handle.getElement().removeAttribute("data-dragged");
    };

    function cancelPress() {
      if (!press) return;
      const { dragging, marker } = press;
      endPress();
      if (!dragging) return;
      // The button may still be down, and its release would press what is
      // under it.
      swallow = true;
      if (marker) (markerOf(marker.key) ?? marker).setLngLat(marker.given);
      handle.remove();
      preview = [];
      changing = undefined;
      paint();
      thin();
    }

    // A second finger, wherever it lands; one on the map is the host's to see.
    function pressedElsewhere(event) {
      if (!host.contains(event.target)) cancelPress();
    }

    // A drag's Escape or C-g is not Tuna's: taken at the window as the event
    // goes down, which is before keys and views listen.
    function abandoned(event) {
      const quits = event.key === "Escape" || (event.key === "g" && event.ctrlKey && !event.altKey && !event.metaKey);
      if (!quits || !press?.dragging) return;
      event.preventDefault();
      event.stopImmediatePropagation();
      cancelPress();
    }

    function dragged(event) {
      if (!press || event.pointerId !== press.id) return;
      const starts = !press.dragging;
      if (starts && Math.hypot(event.clientX - press.x, event.clientY - press.y) <= dragAfter[press.pointer]) return;
      press.dragging = true;
      // A release outside the window sends no pointerup.
      if (press.pointer === "mouse" && event.buttons === 0) return cancelPress();
      const at = map.unproject(pointerAt(event)).wrap();
      press.place = [at.lng, at.lat];
      // A screen may have drawn the point's marker anew.
      const inHand = press.marker ? (markerOf(press.marker.key) ?? press.marker) : handle;
      inHand.setLngLat(at);
      if (!press.marker) handle.addTo(map);
      inHand.getElement().setAttribute("data-dragged", "");
      canvas.setAttribute("data-dragging", "");
      preview = neighbours(press).map((from) => feature("LineString", [from, press.place]));
      if (starts) {
        changing = changedBy(press);
        paint();
        thin();
      } else showPreview();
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
      // Let go off the map, on what floats over it, or where it was taken hold
      // of, what was in hand goes back.
      const [x, y] = pointerAt(event);
      const under = document.elementFromPoint(event.clientX, event.clientY);
      const off = x < 0 || y < 0 || x > canvas.clientWidth || y > canvas.clientHeight
        || !host.contains(under) || under.closest(".map-switches, .maplibregl-ctrl") !== null;
      if (done.dragging && (off || Math.hypot(event.clientX - done.x, event.clientY - done.y) <= dragAfter[done.pointer])) return cancelPress();
      endPress();
      swallow = true;
      if (!done.dragging) return done.marker ? pressPoint(event, done.marker.key) : pressLine(event, done.hit);
      tellOf("map-drag", done.marker ? { key: done.marker.key, place: done.place } : { line: true, from: done.hit.from, to: done.hit.to, place: done.place });
    }

    const pressable = (target) => !target.closest("a, button, summary, .map-switches, .map-distance, .maplibregl-ctrl");

    // What the background writes at a place: a peak, a trailhead or a town,
    // and not a road, whose name runs along a line.
    const nameAt = (at) => {
      const around = [[at[0] - 4, at[1] - 4], [at[0] + 4, at[1] + 4]];
      const found = map.queryRenderedFeatures(around).find((one) => one.layer.type === "symbol" && one.geometry.type === "Point" && (one.properties["name:latin"] || one.properties.name));
      return found ? (found.properties["name:latin"] || found.properties.name) : null;
    };

    // The point a press is on. The areas to grab of pins that stand close
    // lie over each other, so of those the nearest is meant.
    const markerUnder = (event) => {
      const label = event.target.closest(".map-point[data-map-point]");
      if (!label) return undefined;
      if (!label.classList.contains("map-pin")) return points.find((marker) => marker.getElement() === label);
      const [x, y] = pointerAt(event);
      const from = (marker) => {
        const at = map.project(marker.getLngLat());
        return Math.hypot(at.x - x, at.y - y);
      };
      return points.filter((marker) => marker.pinned && marker.key !== undefined).reduce((a, b) => (from(b) < from(a) ? b : a));
    };

    host.addEventListener(
      "pointerdown",
      (event) => {
        swallow = false;
        // A second finger makes it the map's own pinch.
        if (press) return cancelPress();
        if (!map || !has("drag") || event.button !== 0 || !event.isPrimary || !pressable(event.target)) return;
        const marker = markerUnder(event);
        const hit = !marker && hitLine(pointerAt(event), reach[event.pointerType] ?? reach.mouse);
        if (!marker && !hit) return;
        press = { id: event.pointerId, pointer: event.pointerType in reach ? event.pointerType : "mouse", x: event.clientX, y: event.clientY, marker, hit, dragging: false };
        window.addEventListener("pointermove", dragged, true);
        window.addEventListener("pointerup", released, true);
        window.addEventListener("pointercancel", cancelPress, true);
        window.addEventListener("pointerdown", pressedElsewhere, true);
        window.addEventListener("keydown", abandoned, true);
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
      touched = event.pointerType === "touch";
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
      const marker = markerUnder(event);
      const hit = !marker && hitLine(pointerAt(event), event.isTrusted ? reach.mouse : reach.touch);
      const at = map.unproject(pointerAt(event)).wrap();
      const what = marker ? { key: marker.key } : hit ? { line: true, from: hit.from, to: hit.to } : { name: nameAt(pointerAt(event)) };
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
      const marker = markerUnder(event);
      if (marker) return pressPoint(event, marker.key);
      if (!has("press")) return clickBuffer(event, false);
      const hit = hitLine(pointerAt(event), reach[event.pointerType] ?? reach.mouse);
      if (hit) return pressLine(event, hit);
      const at = map.unproject(pointerAt(event)).wrap();
      clickBuffer(event, true);
      tellOf("map-press", { place: [at.lng, at.lat], mods: held(event), spot: spotAt(event), name: nameAt(pointerAt(event)) });
    });

    cleanup(() => {
      disposed = true;
      scheme.removeEventListener("change", recolour);
      document.removeEventListener("load", loaded, true);
      window.removeEventListener("online", online);
      document.removeEventListener("mouseover", over);
      followers.delete(host.id);
      cancelPress();
      creditsSized.disconnect();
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
          if (!map.hasImage("map-arrow")) map.addImage("map-arrow", arrowImage(colours), { pixelRatio: 4 });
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
          thin();
          // A hand cuts the component's own move off, whose end is not the
          // end of the hand's.
          // A pan of a map that is not fitted moves its camera, as a hand's
          // move does, or the next zoom would go back to where it was.
          if (event.byComponent) return void tell(Boolean(event.pan) && !props.camera.fit);
          tell(handMoving);
          handMoving = false;
        });
        let { clientWidth: width, clientHeight: height } = canvas;
        map.on("resize", () => {
          // MapLibre announces a resize outside a movement as a move too,
          // which no hand makes.
          if (!map.isMoving()) handMoving = false;
          // MapLibre keeps the middle, so a question opening under the map
          // would shift all that is on it.
          const lower = canvas.clientWidth === width && height && canvas.clientHeight ? (canvas.clientHeight - height) / 2 : 0;
          ({ clientWidth: width, clientHeight: height } = canvas);
          if (!handMoving) {
            if (props.camera.fit && (props.follows || !fitted)) fit(0);
            else if (pendingBox && fitBox(pendingBox, 0)) pendingBox = null;
            else if (lower) map.panBy([0, lower], { duration: 0 }, notByHand);
          }
          // MapLibre calls a control's resize listener though an earlier one
          // removed it, so the credits are replaced after the event.
          queueMicrotask(() => {
            if (disposed) return;
            attribute();
            thin();
          });
        });
        map.on("render", () => {
          if (!undrawn || !map.getSource("map-runs") || !map.isSourceLoaded("map-runs")) return;
          undrawn = false;
          thin();
        });
        // A finger's tap has no pointer that moves on, so on a map that
        // takes the tap as a press it points at nothing.
        const pointUnder = (event) => point(touched && has("press") ? null : nearest(event.point));
        map.on("mousemove", (event) => {
          pointUnder(event);
          if (press || !has("drag")) return;
          const onMark = event.originalEvent.target.closest(".map-point, .map-distance");
          const hit = onMark ? null : hitLine([event.point.x, event.point.y], reach.mouse);
          canvas.toggleAttribute("data-grab", Boolean(hit));
          if (hit) handle.setLngLat(hit.place).addTo(map);
          else handle.remove();
        });
        map.on("click", pointUnder);
        map.on("mouseout", () => {
          point(null);
          if (!press) handle.remove();
        });
        creditsSized.observe(canvas.querySelector(".maplibregl-ctrl-bottom-right"));
        follow();
        tell(false);
        // Names and distances are measured, in a font that may come later.
        document.fonts.ready.then(() => {
          if (!disposed) thin();
        });
      },
      () => {
        library = null;
        if (!disposed) fail("The map could not be loaded");
      },
    );
  },
});
