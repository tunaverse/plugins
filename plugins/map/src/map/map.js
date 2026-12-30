import { rocket } from "datastar";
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

document.addEventListener("map-point-press", (e) => send({ type: "map-point", map: numberOf(e.target), key: e.detail.key }));
document.addEventListener("map-switch", (e) => send({ type: "map-switch", map: numberOf(e.target), ...e.detail }));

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
  path: ["--map-path", tone("stone", [0.74, 0.03, 70], [0.46, 0.02, 70])],
  text: ["--map-text", "var(--tuna-text)"],
  quiet: ["--map-quiet", "var(--tuna-text-muted)"],
  // Light on a dark halo in both themes, since imagery is neither.
  aerialText: ["--map-aerial-text", "oklch(from var(--tuna-gray-9) 0.99 0 0)"],
  aerialHalo: ["--map-aerial-halo", "oklch(from var(--tuna-gray-9) 0.2 0 0 / 0.75)"],
  halo: ["--map-halo", `var(--map-land, ${land})`],
  track: ["--map-track-color", "var(--tuna-accent)"],
  casing: ["--map-casing-color", "var(--tuna-surface)"],
};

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
    .filter((layer) => layer.type !== "background" && !/shield/.test(layer.id))
    .map((layer) => {
      const paint = { ...layer.paint };
      const colour = colourOf(layer, c);
      if (layer.type === "fill") {
        paint["fill-color"] = colour;
        delete paint["fill-pattern"];
        if (paint["fill-outline-color"]) paint["fill-outline-color"] = c.edge;
      } else if (layer.type === "line") {
        paint["line-color"] = colour;
        if (layer.id === "highway_path") {
          paint["line-dasharray"] = [2, 1];
          paint["line-width"] = ["interpolate", ["linear"], ["zoom"], 12, 0.6, 15, 1.4, 20, 6];
        }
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

const shapeOf = (layer, c) => ({
  id: `map-layer-${layer.name}`,
  type: "fill",
  source: `map-layer-${layer.name}`,
  paint: {
    "fill-color": byProperty(layer, (paint) => c.layer(layer.name, paint.hue), "rgba(0, 0, 0, 0)"),
    "fill-opacity": byProperty(layer, (paint) => paint.opacity, 0),
  },
});

function styleOf(background, data, c, { shares, stretch }, ground = "", layers = []) {
  const colour = ["coalesce", ["get", "colour"], c.track];
  const clear = stretch ? 0.5 : 1;
  const source = (geojson) => ({ type: "geojson", data: geojson });
  const aerial = ground === "aerial";
  const under = background ? recoloured(background.layers, c) : [];
  const names = under.filter((layer) => layer.type === "symbol");
  return {
    version: 8,
    ...(background?.glyphs ? { glyphs: background.glyphs } : {}),
    ...(background?.sprite ? { sprite: background.sprite } : {}),
    sources: {
      ...background?.sources,
      ...(aerial ? { "map-imagery": { type: "raster", tileSize: 256, maxzoom: 19, ...imagery } } : {}),
      // MapLibre's worker resolves no relative address.
      ...Object.fromEntries(layers.map((layer) => [`map-layer-${layer.name}`, { ...source(new URL(layer.address, location.href).href), attribution: layer.credit }])),
      "map-lines": source(linesOf(data.runs, 0, Infinity, shares, c)),
      "map-stretch": source(stretch ? linesOf(data.runs, ...stretch, shares, c) : collection([])),
      "map-joins": source(data.joins),
      "map-ends": source(data.ends),
    },
    layers: [
      { id: "map-land", type: "background", paint: { "background-color": c.land } },
      ...(aerial ? [{ id: "map-imagery", type: "raster", source: "map-imagery" }] : under.filter((layer) => layer.type !== "symbol")),
      ...layers.map((layer) => shapeOf(layer, c)),
      ...(aerial ? names.map((layer) => ({ ...layer, paint: { ...layer.paint, "text-color": c.aerialText, "text-halo-color": c.aerialHalo } })) : names),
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
      note.textContent = trackFailed ? "The track could not be loaded" : backgroundState === "failed" ? "No background map" : "";
      note.hidden = note.textContent === "";
    };

    const wanted = () => asked.get(host.id) ?? {};

    const shownLayers = () => props.layers.filter((layer) => props.shown.includes(layer.name));

    const paint = () => {
      if (styleReady) map.setStyle(styleOf(background, data, colours, wanted(), props.ground, shownLayers()), { diff: true });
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
      const credited = background || props.ground === "aerial" || shownLayers().length > 0;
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

    const flatten = () => {
      const all = data.runs.flat();
      flat = new Float64Array(all.length * 2);
      all.forEach((coordinate, i) => {
        const at = lib.MercatorCoordinate.fromLngLat(coordinate);
        flat[2 * i] = at.x;
        flat[2 * i + 1] = at.y;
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

    let switched = null;
    const followSwitches = () => {
      const layers = props.layers;
      const drawn = JSON.stringify([props.switches, layers, props.shown, props.ground, props.titles]);
      if (drawn === switched) return;
      switched = drawn;
      switches.hidden = !props.switches;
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
      switches.replaceChildren(
        group(...grounds.map(([name, label]) => button({ ground: name }, label, name, props.ground === name))),
        ...(layers.length ? [group(...layers.map((layer) => button({ layer: layer.name }, layer.label, layer.name, props.shown.includes(layer.name))))] : []),
        ...(entries.length ? [group(...entries)] : []),
      );
    };
    switches.addEventListener("click", (event) => {
      const b = event.target.closest("button");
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
        const [longitude, latitude, text, key] = given;
        const label = element("map-point", text);
        if (key !== undefined) label.dataset.mapPoint = key;
        const marker = new lib.Marker({ element: label }).setLngLat([longitude, latitude]).addTo(map);
        marker.point = point;
        marker.key = key;
        return marker;
      });
      for (const markers of old.values()) for (const marker of markers) marker.remove();
      thin();
    };

    // Labels would lie over each other, so one without room at this zoom,
    // beside a track's ends and the labels before it, is drawn as a dot. The
    // selected point's label comes first and always shows.
    const thin = () => {
      const kept = data.corners.map((corner) => ({ at: map.project(corner), half: 5, high: 5 }));
      const boxes = points.map((marker) => marker.getElement());
      // Every size is read before any label is made a dot, as a read after a
      // write lays the page out again.
      for (const box of boxes) box.removeAttribute("data-dot");
      const sizes = boxes.map((box) => [box.offsetWidth / 2, box.offsetHeight / 2]);
      const current = boxes.findIndex((box) => box.hasAttribute("data-current"));
      const order = [...boxes.keys()];
      if (current > 0) order.unshift(...order.splice(current, 1));
      for (const i of order) {
        const at = map.project(points[i].getLngLat());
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

    const fit = (duration) => {
      if (canvas.clientWidth === 0 || canvas.clientHeight === 0) return;
      const box = props.bounds;
      if (!box.length) return void map.easeTo({ center: [0, 0], zoom: 0, duration: 0 }, notByHand);
      const [west, south, east, north] = box;
      const padding = Math.min(56, canvas.clientWidth / 9, canvas.clientHeight / 9);
      map.fitBounds([[west, south], [east, north]], { padding, maxZoom: 16, duration }, notByHand);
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
        if (next.fit) fit(first ? 0 : 200);
        else map.easeTo({ center: next.center, zoom: next.zoom, duration: first ? 0 : 200 }, notByHand);
      } else if (box !== bounds) {
        bounds = box;
        if (next.fit) fit(0);
      }
    };

    const tell = (hand) => {
      const centre = map.getCenter().wrap();
      const at = [centre.lng, Math.max(-90, Math.min(90, centre.lat))];
      const zoom = map.getZoom();
      const text = JSON.stringify([at, zoom]);
      if (!hand && text === reported) return;
      reported = text;
      report({ type: "map-camera", map: number, center: at, zoom, by: me, hand });
    };

    const follow = () => {
      if (!map) return;
      followTracks();
      followPoints();
      followMarker();
      followGround();
      followSwitches();
      followScale();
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
    };
    window.addEventListener("online", online);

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
      if (event.button !== 0 && !event.target.closest("a, button, summary")) return;
      event.stopPropagation();
      event.preventDefault();
    });
    host.addEventListener("click", (event) => {
      if (!event.isTrusted || event.detail !== 1 || !down) return;
      if (Math.hypot(event.clientX - down[0], event.clientY - down[1]) > clickDistance) return;
      if (event.target.closest("a, button, summary")) return;
      const label = event.target.closest(".map-point[data-map-point]");
      if (label) {
        const key = points.find((marker) => marker.getElement() === label)?.key;
        host.dispatchEvent(new CustomEvent("map-point-press", { bubbles: true, detail: { key } }));
        return;
      }
      const { clientX, clientY, screenX, screenY, ctrlKey, altKey, shiftKey, metaKey } = event;
      const press = { bubbles: true, cancelable: true, composed: true, view: window, detail: 1, button: 0,
                      clientX, clientY, screenX, screenY, ctrlKey, altKey, shiftKey, metaKey };
      host.dispatchEvent(new MouseEvent("mousedown", { ...press, buttons: 1 }));
      host.dispatchEvent(new MouseEvent("mouseup", { ...press, buttons: 0 }));
    });

    cleanup(() => {
      disposed = true;
      scheme.removeEventListener("change", recolour);
      document.removeEventListener("load", loaded, true);
      window.removeEventListener("online", online);
      document.removeEventListener("mouseover", over);
      followers.delete(host.id);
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
          style: styleOf(null, data, colours, wanted()),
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
        map.once("style.load", () => {
          styleReady = true;
          paint();
        });
        // A source of the background whose description cannot be had has
        // no tile; a tile missing alone is no loss of the background.
        map.on("error", (event) => {
          if (event.sourceId && !event.tile && background?.sources[event.sourceId]) failBackground();
          else console.warn(event.error);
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
          if (props.camera.fit && !handMoving) fit(0);
          followScale();
          thin();
        });
        map.on("zoomend", thin);
        map.on("mousemove", (event) => point(nearest(event.point)));
        map.on("click", (event) => point(nearest(event.point)));
        map.on("mouseout", () => point(null));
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
