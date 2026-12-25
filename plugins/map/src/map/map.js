import { rocket } from "datastar";
import { report } from "tuna";

const ground = "https://tiles.openfreemap.org/styles/positron";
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

const loadGround = () =>
  fetch(ground).then((answer) => {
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

function styleOf(background, data, c, { shares, stretch }) {
  const colour = ["coalesce", ["get", "colour"], c.track];
  const clear = stretch ? 0.5 : 1;
  const source = (geojson) => ({ type: "geojson", data: geojson });
  return {
    version: 8,
    ...(background?.glyphs ? { glyphs: background.glyphs } : {}),
    ...(background?.sprite ? { sprite: background.sprite } : {}),
    sources: {
      ...background?.sources,
      "map-lines": source(linesOf(data.runs, 0, Infinity, shares, c)),
      "map-stretch": source(stretch ? linesOf(data.runs, ...stretch, shares, c) : collection([])),
      "map-joins": source(data.joins),
      "map-ends": source(data.ends),
    },
    layers: [
      { id: "map-land", type: "background", paint: { "background-color": c.land } },
      ...(background ? recoloured(background.layers, c) : []),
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
  props: ({ json, bool, string }) => ({
    tracks: json.default(() => []),
    bounds: json.default(() => []),
    points: json.default(() => []),
    marker: json.default(() => []),
    camera: json.default(() => ({ n: 0, by: null, fit: true })),
    ground: bool,
    units: string.default("metric"),
  }),
  render: ({ html }) => html`<div class="map-canvas"></div><div class="map-note" role="status" hidden></div>`,
  onFirstRender: ({ host, props, observeProps, cleanup }) => {
    const canvas = host.querySelector(".map-canvas");
    const note = host.querySelector(".map-note");
    const number = Number(host.id.split("-").at(-1));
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

    const paint = () => {
      if (styleReady) map.setStyle(styleOf(background, data, colours, wanted()), { diff: true });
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
      if (background && !attribution) {
        attribution = new lib.AttributionControl({ compact: false });
        map.addControl(attribution, "bottom-right");
      } else if (!background && attribution) {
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
      if (backgroundState !== "off") return;
      backgroundState = "loading";
      loadGround().then(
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

    const followPoints = () => {
      const drawn = JSON.stringify(props.points);
      if (drawn === pointsDrawn) return;
      pointsDrawn = drawn;
      for (const marker of points) marker.remove();
      points = props.points.map(([longitude, latitude, text]) =>
        new lib.Marker({ element: element("map-point", text) }).setLngLat([longitude, latitude]).addTo(map),
      );
      thin();
    };

    // On a way taken twice the points would lie over each other, so those
    // without room at this zoom, beside a track's ends and the points
    // before them, are left out.
    const thin = () => {
      const kept = data.corners.map((corner) => ({ at: map.project(corner), half: 5 }));
      for (const marker of points) {
        const box = marker.getElement();
        box.hidden = false;
        const at = map.project(marker.getLngLat());
        const half = box.offsetWidth / 2;
        const free = kept.every((other) => Math.abs(other.at.x - at.x) > other.half + half + 2 || Math.abs(other.at.y - at.y) > other.half + box.offsetHeight / 2 + 2);
        box.hidden = !free;
        if (free) kept.push({ at, half });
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
      followScale();
      followCamera();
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
      "marker",
      "camera",
      "ground",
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
