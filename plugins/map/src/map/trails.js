// OpenFreeMap's tiles below zoom 13 hold hardly any path, so there a tile of
// trails is made of the paths of the zoom-13 tiles under it.

export const trailZoom = 13;
// Lower still, each tile would take 64 requests or more.
const leastZoom = 11;
const classes = ["path", "track"];
const scheme = "map-trails://";

export const trailSource = (address) => ({
  type: "vector",
  tiles: [`${scheme}{z}/{x}/{y}?${encodeURIComponent(address)}`],
  minzoom: leastZoom,
  maxzoom: trailZoom - 1,
});

// A style names its tiles' address, or the document that holds it.
const templates = new Map();

function templateOf(address) {
  if (address.includes("{z}")) return Promise.resolve(address);
  let found = templates.get(address);
  if (!found) {
    found = fetch(address)
      .then((answer) => {
        if (!answer.ok) throw new Error(`${answer.status}`);
        return answer.json();
      })
      .then((described) => described.tiles[0]);
    found.catch(() => templates.delete(address));
    templates.set(address, found);
  }
  return found;
}

function reader(bytes) {
  let at = 0;
  const number = () => {
    let n = 0;
    let shift = 1;
    let byte;
    do {
      byte = bytes[at++];
      n += (byte & 127) * shift;
      shift *= 128;
    } while (byte > 127);
    return n;
  };
  return {
    number,
    done: () => at >= bytes.length,
    take: (length) => bytes.subarray(at, (at += length)),
    rest: () => bytes.subarray(at),
  };
}

// A protocol buffer message's fields: each a number and a varint's value or
// a length-delimited field's bytes. A vector tile's fixed-width ones are
// values no trail has.
function* fields(bytes) {
  const r = reader(bytes);
  while (!r.done()) {
    const key = r.number();
    const number = Math.floor(key / 8);
    if (key % 8 === 0) yield [number, r.number()];
    else if (key % 8 === 2) yield [number, r.take(r.number())];
    else r.take(key % 8 === 1 ? 8 : 4);
  }
}

const decoder = new TextDecoder();
const encoder = new TextEncoder();

function pathsOf(tile) {
  for (const [, layer] of fields(tile)) {
    const parts = [...fields(layer)];
    const all = (wanted) => parts.filter(([number]) => number === wanted).map(([, part]) => part);
    if (decoder.decode(all(1)[0]) !== "transportation") continue;
    const key = all(3).map((name) => decoder.decode(name)).indexOf("class");
    const values = all(4).map((value) => {
      const text = [...fields(value)].find(([number]) => number === 1);
      return text && decoder.decode(text[1]);
    });
    const paths = all(2).flatMap((feature) => {
      const got = Object.fromEntries(fields(feature));
      // 2 is a line.
      if (got[3] !== 2 || !got[2]) return [];
      const tags = reader(got[2]);
      while (!tags.done()) {
        const [name, value] = [tags.number(), tags.number()];
        if (name !== key) continue;
        const kind = classes.indexOf(values[value]);
        return kind < 0 ? [] : [{ kind, geometry: got[4] }];
      }
      return [];
    });
    return { extent: all(5)[0] ?? 4096, paths };
  }
  return { extent: 4096, paths: [] };
}

function varint(n) {
  const bytes = [];
  for (; n > 127; n = Math.floor(n / 128)) bytes.push((n % 128) + 128);
  bytes.push(n);
  return bytes;
}

const numberField = (number, n) => [...varint(number * 8), ...varint(n)];
const bytesField = (number, bytes) => [...varint(number * 8 + 2), ...varint(bytes.length), ...bytes];
const signed = (n) => (n % 2 ? -(n + 1) / 2 : n / 2);
const unsigned = (n) => (n < 0 ? -2 * n - 1 : 2 * n);

// A line's first step is from the tile's corner and each later one from the
// step before, so moving the first moves the line.
function moved(geometry, right, down) {
  const r = reader(geometry);
  const command = r.number();
  const x = signed(r.number()) + right;
  const y = signed(r.number()) + down;
  return [...varint(command), ...varint(unsigned(x)), ...varint(unsigned(y)), ...r.rest()];
}

// One tile of the paths of the SIDE by SIDE tiles beneath it, whose extents
// laid side by side make its own.
function merged(beneath, side) {
  let extent = 4096;
  const features = [];
  for (const { column, row, bytes } of beneath) {
    const found = pathsOf(bytes);
    extent = found.extent;
    for (const { kind, geometry } of found.paths) {
      features.push(bytesField(2, [...bytesField(2, [0, kind]), ...numberField(3, 2), ...bytesField(4, moved(geometry, column * extent, row * extent))]));
    }
  }
  if (features.length === 0) return new ArrayBuffer(0);
  const layer = [
    ...numberField(15, 2),
    ...bytesField(1, encoder.encode("transportation")),
    ...features.flat(),
    ...bytesField(3, encoder.encode("class")),
    ...classes.flatMap((name) => bytesField(4, bytesField(1, encoder.encode(name)))),
    ...numberField(5, extent * side),
  ];
  return Uint8Array.from(bytesField(3, layer)).buffer;
}

// MapLibre's handler for the tiles of trailSource. A tile beneath that
// cannot be had leaves the others' paths drawn.
export async function trailTile({ url }, { signal }) {
  const [place, address] = url.slice(scheme.length).split("?");
  const [z, x, y] = place.split("/").map(Number);
  const template = await templateOf(decodeURIComponent(address));
  const side = 2 ** (trailZoom - z);
  const answers = await Promise.allSettled(
    Array.from({ length: side * side }, async (_, i) => {
      const column = i % side;
      const row = Math.floor(i / side);
      const beneath = template.replace("{z}", trailZoom).replace("{x}", x * side + column).replace("{y}", y * side + row);
      const answer = await fetch(beneath, { signal });
      if (!answer.ok) throw new Error(`${answer.status}`);
      return { column, row, bytes: new Uint8Array(await answer.arrayBuffer()) };
    }),
  );
  signal.throwIfAborted();
  const had = answers.filter((answer) => answer.status === "fulfilled").map((answer) => answer.value);
  if (had.length === 0) throw answers[0].reason;
  return { data: merged(had, side) };
}
