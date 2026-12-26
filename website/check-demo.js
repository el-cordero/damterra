// Called by check-demo.R. Repeats its cases with the code of the web site.
const fs = require("fs"), path = require("path"), zlib = require("zlib"), D = require("./src/engine.js");
global.window = {};
require(path.resolve(__dirname, "../docs/assets/terrain.js"));
const T = window.TERRAIN, z = T.unpack(zlib.inflateSync(Buffer.from(T.data, "base64")));
const g = { z, nc: T.nc, nr: T.nr, xmin: T.xmin, ymax: T.ymax, res: T.res };
const lines = fs.readFileSync(process.argv[2], "utf8").trim().split("\n").map((l) => l.replace(/"/g, "").split(","));
const names = lines.shift(), worst = {};
// Limit, volume and area must be equal. Lengths and volumes of the embankment are sampled, and rounding can add a sample.
const allowed = { limit: 1e-9, volume: 1e-9, area: 1e-9, fill: 1e-3, net: 1e-3, length: 1e-3, height: 1e-3 };
let bad = 0, none = 0, time = 0;
for (const l of lines) {
  const r = Object.fromEntries(names.map((n, i) => [n, l[i]])), v = r.dam.trim().split(/\s+/).map(Number), dam = [];
  for (let i = 0; i < v.length; i += 2) dam.push([v[i], v[i + 1]]);
  let m = null;
  const t = performance.now();
  try { m = D.damModel(g, dam); } catch (e) { m = null; }
  time = Math.max(time, performance.now() - t);
  if (r.level.trim() === "NA" || !m) { none++; if ((r.level.trim() === "NA") !== !m) { bad++; console.log("case", r.k, "differs"); } continue; }
  const h = +r.level, s = D.stageStorage(m, h), e = D.embankment(m, h, { freeboard: 4.3, width: 8, up: 2.9, down: 2.9 });
  const got = { limit: m.limit, volume: s.volume, area: s.area, fill: e.fill, net: e.net, length: e.length, height: e.height };
  for (const n in got) {
    const d = Math.abs(got[n] - r[n]) / (n === "net" ? +r.volume : +r[n]);
    worst[n] = Math.max(worst[n] || 0, d);
    if (d > allowed[n]) { bad++; console.log("case", r.k, n, +r[n], got[n]); }
  }
}
console.log(lines.length + " dams, " + none + " without a reservoir in both. Largest relative differences:");
for (const n in worst) console.log("  " + n.padEnd(8) + worst[n].toExponential(1));
console.log("Longest reservoir calculation: " + time.toFixed(0) + " ms");
process.exit(bad ? 1 : 0);
