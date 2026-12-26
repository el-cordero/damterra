// The reservoir calculation of the R package damterra for use in a web page.
// Follows dam_model(), stage_storage(), stage_for_volume() and embankment() step by step.
// website/check-demo.R compares the results with those of the package.
(function (root) {
  "use strict";

  // grid: { z: Float32Array (row by row from the north), nc, nr, xmin, ymax, res }
  const gridXY = (g, p) => [(p[0] - g.xmin) / g.res + 0.5, (g.ymax - p[1]) / g.res + 0.5];
  const cellAt = (g, p) => {
    const i = Math.floor((p[0] - g.xmin) / g.res), j = Math.floor((g.ymax - p[1]) / g.res);
    return i < 0 || j < 0 || i >= g.nc || j >= g.nr ? -1 : j * g.nc + i;
  };
  const turn = (a, b, x, y) => (b[0] - a[0]) * (y - a[1]) - (b[1] - a[1]) * (x - a[0]);
  const lineLength = (d) => {
    let s = 0;
    for (let k = 1; k < d.length; k++) s += Math.hypot(d[k][0] - d[k - 1][0], d[k][1] - d[k - 1][1]);
    return s;
  };

  function along(line, dist) {
    let k = 0, s = 0;
    for (;; k++) {
      const len = Math.hypot(line[k + 1][0] - line[k][0], line[k + 1][1] - line[k][1]);
      if (k === line.length - 2 || dist < s + len) {
        const dx = (line[k + 1][0] - line[k][0]) / len, dy = (line[k + 1][1] - line[k][1]) / len;
        return { x: line[k][0] + dx * (dist - s), y: line[k][1] + dy * (dist - s), dx, dy, k };
      }
      s += len;
    }
  }

  // Distance from a line, place along it, side (1 or -1) and whether a point lies beyond an end.
  function beside(line, x, y, out) {
    let d = Infinity, square = 0, start = 0;
    const last = line.length - 2;
    for (let k = 0; k <= last; k++) {
      const a = line[k], vx = line[k + 1][0] - a[0], vy = line[k + 1][1] - a[1], len = Math.hypot(vx, vy);
      const t = ((x - a[0]) * vx + (y - a[1]) * vy) / len, s = (vx * (y - a[1]) - vy * (x - a[0])) / len;
      const on = Math.min(len, Math.max(0, t)), e = Math.sqrt((t - on) * (t - on) + s * s);
      const q = Math.abs(s) / Math.max(e, 1e-12);
      if (e < d - 1e-9 || (e < d + 1e-9 && q > square)) {
        d = e; square = q;
        out.at = start + on; out.side = Math.sign(s);
        out.past = (k === 0 && t < 0) || (k === last && t > len);
      }
      start += len;
    }
    out.distance = d;
    return out;
  }

  function bilinear(g, x, y) {
    const u = (x - g.xmin) / g.res + 0.5, v = (g.ymax - y) / g.res + 0.5;
    if (!(u >= 1 && u <= g.nc && v >= 1 && v <= g.nr)) return NaN;
    const i = Math.min(g.nc - 1, Math.floor(u)), j = Math.min(g.nr - 1, Math.floor(v));
    const a = u - i, b = v - j, k = (j - 1) * g.nc + i - 1, z = g.z;
    return (1 - b) * ((1 - a) * z[k] + a * z[k + 1]) + b * ((1 - a) * z[k + g.nc] + a * z[k + g.nc + 1]);
  }

  // The valley floor is higher on the upstream side.
  function guessUpstream(g, dam, side) {
    const len = lineLength(dam), n = Math.max(3, Math.ceil(2 * len / g.res)), low = [0, 0];
    let best = Infinity, at = null;
    for (let i = 0; i < n; i++) {
      const p = along(dam, len * i / (n - 1)), z = g.z[cellAt(g, [p.x, p.y])];
      if (z < best) { best = z; at = p; }
    }
    if (side) return [at.x - side * 3 * g.res * at.dy, at.y + side * 3 * g.res * at.dx];
    for (const m of [3, 6, 10]) for (const s of [0, 1]) {
      let w = Infinity;
      for (let i = 0; i < n; i++) {
        const p = along(dam, len * i / (n - 1)), d = (s ? 1 : -1) * m * g.res;
        const c = cellAt(g, [p.x - d * p.dy, p.y + d * p.dx]);
        if (c >= 0 && g.z[c] < w) w = g.z[c];
      }
      low[s] += w / 3;
    }
    if (low[0] === low[1] || !isFinite(low[0] + low[1])) throw new Error("The upstream side cannot be determined here.");
    const s = low[1] > low[0] ? 1 : -1;
    return [at.x - s * 3 * g.res * at.dy, at.y + s * 3 * g.res * at.dx];
  }

  // The dam as a set of cut links between neighbouring cells, upstream cell first.
  function barrier(g, dam, up) {
    const nc = g.nc, l = dam.map((p) => { const q = gridXY(g, p); return [q[0] + 1.41e-8, q[1] + 1e-8]; });
    for (const p of l) if (p[0] <= 1.0001 || p[1] <= 1.0001 || p[0] >= nc - 1e-4 || p[1] >= g.nr - 1e-4)
      throw new Error("The dam reaches the edge of the terrain.");
    for (let i = 0; i < l.length - 3 + 1; i++) for (let j = i + 2; j < l.length - 1; j++) {
      const a = turn(l[i], l[i + 1], ...l[j]) * turn(l[i], l[i + 1], ...l[j + 1]);
      const b = turn(l[j], l[j + 1], ...l[i]) * turn(l[j], l[j + 1], ...l[i + 1]);
      if (a < 0 && b < 0) throw new Error("The dam crosses itself.");
    }
    const s = beside(l, ...gridXY(g, up), {});
    const side = s.side;
    const cut = new Map();
    const add = (a, b, k) => {
      const x = (a % nc) + 1, y = Math.floor(a / nc) + 1;
      const pair = turn(l[k], l[k + 1], x, y) * side < 0 ? [b, a] : [a, b];
      const key = Math.min(a, b) * 2 + (Math.abs(a - b) === 1 ? 0 : 1);
      if (cut.has(key)) cut.get(key).n++; else cut.set(key, { pair, n: 1 });
    };
    for (let k = 0; k < l.length - 1; k++) {
      const [x0, y0] = l[k], [x1, y1] = l[k + 1];
      if (y1 !== y0) for (let j = Math.ceil(Math.min(y0, y1)); j < Math.ceil(Math.max(y0, y1)); j++) {
        const i = Math.floor(x0 + (j - y0) / (y1 - y0) * (x1 - x0)), c = (j - 1) * nc + i - 1;
        add(c, c + 1, k);
      }
      if (x1 !== x0) for (let i = Math.ceil(Math.min(x0, x1)); i < Math.ceil(Math.max(x0, x1)); i++) {
        const j = Math.floor(y0 + (i - x0) / (x1 - x0) * (y1 - y0)), c = (j - 1) * nc + i - 1;
        add(c, c + nc, k);
      }
    }
    const links = [...cut.values()].filter((c) => c.n % 2 === 1).map((c) => c.pair);
    if (links.length < 2) throw new Error("The dam is shorter than two cells.");
    const wet = new Set(links.map((p) => p[0]));
    if (links.some((p) => wet.has(p[1]))) throw new Error("Two parts of the dam pass within one cell of each other.");
    return links;
  }

  const store = new WeakMap();  // Work arrays, kept per grid.

  function damModel(g, dam, upstream) {
    const z = g.z, nc = g.nc, n = z.length;
    if (dam.some((p) => cellAt(g, p) < 0)) throw new Error("The dam reaches the edge of the terrain.");
    const up = upstream || guessUpstream(g, dam), links = barrier(g, dam, up);
    let w = store.get(g);
    if (!w) store.set(g, w = { seen: new Uint8Array(n), face: new Uint8Array(n), heap: new Int32Array(n), cost: new Float64Array(n),
      cells: new Int32Array(n), level: new Float64Array(n), touched: new Int32Array(n) });
    const { seen, face, heap, cost, cells, level, touched } = w;
    const blocked = new Map();
    let seed = links[0][0], t = 0;
    for (const [a, b] of links) face[b] = 1;
    for (const [a, b] of links) {
      face[a] = 2;
      if (blocked.has(a)) blocked.get(a).push(b); else blocked.set(a, [b]);
      if (z[a] < z[seed]) seed = a;
    }
    const base = z[seed];
    let cap = Math.min(z[cellAt(g, dam[0])], z[cellAt(g, dam[dam.length - 1])]), reason = "lower dam end";
    let size = 1, count = 0, exit = -1, rim = -1;  // rim: the last cell that raised the water level
    heap[0] = seed; cost[0] = base; seen[seed] = 1; touched[t++] = seed;
    const step = [-nc, -1, 1, nc];
    while (size > 0) {
      const id = heap[0], h = cost[0], x = id % nc;
      if (h >= cap) break;
      if (z[id] === h) rim = id;
      if (face[id] === 1) { reason = "water passing around the dam"; cap = h; exit = rim; break; }
      if (id < nc || id >= n - nc || x === 0 || x === nc - 1) { reason = "edge of the terrain"; cap = h; exit = rim; break; }
      cells[count] = id; level[count++] = h;
      const last = heap[--size], val = cost[size];
      let p = 0;
      for (let q = 1; q < size; q = 2 * p + 1) {
        if (q + 1 < size && cost[q + 1] < cost[q]) q++;
        if (val <= cost[q]) break;
        heap[p] = heap[q]; cost[p] = cost[q]; p = q;
      }
      heap[p] = last; cost[p] = val;
      const no = face[id] === 2 ? blocked.get(id) : null;
      for (let k = 0; k < 4; k++) {
        const j = id + step[k];
        if (seen[j] || (no && no.includes(j))) continue;
        seen[j] = 1; touched[t++] = j;
        const v = Math.max(h, z[j]);
        if (v >= cap) continue;
        p = size++;
        while (p > 0) {
          const q = (p - 1) >> 1;
          if (cost[q] <= v) break;
          heap[p] = heap[q]; cost[p] = cost[q]; p = q;
        }
        heap[p] = j; cost[p] = v;
      }
    }
    for (let i = 0; i < t; i++) seen[touched[i]] = 0;
    for (const [a, b] of links) { face[a] = 0; face[b] = 0; }
    while (count > 0 && level[count - 1] >= cap) count--;
    if (!count) throw new Error("No reservoir forms behind this dam.");
    const sum = new Float64Array(count + 1);
    for (let i = 0; i < count; i++) sum[i + 1] = sum[i] + z[cells[i]] - base;
    const m = { grid: g, dam, upstream: up, links, base, limit: cap, reason, exit, length: lineLength(dam),
      cells: cells.slice(0, count), level: level.slice(0, count), sum, cellArea: g.res * g.res };
    m.capacity = stageStorage(m, cap).volume;
    return m;
  }

  // Number of cells that have joined below a level.
  function joined(m, h) {
    let a = 0, b = m.level.length;
    while (a < b) { const c = (a + b) >> 1; if (m.level[c] < h) a = c + 1; else b = c; }
    return a;
  }
  function stageStorage(m, h) {
    const n = joined(m, h);
    return { level: h, depth: h - m.base, area: n * m.cellArea, volume: ((h - m.base) * n - m.sum[n]) * m.cellArea };
  }
  function stageForVolume(m, v) {
    if (v > m.capacity) return NaN;
    let a = m.base, b = m.limit;
    for (let i = 0; i < 60; i++) { const c = (a + b) / 2; if (stageStorage(m, c).volume < v) a = c; else b = c; }
    return (a + b) / 2;
  }

  // Lengthens the dam in the direction of its last stretches until both ends meet the crest.
  function extend(g, dam, crest, max, step) {
    const out = dam.map((p) => p.slice()), n = dam.length;
    for (const [e, f] of [[0, 1], [n - 1, n - 2]]) {
      const len = Math.hypot(out[e][0] - out[f][0], out[e][1] - out[f][1]);
      const dx = (out[e][0] - out[f][0]) / len, dy = (out[e][1] - out[f][1]) / len;
      for (let i = 0; ; i++) {
        const d = Math.min(i * step, max), x = dam[e][0] + dx * d, y = dam[e][1] + dy * d, z = bilinear(g, x, y);
        if (z !== z) break;
        if (z >= crest) { out[e] = [x, y]; break; }
        if (d === max) break;
      }
    }
    return out;
  }

  // design: { freeboard, width, up, down }, in metres and horizontal to vertical slopes.
  function embankment(m, h, design) {
    const g = m.grid, dam = m.dam, crest = h + design.freeboard, cell = g.res;
    const drawn = lineLength(dam), long = extend(g, dam, crest, 0.75 * drawn, cell / 4);
    const before = Math.hypot(long[0][0] - dam[0][0], long[0][1] - dam[0][1]), total = lineLength(long);
    const n = Math.ceil(total / Math.min(cell / 4, total / 200)) + 1, step = total / (n - 1);
    const s = new Float64Array(n), z = new Float64Array(n);
    let low = Infinity;
    for (let i = 0; i < n; i++) {
      const p = along(long, s[i] = i * step);
      z[i] = bilinear(g, p.x, p.y);
      if (z[i] < low) low = z[i];
    }
    const e0 = bilinear(g, ...dam[0]), e1 = bilinear(g, ...dam[dam.length - 1]);
    let a = before, b = before + drawn;
    if (!(e0 >= crest)) { a = 0; for (let i = 0; i < n && s[i] <= before; i++) if (z[i] >= crest) a = s[i]; }
    if (!(e1 >= crest)) { b = total; for (let i = n - 1; i >= 0 && s[i] >= before + drawn; i--) if (z[i] >= crest) b = s[i]; }
    const reaches = [a, b].every((d) => { const p = along(long, d); return bilinear(g, p.x, p.y) >= crest - 1e-6; });
    let height = 0, length = 0;
    for (let i = 1; i < n; i++) if (s[i - 1] >= a - step && s[i] <= b + step) {
      const p = crest - z[i - 1], q = crest - z[i];
      height = Math.max(height, p, q);
      length += (p > 0 && q > 0 ? 1 : p <= 0 && q <= 0 ? 0 : Math.max(p, q) / Math.max(1e-12, Math.abs(p - q))) * step;
    }
    const upSide = beside(dam, ...m.upstream, {}).side, half = design.width / 2;
    let reach = half + Math.max(design.up, design.down) * 1.3 * (crest - low) + cell;
    let fill = 0, foot = 0, displaced = 0;
    const o = {};
    for (let tries = 0; tries < 4; tries++) {
      let x0 = Infinity, x1 = -Infinity, y0 = Infinity, y1 = -Infinity;
      for (const p of long) { x0 = Math.min(x0, p[0]); x1 = Math.max(x1, p[0]); y0 = Math.min(y0, p[1]); y1 = Math.max(y1, p[1]); }
      x0 -= reach; x1 += reach; y0 -= reach; y1 += reach;
      const d = Math.max(Math.min(cell / 3, design.width / 3), Math.sqrt((x1 - x0) * (y1 - y0) / 1.2e6));
      let over = false;
      fill = foot = displaced = 0;
      const nx = Math.floor((x1 - x0 - d / 2) / d + 1e-10) + 1, ny = Math.floor((y1 - y0 - d / 2) / d + 1e-10) + 1;
      for (let j = 0; j < ny; j++) for (let i = 0; i < nx; i++) {
        const x = x0 + d / 2 + i * d, y = y0 + d / 2 + j * d;
        beside(long, x, y, o);
        if (o.distance > reach || o.past) continue;
        const wet = o.side === upSide;
        const top = crest - Math.max(0, o.distance - half) / (wet ? design.up : design.down);
        const ground = bilinear(g, x, y);
        if (ground !== ground) continue;
        if (o.distance > reach - 2 * d && top > ground) over = true;
        if (top <= ground || o.at < a || o.at > b) continue;
        fill += top - ground; foot++;
        if (wet) displaced += Math.max(0, Math.min(top, h) - ground);
      }
      fill *= d * d; foot *= d * d; displaced *= d * d;
      if (!over) break;
      reach *= 1.7;
    }
    const storage = stageStorage(m, h).volume;
    return { level: h, crest, height, length, fill, foot, displaced, storage, net: Math.max(0, storage - displaced),
      ratio: Math.max(0, storage - displaced) / fill, closed: reaches, axis: long, span: [a, b], upSide };
  }

  root.Damterra = { damModel, stageStorage, stageForVolume, embankment, bilinear, along, beside, lineLength, cellAt, joined, upstreamPoint: guessUpstream };
  if (typeof module !== "undefined") module.exports = root.Damterra;
})(typeof window === "undefined" ? globalThis : window);
