// The front page: view of the terrain, results, plots, example grid and charts of the verification.
(function () {
  "use strict";
  const D = window.Damterra, $ = (s) => document.getElementById(s), NS = "http://www.w3.org/2000/svg";
  const DESIGN = { freeboard: 4.3, width: 8, up: 2.9, down: 2.9 }, SPILLWAY = 248.137608, START = 238;  // 815 ft of the local datum, in metres above NAVD 88. The page opens at START.
  const still = matchMedia("(prefers-reduced-motion: reduce)").matches;
  const isDark = () => (document.documentElement.dataset.theme || (matchMedia("(prefers-color-scheme: dark)").matches ? "dark" : "light")) === "dark";
  const el = (name, attr, parent, text) => { const e = document.createElementNS(NS, name); for (const k in attr) e.setAttribute(k, attr[k]); if (text != null) e.textContent = text; if (parent) parent.append(e); return e; };
  const num = (v, d = 0) => v.toLocaleString("en-US", { minimumFractionDigits: d, maximumFractionDigits: d });
  const round = (v) => { const p = 10 ** Math.max(0, Math.floor(Math.log10(Math.abs(v) || 1)) - 2); return Math.round(v / p) * p; };
  let units = "m";
  try { units = localStorage.getItem("damterra-units") === "us" ? "us" : "m"; } catch (e) { /* not available */ }

  const show = {
    level: (v) => units === "m" ? [num(v, 1), "m"] : [num(v / 0.3048, 1), "ft"],
    length: (v) => units === "m" ? [num(v, 1), "m"] : [num(v / 0.3048, 0), "ft"],
    volume: (v) => { const x = units === "m" ? v : v / 1233.48183754752, u = units === "m" ? "m³" : "acre-ft"; return x >= 1e6 ? [num(x / 1e6, 1), "million " + u] : [num(round(x)), u]; },
    area: (v) => { const x = units === "m" ? v / 1e4 : v / 4046.8564224, d = x < 100 ? 1 : 0; return [num(x, d), units === "m" ? "ha" : "acres"]; },
    fill: (v) => { const x = units === "m" ? v : v / 0.764554857984; return x >= 1e6 ? [num(x / 1e6, 2), "million " + (units === "m" ? "m³" : "yd³")] : [num(round(x)), units === "m" ? "m³" : "yd³"]; }
  };
  const put = (id, v) => { const s = document.createElement("span"), e = $(id); if (!v) { e.textContent = "–"; return; } s.textContent = v[1]; e.replaceChildren(v[0], v[1] ? s : ""); };

  // ---- State of the view ----
  let grid, scene, model, bank, dam, level, wanted, side = 1, site = 0, target, problem = "", first = null, drag = null;
  const T = () => window.TERRAIN;

  function calculate() {
    try {
      // The upstream side is the one with the larger reservoir. The side in use is tried first.
      const tries = [side, -side].map((s) => { try { const u = D.upstreamPoint(grid, dam, s).map((v) => Math.round(v * 10) / 10); return { s, m: D.damModel(grid, dam, u) }; } catch (e) { return { s, e }; } });
      const best = tries.filter((t) => t.m).sort((a, b) => b.m.capacity - a.m.capacity)[0];
      if (!best) throw tries[0].e;
      model = best.m; side = best.s; problem = "";
      level = Math.min(model.limit, Math.max(model.base + 0.05, wanted));
      if (target) { const h = D.stageForVolume(model, target); if (h === h) level = h; }
      if (scene) scene.setModel(model);
    } catch (e) { model = bank = null; problem = e.message; }
    fill();
  }
  function fill() {
    if (model) { bank = D.embankment(model, level, DESIGN); if (scene) { scene.setDam(bank, DESIGN); scene.level = level; } }
    else if (scene) { scene.level = -1; scene.damCount = 0; }
    if (scene) scene.draw();
    write();
  }
  function setLevel(h) { if (!model) return; wanted = level = Math.min(model.limit, Math.max(model.base + 0.05, h)); target = 0; fill(); }

  function write() {
    const s = model && D.stageStorage(model, level);
    put("n-level", s && show.level(level)); put("n-depth", s && show.level(s.depth)); put("n-volume", s && show.volume(s.volume)); put("n-area", s && show.area(s.area));
    put("n-height", s && show.level(bank.height)); put("n-fill", s && show.fill(bank.fill)); put("n-ratio", s && [num(round(bank.ratio)), ""]);
    const t = $("status"); t.classList.toggle("bad", !model);
    if (!model) t.textContent = problem;
    else {
      const top = "Highest usable level " + show.level(model.limit).join(" ") + ", limited by " + (model.reason === "lower dam end" ? "the lower end of the dam" : model.reason) + ".";
      let say = "";
      if (!bank.closed) say = " The ends of the dam do not reach the crest elevation.";
      else if (site && target) { const k = 100 * (bank.fill / first.fill - 1); say = " Same storage as the existing dam at its spillway level, with " + num(Math.abs(k)) + "% " + (k < 0 ? "less" : "more") + " estimated fill."; }
      else if (!site && Math.abs(level - SPILLWAY) < 1e-6) say = " The water level shown is the spillway crest of the existing dam.";
      t.textContent = top + say;
    }
    code(); gauge(); plots();
  }

  function code() {
    const c = (p) => "c(" + p[0].toFixed(1) + ", " + p[1].toFixed(1) + ")", f = (s) => s.replace(/(#.*)$/gm, "<span class=c>$1</span>").replace(/("[^"]*")/g, "<span class=s>$1</span>").replace(/\b(library|rast|rbind|dam_model|stage_storage|embankment|dam_design)(?=\()/g, "<span class=k>$1</span>");
    const h = level ? level.toFixed(2) : "248.14";
    $("rcode").firstElementChild.innerHTML = f(["library(damterra)", "dem <- terra::rast(\"analysis/data/germantown-ground-10m.tif\")", "dam <- rbind(" + dam.map(c).join(",\n             ") + ")", "up  <- " + c(model ? model.upstream : dam[0]), "", "m <- dam_model(dem, dam, up)", "stage_storage(m, " + h + ")", "",
      "design <- dam_design(freeboard_m = 4.3, crest_width_m = 8,", "                     slope_up = 2.9, slope_down = 2.9)", "embankment(m, " + h + ", design)"].join("\n"));
  }

  // ---- Staff gauge ----
  function gauge() {
    const g = $("gauge"), svg = g.querySelector("svg"), now = g.querySelector(".now"), W = g.clientWidth, H = g.clientHeight;
    svg.replaceChildren();
    if (!model || !W) { now.textContent = ""; return; }
    const k = units === "m" ? 1 : 0.3048, a = model.base / k, b = model.limit / k, y = (v) => H - (v - a) / (b - a) * H, px = H / (b - a);
    const minor = [0.2, 0.5, 1, 2, 5, 10].find((s) => s * px >= 5.5) || 20, major = [1, 2, 5, 10, 20, 50].find((s) => s * px >= 34 && s >= minor * 4.9) || 100;
    el("rect", { x: 0, y: 0, width: W, height: H, rx: 4, fill: "#f7f9f9" }, svg);
    const clip = el("clipPath", { id: "board" }, el("defs", {}, svg)); el("rect", { x: 0, y: 0, width: W, height: H, rx: 4 }, clip);
    const q = el("g", { "clip-path": "url(#board)" }, svg), mid = W * 0.52;
    for (let i = Math.floor(a / minor); i * minor < b; i++) {
      const v = i * minor, y1 = y(v + minor), h = minor * px, on = ((i % 2) + 2) % 2;
      if (on) el("rect", { x: mid, y: y1, width: W * 0.3, height: h, fill: "#15242c" }, q);
      if (Math.floor(v / major) % 2) el("rect", { x: mid + W * 0.3, y: y1 - 0.3, width: W * 0.18, height: h + 0.6, fill: "#15242c" }, q);
    }
    el("rect", { x: 0, y: y(level / k), width: W, height: H, fill: "#0b5f8a", opacity: 0.38 }, q);
    for (let v = Math.ceil(a / major) * major; v <= b; v += major) if (y(v) > 9 && y(v) < H - 7 && Math.abs(y(v) - y(level / k)) > 20) { const t = el("text", { x: mid - 6, y: y(v) + 5, "text-anchor": "end", style: "fill:#15242c;font-size:15px;font-weight:650;font-stretch:88%" }, q, num(v)); if (major < 1) t.textContent = num(v, 1); }
    el("rect", { x: -5, y: y(level / k) - 2, width: W + 10, height: 4, rx: 2, fill: isDark() ? "#8ed0f0" : "#0b5f8a" }, svg);
    now.style.top = y(level / k) + "px"; now.textContent = show.level(level).join(" ");
    g.setAttribute("aria-valuemin", model.base.toFixed(1)); g.setAttribute("aria-valuemax", model.limit.toFixed(1)); g.setAttribute("aria-valuenow", level.toFixed(1)); g.setAttribute("aria-valuetext", show.level(level).join(" "));
  }

  // ---- Cross section and storage curve on one elevation axis ----
  const ticks = (a, b, n) => { const r = (b - a) / n, p = 10 ** Math.floor(Math.log10(r)), s = [1, 2, 5, 10].map((k) => k * p).find((k) => k >= r), out = []; for (let v = Math.ceil(a / s) * s; v <= b + s * 1e-6; v += s) out.push(Math.round(v / s) * s); return out; };
  function plots() {
    const c = $("cross"), v = $("curve"), W = c.clientWidth, H = c.clientHeight, V = v.clientWidth, L = 44, B = H - 38, k = units === "m" ? 1 : 0.3048;
    c.replaceChildren(); v.replaceChildren();
    if (!model || !W) return;
    const line = bank.axis, all = D.lineLength(line), x0 = Math.max(0, bank.span[0] - 40), x1 = Math.min(all, bank.span[1] + 40), n = 160, z = [];
    for (let i = 0; i <= n; i++) { const p = D.along(line, x0 + (x1 - x0) * i / n); z.push(D.bilinear(grid, p.x, p.y)); }
    const lo = model.base - 2, hi = Math.max(bank.crest, model.limit) + 4, X = (d) => L + (d - x0) / (x1 - x0) * (W - L - 6), Y = (h) => B - (h - lo) / (hi - lo) * (B - 24);
    for (const t of ticks(lo / k, hi / k, 5)) { el("line", { x1: L, x2: W, y1: Y(t * k), y2: Y(t * k), stroke: "var(--hair)" }, c); el("text", { x: L - 9, y: Y(t * k) + 4, "text-anchor": "end" }, c, num(t)); if (V > W * 0.9) el("text", { x: L - 9, y: Y(t * k) + 4, "text-anchor": "end" }, v, num(t)); el("line", { x1: V > W * 0.9 ? L : 0, x2: V, y1: Y(t * k), y2: Y(t * k), stroke: "var(--hair)" }, v); }
    const cut = "M" + X(x0) + " " + Y(hi - 0.01) + z.map((h, i) => "L" + X(x0 + (x1 - x0) * i / n) + " " + Y(Math.min(h, hi))).join("") + "L" + X(x1) + " " + Y(hi - 0.01) + "Z";
    const id = el("clipPath", { id: "valley" }, el("defs", {}, c)); el("path", { d: cut }, id);
    const a = X(bank.span[0]), b = X(bank.span[1]);
    el("rect", { x: a, width: Math.max(0, b - a), y: Y(bank.crest), height: B - Y(bank.crest), fill: "var(--dam)", opacity: 0.16, "clip-path": "url(#valley)" }, c);
    el("rect", { x: L, width: W - L, y: Y(level), height: Math.max(0, B - Y(level)), fill: "var(--fill)", "clip-path": "url(#valley)" }, c);
    el("path", { d: "M" + X(x0) + " " + B + z.map((h, i) => "L" + X(x0 + (x1 - x0) * i / n) + " " + Y(Math.min(h, hi))).join("") + "L" + X(x1) + " " + B + "Z", fill: "var(--ground)" }, c);
    el("path", { d: "M" + z.map((h, i) => X(x0 + (x1 - x0) * i / n) + " " + Y(Math.min(h, hi))).join("L"), fill: "none", stroke: "var(--edge)", "stroke-width": 2 }, c);
    el("line", { x1: a, x2: b, y1: Y(bank.crest), y2: Y(bank.crest), stroke: "var(--dam)", "stroke-width": 2.5 }, c); el("line", { x1: L, x2: W, y1: Y(level), y2: Y(level), stroke: "var(--water)", "stroke-width": 2, "clip-path": "url(#valley)" }, c);
    el("text", { x: (a + b) / 2, y: Y(bank.crest) - 7, "text-anchor": "middle", style: "fill:var(--damtext);font-weight:600" }, c, "Crest " + show.level(bank.crest).join(" "));
    el("text", { x: (a + b) / 2, y: Y(level) + 18, "text-anchor": "middle", style: "fill:var(--water);font-weight:600" }, c, "Water level " + show.level(level).join(" "));
    el("text", { x: L + 2, y: 13, class: "strong" }, c, "A"); el("text", { x: W - 4, y: 13, "text-anchor": "end", class: "strong" }, c, "A′"); el("text", { x: 0, y: 13 }, c, units === "m" ? "m" : "ft");
    for (const t of ticks(0, (x1 - x0) / k, W < 420 ? 3 : 5)) el("text", { x: X(x0 + t * k), y: B + 17, "text-anchor": t ? "middle" : "start" }, c, num(t));
    el("text", { x: (L + W) / 2, y: H - 4, "text-anchor": "middle" }, c, "Distance along the axis (" + (units === "m" ? "m" : "ft") + ")");
    // Storage
    const u = units === "m" ? 1e6 : 1233.48183754752e3, name = units === "m" ? "Storage (million m³)" : "Storage (thousand acre-ft)", small = model.capacity / u < 2, q = small ? u / 1e3 : u, top = model.capacity * 1.06, own = V > W * 0.9, M = own ? L : 0, x = (s) => M + 14 + s / top * (V - M - 30);
    const pts = []; for (let i = 0; i <= 60; i++) { const h = model.base + (model.limit - model.base) * i / 60, s = D.stageStorage(model, h).volume; pts.push([x(s), Y(h), h]); }
    const now = D.stageStorage(model, level).volume, under = pts.filter((p) => p[2] <= level).concat([[x(now), Y(level)]]);
    el("path", { d: "M" + x(0) + " " + Y(level) + "L" + under.map((p) => p[0] + " " + p[1]).join("L") + "Z", fill: "var(--fill)" }, v);
    el("path", { d: "M" + pts.map((p) => p[0] + " " + p[1]).join("L"), fill: "none", stroke: "var(--water)", "stroke-width": 2.5 }, v);
    el("line", { x1: M, x2: x(now), y1: Y(level), y2: Y(level), stroke: "var(--water)", "stroke-width": 1.5 }, v); el("circle", { cx: x(now), cy: Y(level), r: 6, fill: "var(--bg)", stroke: "var(--water)", "stroke-width": 3 }, v); el("line", { x1: M, x2: V, y1: B, y2: B, stroke: "var(--edge)" }, v);
    for (const t of ticks(0, model.capacity / q, 3)) el("text", { x: x(t * q), y: B + 17, "text-anchor": t ? "middle" : "start" }, v, num(t, t % 1 ? 1 : 0));
    el("text", { x: (M + V) / 2, y: H - 4, "text-anchor": "middle" }, v, small ? (units === "m" ? "Storage (thousand m³)" : "Storage (acre-ft)") : name);
  }

  // ---- Handles ----
  function handles() {
    if (!scene || !scene.view) return;
    const at = (id, p) => { const h = $(id), s = scene.project(p[0], p[1], Math.max(D.bilinear(grid, p[0], p[1]), bank ? bank.crest : 0)), out = !s.front || s.x < 6 || s.y < 6 || s.x > scene.canvas.clientWidth - 6 || s.y > scene.canvas.clientHeight - 6; h.hidden = out; h.style.transform = "translate(" + s.x.toFixed(1) + "px," + s.y.toFixed(1) + "px)"; };
    const n = dam.length - 1; at("end1", dam[0]); at("end2", dam[n]); at("bend", n === 2 ? dam[1] : [(dam[0][0] + dam[1][0]) / 2, (dam[0][1] + dam[1][1]) / 2]);
    const a = $("north").firstElementChild; a.style.transform = "rotate(" + -scene.camera.turn + "rad)"; $("straight").hidden = n !== 2;
  }
  function move(id, p) {
    const g = grid, pad = 40; p = [Math.min(g.xmin + g.nc * g.res - pad, Math.max(g.xmin + pad, p[0])), Math.min(g.ymax - pad, Math.max(g.ymax - g.nr * g.res + pad, p[1]))];
    const n = dam.length - 1, next = dam.map((q) => q.slice());
    if (id === "end1") next[0] = p; else if (id === "end2") next[n] = p; else if (n === 2) next[1] = p; else next.splice(1, 0, p);
    dam = next; target = 0; press(-1); calculate();
  }
  function press(k) { site = k; for (const b of $("sites").querySelectorAll("[data-site]")) b.setAttribute("aria-pressed", String(+b.dataset.site === k)); }

  // ---- Camera ----
  function home() {
    // Looks upstream from below the dam, slightly to one side.
    const a = dam[0], b = dam[dam.length - 1], mid = [(a[0] + b[0]) / 2, (a[1] + b[1]) / 2], up = model ? model.upstream : mid, len = D.lineLength(dam);
    let nx = -(b[1] - a[1]) / len, ny = (b[0] - a[0]) / len; if ((up[0] - mid[0]) * nx + (up[1] - mid[1]) * ny < 0) { nx = -nx; ny = -ny; }
    const phone = innerWidth < 700, turn = Math.atan2(nx, ny) + (site === 0 ? 0.3 : 0.12), ahead = phone ? 120 : 330;
    return { x: mid[0] + Math.sin(turn) * ahead - scene.x0, z: scene.y0 - (mid[1] + Math.cos(turn) * ahead), y: 40, turn, tilt: phone ? 0.42 : 0.3, far: phone ? 2300 : 2000 };
  }
  let flying = 0;
  function fly(to) {
    cancelAnimationFrame(flying); const c = scene.camera, from = { ...c }, t0 = performance.now();
    to.turn = from.turn + ((to.turn - from.turn + 3 * Math.PI) % (2 * Math.PI) - Math.PI);
    if (still) { Object.assign(c, to); scene.draw(); return; }
    const step = (t) => { const k = Math.min(1, (t - t0) / 1100), e = k < 0.5 ? 4 * k * k * k : 1 - (-2 * k + 2) ** 3 / 2; for (const n in to) c[n] = from[n] + (to[n] - from[n]) * e; c.far = from.far + (to.far - from.far) * e + Math.sin(Math.PI * k) * Math.min(1800, Math.hypot(to.x - from.x, to.z - from.z) * 0.6); scene.draw(true); if (k < 1) flying = requestAnimationFrame(step); };
    flying = requestAnimationFrame(step);
  }
  function select(k) {
    press(k); dam = (k ? T().sites[k - 1] : T().built).map((p) => p.slice()); wanted = SPILLWAY; target = k ? first.volume : 0;
    calculate(); const mid = dam[0]; if (scene) { scene.focus(mid[0], mid[1]); fly(home()); }
  }

  // ---- Start ----
  let fine = 0;
  window.startScene = async function () {
    const t = T(), canvas = $("scene");
    try {
      const packed = Uint8Array.from(atob(t.data), (c) => c.charCodeAt(0));
      const bytes = await new Response(new Blob([packed]).stream().pipeThrough(new DecompressionStream("deflate"))).arrayBuffer();
      grid = { z: t.unpack(new Uint8Array(bytes)), nc: t.nc, nr: t.nr, xmin: t.xmin, ymax: t.ymax, res: t.res }; t.data = "";
    } catch (e) { $("wait").hidden = true; return; }
    dam = t.built.map((p) => p.slice()); wanted = SPILLWAY;
    try {
      scene = new window.DamterraScene(canvas, grid, isDark()); scene.shift = innerWidth < 700 ? 0.12 : innerWidth < 1000 ? 0.52 : 0.4; scene.listeners.push(handles);
      scene.focus((dam[0][0] + dam[1][0]) / 2, (dam[0][1] + dam[1][1]) / 2);
    } catch (e) { scene = null; wanted = START; }
    $("gauge").hidden = false; calculate();
    const s = D.stageStorage(model, level), e = bank; first = { volume: s.volume, fill: e.fill };
    if (scene) { Object.assign(scene.camera, home()); scene.draw(true); canvas.classList.add("ready"); document.querySelector(".poster").style.visibility = "hidden"; $("sites").hidden = false; document.querySelector(".view").hidden = false; controls(canvas); }
    $("wait").hidden = true; window.damterraReady = true;
    if (!still && scene) {
      // The reservoir fills once when the page opens.
      const t0 = performance.now(); let stop = false; for (const n of ["pointerdown", "keydown"]) document.querySelector(".stage").addEventListener(n, () => { stop = true; }, { once: true, capture: true });
      const step = (now) => { if (stop) return; const k = Math.min(1, Math.max(0, (now - t0) / 2600)); level = wanted = k === 1 ? SPILLWAY : START + (SPILLWAY - START) * (1 - (1 - k) ** 3); fill(); if (k < 1) requestAnimationFrame(step); };
      requestAnimationFrame(step);
    }
  };

  function controls(canvas) {
    const c = scene.camera, turn = (dx, dy) => { cancelAnimationFrame(flying); c.turn += dx; c.tilt = Math.min(1.45, Math.max(0.1, c.tilt + dy)); scene.draw(); }, zoom = (k) => { cancelAnimationFrame(flying); c.far = Math.min(16000, Math.max(500, c.far * k)); scene.draw(); };
    let last = null;
    canvas.addEventListener("pointerdown", (e) => { last = [e.clientX, e.clientY, e.button === 2 || e.shiftKey]; canvas.setPointerCapture(e.pointerId); canvas.classList.add("turning"); });
    canvas.addEventListener("pointermove", (e) => {
      if (!last) return; const dx = e.clientX - last[0], dy = e.clientY - last[1]; last[0] = e.clientX; last[1] = e.clientY;
      if (last[2]) { const k = c.far * 0.0011; c.x -= (Math.cos(c.turn) * dx + Math.sin(c.turn) * dy) * k; c.z -= (Math.sin(c.turn) * dx - Math.cos(c.turn) * dy) * k; scene.draw(); } else turn(-dx * 0.0045, e.pointerType === "touch" ? 0 : dy * 0.0035);
    });
    for (const n of ["pointerup", "pointercancel"]) canvas.addEventListener(n, () => { last = null; canvas.classList.remove("turning"); });
    canvas.addEventListener("contextmenu", (e) => e.preventDefault());
    canvas.addEventListener("wheel", (e) => { if (e.ctrlKey || e.metaKey) { e.preventDefault(); zoom(Math.exp(e.deltaY * 0.004)); } }, { passive: false });
    canvas.addEventListener("keydown", (e) => { const m = { ArrowLeft: [-0.08, 0], ArrowRight: [0.08, 0], ArrowUp: [0, 0.06], ArrowDown: [0, -0.06] }[e.key]; if (m) { e.preventDefault(); turn(...m); } if (e.key === "+" || e.key === "=") zoom(0.88); if (e.key === "-") zoom(1.14); });
    $("nearer").addEventListener("click", () => zoom(0.8)); $("further").addEventListener("click", () => zoom(1.25)); $("north").addEventListener("click", () => fly(home()));
    $("sites").addEventListener("click", (e) => { const b = e.target.closest("[data-site]"); if (b) select(+b.dataset.site); });
    $("straight").addEventListener("click", () => { dam = [dam[0], dam[dam.length - 1]]; calculate(); handles(); });
    for (const id of ["end1", "bend", "end2"]) {
      const h = $(id); let waiting = 0;
      h.addEventListener("pointerdown", (e) => { e.preventDefault(); h.setPointerCapture(e.pointerId); h.focus({ preventScroll: true }); drag = id; });
      h.addEventListener("pointermove", (e) => { if (drag !== id) return; const r = canvas.getBoundingClientRect(), x = e.clientX - r.left, y = e.clientY - r.top; if (waiting) return; waiting = requestAnimationFrame(() => { waiting = 0; const p = scene.pick(x, y); if (p) move(id, p); }); });
      for (const n of ["pointerup", "pointercancel"]) h.addEventListener(n, () => { if (drag === id) { drag = null; scene.focus((dam[0][0] + dam[dam.length - 1][0]) / 2, (dam[0][1] + dam[dam.length - 1][1]) / 2); scene.draw(); } });
      h.addEventListener("keydown", (e) => { const m = { ArrowLeft: [-1, 0], ArrowRight: [1, 0], ArrowUp: [0, 1], ArrowDown: [0, -1] }[e.key]; if (!m) return; e.preventDefault(); const n = dam.length - 1, k = e.shiftKey ? 50 : 10, p = id === "end1" ? dam[0] : id === "end2" ? dam[n] : n === 2 ? dam[1] : [(dam[0][0] + dam[1][0]) / 2, (dam[0][1] + dam[1][1]) / 2]; move(id, [p[0] + m[0] * k, p[1] + m[1] * k]); });
    }
  }
  {
    const g = $("gauge"); let on = false, waiting = 0, y = 0;
    const set = () => { const r = g.getBoundingClientRect(); setLevel(model.base + (model.limit - model.base) * (1 - (y - r.top) / r.height)); };
    g.addEventListener("pointerdown", (e) => { if (!model) return; e.preventDefault(); g.focus({ preventScroll: true }); g.setPointerCapture(e.pointerId); on = true; y = e.clientY; set(); });
    g.addEventListener("pointermove", (e) => { if (!on) return; y = e.clientY; if (!waiting) waiting = requestAnimationFrame(() => { waiting = 0; if (model) set(); }); });
    for (const n of ["pointerup", "pointercancel"]) g.addEventListener(n, () => { on = false; });
    g.addEventListener("keydown", (e) => { const m = { ArrowUp: 0.2, ArrowRight: 0.2, ArrowDown: -0.2, ArrowLeft: -0.2, PageUp: 2, PageDown: -2 }[e.key]; if (m) { e.preventDefault(); setLevel(level + m); } if (e.key === "Home") { e.preventDefault(); setLevel(model.base); } if (e.key === "End") { e.preventDefault(); setLevel(model.limit); } });
    for (const b of document.querySelectorAll("[data-units]")) { b.setAttribute("aria-pressed", String(b.dataset.units === units)); b.addEventListener("click", () => { units = b.dataset.units; for (const x of document.querySelectorAll("[data-units]")) x.setAttribute("aria-pressed", String(x === b)); try { localStorage.setItem("damterra-units", units); } catch (e) { /* not available */ } if (grid) write(); }); }
    new ResizeObserver(() => { cancelAnimationFrame(fine); fine = requestAnimationFrame(() => { if (grid) { plots(); gauge(); } }); }).observe($("cross"));
    const theme = () => { if (scene) scene.setTheme(isDark()); if (grid) gauge(); };
    matchMedia("(prefers-color-scheme: dark)").addEventListener("change", theme); new MutationObserver(theme).observe(document.documentElement, { attributes: true, attributeFilter: ["data-theme"] });
  }
  if (!window.TERRAIN) $("wait").hidden = false;

  // ---- Example grid ----
  {
    const svg = $("cells"), nc = 26, nr = 14, S = 28, z = new Float32Array(nc * nr);
    for (let j = 0; j < nr; j++) for (let i = 0; i < nc; i++) {
      const mid = 6.4 + 1.7 * Math.sin(i * 0.36 + 0.6), away = Math.abs(j - mid), bump = 0.35 * Math.sin(i * 1.7 + j * 2.3) + 0.25 * Math.sin(i * 0.9 - j * 1.4);
      z[j * nc + i] = 100 + 0.3 * i + 0.34 * away ** 1.5 + bump + (j === 0 || j === nr - 1 ? 4 : 0);
    }
    // A closed depression on the slope, and a low place beside the dam.
    for (const [i, j, d] of [[15, 1, 3.4], [16, 1, 3.8], [15, 2, 1.7], [16, 2, 2], [17, 1, 2.6]]) z[j * nc + i] -= d;
    for (const [i, j] of [[14, 0], [15, 0], [16, 0], [17, 0], [18, 0], [18, 1], [14, 1], [14, 2], [18, 2], [15, 3], [16, 3], [17, 3], [17, 2]]) z[j * nc + i] += 1.1;
    for (const [i, j, d] of [[9, 11, 1], [9, 12, 2], [8, 12, 2.2], [7, 12, 2.4], [6, 12, 2.5], [7, 11, 2]]) z[j * nc + i] -= d;
    const g = { z, nc, nr, xmin: 0, ymax: nr, res: 1 }, axis = [[6.35, nr - 1.7], [8.15, nr - 11.45]], m = D.damModel(g, axis, [14, nr - 6]);
    const lo = Math.min(...z), hi = Math.max(...z), rects = [], base = el("g", {}, svg), join = new Float64Array(nc * nr).fill(Infinity);
    m.cells.forEach((c, i) => { join[c] = m.level[i]; });
    for (let c = 0; c < z.length; c++) {
      const i = c % nc, j = Math.floor(c / nc), t = (z[c] - lo) / (hi - lo);
      el("rect", { x: i * S, y: j * S, width: S, height: S, style: `fill:color-mix(in oklab, light-dark(#f4f0e5,#59625d) ${Math.round(100 * t ** 0.7)}%, light-dark(#c3b99f,#283439))` }, base);
      rects.push(el("rect", { x: i * S, y: j * S, width: S, height: S, fill: "none" }, base));
    }
    for (let i = 1; i < nc; i++) el("line", { x1: i * S, x2: i * S, y1: 0, y2: nr * S, stroke: "var(--field)", "stroke-width": 1.5 }, svg);
    for (let j = 1; j < nr; j++) el("line", { x1: 0, x2: nc * S, y1: j * S, y2: j * S, stroke: "var(--field)", "stroke-width": 1.5 }, svg);
    for (const [a, b] of m.links) { const i = a % nc, j = Math.floor(a / nc), p = b % nc, q = Math.floor(b / nc); const d = j === q ? { x1: Math.max(i, p) * S, x2: Math.max(i, p) * S, y1: j * S, y2: (j + 1) * S } : { x1: i * S, x2: (i + 1) * S, y1: Math.max(j, q) * S, y2: Math.max(j, q) * S }; el("line", { ...d, stroke: "var(--dam)", "stroke-width": 5, "stroke-linecap": "round" }, svg); }
    el("line", { x1: axis[0][0] * S, y1: (nr - axis[0][1]) * S, x2: axis[1][0] * S, y2: (nr - axis[1][1]) * S, stroke: "var(--ink)", "stroke-width": 1.5, "stroke-dasharray": "5 4" }, svg);
    for (const [p, t, dx, dy] of [[axis[0], "A", -16, 4], [axis[1], "A′", -18, 14]]) { el("circle", { cx: p[0] * S, cy: (nr - p[1]) * S, r: 4.5, fill: "var(--ink)" }, svg); el("text", { x: p[0] * S + dx, y: (nr - p[1]) * S + dy, class: "strong", "text-anchor": "middle", style: "font-size:16px" }, svg, t); }
    el("rect", { x: 15 * S, y: S, width: 3 * S, height: 2 * S, fill: "none", stroke: "var(--ink)", "stroke-width": 1.5, "stroke-dasharray": "3 4" }, svg); el("text", { x: 18 * S + 9, y: 2 * S + 5, class: "strong", style: "font-size:14.5px;font-weight:500" }, svg, "Closed depression");
    const mark = el("g", { visibility: "hidden" }, svg);
    if (m.exit >= 0) { const x = (m.exit % nc) * S, y = Math.floor(m.exit / nc) * S; el("rect", { x: x + 1.5, y: y + 1.5, width: S - 3, height: S - 3, fill: "none", stroke: "var(--dam)", "stroke-width": 3.5 }, mark); }
    const range = $("stage"), set = () => {
      const h = m.base + 0.02 + (m.limit - m.base - 0.02) * range.value / 1000, full = +range.value === 1000; let n = 0;
      rects.forEach((r, c) => { const wet = join[c] < h || (full && join[c] <= h); if (wet) n++; r.style.fill = wet ? `color-mix(in oklab, light-dark(#0a4f78,#0d4a6e) ${Math.round(Math.min(100, 14 + 100 * (h - z[c]) / 4.6))}%, light-dark(#a9d2e6,#5aa9cf))` : "none"; });
      mark.setAttribute("visibility", full && m.exit >= 0 ? "visible" : "hidden"); $("stage-now").textContent = h.toFixed(1) + " m";
      $("say").textContent = full ? "Highest usable level. Water would " + (m.exit >= 0 ? "leave at the marked cell, around end A′ of the dam." : "flow over the lower end of the dam.") : n + " of " + nc * nr + " cells belong to the reservoir. The red line shows the cut links, and the dashed line the axis A–A′ of the dam.";
    };
    range.addEventListener("input", () => { run = 0; label(); set(); }); set();
    let run = 0; const label = () => { $("play").textContent = run ? "Stop" : "Fill"; };
    $("play").addEventListener("click", () => {
      if (run) { run = 0; label(); return; }
      if (still) { range.value = 1000; set(); return; }
      const id = run = performance.now(), from = +range.value >= 990 ? 0 : +range.value; label();
      const step = (t) => { if (run !== id) return; const v = from + (t - id) / 4.2; range.value = Math.min(1000, v); set(); if (v < 1000) requestAnimationFrame(step); else { run = 0; label(); } }; requestAnimationFrame(step);
    });
  }

  // ---- Charts of the verification ----
  {
    const R = window.RESULTS, tip = $("tip"), WHITE = "#ffffff", LINE = "#3b6f8e", PALE = "#8ed0f0";
    const hint = (e, text) => { const on = (ev) => { tip.textContent = text; tip.hidden = false; const b = e.getBoundingClientRect(), x = b.left + b.width / 2, w = tip.offsetWidth; tip.style.left = Math.min(document.documentElement.clientWidth - w - 8, Math.max(8, x - w / 2)) + scrollX + "px"; tip.style.top = b.top + scrollY - tip.offsetHeight - 8 + "px"; }; e.addEventListener("pointerenter", on); e.addEventListener("pointerleave", () => { tip.hidden = true; }); };
    const dot = (svg, x, y, r, text, attr) => { el("circle", { cx: x, cy: y, r, ...attr }, svg); hint(el("circle", { cx: x, cy: y, r: Math.max(10, r + 4), fill: "transparent" }, svg), text); };
    const signed = (v, d = 1) => (v < 0 ? "−" : "+") + Math.abs(v).toFixed(d);
    function exact(svg) {
      const W = svg.clientWidth, H = svg.clientHeight, L = 34, B = H - 40, n = R.exact.length, X = (i) => L + (i + 0.5) / n * (W - L), Y = (v) => 10 + (6 - v) / 14 * (B - 10);
      for (const v of [-8, -4, 0, 4]) { el("line", { x1: L, x2: W, y1: Y(v), y2: Y(v), stroke: v ? LINE : WHITE, "stroke-width": v ? 1 : 1.5 }, svg); el("text", { x: L - 8, y: Y(v) + 4, "text-anchor": "end" }, svg, String(v).replace("-", "−")); }
      R.exact.forEach((d, i) => { el("line", { x1: X(i), x2: X(i), y1: Y(d.m - d.s), y2: Y(d.m + d.s), stroke: PALE, "stroke-width": 9, "stroke-linecap": "round", opacity: 0.45 }, svg); dot(svg, X(i), Y(d.m), 5, "Cell size " + d.r * 100 + "% of the reservoir length\nMean error " + signed(d.m, 2) + "%\nStandard deviation " + d.s.toFixed(2) + "%\n" + d.n + " grids", { fill: WHITE }); el("text", { x: X(i), y: B + 16, "text-anchor": "middle" }, svg, d.r * 100 + "%"); });
      el("text", { x: (L + W) / 2, y: H - 4, "text-anchor": "middle" }, svg, "Cell size relative to reservoir length"); el("text", { x: L + 6, y: Y(6) + 6 }, svg, "Error in % (mean and SD)");
    }
    function locasin(svg) {
      const W = svg.clientWidth, H = svg.clientHeight, L = 34, B = H - 40, d = R.locasin.map((x) => [...x, 100 * (x[2] / x[1] - 1)]).sort((a, b) => a[3] - b[3]), X = (i) => L + 8 + i / (d.length - 1) * (W - L - 16), Y = (v) => 10 + (2.4 - v) / 4.4 * (B - 10);
      for (const v of [-2, -1, 0, 1, 2]) { el("line", { x1: L, x2: W, y1: Y(v), y2: Y(v), stroke: v ? LINE : WHITE, "stroke-width": v ? 1 : 1.5 }, svg); el("text", { x: L - 8, y: Y(v) + 4, "text-anchor": "end" }, svg, String(v).replace("-", "−")); }
      d.forEach((x, i) => dot(svg, X(i), Y(x[3]), 3.5, "Dam " + x[0] + "\nLOCASIN " + num(x[1], 1) + " thousand m³\ndamterra " + num(x[2], 1) + " thousand m³\nDifference " + signed(x[3], 2) + "%", { fill: WHITE, stroke: "var(--band)", "stroke-width": 0.8 }));
      for (const i of [1, 50, 106]) el("text", { x: X(i - 1), y: B + 16, "text-anchor": "middle" }, svg, String(i));
      el("text", { x: (L + W) / 2, y: H - 4, "text-anchor": "middle" }, svg, "Dams in order of difference"); el("text", { x: L + 6, y: Y(2.4) + 6 }, svg, "Difference in %");
    }
    function germantown(svg) {
      const W = svg.clientWidth, H = svg.clientHeight, L = 34, B = H - 40, X = (v) => L + Math.log(v / 15) / Math.log(170 / 15) * (W - L), Y = (v) => 10 + (6 - v) / 12 * (B - 10);
      for (const v of [-4, -2, 0, 2, 4]) { el("line", { x1: L, x2: W, y1: Y(v), y2: Y(v), stroke: v ? LINE : WHITE, "stroke-width": v ? 1 : 1.5 }, svg); el("text", { x: L - 8, y: Y(v) + 4, "text-anchor": "end" }, svg, String(v).replace("-", "−")); }
      for (const v of [20, 50, 100]) el("text", { x: X(v), y: B + 16, "text-anchor": "middle" }, svg, num(v));
      for (const d of R.germantown) dot(svg, X(d.p), Y(d.d), 5.5, d.n + "\nPublished " + num(d.p, 1) + " million m³\nCalculated " + num(d.c, 1) + " million m³\nDifference " + signed(d.d) + "%", { fill: WHITE });
      const s = R.germantown.find((d) => d.n === "Spillway level"); el("text", { x: X(s.p) - 10, y: Y(s.d) + 4, "text-anchor": "end", style: "fill:#fff" }, svg, "Spillway level");
      const f = R.germantown.find((d) => d.n === "Flood of 1959"); el("text", { x: X(f.p) + 11, y: Y(f.d) + 4, style: "fill:#fff" }, svg, "Flood of 1959");
      el("text", { x: (L + W) / 2, y: H - 4, "text-anchor": "middle" }, svg, "Published storage (million m³)"); el("text", { x: L + 6, y: Y(6) + 6 }, svg, "Difference in %");
    }
    const drawAll = () => { for (const [id, f] of [["exact", exact], ["locasin", locasin], ["germantown", germantown]]) { const s = $(id); s.replaceChildren(); if (s.clientWidth) f(s); } };
    new ResizeObserver(drawAll).observe($("exact"));
  }
})();
