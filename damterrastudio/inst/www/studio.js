/* Map drawing and the shared water line for damterrastudio. */
(function () {
  "use strict";
  var S = window.damStudio = { map: null, queue: [], layers: {}, mode: null, draft: [], dam: [], chosen: null };
  var DAM = "#D2450E", INK = "#15242C", BROWN = "#7C6F58", BLUE = "#0B5F8A";

  function send(name, value) { Shiny.setInputValue(name, value, { priority: "event" }); }
  function el(id) { return document.getElementById(id); }

  // Messages from R wait here until the map exists.
  function on(type, fn) {
    Shiny.addCustomMessageHandler("studio-" + type, function (m) {
      if (S.map) fn(m); else S.queue.push([fn, m]);
    });
  }

  S.ready = function (map) {
    S.map = map;
    map.createPane("terrain").style.zIndex = 250;
    map.createPane("contours").style.zIndex = 320;
    map.getPane("contours").style.pointerEvents = "none";
    map.createPane("contour-text").style.zIndex = 330;
    map.getPane("contour-text").style.pointerEvents = "none";
    map.createPane("pool").style.zIndex = 300;
    map.createPane("other-pools").style.zIndex = 290;
    map.createPane("others").style.zIndex = 440;
    map.createPane("draw").style.zIndex = 450;
    map.doubleClickZoom.disable();
    map.zoomControl.setPosition("topright");
    L.control.scale({ position: "bottomright" }).addTo(map);
    S.layers.draft = L.layerGroup().addTo(map);
    S.layers.dam = L.layerGroup().addTo(map);
    map.on("click", onClick);
    map.on("dblclick", function () { if (drafting()) finish(); });
    map.on("mousemove", onMove);
    map.on("moveend", sendView);
    map.on("moveend zoomend", contourText);
    map.on("zoomend", function () { if (S.shown) drawScenarios(); });
    document.addEventListener("keydown", function (e) {
      if (/INPUT|TEXTAREA|SELECT/.test(e.target.tagName) || el("guide").open) return;
      if ((e.ctrlKey || e.metaKey) && e.key.toLowerCase() === "z") {
        e.preventDefault();
        el(e.shiftKey ? "redo" : "undo").click();
        return;
      }
      if (!S.mode && S.chosen !== null) {
        if (e.key === "Delete" || e.key === "Backspace") { e.preventDefault(); dropVertex(S.chosen); }
        if (e.key === "Escape") choose(null);
        return;
      }
      if (!S.mode) return;
      if (e.key === "Enter" && drafting()) finish();
      if (e.key === "Escape") setMode(null);
      if (e.key === "Backspace" && S.draft.length) { S.draft.pop(); drawDraft(); }
    });
    new ResizeObserver(function () { map.invalidateSize(); }).observe(map.getContainer());
    S.queue.forEach(function (q) { q[0](q[1]); });
    S.queue = [];
    send("map_ready", Date.now());
  };

  function sendView() {
    var b = S.map.getBounds();
    Shiny.setInputValue("view", [b.getWest(), b.getSouth(), b.getEast(), b.getNorth()]);
  }

  function swap(name, layer) {
    if (S.layers[name]) S.map.removeLayer(S.layers[name]);
    S.layers[name] = layer ? layer.addTo(S.map) : null;
  }

  /* Drawing -------------------------------------------------------------- */
  function setMode(mode) {
    S.mode = mode;
    S.chosen = null;
    document.querySelectorAll(".handle.on").forEach(function (h) { h.classList.remove("on"); });
    S.draft = [];
    drawDraft();
    S.map.getContainer().classList.toggle("drawing", !!mode);
    document.querySelectorAll("[data-draw]").forEach(function (b) {
      b.setAttribute("aria-pressed", String(b.dataset.draw === mode));
    });
    hint();
  }

  function hint() {
    var h = el("map_hint"), n = S.draft.length, t = "";
    if (S.mode === "dam")
      t = n === 0 ? "Select the first abutment." :
          n === 1 ? "Select the opposite abutment. Intermediate points create a bend." :
          "Double-click or press Enter to finish. Backspace removes the last point.";
    if (S.mode === "culvert")
      t = n === 0 ? "Select the culvert inlet at low ground." : "Select the culvert outlet.";
    if (S.mode === "add")
      t = S.dam.length ? "Select a point to insert a vertex. Beyond an end, the alignment is lengthened. Press Esc to finish." :
          "Draw an alignment first.";
    if (S.mode === "remove")
      t = S.dam.length > 2 ? "Select a vertex to delete it. Press Esc to finish." :
          S.dam.length ? "The alignment has only its two end vertices." : "Draw an alignment first.";
    if (!S.mode && S.chosen !== null)
      t = "Vertex " + (S.chosen + 1) + " selected. Drag it to move it, or press Delete to remove it.";
    h.textContent = t;
    h.hidden = !t;
  }

  function onClick(e) {
    if (!S.mode) return choose(null);
    if (S.mode === "add") return addVertex(e.latlng);
    if (S.mode === "remove") return;
    var last = S.draft[S.draft.length - 1];
    // The second click of a double-click lands on the same spot.
    if (last && S.map.latLngToContainerPoint(last)
        .distanceTo(S.map.latLngToContainerPoint(e.latlng)) < 4) return;
    S.draft.push(e.latlng);
    drawDraft();
    hint();
    if (S.mode === "culvert" && S.draft.length === 2) finish();
  }

  function drafting() { return S.mode === "dam" || S.mode === "culvert"; }
  function onMove(e) { if (S.mode && S.draft.length) drawDraft(e.latlng); }

  function drawDraft(tip) {
    var g = S.layers.draft;
    g.clearLayers();
    if (!S.draft.length) return;
    var pts = tip ? S.draft.concat([tip]) : S.draft;
    L.polyline(pts, { color: "#fff", weight: 7, pane: "draw", interactive: false }).addTo(g);
    L.polyline(pts, { color: S.colour, weight: 3, dashArray: "6 5", pane: "draw", interactive: false }).addTo(g);
    S.draft.forEach(function (p) {
      L.circleMarker(p, { radius: 5, color: S.colour, weight: 2, fillColor: "#fff", fillOpacity: 1,
                          pane: "draw", interactive: false }).addTo(g);
    });
  }

  function finish() {
    var mode = S.mode, pts = S.draft.map(pair);
    if (pts.length < 2) return;
    setMode(null);
    send(mode === "dam" ? "drawn_dam" : "drawn_culvert", { points: pts, id: Date.now() });
  }

  function pair(p) { return [p.lng, p.lat]; }

  /* The dam: draggable vertices, and handles between them that add one ---------- */
  S.colour = DAM;
  function moved() { send("moved_dam", { points: S.dam.map(pair), id: Date.now() }); }
  function choose(i) {
    S.chosen = i;
    document.querySelectorAll(".handle.on").forEach(function (h) { h.classList.remove("on"); });
    document.querySelectorAll(".vertices tr.on").forEach(function (r) { r.classList.remove("on"); });
    if (i !== null && S.handles[i]) {
      S.handles[i].getElement().classList.add("on");
      var row = document.querySelector(".vertices tr[data-row='" + (i + 1) + "']");
      if (row) row.classList.add("on");
    }
    hint();
  }
  function dropVertex(i) {
    if (S.dam.length <= 2) return send("too_few", Date.now());
    S.chosen = null;
    S.dam.splice(i, 1);
    moved();
    hint();
  }
  // Goes into the nearest stretch, or extends the alignment beyond an end.
  function addVertex(p) {
    var pts = S.dam;
    if (pts.length < 2) return;
    var q = S.map.latLngToLayerPoint(p), best = Infinity, at = 1;
    for (var k = 0; k < pts.length - 1; k++) {
      var a = S.map.latLngToLayerPoint(pts[k]), b = S.map.latLngToLayerPoint(pts[k + 1]);
      var dx = b.x - a.x, dy = b.y - a.y;
      var t = ((q.x - a.x) * dx + (q.y - a.y) * dy) / Math.max(1e-9, dx * dx + dy * dy);
      var c = Math.min(1, Math.max(0, t)), d = Math.hypot(q.x - a.x - c * dx, q.y - a.y - c * dy);
      if (d < best) {
        best = d;
        at = k === 0 && t < 0 ? 0 : k === pts.length - 2 && t > 1 ? pts.length : k + 1;
      }
    }
    pts.splice(at, 0, p);
    moved();
  }
  S.handles = [];
  var before = 0;
  function drawDam(m) {
    var g = S.layers.dam;
    g.clearLayers();
    S.handles = [];
    var pts = S.dam = (m.points || []).map(function (p) { return L.latLng(p[1], p[0]); });
    if (pts.length !== before || !pts.length) S.chosen = null;
    before = pts.length;
    hint();
    if (!pts.length) { if (S.shown) drawScenarios(); return; }
    var back = L.polyline(pts, { color: "#fff", weight: 8, pane: "draw", interactive: false }).addTo(g);
    var line = L.polyline(pts, { color: S.colour, weight: 4, pane: "draw", interactive: false }).addTo(g);
    S.teeth = m.teeth;
    if (m.teeth) L.geoJSON(JSON.parse(m.teeth), {
      pane: "draw", interactive: false,
      style: { color: "#fff", weight: 1, fillColor: S.colour, fillOpacity: 1 }
    }).addTo(g);
    function follow() { back.setLatLngs(pts); line.setLatLngs(pts); }

    pts.forEach(function (p, i) {
      var h = L.marker(p, { draggable: true, icon: dot("point", i + 1), zIndexOffset: 500,
        title: "Vertex " + (i + 1) + ". Drag to move, right-click to delete." }).addTo(g);
      S.handles.push(h);
      h.on("drag", function (e) { pts[i] = e.latlng; follow(); });
      h.on("dragend", function () { S.chosen = i; moved(); });
      h.on("click", function (e) {
        L.DomEvent.stop(e);
        if (S.mode === "remove") return dropVertex(i);
        if (!S.mode) choose(i);
      });
      ["dblclick", "contextmenu"].forEach(function (n) {
        h.on(n, function (e) { L.DomEvent.stop(e); if (!drafting()) dropVertex(i); });
      });
    });
    pts.slice(0, -1).forEach(function (p, i) {
      var q = pts[i + 1], mid = L.latLng((p.lat + q.lat) / 2, (p.lng + q.lng) / 2), dragged = false;
      var h = L.marker(mid, { draggable: true, icon: dot("bend"), title: "Drag or select to add a vertex" }).addTo(g);
      h.on("dragstart", function () { dragged = true; pts.splice(i + 1, 0, h.getLatLng()); });
      h.on("drag", function (e) { pts[i + 1] = e.latlng; follow(); });
      h.on("dragend", function () { S.chosen = null; moved(); });
      h.on("click", function (e) {
        L.DomEvent.stop(e);
        if (dragged || drafting() || S.mode === "remove") return;
        pts.splice(i + 1, 0, mid);
        moved();
      });
    });
    if (S.chosen !== null) choose(S.chosen);
    if (S.shown) drawScenarios();
  }

  function dot(kind, text) {
    return L.divIcon({ className: "handle", html: "<i class='" + kind + "'>" + (text || "") + "</i>", iconSize: [26, 26] });
  }

  /* Pictures and shapes from R ---------------------------------------------- */
  function picture(m, pane, opacity) {
    return L.imageOverlay(m.url, [[m.bounds[1], m.bounds[0]], [m.bounds[3], m.bounds[2]]],
      { pane: pane, opacity: opacity, className: "crisp" });
  }

  /* Contours. On imagery each line gets a dark outline, so that it stays readable
     over both light and dark ground. -------------------------------------------- */
  var C = S.contour = { data: null, colour: "auto", weight: 1, labels: true, unit: "" };
  var INKS = {
    yellow: { line: "#FFE45C", edge: "#10191E", text: "#FFF0A0", halo: "#10191E", wide: 1.35, faint: 0.95 },
    white: { line: "#FFFFFF", edge: "#10191E", text: "#FFFFFF", halo: "#10191E", wide: 1.35, faint: 0.95 },
    brown: { line: "#6A5333", edge: null, text: "#4C3A20", halo: "#FFFFFF", wide: 1, faint: 0.6 },
    black: { line: "#10191E", edge: "#FFFFFF", text: "#10191E", halo: "#FFFFFF", wide: 1, faint: 0.8 }
  };
  function contourInk() {
    var shade = S.opacity === undefined ? 1 : S.opacity;
    return INKS[C.colour === "auto" ? (S.base === "imagery" && shade < 0.6 ? "yellow" : "brown") : C.colour];
  }
  function drawContours() {
    if (!S.map) return;
    ["contourEdge", "contours"].forEach(function (n) { swap(n, null); });
    C.ink = contourInk();
    C.renderer = C.renderer || L.canvas({ pane: "contours", padding: 0.4 });
    if (C.data) {
      var k = C.ink, w = function (f, more) { return (f.properties.main ? 1.5 : 0.8) * k.wide * C.weight + more; };
      if (k.edge) swap("contourEdge", L.geoJSON(C.data, { renderer: C.renderer, pane: "contours", interactive: false,
        style: function (f) { return { renderer: C.renderer, color: k.edge, weight: w(f, 2.2), opacity: f.properties.main ? 0.62 : 0.42 }; } }));
      swap("contours", L.geoJSON(C.data, { renderer: C.renderer, pane: "contours", interactive: false,
        style: function (f) { return { renderer: C.renderer, color: k.line, weight: w(f, 0), opacity: f.properties.main ? 1 : k.faint }; } }));
    }
    contourText();
  }
  // Elevations along the index contours, turned with the line and kept apart.
  function contourText() {
    var g = S.layers.contourText || (S.layers.contourText = L.layerGroup().addTo(S.map));
    g.clearLayers();
    if (!C.data || !C.labels) return;
    var size = S.map.getSize(), placed = [], k = C.ink || contourInk();
    C.data.features.forEach(function (f) {
      if (!f.properties.main) return;
      var parts = f.geometry.type === "LineString" ? [f.geometry.coordinates] : f.geometry.coordinates;
      parts.forEach(function (line) {
        var last = null, run = 130;
        for (var i = 0; i < line.length && placed.length < 90; i++) {
          var p = S.map.latLngToContainerPoint([line[i][1], line[i][0]]);
          if (last) run += Math.hypot(p.x - last.x, p.y - last.y);
          last = p;
          if (run < 330 || p.x < 40 || p.y < 60 || p.x > size.x - 40 || p.y > size.y - 30) continue;
          if (placed.some(function (q) { return Math.hypot(q.x - p.x, q.y - p.y) < 85; })) continue;
          // Direction over a longer stretch, so that small wiggles do not tilt the text.
          var a = null, b = null, j = i, m = i;
          while (j > 0 && !a) { j--; var s = S.map.latLngToContainerPoint([line[j][1], line[j][0]]);
            if (Math.hypot(s.x - p.x, s.y - p.y) > 16) a = s; }
          while (m < line.length - 1 && !b) { m++; var t = S.map.latLngToContainerPoint([line[m][1], line[m][0]]);
            if (Math.hypot(t.x - p.x, t.y - p.y) > 16) b = t; }
          if (!a || !b || Math.hypot(b.x - a.x, b.y - a.y) < 26) continue;
          var turn = Math.atan2(b.y - a.y, b.x - a.x) * 180 / Math.PI;
          if (turn > 90) turn -= 180;
          if (turn < -90) turn += 180;
          placed.push(p);
          run = 0;
          L.marker([line[i][1], line[i][0]], { pane: "contour-text", interactive: false, keyboard: false,
            icon: L.divIcon({ className: "contour-label", iconSize: [0, 0],
              html: "<span style='color:" + k.text + ";--halo:" + k.halo + ";transform:translate(-50%,-50%) rotate(" +
                turn.toFixed(1) + "deg)'>" + f.properties.level + "</span>" }) }).addTo(g);
        }
      });
    });
  }
  on("contours", function (m) { C.data = m.json ? JSON.parse(m.json) : null; C.unit = m.unit; drawContours(); });
  on("contour-style", function (m) { C.colour = m.colour || "auto"; C.weight = m.weight || 1; C.labels = m.labels; drawContours(); });
  on("terrain", function (m) {
    setMode(null);
    swap("terrain", picture(m, "terrain", S.opacity === undefined ? 1 : S.opacity));
    if (!m.same) S.map.fitBounds([[m.bounds[1], m.bounds[0]], [m.bounds[3], m.bounds[2]]], { animate: false });
    sendView();
  });
  on("dam", drawDam);
  on("mode", function (m) { setMode(m.name); });
  on("colour", function (m) {
    S.colour = m.value;
    document.documentElement.style.setProperty("--axis", m.value);
    drawDam({ points: S.dam.map(pair), teeth: S.teeth });
    if (S.layers.footprint) S.layers.footprint.setStyle({ color: m.value, fillColor: m.value });
  });
  on("footprint", function (m) {
    swap("footprint", m.json ? L.geoJSON(JSON.parse(m.json), { pane: "pool", interactive: false,
      style: { color: S.colour, weight: 1.25, fillColor: S.colour, fillOpacity: 0.3 } }) : null);
  });
  // The other scenarios: axis, reservoir outline and name. Selecting one opens it.
  on("scenarios", function (m) { S.shown = m; drawScenarios(); });
  function drawScenarios() {
    var m = S.shown, g = L.layerGroup(), taken = [];
    if (!m) return;
    function name(at, text, colour, open) {
      // Names of dams that share an end are stacked.
      var p = S.map.latLngToLayerPoint([at[1], at[0]]), wide = 9 + 3.6 * text.length, up = 0;
      while (taken.some(function (q) { return Math.abs(q.x - p.x) < q.w + wide && Math.abs(q.y - (p.y - up)) < 25; })) up += 26;
      taken.push({ x: p.x, y: p.y - up, w: wide });
      var t = document.createElement("span");
      t.textContent = text;
      t.style.setProperty("--own", colour);
      t.style.marginTop = -up + "px";
      return L.marker([at[1], at[0]], { pane: "markerPane", keyboard: !!open, interactive: !!open, zIndexOffset: 300,
        title: open ? "Open " + text : "",
        icon: L.divIcon({ className: "scenario-name" + (open ? "" : " active"), html: t.outerHTML, iconSize: [0, 0] }) }).addTo(g);
    }
    // Beside the northern end, where the name does not cover the dam.
    function north(p) { var a = p[0], b = p[p.length - 1]; return a[1] >= b[1] ? a : b; }
    if (m.active && S.dam.length) name(north(S.dam.map(pair)), m.active.name, S.colour, false);
    (m.items || []).forEach(function (s) {
      var pts = s.points.map(function (p) { return [p[1], p[0]]; });
      if (s.pool) L.geoJSON(JSON.parse(s.pool), { pane: "other-pools", interactive: false,
        style: { color: s.colour, weight: 1.5, fillColor: s.colour, fillOpacity: 0.16 } }).addTo(g);
      L.polyline(pts, { color: "#fff", weight: 7, pane: "others" }).addTo(g);
      var l = L.polyline(pts, { color: s.colour, weight: 3.5, pane: "others" }).addTo(g);
      var n = name(north(s.points), s.name, s.colour, true);
      [l, n].forEach(function (x) { x.on("click", function (e) {
        if (S.mode) return;
        L.DomEvent.stop(e);
        send("open_scenario", s.id);
      }); });
    });
    swap("scenarios", g);
  }
  on("pressed", function (m) { el(m.id).setAttribute("aria-pressed", String(m.on)); });
  on("enabled", function (m) { el(m.id).disabled = !m.on; });
  // Closing the page would lose scenarios that are not in a file.
  on("unsaved", function (m) { S.unsaved = m.on; });
  on("saved", function () { S.unsaved = false; });
  window.addEventListener("beforeunload", function (e) { if (S.unsaved) { e.preventDefault(); e.returnValue = ""; } });
  on("pool", function (m) {
    swap("pool", m && m.url ? picture(m, "pool", 0.92) : null);
    var k = el("depth_key");
    k.hidden = !(m && m.url);
    if (m && m.url) k.innerHTML = "Water depth (" + m.unit + ")<div></div><p><span>0</span><span>" + m.top + "</span></p>";
  });
  on("shape", function (m) {
    var style = {
      catchment: { color: INK, weight: 1.75, dashArray: "7 5", fill: false },
      layers: { color: "#4B5A63", weight: 1.25, fillColor: "#4B5A63", fillOpacity: 0.1 },
      culverts: { color: INK, weight: 5 }
    }[m.name];
    var g = null;
    if (m.json) {
      var data = JSON.parse(m.json);
      g = L.layerGroup();
      // A light edge keeps dark lines readable on imagery.
      if (m.name !== "layers") L.geoJSON(data, { pane: "draw", interactive: false,
        style: { color: "#fff", weight: style.weight + 2.5, opacity: 0.8, fill: false } }).addTo(g);
      L.geoJSON(data, { pane: "draw", style: style, interactive: false,
        pointToLayer: function (f, p) { return L.circleMarker(p, { radius: 4 }); } }).addTo(g);
    }
    swap(m.name, g);
  });
  on("marks", function (m) {
    // Numbered lines: ranked sites and suggested culverts.
    var g = L.layerGroup();
    (m.items || []).forEach(function (s) {
      var a = L.latLng(s.line[0][1], s.line[0][0]);
      var line = s.line.map(function (p) { return [p[1], p[0]]; });
      L.polyline(line, { color: "#fff", weight: 6, pane: "draw" }).addTo(g);
      var l = L.polyline(line, { color: INK, weight: 2.5, pane: "draw" }).addTo(g);
      var b = s.at ? L.latLng(s.at[1], s.at[0]) : a;
      var n = L.marker(b, { icon: L.divIcon({ className: "number", html: String(s.n), iconSize: [24, 24] }),
                            title: m.title + " " + s.n, keyboard: true }).addTo(g);
      [l, n].forEach(function (x) { x.on("click", function (e) {
        if (S.mode) return; L.DomEvent.stop(e); send(m.input, s.n); }); });
    });
    if (S.layers[m.name]) S.map.removeLayer(S.layers[m.name]);
    S.layers[m.name] = g;
    marks();
  });
  on("crossings", function (m) {
    var g = L.layerGroup();
    (m.items || []).forEach(function (c) {
      L.circleMarker([c.at[1], c.at[0]], c.ok ?
        { radius: 5, color: BLUE, weight: 2, fillColor: "#fff", fillOpacity: 1, pane: "draw" } :
        { radius: 3.5, color: "#fff", weight: 1, fillColor: "#64737B", fillOpacity: 1, pane: "draw" })
        .bindTooltip(c.why).addTo(g);
    });
    if (S.layers.crossings) S.map.removeLayer(S.layers.crossings);
    S.layers.crossings = g;
    marks();
  });
  // Numbers belong to one tab at a time.
  var shown = "dam";
  function marks() {
    [["ideas", "dam"], ["crossings", "sites"], ["sites", "sites"]].forEach(function (p) {
      var g = S.layers[p[0]];
      if (!g || !S.map) return;
      if (shown === p[1]) g.addTo(S.map); else S.map.removeLayer(g);
    });
  }
  on("zoom", function (m) {
    S.map.fitBounds([[m.bounds[1], m.bounds[0]], [m.bounds[3], m.bounds[2]]], { padding: [60, 60] });
  });
  on("basemap", function (m) {
    var url = {
      streets: ["https://tile.openstreetmap.org/{z}/{x}/{y}.png", "&copy; OpenStreetMap contributors"],
      imagery: ["https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/{z}/{y}/{x}",
                "Imagery &copy; Esri and its suppliers"]
    }[m.name];
    S.base = m.name;
    swap("basemap", url ? L.tileLayer(url[0], { attribution: url[1], maxZoom: 23, maxNativeZoom: 19 }) : null);
    drawContours();
  });
  on("opacity", function (m) {
    S.opacity = m.value;
    if (S.layers.terrain) S.layers.terrain.setOpacity(m.value);
    if (contourInk() !== C.ink) drawContours();
  });

  /* The water line: one level across the valley section and the storage curve -- */
  var W = S.water = { d: null, level: null, drag: false };
  var NS = "http://www.w3.org/2000/svg";
  function make(tag, a, parent, text) {
    var e = document.createElementNS(NS, tag);
    for (var k in a) e.setAttribute(k, a[k]);
    if (text !== undefined) e.textContent = text;
    parent.appendChild(e);
    return e;
  }
  function nice(lo, hi, n) {
    var raw = (hi - lo) / n, p = Math.pow(10, Math.floor(Math.log10(raw))), f = raw / p;
    var s = (f < 1.5 ? 1 : f < 3.5 ? 2 : f < 7.5 ? 5 : 10) * p, out = [];
    for (var v = Math.ceil(lo / s) * s; v <= hi + 1e-9; v += s) out.push(+v.toPrecision(10));
    return out;
  }
  function fmt(v) {
    var a = Math.abs(v);
    return v.toLocaleString("en-US", { maximumFractionDigits: a >= 100 ? 0 : a >= 10 ? 1 : 2 });
  }

  W.view = "cross";
  W.long = null;
  W.draw = function () {
    var box = el("water"), d = W.d;
    box.innerHTML = "";
    document.querySelector(".charts").hidden = !d;
    if (!d) return;
    var w = box.clientWidth, h = box.clientHeight;
    if (w < 200 || h < 80) return;
    var svg = make("svg", { width: w, height: h, viewBox: "0 0 " + w + " " + h }, box);
    var top = 42, bottom = h - 34, left = 54, gap = 104, right = 14;
    var split = Math.round((w - left - gap - right) * 0.6);
    var x2 = left + split + gap, end = w - right;
    var fixed = W.fixed = typeof d.fixed === "number" ? d.fixed : null;
    var low = d.base - Math.max(0.1 * (d.limit - d.base), 1.15 * d.deep);
    var high = d.limit + Math.max(0.08 * (d.limit - d.base), fixed === null ? 1.15 * d.freeboard : 1.05 * (fixed - d.limit));
    var y = W.y = function (v) { return bottom - (v - low) / (high - low) * (bottom - top); };
    W.inv = function (p) { return low + (bottom - p) / (bottom - top) * (high - low); };
    var far = W.view === "long" && W.long && W.long.distance.length > 1 ? W.long : null;
    // Horizontal scale in metres: along the axis, or upstream from it.
    var x0 = 0, x1 = d.length;
    if (far) {
      x1 = far.distance[far.distance.length - 1];
      x0 = -Math.max(0.04 * x1, 1.1 * (d.crest / 2 + d.down *
        ((fixed === null ? d.limit + d.freeboard : fixed) - far.ground[0])));
    }
    var x = function (v) { return left + (v - x0) / (x1 - x0) * split; };
    var vmax = d.volume[d.volume.length - 1];
    var xv = function (v) { return x2 + (vmax ? v / vmax : 0) * (end - x2); };
    make("text", { x: x2, y: 13, "class": "panel-name" }, svg, "Elevation-storage curve");

    // Gridlines first, then water, embankment and ground over them.
    var levels = nice(low * d.len, high * d.len, Math.max(3, Math.floor((bottom - top) / 34)))
      .filter(function (t) { var q = y(t / d.len); return q >= top - 2 && q <= bottom + 1; });
    levels.forEach(function (t) {
      [[left, left + split], [x2, end]].forEach(function (p) {
        make("line", { x1: p[0], x2: p[1], y1: y(t / d.len), y2: y(t / d.len), "class": "grid" }, svg);
      });
    });
    W.wet = make("g", { "class": "wet" }, svg);
    if (far) W.bank = make("path", { "class": "bank" }, svg); else W.bank = null;
    W.crest = make("line", { x1: left, x2: left + split, "class": "crest" }, svg);
    if (far) W.crest.setAttribute("visibility", "hidden");
    W.levelLeft = make("line", { x1: left, x2: left + split, "class": "level" }, svg);
    var dist = far ? [x0].concat(far.distance) : d.distance;
    var ground = far ? [far.ground[0]].concat(far.ground) : d.ground;
    var path = dist.map(function (s, i) {
      return x(s).toFixed(1) + "," + Math.max(top - 6, y(ground[i])).toFixed(1); }).join("L");
    make("path", { d: "M" + left + "," + bottom + "L" + path + "L" + x(dist[dist.length - 1]).toFixed(1) + "," + bottom + "Z",
                   "class": "ground" }, svg);
    make("path", { d: "M" + path, "class": "surface" }, svg);
    // What lies below ground, over the soil: a foundation or the driven part of a sheet.
    W.foot = null;
    if (d.deep > 0) W.foot = far ? make("path", { "class": "bank below" }, svg) :
      make("path", { "class": "tip" }, svg);
    if (!far) W.crestName = make("text", { x: x(d.distance[d.ground.indexOf(Math.min.apply(null, d.ground))]),
      "text-anchor": "middle", "class": "crest-name" }, svg, "Crest");
    else W.crestName = null;
    W.far = far;
    W.area = make("path", { "class": "stored" }, svg);
    make("path", { "class": "curve", d: "M" + d.level.map(function (v, i) {
      return xv(d.volume[i]).toFixed(1) + "," + y(v).toFixed(1); }).join("L") }, svg);

    levels.forEach(function (t) {
      make("text", { x: left - 8, y: y(t / d.len) + 4, "text-anchor": "end" }, svg, fmt(t));
    });
    make("line", { x1: left, x2: left + split, y1: bottom, y2: bottom, "class": "axis" }, svg);
    make("line", { x1: x2, x2: end, y1: bottom, y2: bottom, "class": "axis" }, svg);
    nice(x0 * d.len, x1 * d.len, Math.max(2, Math.floor(split / 90))).forEach(function (t) {
      make("text", { x: x(t / d.len), y: bottom + 15, "text-anchor": "middle" }, svg, fmt(t));
    });
    // Fewer marks where the numbers are long.
    var wide = 7 * fmt(vmax * d.vol).length + 16;
    nice(0, vmax * d.vol, Math.max(1, Math.floor((end - x2) / Math.max(80, 1.5 * wide)))).forEach(function (t) {
      make("text", { x: xv(t / d.vol), y: bottom + 15, "text-anchor": "middle" }, svg, fmt(t));
    });
    make("text", { x: left + split / 2, y: bottom + 31, "text-anchor": "middle" }, svg,
      (far ? "Distance upstream of dam axis (" : "Distance along dam axis (") + d.lenShort + ")");
    make("text", { x: (x2 + end) / 2, y: bottom + 31, "text-anchor": "middle" }, svg, "Storage (" + d.volName + ")");
    make("text", { x: left - 8, y: 13, "text-anchor": "end" }, svg, d.lenShort);

    // Required volumes as marks on the curve.
    var lowest = -99;
    (d.marks || []).slice().sort(function (p, q) { return q.level - p.level; }).forEach(function (m) {
      // Labels step down so that close ones stay readable.
      var cx = xv(m.volume), cy = y(m.level), ty = Math.max(cy + 14, lowest + 14);
      var flip = cx + 8 + 7 * m.label.length > end;
      lowest = ty;
      var g = make("g", { "class": "need", "data-send": "pick_need", "data-value": m.n }, svg);
      make("circle", { cx: cx, cy: cy, r: 5 }, g);
      make("text", { x: flip ? cx - 8 : cx + 10, y: ty, "text-anchor": flip ? "end" : "start" }, g, m.label);
      make("title", {}, g, "Set water level for " + m.label);
    });

    W.line = make("line", { x1: left + split, x2: end, "class": "level" }, svg);
    W.spot = make("circle", { r: 6, "class": "spot" }, svg);
    W.tag = make("g", { "class": "tag", tabindex: 0, role: "slider", "aria-label": "Water surface elevation",
                        "aria-valuemin": d.base * d.len, "aria-valuemax": d.limit * d.len }, svg);
    make("rect", { x: 0, y: -12, width: gap - 18, height: 24, rx: 4 }, W.tag);
    W.text = make("text", { x: (gap - 18) / 2, y: 4.5, "text-anchor": "middle" }, W.tag);
    W.tagX = left + split + 7;

    W.x = x; W.xv = xv; W.bottom = bottom; W.x2 = x2; W.left = left;
    // Keep the marks above the line.
    svg.querySelectorAll(".need").forEach(function (g) { svg.insertBefore(g, W.tag); });
    svg.addEventListener("pointerdown", function (e) {
      if (e.target.closest("[data-send]")) return;
      W.drag = true;
      svg.setPointerCapture(e.pointerId);
      W.set(W.inv(e.offsetY), true);
      W.tag.focus({ preventScroll: true });
      e.preventDefault();
    });
    svg.addEventListener("pointermove", function (e) { if (W.drag) W.set(W.inv(e.offsetY), true); });
    ["pointerup", "pointercancel"].forEach(function (n) {
      svg.addEventListener(n, function () { if (W.drag) { W.drag = false; W.tell(true); } });
    });
    W.tag.addEventListener("keydown", function (e) {
      var step = (d.limit - d.base) / (e.shiftKey ? 20 : 200);
      var go = { ArrowUp: step, ArrowDown: -step }[e.key];
      if (e.key === "Home") { W.set(d.base, true); W.tell(true); e.preventDefault(); }
      if (e.key === "End") { W.set(d.limit, true); W.tell(true); e.preventDefault(); }
      if (go) { W.set(W.level + go, true); W.tell(true); e.preventDefault(); }
    });
    W.set(W.level === null ? d.limit : W.level, false);
  };

  W.set = function (v, tell) {
    var d = W.d;
    if (!d || !W.line) return;
    v = W.level = Math.min(d.limit, Math.max(d.base, v));
    var yy = W.y(v);
    [W.line, W.levelLeft].forEach(function (l) { l.setAttribute("y1", yy); l.setAttribute("y2", yy); });
    var crest = W.fixed === null ? v + d.freeboard : W.fixed, yc = W.y(crest);
    W.crest.setAttribute("y1", yc); W.crest.setAttribute("y2", yc);
    if (W.crestName) W.crestName.setAttribute("y", Math.min(yc, yy) - 5);
    W.tag.setAttribute("transform", "translate(" + W.tagX + "," + yy + ")");
    W.text.textContent = (v * d.len).toLocaleString("en-US",
      { minimumFractionDigits: 1, maximumFractionDigits: 1, useGrouping: false }) + " " + d.lenShort;
    W.tag.setAttribute("aria-valuenow", v * d.len);
    W.tag.setAttribute("aria-valuetext", fmt(v * d.len) + " " + d.lenName);
    // Volume between the sampled levels.
    var i = 1;
    while (i < d.level.length - 1 && d.level[i] < v) i++;
    var f = (v - d.level[i - 1]) / Math.max(1e-9, d.level[i] - d.level[i - 1]);
    var vol = d.volume[i - 1] + Math.min(1, Math.max(0, f)) * (d.volume[i] - d.volume[i - 1]);
    W.spot.setAttribute("cx", W.xv(vol)); W.spot.setAttribute("cy", yy);
    var a = "M" + W.x2 + "," + W.y(d.level[0]);
    for (var k = 0; k < i; k++) a += "L" + W.xv(d.volume[k]).toFixed(1) + "," + W.y(d.level[k]).toFixed(1);
    W.area.setAttribute("d", a + "L" + W.xv(vol).toFixed(1) + "," + yy + "L" + W.x2 + "," + yy + "Z");
    W.wet.innerHTML = "";
    if (W.far) {
      // Water up the valley as far as the ground stays below it, and the dam itself.
      var g = W.far.ground, s = W.far.distance, k = 0, p = "";
      while (k < g.length && g[k] < v) { p += "L" + W.x(s[k]).toFixed(1) + "," + W.y(g[k]).toFixed(1); k++; }
      var last = W.x(s[Math.max(0, k - 1)]);
      if (k > 0 && k < g.length) last = W.x(s[k - 1] + (v - g[k - 1]) / Math.max(1e-9, g[k] - g[k - 1]) * (s[k] - s[k - 1]));
      if (k) make("path", { d: "M" + W.x(0) + "," + yy + p + "L" + last.toFixed(1) + "," + yy + "Z" }, W.wet);
      var c = crest, b = g[0], half = d.crest / 2, thin = d.up === 0 && d.down === 0;
      var span = function (a0, a1, lo, hi) {
        // Thin walls are drawn at least three pixels wide.
        var p0 = W.x(a0), p1 = W.x(a1), more = Math.max(0, 3.4 - (p1 - p0)) / 2;
        return "M" + (p0 - more).toFixed(1) + "," + W.y(lo).toFixed(1) + "V" + W.y(hi).toFixed(1) +
          "H" + (p1 + more).toFixed(1) + "V" + W.y(lo).toFixed(1) + "Z";
      };
      W.levelLeft.setAttribute("x1", W.x(half + d.up * Math.max(0, c - v))); W.levelLeft.setAttribute("x2", last);
      W.bank.setAttribute("d", thin ? span(-half, half, b, c) :
        "M" + [[-half - d.down * (c - b), b], [-half, c], [half, c], [half + d.up * (c - b), b]]
        .map(function (q) { return W.x(q[0]).toFixed(1) + "," + W.y(q[1]).toFixed(1); }).join("L") + "Z");
      W.bank.classList.toggle("solid", d.type === "sheet");
      if (W.foot) {
        W.foot.setAttribute("d", span(-half - d.down * (c - b), half + d.up * (c - b), b - d.deep, b));
        W.foot.classList.toggle("solid", d.type === "sheet");
      }
    } else {
      var from = Infinity, to = -Infinity;
      d.contact.forEach(function (c) {
        if (c[2] === null || c[2] >= v) return;
        from = Math.min(from, c[0]); to = Math.max(to, c[1]);
        make("rect", { x: W.x(c[0]), y: yy, width: W.x(c[1]) - W.x(c[0]) + 0.6, height: W.bottom - yy }, W.wet);
      });
      if (W.foot) {
        // Depth of the foundation or sheet below the ground, where the dam stands.
        var tip = "", pen = "M";
        d.distance.forEach(function (s, i) {
          if (d.ground[i] >= crest) { pen = "M"; return; }
          tip += pen + W.x(s).toFixed(1) + "," + Math.min(W.bottom, W.y(d.ground[i] - d.deep)).toFixed(1);
          pen = "L";
        });
        W.foot.setAttribute("d", tip || "M0,0");
      }
      if (to < from) { from = to = 0; }
      W.levelLeft.setAttribute("x1", W.x(from)); W.levelLeft.setAttribute("x2", W.x(to));
    }
    if (tell) W.tell(false);
  };

  // While dragging, R hears about the level a few times a second.
  W.last = 0;
  W.tell = function (now) {
    var t = Date.now();
    if (!now && t - W.last < 250) return;
    W.last = t;
    send("dragged_level", W.level);
  };

  on("section", function (m) { W.d = m.base === undefined ? null : m; W.long = null; W.draw(); });
  on("long", function (m) { W.long = m.distance ? m : null; if (W.view === "long") W.draw(); });
  on("level", function (m) { if (!W.drag) W.set(m.value, false); });

  /* Buttons that act on the page or name a row -------------------------------- */
  document.addEventListener("click", function (e) {
    var b = e.target.closest("[data-draw], [data-send], [data-tab], [data-view], [data-help]");
    if (!b || b.disabled) return;
    if (b.dataset.help) S.guide(b.dataset.help);
    if (b.dataset.draw) setMode(S.mode === b.dataset.draw ? null : b.dataset.draw);
    if (b.dataset.send) send(b.dataset.send, b.dataset.value);
    if (b.dataset.tab) S.tab(b.dataset.tab);
    if (b.dataset.view) {
      W.view = b.dataset.view;
      document.querySelectorAll("[data-view]").forEach(function (q) {
        q.setAttribute("aria-pressed", String(q === b)); });
      Shiny.setInputValue("section_view", W.view);
      W.draw();
    }
  });
  // Fields that belong to a row of a table or list.
  document.addEventListener("change", function (e) {
    var d = e.target.dataset;
    if (!d) return;
    if (d.vertex) send("typed_vertex", { i: +d.vertex, axis: d.axis, value: e.target.value });
    if (d.rename) send("rename_scenario", { id: d.rename, name: e.target.value });
    if (d.see) send("see_scenario", { id: d.see, on: e.target.checked });
  });
  document.addEventListener("keydown", function (e) {
    if (e.key === "Enter" && e.target.dataset && (e.target.dataset.vertex || e.target.dataset.rename)) e.target.blur();
  });
  document.addEventListener("focusin", function (e) {
    if (e.target.dataset && e.target.dataset.vertex && !S.mode) choose(+e.target.dataset.vertex - 1);
  });

  /* User guide ----------------------------------------------------------------- */
  S.guide = function (id) {
    var g = el("guide");
    if (!g.open) g.showModal();
    el("guide_find").value = "";
    find("");
    var at = el("guide_" + id);
    if (at) at.scrollIntoView();
  };
  function find(text) {
    text = text.trim().toLowerCase();
    var any = false;
    document.querySelectorAll("#guide article > section").forEach(function (s) {
      var hit = !text || s.textContent.toLowerCase().indexOf(text) >= 0;
      s.hidden = !hit;
      any = any || hit;
      var a = document.querySelector("#guide nav a[href='#" + s.id + "']");
      if (a) a.parentNode.hidden = !hit;
    });
    el("guide_none").hidden = any;
  }
  document.addEventListener("input", function (e) { if (e.target.id === "guide_find") find(e.target.value); });
  document.addEventListener("click", function (e) {
    if (e.target.closest("#guide_close") || e.target.id === "guide") el("guide").close();
    var a = e.target.closest("#guide a[href^='#guide_']");
    if (a) { e.preventDefault(); el(a.getAttribute("href").slice(1)).scrollIntoView({ block: "start" }); }
  });

  // The vertex table is drawn again after each change, so mark the chosen row once more.
  window.jQuery(document).on("shiny:value", function (e) {
    if (e.name === "vertices" && S.chosen !== null) setTimeout(function () { if (S.chosen !== null) choose(S.chosen); }, 0);
  });

  S.tab = function (name) {
    document.querySelectorAll("[data-tab]").forEach(function (b) {
      b.setAttribute("aria-selected", String(b.dataset.tab === name));
    });
    document.querySelectorAll(".sheet").forEach(function (s) { s.hidden = s.id !== "sheet_" + name; });
    Shiny.setInputValue("tab", name);
    shown = name;
    if (name !== "dam" && S.chosen !== null) choose(null);
    marks();
    // Hidden outputs need to hear that they are visible now.
    window.jQuery("#sheet_" + name).trigger("shown");
  };
  Shiny.addCustomMessageHandler("studio-tab", function (m) { S.tab(m.name); });
  document.addEventListener("DOMContentLoaded", function () {
    new ResizeObserver(function () { W.draw(); }).observe(el("water"));
  });
})();
