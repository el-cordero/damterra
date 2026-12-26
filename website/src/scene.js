// The three-dimensional view of the terrain, the reservoir and the dam. Draws only when something changes.
(function () {
  "use strict";
  const D = window.Damterra, FLOOR = 225, STRETCH = 4;

  const rgb = (s) => [1, 3, 5].map((i) => parseInt(s.slice(i, i + 2), 16) / 255);
  const PALETTE = {
    light: { low: "#cfc7b1", high: "#f3efe4", line: "#6f6248", shallow: "#7db7d3", deep: "#0a4f78", dam: "#d2450e", shore: "#ffffff", lineA: 0.42, dark: 0.5 },
    dark: { low: "#26343a", high: "#5a625c", line: "#d8cfae", shallow: "#4fa3cc", deep: "#0c4568", dam: "#f0632b", shore: "#bfe3f4", lineA: 0.22, dark: 0.42 }
  };

  const TERRAIN_VS = `#version 300 es
  precision highp float; precision highp sampler2D;
  layout(location=0) in uvec2 cell; uniform sampler2D ground, joins; uniform mat4 view; uniform vec4 frame; uniform float level;
  out vec2 at; out float far;
  void main(){ ivec2 c=ivec2(cell); float h=texelFetch(ground,c,0).r, e=texelFetch(joins,c,0).r;
    float y=(e<level&&h<level)?level:h; at=vec2(c)+.5;
    vec4 p=view*vec4(at.x*frame.x+frame.y,(y-${FLOOR}.)*${STRETCH}.,at.y*frame.x+frame.z,1.); far=p.w; gl_Position=p; }`;
  const TERRAIN_FS = `#version 300 es
  precision highp float; precision highp sampler2D;
  in vec2 at; in float far; out vec4 colour; uniform sampler2D ground, joins, shade; uniform float level, reach, lineA, dark;
  uniform vec3 low, high, line, shallow, deep, shore; uniform vec2 size;
  float sample_(vec2 p){ vec2 q=p-.5; ivec2 i=ivec2(floor(q)); vec2 f=q-vec2(i); ivec2 m=ivec2(size)-1;
    float a=texelFetch(ground,clamp(i,ivec2(0),m),0).r, b=texelFetch(ground,clamp(i+ivec2(1,0),ivec2(0),m),0).r,
      c=texelFetch(ground,clamp(i+ivec2(0,1),ivec2(0),m),0).r, d=texelFetch(ground,clamp(i+ivec2(1,1),ivec2(0),m),0).r;
    return mix(mix(a,b,f.x),mix(c,d,f.x),f.y); }
  float contour(float g,float w,float every,float px){ float v=g/every, k=abs(fract(v-.5)-.5)/max(w/every,1e-5); return (1.-smoothstep(px-.6,px+.6,k))*(1.-smoothstep(.12,.42,w/every)); }
  void main(){ float g=sample_(at), w=fwidth(g), s=texture(shade,at/size).r;
    float e=texelFetch(joins,clamp(ivec2(at),ivec2(0),ivec2(size)-1),0).r;
    vec3 c=mix(low,high,smoothstep(222.,268.,g))*mix(dark,1.08,s);
    float k=max(contour(g,w,5.,.5)*.55,contour(g,w,25.,.9));
    c=mix(c,line,k*lineA);
    if(e<level&&g<level){ float d=level-g; vec3 b=mix(shallow,deep,1.-exp(-d/7.));
      b=mix(b,shallow,.16*(s-.5)); float edge=1.-smoothstep(.6,1.8,d/max(w,1e-4)); c=mix(b,shore,edge*.55); }
    vec2 q=min(at,size-at); float a=smoothstep(4.,70.,min(q.x,q.y))*(1.-smoothstep(reach*.55,reach,far));
    colour=vec4(c*a,a); }`;
  const DAM_VS = `#version 300 es
  layout(location=0) in vec3 p; layout(location=1) in float lit; uniform mat4 view; out float l; void main(){ l=lit; gl_Position=view*vec4(p,1.); }`;
  const DAM_FS = `#version 300 es
  precision highp float; in float l; uniform vec3 dam; out vec4 colour; void main(){ colour=vec4(mix(dam*l,vec3(1.),max(0.,l-1.)),1.); }`;

  function multiply(a, b) {
    const o = new Float32Array(16);
    for (let c = 0; c < 4; c++) for (let r = 0; r < 4; r++) for (let k = 0; k < 4; k++) o[c * 4 + r] += a[k * 4 + r] * b[c * 4 + k];
    return o;
  }

  class Scene {
    constructor(canvas, grid, dark) {
      const gl = canvas.getContext("webgl2", { antialias: true, alpha: true, premultipliedAlpha: true, powerPreference: "high-performance" });
      if (!gl) throw new Error("no WebGL");
      Object.assign(this, { canvas, gl, grid, level: 0, camera: { x: 0, z: 0, y: 40, turn: 0, tilt: 0.4, far: 1700 }, listeners: [] });
      this.x0 = grid.xmin + grid.nc * grid.res / 2; this.y0 = grid.ymax - grid.nr * grid.res / 2;
      this.terrain = this.program(TERRAIN_VS, TERRAIN_FS); this.dam = this.program(DAM_VS, DAM_FS);
      const { nc, nr } = grid;
      this.ground = this.texture(gl.R32F, gl.RED, gl.FLOAT, grid.z, gl.NEAREST);
      this.joinValues = new Float32Array(nc * nr).fill(1e9); this.touched = [];
      this.joins = this.texture(gl.R32F, gl.RED, gl.FLOAT, this.joinValues, gl.NEAREST);
      this.shade = this.texture(gl.R8, gl.RED, gl.UNSIGNED_BYTE, this.shading(), gl.LINEAR_MIPMAP_LINEAR);
      gl.generateMipmap(gl.TEXTURE_2D);
      const any = gl.getExtension("EXT_texture_filter_anisotropic");
      if (any) gl.texParameterf(gl.TEXTURE_2D, any.TEXTURE_MAX_ANISOTROPY_EXT, 8);
      this.meshArray = gl.createVertexArray(); this.meshCells = gl.createBuffer(); this.meshIndex = gl.createBuffer();
      this.damArray = gl.createVertexArray(); this.damBuffer = gl.createBuffer(); this.damCount = 0;
      gl.enable(gl.DEPTH_TEST); gl.enable(gl.BLEND); gl.blendFunc(gl.ONE, gl.ONE_MINUS_SRC_ALPHA);
      this.setTheme(dark);
      new ResizeObserver(() => this.resize()).observe(canvas);
      canvas.addEventListener("webglcontextlost", (e) => { e.preventDefault(); this.lost = true; canvas.classList.remove("ready"); });
      this.resize();
    }
    setTheme(dark) {
      const p = PALETTE[dark ? "dark" : "light"];
      this.colours = {}; for (const n in p) this.colours[n] = typeof p[n] === "string" ? rgb(p[n]) : p[n];
      this.draw();
    }
    program(vs, fs) {
      const gl = this.gl, p = gl.createProgram();
      for (const [type, src] of [[gl.VERTEX_SHADER, vs], [gl.FRAGMENT_SHADER, fs]]) {
        const s = gl.createShader(type); gl.shaderSource(s, src); gl.compileShader(s);
        if (!gl.getShaderParameter(s, gl.COMPILE_STATUS)) throw new Error(gl.getShaderInfoLog(s));
        gl.attachShader(p, s);
      }
      gl.linkProgram(p);
      if (!gl.getProgramParameter(p, gl.LINK_STATUS)) throw new Error(gl.getProgramInfoLog(p));
      const u = {}, n = gl.getProgramParameter(p, gl.ACTIVE_UNIFORMS);
      for (let i = 0; i < n; i++) { const a = gl.getActiveUniform(p, i); u[a.name] = gl.getUniformLocation(p, a.name); }
      return { p, u };
    }
    texture(inner, format, type, data, filter) {
      const gl = this.gl, t = gl.createTexture();
      gl.bindTexture(gl.TEXTURE_2D, t); gl.pixelStorei(gl.UNPACK_ALIGNMENT, 1);
      gl.texImage2D(gl.TEXTURE_2D, 0, inner, this.grid.nc, this.grid.nr, 0, format, type, data);
      for (const k of [gl.TEXTURE_WRAP_S, gl.TEXTURE_WRAP_T]) gl.texParameteri(gl.TEXTURE_2D, k, gl.CLAMP_TO_EDGE);
      gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MIN_FILTER, filter); gl.texParameteri(gl.TEXTURE_2D, gl.TEXTURE_MAG_FILTER, filter === gl.NEAREST ? filter : gl.LINEAR);
      return t;
    }
    // Light from the south-west, combined with the height above the surroundings so that valleys read as valleys.
    shading() {
      const { z, nc, nr, res } = this.grid, out = new Uint8Array(nc * nr), wide = this.blur(z, 14), near = this.blur(z, 4);
      const lx = -0.62, ly = -0.42, lz = 0.66, f = 5 / (2 * res);
      for (let j = 0, i = 0; j < nr; j++) for (let x = 0; x < nc; x++, i++) {
        const dx = (z[x < nc - 1 ? i + 1 : i] - z[x ? i - 1 : i]) * f, dy = (z[j ? i - nc : i] - z[j < nr - 1 ? i + nc : i]) * f;
        const n = 1 / Math.sqrt(dx * dx + dy * dy + 1), lit = Math.max(0, (-dx * lx - dy * ly + lz) * n);
        const v = 0.16 + 0.72 * lit + 0.012 * (z[i] - wide[i]) + 0.03 * (z[i] - near[i]);
        out[i] = 255 * Math.min(1, Math.max(0, v));
      }
      return out;
    }
    blur(z, r) {
      const { nc, nr } = this.grid, a = new Float32Array(z.length), b = new Float32Array(z.length), w = 2 * r + 1;
      for (let j = 0; j < nr; j++) {
        let s = 0; const o = j * nc, at = (x) => z[o + Math.min(nc - 1, Math.max(0, x))];
        for (let x = -r; x <= r; x++) s += at(x);
        for (let x = 0; x < nc; x++) { a[o + x] = s / w; s += at(x + r + 1) - at(x - r); }
      }
      const sum = new Float64Array(nc), row = (j) => Math.min(nr - 1, Math.max(0, j)) * nc;
      for (let j = -r; j <= r; j++) for (let x = 0, o = row(j); x < nc; x++) sum[x] += a[o + x];
      for (let j = 0; j < nr; j++) { const p = row(j + r + 1), m = row(j - r), o = j * nc; for (let x = 0; x < nc; x++) { b[o + x] = sum[x] / w; sum[x] += a[p + x] - a[m + x]; } }
      return b;
    }
    // Rows and columns of the drawn grid lie closest together around the dam.
    focus(x, y) {
      const gl = this.gl, { nc, nr, res, xmin, ymax } = this.grid, small = Math.min(innerWidth, innerHeight) < 600 ? 0.6 : 1;
      const lines = (c, n) => {
        const out = [c], go = (dir) => { let p = c, k = 0; while (p > 0 && p < n - 1) { const far = Math.abs(p - c) * 1; p += dir * (far < 120 * small ? 1 : far < 300 * small ? 2 : far < 640 ? 4 : 7); p = Math.min(n - 1, Math.max(0, p)); dir < 0 ? out.unshift(p) : out.push(p); if (++k > 2000) break; } };
        go(-1); go(1); return out;
      };
      const cx = lines(Math.max(1, Math.min(nc - 2, Math.round((x - xmin) / res))), nc), cy = lines(Math.max(1, Math.min(nr - 2, Math.round((ymax - y) / res))), nr);
      const w = cx.length, h = cy.length, v = new Uint16Array(w * h * 2), t = new Uint32Array((w - 1) * (h - 1) * 6);
      for (let j = 0, i = 0; j < h; j++) for (let k = 0; k < w; k++) { v[i++] = cx[k]; v[i++] = cy[j]; }
      for (let j = 0, i = 0; j < h - 1; j++) for (let k = 0; k < w - 1; k++) { const a = j * w + k; t[i++] = a; t[i++] = a + w; t[i++] = a + 1; t[i++] = a + 1; t[i++] = a + w; t[i++] = a + w + 1; }
      gl.bindVertexArray(this.meshArray);
      gl.bindBuffer(gl.ARRAY_BUFFER, this.meshCells); gl.bufferData(gl.ARRAY_BUFFER, v, gl.DYNAMIC_DRAW);
      gl.enableVertexAttribArray(0); gl.vertexAttribIPointer(0, 2, gl.UNSIGNED_SHORT, 0, 0);
      gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER, this.meshIndex); gl.bufferData(gl.ELEMENT_ARRAY_BUFFER, t, gl.DYNAMIC_DRAW);
      this.meshCount = t.length;
    }
    // Every cell gets the level at which it joins. Neighbours on the same side of the dam are included, so that
    // the shoreline can follow the ground between cell centres.
    setModel(m) {
      const e = this.joinValues, gl = this.gl, nc = this.grid.nc;
      for (const i of this.touched) e[i] = 1e9;
      const t = this.touched = [];
      const cut = new Map(); for (const [a, b] of m.links) cut.has(a) ? cut.get(a).push(b) : cut.set(a, [b]);
      for (let i = 0; i < m.cells.length; i++) { e[m.cells[i]] = m.level[i]; t.push(m.cells[i]); }
      const n = t.length, other = new Set(m.links.map((l) => l[1]));
      for (let i = 0; i < n; i++) { const c = t[i], no = cut.get(c); for (const j of [c - nc, c - 1, c + 1, c + nc, c - nc - 1, c - nc + 1, c + nc - 1, c + nc + 1]) if (e[j] === 1e9 && !(no && no.includes(j)) && !other.has(j)) { e[j] = e[c]; t.push(j); } }
      gl.bindTexture(gl.TEXTURE_2D, this.joins);
      gl.texSubImage2D(gl.TEXTURE_2D, 0, 0, 0, nc, this.grid.nr, gl.RED, gl.FLOAT, e);
    }
    place(x, y, z) { return [x - this.x0, (z - FLOOR) * STRETCH, this.y0 - y]; }
    setDam(e, design) {
      const g = this.grid, gl = this.gl, out = [], line = e.axis, [a, b] = e.span, n = Math.max(12, Math.ceil((b - a) / 5)), rows = [];
      const sun = (dx, dy, dz) => { const k = Math.hypot(dx, dy, dz); return (-0.62 * dx - 0.42 * dy + 0.66 * dz) / k; };
      const row = (x, y, dx, dy) => rows.push([[e.upSide, design.up], [-e.upSide, design.down]].map(([side, slope]) => {
        const nx = -dy * side, ny = dx * side, half = design.width / 2; let d = half;
        for (; d < 400; d += 2) { const z = D.bilinear(g, x + nx * d, y + ny * d); if (!(e.crest - (d - half) / slope > z - 1.5)) break; }
        return { crest: [x + nx * half, y + ny * half, e.crest], toe: [x + nx * d, y + ny * d, e.crest - (d - half) / slope], lit: 0.8 + 0.35 * Math.max(0, sun(nx, ny, slope / 1.6)) };
      }));
      let start = 0, last = null;
      for (let k = 0; k < line.length - 1; k++) {
        const p = line[k], q = line[k + 1], len = Math.hypot(q[0] - p[0], q[1] - p[1]), dx = (q[0] - p[0]) / len, dy = (q[1] - p[1]) / len;
        const lo = Math.max(a, start) - start, hi = Math.min(b, start + len) - start; start += len;
        if (hi <= lo) continue;
        // The faces turn around the axis at a bend.
        if (last) { const t = Math.atan2(last[0] * dy - last[1] * dx, last[0] * dx + last[1] * dy); for (let i = 1; i < 10; i++) { const c = Math.cos(t * i / 10), s = Math.sin(t * i / 10); row(p[0], p[1], last[0] * c - last[1] * s, last[0] * s + last[1] * c); } }
        const m = Math.max(2, Math.ceil((hi - lo) / (b - a) * n)); for (let i = 0; i <= m; i++) { const s = lo + (hi - lo) * i / m; row(p[0] + dx * s, p[1] + dy * s, dx, dy); }
        last = [dx, dy];
      }
      const put = (p, l) => out.push(...this.place(...p), l), quad = (p, q, r, s, l) => { put(p, l); put(q, l); put(r, l); put(r, l); put(q, l); put(s, l); };
      for (let i = 1; i < rows.length; i++) {
        const [u0, d0] = rows[i - 1], [u1, d1] = rows[i];
        quad(u0.crest, u1.crest, d0.crest, d1.crest, 1.3); for (const [p, q] of [[u0, u1], [d0, d1]]) { put(p.toe, p.lit * 0.72); put(q.toe, q.lit * 0.72); put(p.crest, p.lit); put(p.crest, p.lit); put(q.toe, q.lit * 0.72); put(q.crest, q.lit); }
      }
      gl.bindVertexArray(this.damArray); gl.bindBuffer(gl.ARRAY_BUFFER, this.damBuffer);
      gl.bufferData(gl.ARRAY_BUFFER, new Float32Array(out), gl.DYNAMIC_DRAW);
      gl.enableVertexAttribArray(0); gl.vertexAttribPointer(0, 3, gl.FLOAT, false, 16, 0);
      gl.enableVertexAttribArray(1); gl.vertexAttribPointer(1, 1, gl.FLOAT, false, 16, 12);
      this.damCount = out.length / 4;
    }
    resize() {
      const r = Math.min(devicePixelRatio || 1, this.canvas.clientWidth < 700 ? 2 : 1.75), w = Math.round(this.canvas.clientWidth * r), h = Math.round(this.canvas.clientHeight * r);
      if (w && h && (this.canvas.width !== w || this.canvas.height !== h)) { this.canvas.width = w; this.canvas.height = h; this.draw(true); }
    }
    matrices() {
      const c = this.camera, w = this.canvas.width, h = this.canvas.height, ct = Math.cos(c.tilt), st = Math.sin(c.tilt), ca = Math.cos(c.turn), sa = Math.sin(c.turn);
      // turn: direction of view, clockwise from north. The eye lies behind the target.
      const dir = [sa * ct, -st, -ca * ct], eye = [c.x - dir[0] * c.far, c.y - dir[1] * c.far, c.z - dir[2] * c.far], right = [ca, 0, sa];
      const up = [right[1] * dir[2] - right[2] * dir[1], right[2] * dir[0] - right[0] * dir[2], right[0] * dir[1] - right[1] * dir[0]];
      const dot = (a) => -(a[0] * eye[0] + a[1] * eye[1] + a[2] * eye[2]);
      const look = [right[0], up[0], -dir[0], 0, right[1], up[1], -dir[1], 0, right[2], up[2], -dir[2], 0, dot(right), dot(up), -dot(dir), 1];
      const f = 1 / Math.tan(0.29), near = c.far * 0.05, far = 24000, k = w / h, shift = this.shift || 0;
      const proj = [f / Math.max(k, 0.9), 0, 0, 0, 0, f * k / Math.max(k, 0.9), 0, 0, 0, shift, (far + near) / (near - far), -1, 0, 0, 2 * far * near / (near - far), 0];
      this.view = multiply(proj, look); this.eye = eye; this.basis = { dir, right, up, fx: Math.max(k, 0.9) / f, fy: Math.max(k, 0.9) / f / k, shift };
    }
    draw(now) {
      if (now) { cancelAnimationFrame(this.waiting); this.waiting = 0; return this.render(); }
      if (!this.waiting) this.waiting = requestAnimationFrame(() => { this.waiting = 0; this.render(); });
    }
    render() {
      if (this.lost || !this.meshCount) return;
      const gl = this.gl, c = this.colours, g = this.grid;
      this.matrices();
      gl.viewport(0, 0, this.canvas.width, this.canvas.height); gl.clearColor(0, 0, 0, 0); gl.clear(gl.COLOR_BUFFER_BIT | gl.DEPTH_BUFFER_BIT);
      const { p, u } = this.terrain; gl.useProgram(p);
      [this.ground, this.joins, this.shade].forEach((t, i) => { gl.activeTexture(gl.TEXTURE0 + i); gl.bindTexture(gl.TEXTURE_2D, t); });
      gl.uniform1i(u.ground, 0); gl.uniform1i(u.joins, 1); gl.uniform1i(u.shade, 2); gl.activeTexture(gl.TEXTURE0);
      gl.uniformMatrix4fv(u.view, false, this.view); gl.uniform4f(u.frame, g.res, g.xmin - this.x0, this.y0 - g.ymax, 0);
      gl.uniform2f(u.size, g.nc, g.nr); gl.uniform1f(u.level, this.level); gl.uniform1f(u.reach, Math.max(14500, this.camera.far * 2.4));
      gl.uniform1f(u.lineA, c.lineA); gl.uniform1f(u.dark, c.dark);
      for (const n of ["low", "high", "line", "shallow", "deep", "shore"]) gl.uniform3fv(u[n], c[n]);
      gl.bindVertexArray(this.meshArray); gl.drawElements(gl.TRIANGLES, this.meshCount, gl.UNSIGNED_INT, 0);
      if (this.damCount) { gl.useProgram(this.dam.p); gl.uniformMatrix4fv(this.dam.u.view, false, this.view); gl.uniform3fv(this.dam.u.dam, c.dam); gl.bindVertexArray(this.damArray); gl.drawArrays(gl.TRIANGLES, 0, this.damCount); }
      for (const f of this.listeners) f(this);
    }
    // Page position of a map point, in CSS pixels of the canvas.
    project(x, y, z) {
      const p = this.place(x, y, z), v = this.view, w = v[3] * p[0] + v[7] * p[1] + v[11] * p[2] + v[15];
      return { x: ((v[0] * p[0] + v[4] * p[1] + v[8] * p[2] + v[12]) / w * 0.5 + 0.5) * this.canvas.clientWidth, y: (0.5 - (v[1] * p[0] + v[5] * p[1] + v[9] * p[2] + v[13]) / w * 0.5) * this.canvas.clientHeight, front: w > 0 };
    }
    // Map point under a page position.
    pick(px, py) {
      const b = this.basis, g = this.grid, sx = (px / this.canvas.clientWidth * 2 - 1) * b.fx, sy = (1 - py / this.canvas.clientHeight * 2 + b.shift) * b.fy;
      const d = [0, 1, 2].map((i) => b.dir[i] + b.right[i] * sx + b.up[i] * sy);
      let last = null;
      for (let t = 20; t < 22000; t += Math.max(4, t * 0.004)) {
        const x = this.eye[0] + d[0] * t + this.x0, y = this.y0 - (this.eye[2] + d[2] * t), h = (this.eye[1] + d[1] * t) / STRETCH + FLOOR, z = D.bilinear(g, x, y);
        if (z === z && h <= z) return last || [x, y];
        last = z === z ? [x, y] : null;
      }
      return null;
    }
  }
  window.DamterraScene = Scene;
})();
