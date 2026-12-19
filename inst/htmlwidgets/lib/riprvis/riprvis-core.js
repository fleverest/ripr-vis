/* riprvis core: palette, geometry and field helpers. No DOM, so it also loads
 * under node for testing. The constants mirror R/palette.R and R/frame.R. */
(function (root) {
  "use strict";

  var C = {
    INK: "#1f1d1a", CLAY: "#b8452f", COOL: "#2c6e8f", EDGE: "#8d867a",
    PART_FILL: "#dedad0", PART_EDGE: "#9c9488",
    PRUNED_FILL: "#e6e2d8", PRUNED_EDGE: "#c9c3b6",
    HATCH: "#6e665a", HATCH_BG: "#f4f1ea", HATCH_EVERY: 12, HATCH_WIDE: 2, NA: "#cfcabf",
    RUNS: ["#2a6aa8", "#b8452f", "#2f8f6f", "#8455b0", "#b5820a"],
    STOPS: [-1, -0.6, -0.25, 0, 0.25, 0.6, 1],
    COLS: ["#1d4a63", "#2c6e8f", "#a9c8d8", "#f4f1ea", "#e3ae9a", "#b8452f", "#7a2415"],
    Z_INF: 999, WASH: 0.7,
    LIMITS: [1.1, 1.2, 1.5, 2, 3, 5, 10, 30, 100, 1000],
    LIMIT_MID: [1.05, 1.1, 1.2, 1.4, 1.7, 2, 3, 5, 10, 30]
  };
  var SQ3 = Math.sqrt(3) / 2;
  var TERNARY = [[0.5, SQ3], [0, 0], [1, 0]];

  function hex(h) {
    return [parseInt(h.slice(1, 3), 16), parseInt(h.slice(3, 5), 16), parseInt(h.slice(5, 7), 16)];
  }
  var RGB = C.COLS.map(hex), RGB_HATCH = hex(C.HATCH), RGB_HATCH_BG = hex(C.HATCH_BG), RGB_NA = hex(C.NA);

  // JSON unboxes length-one vectors and writes an absent value as {}.
  function arr(x) {
    if (x === null || x === undefined) return [];
    if (Array.isArray(x)) return x;
    if (typeof x === "object") return [];
    return [x];
  }
  function pts(x) { return arr(x).map(arr); }

  // Is raster pixel (i, j) on a line of the crosshatch?
  function onHatch(i, j) {
    var m = C.HATCH_EVERY, a = (i + j) % m, b = ((i - j) % m + m) % m;
    return a < C.HATCH_WIDE || b < C.HATCH_WIDE;
  }

  // [r, g, b] for a log10 value: null for a missing one; at the sentinel for
  // infinity, the hatch's line colour where `hatch` and its background
  // elsewhere. `wash` mixes towards white.
  function fieldRGB(z, limit, wash, hatch) {
    var c;
    if (z === null || z === undefined || isNaN(z)) return null;
    if (z >= C.Z_INF) c = hatch ? RGB_HATCH : RGB_HATCH_BG;
    else {
      var u = Math.max(-1, Math.min(1, z / limit)), i = 0;
      while (i < C.STOPS.length - 2 && u > C.STOPS[i + 1]) i++;
      var t = (u - C.STOPS[i]) / (C.STOPS[i + 1] - C.STOPS[i]);
      c = [0, 1, 2].map(function (k) { return RGB[i][k] + t * (RGB[i + 1][k] - RGB[i][k]); });
    }
    wash = wash || 0;
    return c.map(function (v) { return Math.round(v + (255 - v) * wash); });
  }
  function fieldCSS(z, limit, wash) {
    var c = fieldRGB(z, limit, wash) || RGB_NA;
    return "rgb(" + c[0] + "," + c[1] + "," + c[2] + ")";
  }

  function keyTicks(limit) {
    var top = Math.pow(10, limit), up = null;
    C.LIMITS.forEach(function (l, i) {
      if (Math.abs(l - top) < 1e-6 * top) up = [C.LIMIT_MID[i], l];
    });
    if (!up) up = [Number(Math.sqrt(top).toPrecision(2)), Number(top.toPrecision(2))];
    return up;
  }

  function toXY(theta, geometry) {
    theta = arr(theta);
    if (geometry === "ternary") {
      return [theta[0] * TERNARY[0][0] + theta[1] * TERNARY[1][0] + theta[2] * TERNARY[2][0],
              theta[0] * TERNARY[0][1]];
    }
    if (geometry === "line") return [theta[0], 0];
    return [theta[0], theta[1]];
  }
  function ternaryBary(x, y) {
    var b1 = y / SQ3, b3 = x - b1 / 2;
    return [b1, 1 - b1 - b3, b3];
  }
  // Drawing coordinates back to theta.
  function toTheta(x, y, geometry) {
    if (geometry === "ternary") return ternaryBary(x, y);
    if (geometry === "line") return [x];
    return [x, y];
  }

  function inPart(part, theta, tol) {
    var a = pts(part.a), b = arr(part.b);
    for (var i = 0; i < a.length; i++) {
      var s = -b[i];
      for (var k = 0; k < theta.length; k++) s += a[i][k] * theta[k];
      if (s > tol) return false;
    }
    return true;
  }
  function inAnyPart(parts, theta, tol) {
    for (var i = 0; i < parts.length; i++) if (inPart(parts[i], theta, tol)) return true;
    return false;
  }

  // Bilinear value of a grid field at fractional grid position (fx, fy);
  // infinite and missing corners win by nearest neighbour.
  function gridValue(z, nx, ny, fx, fy) {
    var i0 = Math.max(0, Math.min(nx - 2, Math.floor(fx)));
    var j0 = ny > 1 ? Math.max(0, Math.min(ny - 2, Math.floor(fy))) : 0;
    var tx = Math.max(0, Math.min(1, fx - i0)), ty = ny > 1 ? Math.max(0, Math.min(1, fy - j0)) : 0;
    var near = z[Math.round(i0 + tx) + nx * Math.round(j0 + ty)];
    var v00 = z[i0 + nx * j0], v10 = z[i0 + 1 + nx * j0];
    var v01 = ny > 1 ? z[i0 + nx * (j0 + 1)] : v00, v11 = ny > 1 ? z[i0 + 1 + nx * (j0 + 1)] : v10;
    var vs = [v00, v10, v01, v11];
    for (var k = 0; k < 4; k++) {
      if (vs[k] === null || vs[k] === undefined || Math.abs(vs[k]) >= C.Z_INF) return near === undefined ? null : near;
    }
    return (1 - tx) * ((1 - ty) * v00 + ty * v01) + tx * ((1 - ty) * v10 + ty * v11);
  }

  // Which nodes stand at iteration t, and which of those are pruned.
  function nodesAt(nodes, t) {
    var live = [], pruned = [];
    var born = arr(nodes.born), retired = arr(nodes.retired), fate = arr(nodes.fate);
    for (var i = 0; i < born.length; i++) {
      var r = retired[i], done = r !== null && r !== undefined && r <= t;
      if (born[i] > t || (fate[i] === "split" && done)) continue;
      if (fate[i] === "pruned" && done) pruned.push(i); else live.push(i);
    }
    return { live: live, pruned: pruned };
  }

  function fmt(v, digits) {
    if (v === null || v === undefined || isNaN(v)) return "n/a";
    if (!isFinite(v)) return v > 0 ? "infinite" : "-infinite";
    if (v === 0) return "0";
    var a = Math.abs(v);
    if (a < 1e-3 || a >= 1e5) return v.toExponential(2).replace("e-", "e\u2212").replace("e+", "e");
    return String(Number(v.toPrecision(digits || 4)));
  }
  function fmtRatio(z) {
    if (z === null || z === undefined || isNaN(z)) return "not computed";
    if (z >= C.Z_INF) return "infinite";
    if (z <= -C.Z_INF) return "0";
    return fmt(Math.pow(10, z), 4);
  }

  // Round tick positions covering [lo, hi].
  function ticks(lo, hi, n) {
    var span = hi - lo, raw = span / Math.max(1, n || 5);
    var mag = Math.pow(10, Math.floor(Math.log10(raw))), f = raw / mag;
    var step = (f < 1.5 ? 1 : f < 3 ? 2 : f < 7 ? 5 : 10) * mag, out = [];
    for (var v = Math.ceil(lo / step - 1e-9) * step; v <= hi + 1e-9 * span; v += step) {
      out.push(Math.abs(v) < step * 1e-9 ? 0 : Number(v.toPrecision(12)));
    }
    return out;
  }
  // Ratio ticks for a log10 axis over [lo, hi].
  function ratioTicks(lo, hi) {
    var sets = [
      [0.001, 0.01, 0.1, 1, 10, 100, 1000],
      [0.01, 0.03, 0.1, 0.3, 1, 3, 10, 30, 100],
      [0.1, 0.2, 0.5, 1, 2, 5, 10],
      [0.5, 0.7, 1, 1.5, 2, 3],
      [0.6, 0.8, 1, 1.2, 1.5],
      [0.5, 0.6, 0.7, 0.8, 0.9, 1, 1.1, 1.2, 1.3, 1.4, 1.5],
      [0.9, 0.92, 0.94, 0.96, 0.98, 1, 1.02, 1.04, 1.06, 1.08, 1.1]
    ], at = [];
    for (var i = 0; i < sets.length; i++) {
      at = sets[i].filter(function (v) { return Math.log10(v) >= lo && Math.log10(v) <= hi; });
      if (at.length >= 3) break;
    }
    return at;
  }

  var api = {
    C: C, TERNARY: TERNARY, arr: arr, pts: pts, fieldRGB: fieldRGB, fieldCSS: fieldCSS, onHatch: onHatch,
    keyTicks: keyTicks, toXY: toXY, toTheta: toTheta, ternaryBary: ternaryBary,
    inPart: inPart, inAnyPart: inAnyPart, gridValue: gridValue, nodesAt: nodesAt,
    fmt: fmt, fmtRatio: fmtRatio, ticks: ticks, ratioTicks: ratioTicks, views: {}
  };
  root.RiprVis = api;
  if (typeof module !== "undefined" && module.exports) module.exports = api;
})(typeof window !== "undefined" ? window : globalThis);
