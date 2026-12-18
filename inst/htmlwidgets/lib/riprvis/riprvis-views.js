/* riprvis views: draws a payload into an element with SVG and one canvas per
 * field. RiprVis.render(el, payload, {width, height}) returns
 * {resize(width, height), destroy()}. Everything drawn is in the payload. */
(function (R) {
  "use strict";
  var C = R.C, arr = R.arr, pts = R.pts, NS = "http://www.w3.org/2000/svg";
  var SQ3 = Math.sqrt(3) / 2, SUB = ["", "\u2081", "\u2082", "\u2083"];

  function svg(tag, attrs, parent) {
    var n = document.createElementNS(NS, tag);
    for (var k in attrs) if (attrs[k] !== null && attrs[k] !== undefined) n.setAttribute(k, attrs[k]);
    if (parent) parent.appendChild(n);
    return n;
  }
  function html(tag, cls, parent, text) {
    var n = document.createElement(tag);
    if (cls) n.className = cls;
    if (text !== undefined) n.textContent = text;
    if (parent) parent.appendChild(n);
    return n;
  }
  function text(parent, x, y, s, attrs) {
    var n = svg("text", Object.assign({ x: x, y: y }, attrs || {}), parent);
    n.textContent = s;
    return n;
  }
  function clear(n) { while (n.firstChild) n.removeChild(n.firstChild); }
  function path(points) {
    return points.map(function (q, i) { return (i ? "L" : "M") + q[0].toFixed(2) + "," + q[1].toFixed(2); }).join("");
  }
  function axisLabel(ax) {
    return "\u03b8" + (SUB[Number(ax.sub)] || "") + (ax.note ? "  (" + ax.note + ")" : "");
  }
  function thetaText(theta) {
    theta = arr(theta);
    var s = theta.map(function (v) { return R.fmt(v, 3); }).join(", ");
    return theta.length > 1 ? "(" + s + ")" : s;
  }
  function num(v) { return String(v).replace("-", "\u2212"); }
  function radius(w) { return Math.max(2.6, 11 * Math.sqrt(Math.max(w, 0))); }

  // --- The field as an image ------------------------------------------------

  function fieldImage(p, z, wide) {
    var gx = arr(p.grid.x), gy = arr(p.grid.y), nx = gx.length, ny = gy.length;
    var line = p.geometry === "line";
    // A line's strip gets a few rows, so that the hatch for infinity shows.
    var w = wide || 300, h = line ? 12 : Math.max(2, Math.round(w * (gy[ny - 1] - gy[0]) / (gx[nx - 1] - gx[0])));
    var cv = document.createElement("canvas");
    cv.width = w; cv.height = h;
    var ctx = cv.getContext("2d"), img = ctx.createImageData(w, h), d = img.data;
    var tol = 1e-9 * (gx[nx - 1] - gx[0]), parts = arr(p.parts);
    for (var j = 0; j < h; j++) {
      var fy = line ? 0 : (1 - (j + 0.5) / h) * (ny - 1);
      var y = line ? 0 : gy[0] + (1 - (j + 0.5) / h) * (gy[ny - 1] - gy[0]);
      for (var i = 0; i < w; i++) {
        var fx = (i + 0.5) / w * (nx - 1), x = gx[0] + (i + 0.5) / w * (gx[nx - 1] - gx[0]);
        var theta = R.toTheta(x, y, p.geometry), o = 4 * (j * w + i);
        if (p.geometry === "ternary" && Math.min(theta[0], theta[1], theta[2]) < -1e-9) { d[o + 3] = 0; continue; }
        var v = R.gridValue(z, nx, line ? 1 : ny, fx, fy);
        var c = R.fieldRGB(v, p.limit, R.inAnyPart(parts, theta, tol) ? 0 : C.WASH, R.onHatch(i, j)) || [207, 202, 191];
        d[o] = c[0]; d[o + 1] = c[1]; d[o + 2] = c[2]; d[o + 3] = 255;
      }
    }
    ctx.putImageData(img, 0, 0);
    return cv.toDataURL("image/png");
  }

  // --- Small charts in the side column ---------------------------------------

  // A sparkline of ys against xs; returns a function moving its marker, and
  // calls onPick(x) on a click.
  function spark(parent, o) {
    var W = o.width, H = 84, m = { l: 40, r: 8, t: 16, b: 16 };
    var s = svg("svg", { width: W, height: H, "class": "rv-spark" }, parent);
    var floor = 1e-16, tf = function (v) { return o.log ? Math.log10(Math.max(v, floor)) : v; };
    var series = o.series.map(function (ys) { return ys.map(function (v) { return v === null || isNaN(v) ? null : tf(v); }); });
    var all = [].concat.apply([], series).filter(function (v) { return v !== null && isFinite(v); });
    var lo = Math.min.apply(null, all), hi = Math.max.apply(null, all);
    if (!(hi > lo)) { hi = lo + 1e-9 + Math.abs(lo) * 0.05; lo = lo - 1e-9 - Math.abs(lo) * 0.05; }
    var x0 = o.xs[0], x1 = o.xs[o.xs.length - 1];
    var sx = function (x) { return m.l + (x1 > x0 ? (x - x0) / (x1 - x0) : 0.5) * (W - m.l - m.r); };
    var sy = function (v) { return H - m.b - (v - lo) / (hi - lo) * (H - m.t - m.b); };
    text(s, m.l + 5, 10, o.title, { "class": "rv-small" });
    svg("path", { d: "M" + m.l + "," + m.t + "V" + (H - m.b) + "H" + (W - m.r), "class": "rv-axis" }, s);
    var lab = function (v) { return o.log ? "1e" + Math.round(v) : R.fmt(v, 3); };
    text(s, m.l - 4, m.t + 4, lab(hi), { "class": "rv-tick", "text-anchor": "end" });
    text(s, m.l - 4, H - m.b, lab(lo), { "class": "rv-tick", "text-anchor": "end" });
    text(s, m.l, H - 3, String(x0), { "class": "rv-tick", "text-anchor": "middle" });
    text(s, W - m.r, H - 3, String(x1), { "class": "rv-tick", "text-anchor": "end" });
    text(s, (m.l + W - m.r) / 2, H - 3, o.xlab, { "class": "rv-tick", "text-anchor": "middle" });
    series.forEach(function (ys, k) {
      var q = [];
      ys.forEach(function (v, i) { if (v !== null && isFinite(v)) q.push([sx(o.xs[i]), sy(v)]); });
      if (q.length) svg("path", { d: path(q), "class": "rv-line" + (k ? " rv-dash" : "") }, s);
    });
    var rule = svg("line", { y1: m.t, y2: H - m.b, "class": "rv-rule" }, s);
    var dot = svg("circle", { r: 3.2, "class": "rv-dot" }, s);
    if (o.onPick) {
      s.style.cursor = "pointer";
      s.addEventListener("click", function (e) {
        var r = s.getBoundingClientRect();
        o.onPick(x0 + (e.clientX - r.left - m.l) / (W - m.l - m.r) * (x1 - x0));
      });
    }
    return function (x) {
      var i = o.xs.indexOf(x), v = i >= 0 ? series[0][i] : null;
      rule.setAttribute("x1", sx(x)); rule.setAttribute("x2", sx(x));
      dot.setAttribute("cx", sx(x));
      dot.setAttribute("cy", v !== null && isFinite(v) ? sy(v) : -10);
    };
  }

  // Returns a function setting whether the key is titled as a bound.
  function drawKey(parent, p, width, infinite) {
    var H = 150, s = svg("svg", { width: width, height: H + (infinite ? 18 : 0), "class": "rv-key" }, parent);
    var t = text(s, 0, 11, "", { "class": "rv-small" });
    var title = function (bound) {
      t.innerHTML = (bound ? "bound on " : "") + 'E<tspan dy="3" font-size="9">\u03b8</tspan><tspan dy="-3">[Q / P]</tspan>';
    };
    title(false);
    var top = 22, bot = H - 8, n = 64, L = p.limit;
    for (var i = 0; i < n; i++) {
      var z = L - (i + 0.5) / n * 2 * L;
      svg("rect", { x: 2, y: top + i * (bot - top) / n, width: 16, height: (bot - top) / n + 0.6, fill: R.fieldCSS(z, L, 0) }, s);
    }
    svg("rect", { x: 2, y: top, width: 16, height: bot - top, fill: "none", stroke: C.EDGE, "stroke-width": 0.6 }, s);
    var up = R.keyTicks(L), ticks = [];
    up.slice().reverse().forEach(function (u) { ticks.push([-Math.log10(u), "1/" + u]); });
    ticks.push([0, "1"]);
    up.forEach(function (u) { ticks.push([Math.log10(u), String(u)]); });
    ticks.forEach(function (tk) {
      var y = top + (L - tk[0]) / (2 * L) * (bot - top), one = tk[0] === 0;
      svg("line", { x1: one ? 2 : 18, x2: 22, y1: y, y2: y, stroke: C.INK, "stroke-width": one ? 1.4 : 0.7 }, s);
      text(s, 26, y + 3.5, tk[1], { "class": "rv-tick", "font-weight": one ? 700 : 400 });
    });
    if (infinite) {
      svg("rect", { x: 2, y: H + 2, width: 16, height: 9, fill: C.HATCH_BG, stroke: C.EDGE, "stroke-width": 0.6 }, s);
      svg("path", { d: "M2," + (H + 8) + "l6,-6M7," + (H + 11) + "l9,-9M14," + (H + 11) + "l4,-4" +
                       "M2," + (H + 5) + "l6,6M5," + (H + 2) + "l9,9M12," + (H + 2) + "l6,6",
                    stroke: C.HATCH, "stroke-width": 0.9, fill: "none" }, s);
      text(s, 26, H + 10, "infinite", { "class": "rv-tick" });
    }
    return title;
  }

  var MARKS = {
    one: ['<line x1="1" x2="19" y1="7" y2="7" stroke="INK" stroke-width="1.3"/>', "g = 1"],
    oneDash: ['<line x1="1" x2="19" y1="7" y2="7" stroke="INK" stroke-width="1.1" stroke-dasharray="4 3"/>', "g = 1"],
    alt: ['<path d="M10,2L15,7L10,12L5,7Z" fill="INK" stroke="#fff" stroke-width="0.8"/>', "alternative"],
    atom: ['<circle cx="10" cy="7" r="4.5" fill="#fff" stroke="INK" stroke-width="1.3"/>', "mixture atom (area = weight)"],
    oracle: ['<path d="M6,3L14,11M14,3L6,11" stroke="INK" stroke-width="1.6"/>', "largest g"],
    best: ['<path d="M6,3L14,11M14,3L6,11" stroke="INK" stroke-width="1.6"/>', "best found"],
    slide: ['<path d="M1,7H17M13,4L18,7L13,10" fill="none" stroke="INK" stroke-width="1.4"/>', "slide"],
    added: ['<path d="M10,2V12M5,7H15" stroke="INK" stroke-width="1.6"/>', "atom added"],
    live: ['<rect x="3" y="2" width="14" height="10" fill="#e3ae9a" stroke="INK" stroke-width="0.8"/>', "live cell"],
    pruned: ['<rect x="3" y="2" width="14" height="10" fill="#a9c8d8" stroke="PE" stroke-width="0.8"/>', "pruned cell"],
    upper: ['<line x1="1" x2="19" y1="7" y2="7" stroke="INK" stroke-width="3.2"/>', "cell bounds"],
    nullRegion: ['<rect x="3" y="2" width="14" height="10" fill="PF2" stroke="PE2" stroke-width="0.8"/>', "null region"],
    altComponents: ['<path d="M10,2L15,7L10,12L5,7Z" fill="INK" stroke="#fff" stroke-width="0.8"/>', "alternative components"],
    tailPiece: ['<line x1="2" x2="19" y1="7" y2="7" stroke="INK" stroke-width="2" stroke-dasharray="0.1 4" stroke-linecap="round"/>', "tail piece"],
    runsOn: ['<path d="M1,7H16M12,3.5L17,7L12,10.5" fill="none" stroke="INK" stroke-width="1.5"/>', "null runs on"],
    prunedLine: ['<line x1="1" x2="19" y1="7" y2="7" stroke="INK" stroke-width="1.6"/>', "pruned cell"]
  };
  function drawLegend(parent, names) {
    var box = html("div", "rv-legend", parent);
    names.forEach(function (nm) {
      var row = html("div", "rv-legend-row", box), m = MARKS[nm];
      row.innerHTML = '<svg width="20" height="14">' +
        m[0].replace(/INK/g, C.INK).replace(/CLAY/g, C.CLAY).replace(/COOL/g, C.COOL).replace(/PF2/g, C.PART_FILL).replace(/PE2/g, C.PART_EDGE).replace(/PF/g, C.PRUNED_FILL).replace(/PE/g, C.PRUNED_EDGE) +
        "</svg><span></span>";
      row.lastChild.textContent = m[1];
    });
    return box;
  }

  // A one-coordinate problem as a number line: the null a band standing on
  // the axis, heavy ticks at its ends, the alternative's components on the
  // axis. The axis ends in a tick where the coordinate does and an arrow
  // where it goes on.
  function drawNumberLine(P, p) {
    var xr = P.xr, pad = 0.03 * (xr[1] - xr[0]), L = P.axes;
    var space = arr(p.space).map(function (v, k) { return v === null || v === undefined || isNaN(v) || v < xr[0] || v > xr[1] ? null : v; });
    if (space.length < 2) space = [null, null];
    var ends = [space[0] === null ? xr[0] + pad : space[0], space[1] === null ? xr[1] - pad : space[1]];
    var bandH = Math.min(110, 0.45 * P.ph), ya = P.y0 + P.ph / 2 + bandH / 2, tol = 1e-9 * (xr[1] - xr[0]), bounds = [];
    arr(p.parts).forEach(function (part) {
      var iv = arr(part.poly), open = arr(part.open);
      if (iv.length < 2 || iv[1] < iv[0]) return;
      var a = Math.max(iv[0], ends[0]), b = Math.min(iv[1], ends[1]);
      svg("rect", { x: P.sx(a), y: ya - bandH, width: Math.max(1.5, P.sx(b) - P.sx(a)), height: bandH, fill: C.PART_FILL }, L);
      if (P.sx(b) - P.sx(a) > 90) text(L, (P.sx(a) + P.sx(b)) / 2, ya - bandH / 2 + 4, "null region", { "class": "rv-lab", "text-anchor": "middle" });
      iv.forEach(function (v, k) { if (!open[k] && v > ends[0] + tol && v < ends[1] - tol && bounds.indexOf(v) < 0) bounds.push(v); });
    });
    svg("line", { x1: P.sx(ends[0]), x2: P.sx(ends[1]), y1: ya, y2: ya, stroke: C.INK, "stroke-width": 2.2, "marker-start": space[0] === null ? P.arrow : null, "marker-end": space[1] === null ? P.arrow : null }, L);
    space.forEach(function (v) { if (v !== null) svg("line", { x1: P.sx(v), x2: P.sx(v), y1: ya - 6, y2: ya + 6, stroke: C.INK, "stroke-width": 1.3 }, L); });
    R.ticks(ends[0], ends[1], Math.max(3, Math.round(P.pw / 80))).forEach(function (v) {
      if (bounds.some(function (b) { return Math.abs(b - v) < tol; })) return;
      svg("line", { x1: P.sx(v), x2: P.sx(v), y1: ya, y2: ya + 5, stroke: C.EDGE, "stroke-width": 0.9 }, L);
      text(L, P.sx(v), ya + 20, num(v), { "class": "rv-tick", "text-anchor": "middle" });
    });
    bounds.forEach(function (v) {
      svg("line", { x1: P.sx(v), x2: P.sx(v), y1: ya - 10, y2: ya + 10, stroke: C.INK, "stroke-width": 2.6 }, L);
      text(L, P.sx(v), ya + 21, num(v), { "class": "rv-tick", "text-anchor": "middle", "font-weight": 700, fill: C.INK });
    });
    var w = arr(p.alt.weights), atoms = pts(p.alt.atoms);
    atoms.forEach(function (a, i) {
      var wi = w[i] === undefined ? 1 : w[i];
      diamond(P.marks, [P.sx(a[0]), ya], 4 + 0.45 * radius(wi));
      if (atoms.length > 1) text(P.marks, P.sx(a[0]), ya - 16, num(Math.round(wi * 100) / 100), { "class": "rv-tick", "text-anchor": "middle" });
    });
  }

  // --- The main panel --------------------------------------------------------

  // Scales and static furniture for the payload's geometry, in an SVG of the
  // given size. Returns the layers the views draw into.
  function panel(parent, p, W, H) {
    var g = p.geometry, s = svg("svg", { width: W, height: H, "class": "rv-panel" }, parent);
    var m = g === "ternary" ? { l: 16, r: 16, t: 24, b: 24 } : { l: g === "line" ? 50 : 44, r: 12, t: 12, b: 40 };
    var xr = arr(p.frame.x), yr = g === "line" ? arr(p.zrange) : arr(p.frame.y);
    if (g === "line" && yr.length < 2) yr = [-1, 1];
    var pw = W - m.l - m.r, ph = H - m.t - m.b, x0 = m.l, y0 = m.t;
    if (g !== "line" && p.frame.equal) {
      var ratio = (yr[1] - yr[0]) / (xr[1] - xr[0]);
      if (ph / pw > ratio) ph = pw * ratio; else { x0 += (pw - ph / ratio) / 2; pw = ph / ratio; }
    }
    var sx = function (x) { return x0 + (x - xr[0]) / (xr[1] - xr[0]) * pw; };
    var sy = function (y) { return y0 + ph - (y - yr[0]) / (yr[1] - yr[0]) * ph; };
    var P = {
      svg: s, sx: sx, sy: sy, x0: x0, y0: y0, pw: pw, ph: ph, xr: xr, yr: yr,
      ix: function (px) { return xr[0] + (px - x0) / pw * (xr[1] - xr[0]); },
      iy: function (py) { return yr[0] + (y0 + ph - py) / ph * (yr[1] - yr[0]); },
      xy: function (theta, y) { var q = R.toXY(theta, g); return [sx(q[0]), y === undefined ? sy(q[1]) : y]; }
    };
    var id = "rv" + Math.random().toString(36).slice(2, 9);
    var defs = svg("defs", {}, s);
    svg("rect", { x: x0, y: y0, width: pw, height: ph }, svg("clipPath", { id: id }, defs));
    var mk = svg("marker", { id: id + "a", viewBox: "0 0 10 10", refX: 8.5, refY: 5, markerWidth: 6.5, markerHeight: 6.5, orient: "auto-start-reverse" }, defs);
    svg("path", { d: "M1,1.5L9,5L1,8.5", fill: "none", stroke: C.INK, "stroke-width": 1.6 }, mk);
    P.arrow = "url(#" + id + "a)";
    var hp = svg("pattern", { id: id + "h", width: 8, height: 8, patternUnits: "userSpaceOnUse" }, defs);
    svg("rect", { width: 8, height: 8, fill: C.HATCH_BG }, hp);
    svg("path", { d: "M0,0L8,8M0,8L8,0", stroke: C.HATCH, "stroke-width": 1, fill: "none" }, hp);
    P.hatch = "url(#" + id + "h)";
    var clip = g === "ternary" ? null : "url(#" + id + ")";
    var layer = function (clipped) { return svg("g", { "clip-path": clipped ? clip : null }, s); };
    P.bands = layer(true); P.field = layer(true); P.cells = layer(true); P.parts = layer(true);
    P.curve = layer(true); P.slides = layer(true); P.marks = layer(false); P.axes = layer(false);
    P.hover = layer(false);

    if (g === "ternary") {
      var tri = R.TERNARY.map(function (q) { return [sx(q[0]), sy(q[1])]; });
      svg("path", { d: path(tri) + "Z", fill: "none", stroke: C.EDGE, "stroke-width": 1 }, P.axes);
      text(P.axes, tri[0][0], tri[0][1] - 7, "\u03b8\u2081", { "class": "rv-lab", "text-anchor": "middle" });
      text(P.axes, tri[1][0] - 2, tri[1][1] + 15, "\u03b8\u2082", { "class": "rv-lab", "text-anchor": "middle" });
      text(P.axes, tri[2][0] + 2, tri[2][1] + 15, "\u03b8\u2083", { "class": "rv-lab", "text-anchor": "middle" });
    } else if (g === "line" && p.kind === "problem") {
      // A number line: drawNumberLine() draws the axis itself.
      text(P.axes, x0 + pw / 2, y0 + ph + 32, axisLabel(p.frame.axes[0]), { "class": "rv-lab", "text-anchor": "middle" });
    } else {
      svg("rect", { x: x0, y: y0, width: pw, height: ph, fill: "none", stroke: C.EDGE, "stroke-width": 0.8 }, P.axes);
      R.ticks(xr[0], xr[1], Math.max(3, Math.round(pw / 70))).forEach(function (v) {
        svg("line", { x1: sx(v), x2: sx(v), y1: y0 + ph, y2: y0 + ph + 4, "class": "rv-axis" }, P.axes);
        text(P.axes, sx(v), y0 + ph + 15, num(v), { "class": "rv-tick", "text-anchor": "middle" });
      });
      text(P.axes, x0 + pw / 2, y0 + ph + 32, axisLabel(p.frame.axes[0]), { "class": "rv-lab", "text-anchor": "middle" });
      var bare = g === "line" && p.kind === "problem";
      var yt = bare ? [] : g === "line"
        ? R.ratioTicks(yr[0], yr[1]).map(function (v) { return [Math.log10(v), String(v)]; })
        : R.ticks(yr[0], yr[1], Math.max(3, Math.round(ph / 60))).map(function (v) { return [v, num(v)]; });
      yt.forEach(function (tk) {
        svg("line", { x1: x0 - 4, x2: x0, y1: sy(tk[0]), y2: sy(tk[0]), "class": "rv-axis" }, P.axes);
        text(P.axes, x0 - 7, sy(tk[0]) + 3.5, tk[1], { "class": "rv-tick", "text-anchor": "end" });
      });
      var yl = text(P.axes, 0, 0, "", { "class": "rv-lab", "text-anchor": "middle", transform: "translate(" + (x0 - m.l + 11) + "," + (y0 + ph / 2) + ") rotate(-90)" });
      if (bare) yl.textContent = "";
      else if (g === "line") yl.innerHTML = 'E<tspan dy="3" font-size="9">\u03b8</tspan><tspan dy="-3">[Q / P]</tspan>';
      else yl.textContent = axisLabel(p.frame.axes[1]);
    }
    return P;
  }

  // Where an unbounded part's edges leave the frame, an arrow pointing off
  // the plot: one for each of its vertices in the frame and each ray.
  function rayArrows(P, base, rays) {
    var lo = [P.xr[0], P.yr[0]], hi = [P.xr[1], P.yr[1]];
    pts(base).forEach(function (v) {
      if (v.length < 2 || v[0] < lo[0] || v[0] > hi[0] || v[1] < lo[1] || v[1] > hi[1]) return;
      pts(rays).forEach(function (u) {
        var t = Infinity;
        [0, 1].forEach(function (c) {
          if (u[c] > 0) t = Math.min(t, (hi[c] - v[c]) / u[c]);
          if (u[c] < 0) t = Math.min(t, (lo[c] - v[c]) / u[c]);
        });
        if (!isFinite(t) || t <= 0) return;
        var q0 = P.xy(v), q1 = P.xy([v[0] + t * u[0], v[1] + t * u[1]]);
        var dx = q1[0] - q0[0], dy = q1[1] - q0[1], len = Math.sqrt(dx * dx + dy * dy) || 1;
        var tip = [q1[0] - dx / len * 3, q1[1] - dy / len * 3];
        svg("line", { x1: tip[0] - dx / len * 24, y1: tip[1] - dy / len * 24, x2: tip[0], y2: tip[1], stroke: C.INK, "stroke-width": 2, "marker-end": P.arrow }, P.axes);
      });
    });
  }

  function drawParts(P, p, filled, skipFlat) {
    arr(p.parts).forEach(function (part) {
      if (p.geometry === "plane") rayArrows(P, part.base, part.rays);
      // A part that is a line is left to whoever draws over it.
      if (skipFlat && p.geometry !== "line" && pts(part.poly).length === 2) return;
      if (p.geometry === "line") {
        var iv = arr(part.poly), open = arr(part.open);
        if (iv[1] < iv[0]) return;
        svg("rect", { x: P.sx(iv[0]), y: P.y0, width: Math.max(1.5, P.sx(iv[1]) - P.sx(iv[0])), height: P.ph, fill: C.PART_FILL }, P.bands);
        iv.forEach(function (v, k) {
          if (!open[k]) svg("line", { x1: P.sx(v), x2: P.sx(v), y1: P.y0, y2: P.y0 + P.ph, stroke: C.PART_EDGE, "stroke-width": 0.8 }, P.bands);
        });
        return;
      }
      var poly = pts(part.poly).map(function (q) { return [P.sx(q[0]), P.sy(q[1])]; }), op = arr(part.open);
      if (!poly.length) return;
      if (poly.length === 1) { svg("rect", { x: poly[0][0] - 3, y: poly[0][1] - 3, width: 6, height: 6, fill: C.INK }, P.parts); return; }
      if (filled && poly.length > 2) svg("path", { d: path(poly) + "Z", fill: C.PART_FILL }, P.bands);
      poly.forEach(function (q, j) {
        if (op[j]) return;
        var r = poly[(j + 1) % poly.length];
        svg("line", { x1: q[0], y1: q[1], x2: r[0], y2: r[1], stroke: filled ? C.PART_EDGE : C.INK, "stroke-width": 1.1, "stroke-dasharray": filled ? null : "5 3.5" }, P.parts);
      });
    });
  }

  function diamond(parent, q, r) {
    return svg("path", { d: "M" + q[0] + "," + (q[1] - r) + "l" + r + "," + r + "l" + (-r) + "," + r + "l" + (-r) + "," + (-r) + "Z", fill: C.INK, stroke: "#fff", "stroke-width": 0.9 }, parent);
  }
  function cross(parent, q, r) {
    var d = "M" + (q[0] - r) + "," + (q[1] - r) + "l" + 2 * r + "," + 2 * r + "M" + (q[0] + r) + "," + (q[1] - r) + "l" + (-2 * r) + "," + 2 * r;
    svg("path", { d: d, stroke: "#fff", "stroke-width": 4, fill: "none", "stroke-linecap": "round" }, parent);
    svg("path", { d: d, stroke: C.INK, "stroke-width": 1.8, fill: "none" }, parent);
  }
  function drawAlt(P, p, y) {
    var w = arr(p.alt.weights);
    pts(p.alt.atoms).forEach(function (a, i) { diamond(P.marks, P.xy(a, y), 3 + 0.35 * radius(w[i] === undefined ? 1 : w[i])); });
  }
  function drawAtoms(P, atoms, weights, y) {
    atoms.forEach(function (a, i) {
      var q = P.xy(a, y);
      svg("circle", { cx: q[0], cy: q[1], r: radius(weights[i]), fill: "#fff", stroke: C.INK, "stroke-width": 1.4 }, P.marks);
    });
  }

  // --- Views -----------------------------------------------------------------

  R.render = function (el, p, opts) {
    opts = opts || {};
    var kind = p.kind, g = p.geometry, timer = null, playing = false, raf = null, images = {};
    var steps = kind === "fit" ? arr(p.steps) : [];
    var n = kind === "fit" ? steps.length : kind === "bound" ? p.t_max + 1 : 1;
    var state = { i: n - 1, slides: true, field: false };
    var P, readout, label, slider, playBtn, moveMarkers = [], keyTitle = function () {};
    var boundKey = function () { keyTitle(kind === "bound" && (g === "line" || !state.field)); };

    function stop() {
      playing = false;
      if (timer) { clearTimeout(timer); timer = null; }
      if (raf) { cancelAnimationFrame(raf); raf = null; }
      if (playBtn) playBtn.textContent = "\u25b6";
    }

    function build(W, H) {
      stop();
      clear(el);
      el.classList.add("riprvis");
      if (kind === "compare") return buildCompare(W, H);
      var root = html("div", "rv-root", el);
      var wide = W >= 540 && kind !== "problem", sideW = wide ? 190 : 0;
      var ctrlH = kind === "problem" ? 0 : wide ? 38 : 38 + 160;
      var top = html("div", "rv-top", root);
      var main = html("div", "rv-main", top);
      P = panel(main, p, Math.max(200, W - sideW - (wide ? 14 : 0)), Math.max(120, H - ctrlH - (kind === "problem" ? 48 : 42)));
      readout = html("div", "rv-readout", main, "\u00a0");
      if (kind === "problem") {
        if (g === "line") drawNumberLine(P, p);
        else { drawParts(P, p, true); drawAlt(P, p); }
        var lg = drawLegend(root, pts(p.alt.atoms).length ? ["nullRegion", "altComponents"] : ["nullRegion"]);
        lg.className = "rv-legend rv-legend-inline";
        root.insertBefore(lg, top);
        return;
      }
      drawParts(P, p, false, kind === "bound");

      moveMarkers = [];
      var side = html("div", "rv-side", wide ? top : root);
      if (!wide) {
        // Too narrow for a side column: the key and legend go underneath.
        side.className = "rv-side rv-under";
        keyTitle = drawKey(side, p, 110, false); boundKey();
        drawLegend(side, kind === "fit" ? ["alt", "atom", "oracle", "slide", "added"]
          : g === "line" ? ["upper", "prunedLine", "best", "alt", "atom"] : ["live", "pruned", "best", "alt", "atom"]);
      } else {
        side.style.width = sideW + "px";
        var inf = kind === "fit"
          ? steps.some(function (s) { return arr(s.z).some(function (v) { return v !== null && v >= C.Z_INF; }); })
          : arr(p.z).some(function (v) { return v !== null && v >= C.Z_INF; });
        keyTitle = drawKey(side, p, sideW, inf); boundKey();
        if (kind === "fit") {
          var xs = arr(p.trace.step), have = steps.map(function (s) { return s.step; });
          var pick = function (x) {
            var best = 0;
            have.forEach(function (h, k) { if (Math.abs(h - x) < Math.abs(have[best] - x)) best = k; });
            go(best, false);
          };
          moveMarkers.push(spark(side, { width: sideW, xs: xs, series: [arr(p.trace.kl)], title: "KL(Q || P)", xlab: "step", onPick: pick }));
          moveMarkers.push(spark(side, { width: sideW, xs: xs, series: [arr(p.trace.gap)], title: "gap (log)", xlab: "step", log: true, onPick: pick }));
          drawLegend(side, [g === "line" ? "oneDash" : "one", "alt", "atom", "oracle", "slide", "added"]);
        } else {
          var ts = arr(p.upper).map(function (_, k) { return k; }), up = arr(p.upper), lo = arr(p.lower);
          var pickT = function (x) { go(Math.max(0, Math.min(n - 1, Math.round(x))), false); };
          moveMarkers.push(spark(side, { width: sideW, xs: ts, series: [up, lo], title: "bound and attained", xlab: "iteration", onPick: pickT }));
          moveMarkers.push(spark(side, { width: sideW, xs: ts, series: [up.map(function (u, k) { return u - lo[k]; })], title: "window (log)", xlab: "iteration", log: true, onPick: pickT }));
          var hasTail = arr(p.nodes.tail).some(function (v) { return v; });
          drawLegend(side, g === "line" ? ["oneDash", "upper", "prunedLine", "best", "alt", "atom"] : ["live", "pruned"].concat(hasTail ? ["tailPiece", "runsOn"] : [], ["best", "alt", "atom"]));
        }
      }

      var ctrl = html("div", "rv-ctrl", root);
      playBtn = html("button", "rv-play", ctrl, "\u25b6");
      playBtn.setAttribute("aria-label", "play");
      // Each step is held for `hold` once drawn, and a fit step is drawn only
      // when its slides have finished.
      var hold = kind === "fit" ? 700 : Math.max(45, Math.min(500, 9000 / n));
      var next = function () {
        timer = null;
        if (!playing) return;
        if (state.i >= n - 1) return stop();
        go(state.i + 1, true, function () { if (playing) timer = setTimeout(next, hold); });
      };
      playBtn.addEventListener("click", function () {
        if (playing) return stop();
        if (state.i >= n - 1) go(0, false);
        playing = true;
        playBtn.textContent = "\u275a\u275a";
        timer = setTimeout(next, hold);
      });
      slider = html("input", "rv-slider", ctrl);
      slider.type = "range"; slider.min = 0; slider.max = n - 1; slider.step = 1; slider.value = state.i;
      slider.addEventListener("input", function () { stop(); go(Number(slider.value), false); });
      var toggle = html("label", "rv-toggle", ctrl), box = html("input", "", toggle);
      box.type = "checkbox";
      if (kind === "fit") { box.checked = state.slides; toggle.appendChild(document.createTextNode(" slides")); }
      else { box.checked = state.field; toggle.appendChild(document.createTextNode(" field")); }
      if (kind === "bound" && g === "line") toggle.style.display = "none";
      box.addEventListener("change", function () {
        if (kind === "fit") state.slides = box.checked; else state.field = box.checked;
        boundKey();
        draw(false);
      });
      label = html("div", "rv-label", root, "");
      hover();
      draw(false);
    }

    function go(i, animate, done) {
      state.i = Math.max(0, Math.min(n - 1, i));
      if (slider) slider.value = state.i;
      draw(animate, done);
    }

    function image(key, z) {
      if (!images[key]) images[key] = fieldImage(p, z, g === "line" ? arr(p.grid.x).length : 300);
      return images[key];
    }

    function drawField(key, z, contour) {
      var gx = arr(p.grid.x), gy = arr(p.grid.y);
      svg("image", { href: image(key, z), x: P.sx(gx[0]), y: P.sy(gy[gy.length - 1]), width: P.sx(gx[gx.length - 1]) - P.sx(gx[0]), height: P.sy(gy[0]) - P.sy(gy[gy.length - 1]), preserveAspectRatio: "none" }, P.field);
      arr(contour).forEach(function (cl) {
        var xs = arr(cl.x), ys = arr(cl.y), q = [], d = "";
        var flush = function () { if (q.length > 1) d += path(q); q = []; };
        xs.forEach(function (x, k) {
          q.push([P.sx(x), P.sy(ys[k])]);
        });
        flush();
        if (d) svg("path", { d: d, fill: "none", stroke: C.INK, "stroke-width": 1.4 }, P.field);
      });
    }

    // The 1-D curve: grey over the frame, ink over the null; with a strip of
    // the field's colour at its foot. Returns the atoms' height in pixels.
    function drawCurve(key, z) {
      var gx = arr(p.grid.x), stripH = Math.max(8, 0.07 * P.ph), tol = 1e-9 * (gx[gx.length - 1] - gx[0]);
      svg("image", { href: image(key, z), x: P.sx(gx[0]), y: P.y0 + P.ph - stripH, width: P.sx(gx[gx.length - 1]) - P.sx(gx[0]), height: stripH, preserveAspectRatio: "none", style: "image-rendering:pixelated" }, P.curve);
      svg("line", { x1: P.x0, x2: P.x0 + P.pw, y1: P.sy(0), y2: P.sy(0), stroke: C.INK, "stroke-width": 0.9, "stroke-dasharray": "4 3" }, P.curve);
      var all = "", inside = "", qa = [], qi = [];
      var flushA = function () { if (qa.length > 1) all += path(qa); qa = []; };
      var flushI = function () { if (qi.length > 1) inside += path(qi); qi = []; };
      gx.forEach(function (x, k) {
        var v = z[k];
        if (v === null || v === undefined || Math.abs(v) >= C.Z_INF) { flushA(); flushI(); return; }
        var q = [P.sx(x), P.sy(Math.min(v, P.yr[1] + 1))];
        qa.push(q);
        if (R.inAnyPart(arr(p.parts), [x], tol)) qi.push(q); else flushI();
      });
      flushA(); flushI();
      svg("path", { d: all, fill: "none", stroke: C.EDGE, "stroke-width": 1.2 }, P.curve);
      svg("path", { d: inside, fill: "none", stroke: C.INK, "stroke-width": 2 }, P.curve);
      return P.y0 + P.ph - stripH;
    }

    function drawSlides(s, ay) {
      var span = P.pw;
      arr(s.slides).forEach(function (sl, k) {
        var from = pts(sl.from), to = pts(sl.to), nw = arr(sl["new"]).map(function (v) { return v - 1; });
        var wf = arr(sl.weights_from);
        from.forEach(function (a, r) {
          var q0 = P.xy(a, ay), q1 = P.xy(to[r], ay), isNew = nw.indexOf(r) >= 0;
          var d = Math.hypot(q1[0] - q0[0], q1[1] - q0[1]);
          if (!isNew && k === 0) svg("circle", { cx: q0[0], cy: q0[1], r: radius(wf[r]), fill: "rgba(255,255,255,0.5)", stroke: C.EDGE, "stroke-width": 1, "stroke-dasharray": "2 2" }, P.slides);
          if (d > 0.012 * span) svg("line", { x1: q0[0], y1: q0[1], x2: q1[0], y2: q1[1], stroke: C.INK, "stroke-width": 1.6, "marker-end": P.arrow }, P.slides);
          if (isNew) svg("path", { d: "M" + (q0[0] - 6) + "," + q0[1] + "h12M" + q0[0] + "," + (q0[1] - 6) + "v12", stroke: C.INK, "stroke-width": 1.8 }, P.slides);
        });
      });
    }

    function drawFit(animate, done) {
      var s = steps[state.i], ay;
      if (g === "line") ay = drawCurve("s" + state.i, arr(s.z));
      else drawField("s" + state.i, arr(s.z), s.contour);
      if (state.slides) drawSlides(s, ay);
      var finish = function () {
        clear(P.marks);
        drawAtoms(P, pts(s.atoms), arr(s.weights), ay);
        drawAlt(P, p, ay);
        var o = arr(s.oracle);
        if (o.length && s.gap !== null && s.gap > 1e-8) {
          cross(P.marks, g === "line" ? [P.sx(o[0]), P.sy(Math.min(Math.log10(1 + s.gap), P.yr[1]))] : P.xy(o), 5);
        }
        if (done) done();
      };
      var sl = arr(s.slides);
      if (!animate || !sl.length || !state.slides) return finish();
      // Play each descent in turn: atoms travel from `from` to `to`.
      var t0 = null, each = 700;
      var frame = function (now) {
        if (t0 === null) t0 = now;
        var u = (now - t0) / each, k = Math.floor(u);
        if (k >= sl.length) { raf = null; return finish(); }
        var e = u - k; e = e * e * (3 - 2 * e);
        var from = pts(sl[k].from), to = pts(sl[k].to), wf = arr(sl[k].weights_from), wt = arr(sl[k].weights_to);
        clear(P.marks);
        drawAtoms(P, from.map(function (a, r) { return a.map(function (v, c) { return v + e * (to[r][c] - v); }); }),
                  wf.map(function (w, r) { return w + e * (wt[r] - w); }), ay);
        drawAlt(P, p, ay);
        raf = requestAnimationFrame(frame);
      };
      raf = requestAnimationFrame(frame);
    }

    function drawBound() {
      var t = state.i, N = p.nodes, st = R.nodesAt(N, t), upper = arr(N.upper), verts = arr(N.vertices), ay;
      var zu = function (k) { var u = upper[k]; return u === null ? null : u > 0 ? Math.log10(u) : -C.Z_INF; };
      if (g === "line") {
        ay = drawCurve("b", arr(p.z));
        // Each cell's upper bound and, under it, the best value at its
        // vertices: horizontal lines in the colour of their value on an ink
        // casing; pruned cells are drawn thinner.
        var lower = arr(N.lower);
        var levelAt = function (k, z, width) {
          if (z === null || z === undefined || isNaN(z)) return;
          var v = pts(verts[k]).map(function (q) { return q[0]; }), a = P.sx(Math.min.apply(null, v)), b = P.sx(Math.max.apply(null, v));
          var y = P.sy(Math.max(Math.min(z, P.yr[1]), P.yr[0]));
          svg("line", { x1: a, x2: b, y1: y, y2: y, stroke: C.INK, "stroke-width": width + 1.6 }, P.cells);
          svg("line", { x1: a, x2: b, y1: y, y2: y, stroke: R.fieldCSS(Math.min(z, C.Z_INF - 1), p.limit, 0), "stroke-width": width }, P.cells);
        };
        var zl = function (k) { var l = lower[k]; return l === null || l === undefined ? null : l > 0 ? Math.log10(l) : -C.Z_INF; };
        [zl, zu].forEach(function (z) {
          st.pruned.forEach(function (k) { levelAt(k, z(k), 1.2); });
          st.live.forEach(function (k) { levelAt(k, z(k), 2.6); });
        });
      } else {
        if (state.field) drawField("b", arr(p.z), p.contour);
        var poly = function (k) { return path(pts(verts[k]).map(function (v) { return P.xy(v); })) + "Z"; };
        // Every cell keeps the colour of its upper bound; the edge tells a
        // pruned cell from a live one. Over the field, pruned cells are washed.
        // An unbounded piece, under the blend bound, is outlined in dots,
        // live or pruned.
        var tails = arr(N.tail);
        var cell = function (k, stroke, width) {
          var z = zu(k), fill = z !== null && z >= C.Z_INF ? P.hatch : R.fieldCSS(z, p.limit, 0);
          // A cell with no area (a null that is a line in the plane): a band
          // in its bound's colour, thinly edged, with a tick at each end; a
          // tail piece's edge is dotted. Over the field, a plain line.
          var ends = pts(verts[k]);
          if (ends.length === 2) {
            var a = P.xy(ends[0]), b = P.xy(ends[1]), wide = stroke === C.INK ? 9 : 6;
            var line = function (extra) { var at = { x1: a[0], y1: a[1], x2: b[0], y2: b[1] }; for (var key in extra) at[key] = extra[key]; svg("line", at, P.cells); };
            if (state.field) { line({ stroke: C.INK, "stroke-width": 1.4 }); return; }
            line({ stroke: C.INK, "stroke-width": wide + 1.6, "stroke-dasharray": tails[k] ? "2 3" : null });
            line({ stroke: R.fieldCSS(z === null ? null : Math.min(z, C.Z_INF - 1), p.limit, 0), "stroke-width": wide });
            var dx = b[0] - a[0], dy = b[1] - a[1], len = Math.sqrt(dx * dx + dy * dy) || 1, h = wide / 2 + 0.8;
            [a, b].forEach(function (q) {
              svg("line", { x1: q[0] + dy / len * h, y1: q[1] - dx / len * h, x2: q[0] - dy / len * h, y2: q[1] + dx / len * h, stroke: C.EDGE, "stroke-width": 0.7 }, P.cells);
            });
            return;
          }
          var dotted = tails[k] ? { stroke: C.INK, "stroke-width": 1.8, "stroke-dasharray": "0.1 4", "stroke-linecap": "round" } : { stroke: stroke, "stroke-width": width };
          dotted.d = poly(k); dotted.fill = state.field ? "none" : fill;
          svg("path", dotted, P.cells);
        };
        var dp = st.pruned.map(poly).join("");
        if (state.field) { if (dp) svg("path", { d: dp, fill: C.PRUNED_FILL, "fill-opacity": 0.8, stroke: C.PRUNED_EDGE, "stroke-width": 0.5 }, P.cells); }
        else st.pruned.forEach(function (k) { if (!tails[k]) cell(k, C.PRUNED_EDGE, 0.5); });
        st.live.forEach(function (k) { if (!tails[k]) cell(k, C.INK, 0.7); });
        // Tail pieces last, so that a neighbour does not cover their dots.
        st.pruned.concat(st.live).forEach(function (k) { if (tails[k] && !state.field) cell(k, C.INK, 0.7); });
        st.live.forEach(function (k) { if (tails[k] && state.field) cell(k, C.INK, 0.7); });
      }
      drawAtoms(P, pts(p.support.atoms), arr(p.support.weights), ay);
      drawAlt(P, p, ay);
      if (p.best && p.best.theta) {
        var b = arr(p.best.theta)[t], bv = arr(p.best.value)[t];
        cross(P.marks, g === "line" ? [P.sx(arr(b)[0]), P.sy(Math.min(Math.log10(bv), P.yr[1]))] : P.xy(b), 5);
      }
    }

    function draw(animate, done) {
      if (raf) { cancelAnimationFrame(raf); raf = null; }
      [P.field, P.cells, P.curve, P.slides, P.marks].forEach(clear);
      if (kind === "fit") {
        var s = steps[state.i];
        drawFit(animate, done);
        label.textContent = (s.step === 0 ? "start" : "step " + s.step + " (" + s.phase + ")") +
          "  \u00b7  KL " + R.fmt(s.kl, 5) + "  \u00b7  gap " + R.fmt(s.gap, 3) + "  \u00b7  " + arr(s.weights).length + " atoms";
        moveMarkers.forEach(function (f) { f(s.step); });
      } else {
        drawBound();
        var st = R.nodesAt(p.nodes, state.i), u = arr(p.upper)[state.i], l = arr(p.lower)[state.i];
        label.textContent = "iteration " + state.i + " of " + p.t_max + "  \u00b7  " + R.fmt(l, 7) + " \u2264 sup \u2264 " + R.fmt(u, 7) +
          "  \u00b7  " + st.live.length + " live, " + st.pruned.length + " pruned  \u00b7  " + arr(p.summary.method).join(", ");
        moveMarkers.forEach(function (f) { f(state.i); });
        if (done) done();
      }
    }

    // Read-outs under the pointer: an atom or slide if one is near, else the
    // field and, on a bound, the live cell's upper bound.
    function hover() {
      var s = P.svg;
      var rule = svg("line", { "class": "rv-rule", y1: P.y0, y2: P.y0 + P.ph, visibility: "hidden" }, P.hover);
      s.addEventListener("mouseleave", function () { readout.textContent = "\u00a0"; rule.setAttribute("visibility", "hidden"); });
      s.addEventListener("mousemove", function (e) {
        var r = s.getBoundingClientRect(), px = e.clientX - r.left, py = e.clientY - r.top;
        if (px < P.x0 || px > P.x0 + P.pw || py < P.y0 || py > P.y0 + P.ph) { readout.textContent = "\u00a0"; rule.setAttribute("visibility", "hidden"); return; }
        var x = P.ix(px), y = g === "line" ? 0 : P.iy(py), theta = R.toTheta(x, y, g), out = [];
        if (g === "ternary" && Math.min(theta[0], theta[1], theta[2]) < 0) { readout.textContent = "\u00a0"; return; }
        if (g === "line") { rule.setAttribute("x1", px); rule.setAttribute("x2", px); rule.setAttribute("visibility", "visible"); }
        var gx = arr(p.grid.x), gy = arr(p.grid.y), z = kind === "fit" ? arr(steps[state.i].z) : arr(p.z);
        var fx = (x - gx[0]) / (gx[gx.length - 1] - gx[0]) * (gx.length - 1);
        var fy = gy.length ? (y - gy[0]) / (gy[gy.length - 1] - gy[0]) * (gy.length - 1) : 0;
        out.push("\u03b8 = " + thetaText(theta) + "   E\u03b8[Q / P] = " + R.fmtRatio(R.gridValue(z, gx.length, Math.max(1, gy.length), fx, fy)));
        var near = function (a) {
          var q = P.xy(a, g === "line" ? py : undefined);
          return Math.hypot(q[0] - px, q[1] - py) < 10;
        };
        if (kind === "fit") {
          var st = steps[state.i], w = arr(st.weights), hit = false;
          if (state.slides) arr(st.slides).forEach(function (sl, k) {
            var to = pts(sl.to), from = pts(sl.from), wf = arr(sl.weights_from), wt = arr(sl.weights_to);
            to.forEach(function (a, i) {
              if (hit || !(near(a) || near(from[i]))) return;
              hit = true;
              out = ["slide " + (k + 1) + ": \u03b8 " + thetaText(from[i]) + " \u2192 " + thetaText(a) + "   weight " + R.fmt(wf[i], 3) + " \u2192 " + R.fmt(wt[i], 3)];
            });
          });
          if (!hit) pts(st.atoms).forEach(function (a, i) {
            if (near(a)) out = ["atom at \u03b8 = " + thetaText(a) + "   weight " + R.fmt(w[i], 4)];
          });
        } else {
          var live = R.nodesAt(p.nodes, state.i).live, verts = arr(p.nodes.vertices), up = arr(p.nodes.upper);
          for (var k = 0; k < live.length; k++) {
            if (inCell(pts(verts[live[k]]), theta)) { out.push("cell bound \u2264 " + R.fmt(up[live[k]], 6)); break; }
          }
        }
        readout.textContent = out.join("   \u00b7   ");
      });
    }

    function inCell(v, theta) {
      if (g === "line") {
        var a = v.map(function (q) { return q[0]; });
        return theta[0] >= Math.min.apply(null, a) && theta[0] <= Math.max.apply(null, a);
      }
      var q = R.toXY(theta, g), poly = v.map(function (t) { return R.toXY(t, g); }), sign = 0;
      for (var i = 0; i < poly.length; i++) {
        var a0 = poly[i], b0 = poly[(i + 1) % poly.length];
        var c = (b0[0] - a0[0]) * (q[1] - a0[1]) - (b0[1] - a0[1]) * (q[0] - a0[0]);
        if (Math.abs(c) < 1e-14) continue;
        if (sign && Math.sign(c) !== sign) return false;
        sign = Math.sign(c);
      }
      return poly.length > 2;
    }

    function buildCompare(W, H) {
      var root = html("div", "rv-root", el), runs = arr(p.runs);
      var leg = html("div", "rv-legend rv-legend-inline", root);
      runs.forEach(function (r, k) {
        var row = html("span", "rv-legend-row", leg);
        row.innerHTML = '<svg width="20" height="14"><line x1="1" x2="19" y1="7" y2="7" stroke="' + (C.RUNS[k] || C.EDGE) + '" stroke-width="2"/></svg><span></span>';
        row.lastChild.textContent = r.label;
      });
      var ph = Math.max(120, (H - 40) / 2);
      [["kl", "KL(Q || P)", false], ["gap", "gap", true]].forEach(function (spec) {
        var s = svg("svg", { width: W, height: ph, "class": "rv-panel" }, root), m = { l: 56, r: 14, t: 12, b: 30 };
        var tf = function (v) { return spec[2] ? Math.log10(Math.max(v, 1e-16)) : v; };
        var xs = [], ys = [];
        runs.forEach(function (r) { arr(r.step).forEach(function (x, i) { var v = arr(r[spec[0]])[i]; if (v !== null) { xs.push(x); ys.push(tf(v)); } }); });
        var x0 = Math.min.apply(null, xs), x1 = Math.max.apply(null, xs), y0 = Math.min.apply(null, ys), y1 = Math.max.apply(null, ys);
        if (!(y1 > y0)) { y1 += 1e-9; y0 -= 1e-9; }
        var sx = function (x) { return m.l + (x1 > x0 ? (x - x0) / (x1 - x0) : 0.5) * (W - m.l - m.r); };
        var sy = function (y) { return ph - m.b - (y - y0) / (y1 - y0) * (ph - m.t - m.b); };
        svg("path", { d: "M" + m.l + "," + m.t + "V" + (ph - m.b) + "H" + (W - m.r), "class": "rv-axis" }, s);
        R.ticks(y0, y1, 4).forEach(function (v) {
          text(s, m.l - 6, sy(v) + 3.5, spec[2] ? "1e" + R.fmt(v, 3) : R.fmt(v, 4), { "class": "rv-tick", "text-anchor": "end" });
        });
        R.ticks(x0, x1, 6).forEach(function (v) { text(s, sx(v), ph - m.b + 14, String(v), { "class": "rv-tick", "text-anchor": "middle" }); });
        text(s, (m.l + W - m.r) / 2, ph - 2, "step", { "class": "rv-lab", "text-anchor": "middle" });
        text(s, m.l + 6, m.t + 8, spec[1], { "class": "rv-small" });
        runs.forEach(function (r, k) {
          var q = [];
          arr(r.step).forEach(function (x, i) {
            var v = arr(r[spec[0]])[i];
            if (v === null) return;
            q.push([sx(x), sy(tf(v))]);
            var c = svg("circle", { cx: sx(x), cy: sy(tf(v)), r: 5, fill: "transparent" }, s);
            svg("title", {}, c).textContent = r.label + ", step " + x + ": " + R.fmt(v, 5);
          });
          if (q.length) svg("path", { d: path(q), fill: "none", stroke: C.RUNS[k] || C.EDGE, "stroke-width": 2 }, s);
        });
      });
    }

    var size = function (w, h) {
      return [w || opts.width || el.clientWidth || 720, h || opts.height || el.clientHeight || 520];
    };
    var s0 = size();
    build(s0[0], s0[1]);
    return {
      resize: function (w, h) { var s1 = size(w, h); build(s1[0], s1[1]); },
      destroy: function () { stop(); clear(el); }
    };
  };
})(typeof window !== "undefined" ? window.RiprVis : globalThis.RiprVis);
