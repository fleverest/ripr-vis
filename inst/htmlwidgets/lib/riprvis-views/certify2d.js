/* Certifying the fit over the parameter plane: the branch-and-bound search of
 * a planar (Gaussian) null, cell by cell. The planar analogue of
 * certify_simplex.js, with two additions the plane affords:
 *
 * - the field log10 G(theta) = log10 E_theta[X] drawn under the cells, so the
 *   partition can be read against what it is bounding: cells pile up where G
 *   is near its maximum and are pruned where it is low;
 * - for a family with a difference-of-convex bound, each node's slack (its
 *   bound over its best vertex, on the log scale) against its squared
 *   diameter in the bound's metric. The DC bound promises slack at most
 *   k D^2 / (4(k + 1)) whatever X is, so the points sit under a line of slope
 *   one on log-log axes, and the search's progress is the march down it. */
window.RiprVis.views.certify2d = function (el, width, height) {
  var V = window.RiprVis, d3 = window.d3, C = window.RiprVis.certify;

  function polyPath(view, pts) {
    return "M" + pts.map(function (p) {
      return view.sx(p[0]).toFixed(2) + "," + view.sy(p[1]).toFixed(2);
    }).join("L") + "Z";
  }

  // The best certified lower bound found by iteration t in this cell, and
  // where: the incumbent, read off the nodes' vertex values.
  function incumbentAt(ex, t, cellId) {
    var best = null;
    ex.node.forEach(function (d) {
      if (d.cell === cellId && d.born <= t && d.best != null &&
          (best === null || d.best > best.best)) {
        best = d;
      }
    });
    return best;
  }

  // A square extent around the live (unpruned) cells, so later frames, when
  // cells are tiny, still show something. Scale then differs between frames,
  // which the toggle's label owns up to.
  function liveExtent(ex, t, cellId) {
    var live = C.aliveAt(ex, t, cellId).filter(function (d) {
      return !C.settled(d, t);
    });
    if (!live.length) return ex.extent;
    var xs = [], ys = [];
    live.forEach(function (d) {
      d.V.forEach(function (v) { xs.push(v[0]); ys.push(v[1]); });
    });
    var cx = (d3.min(xs) + d3.max(xs)) / 2, cy = (d3.min(ys) + d3.max(ys)) / 2;
    var half = 0.85 * Math.max(d3.max(xs) - d3.min(xs),
      d3.max(ys) - d3.min(ys), 1e-9);
    return { x: [cx - half, cx + half], y: [cy - half, cy + half] };
  }

  function drawPlane(ex, t, ci, opts) {
    var svg = d3.create("svg").attr("viewBox", "0 0 500 456")
      .attr("width", "100%").style("height", "auto")
      .style("overflow", "visible");
    var cellId = ex.cellIds[ci];
    var cell = ex.cells[ci];
    var partIdx = cell.part - 1;
    var view = V.planeView(opts.zoom ? liveExtent(ex, t, cellId) : ex.extent);
    var r = view.rect;
    var clipId = ("clip-" + el.id + "-" + ex.labels.title + "-cert")
      .replace(/[^A-Za-z0-9_-]/g, "-");
    svg.append("clipPath").attr("id", clipId).append("rect")
      .attr("x", r.x0).attr("y", r.y0)
      .attr("width", r.x1 - r.x0).attr("height", r.y1 - r.y0);
    var g = svg.append("g").attr("clip-path", "url(#" + clipId + ")");
    var showField = opts.field && ex.field;

    g.append("rect").attr("x", r.x0).attr("y", r.y0)
      .attr("width", r.x1 - r.x0).attr("height", r.y1 - r.y0)
      .attr("fill", showField ? V.fieldColour(-1.2) : "#fdfcf9");
    if (showField) {
      var f = ex.field;
      var path = d3.geoPath(d3.geoTransform({
        point: function (px, py) {
          this.stream.point(view.sx(f.x0 + px * f.dx), view.sy(f.y0 + py * f.dy));
        }
      }));
      g.selectAll("path.band").data(ex.bands).join("path")
        .attr("class", "band").attr("d", path)
        .attr("fill", function (d) { return V.fieldColour(d.value); });
      g.append("g").selectAll("path").data(ex.level).join("path")
        .attr("d", path).attr("fill", "none")
        .attr("stroke", V.INK).attr("stroke-width", 1.4);
    }

    // The other parts, faintly, so it is clear this is one cell's search.
    g.append("g").selectAll("path")
      .data(ex.seeds.filter(function (d, i) { return i !== partIdx; }))
      .join("path").attr("d", function (s) { return V.polyhedronPath(s, view); })
      .attr("fill", "none").attr("stroke", "#9c9488")
      .attr("stroke-dasharray", "4 3");

    // Light = low bound, dark = high; fixed across the run so frames compare.
    // On the field, live cells are outlines only, so the field shows through.
    var logUpper = function (d) { return Math.log(d.upper); };
    var fill = d3.scaleLinear()
      .domain(d3.extent(ex.node, logUpper))
      .range(["#f6f2e8", V.CLAY]).interpolate(d3.interpolateLab).clamp(true);
    var nodes = C.aliveAt(ex, t, cellId);
    g.append("g").selectAll("path").data(nodes).join("path")
      .attr("d", function (d) { return polyPath(view, d.V); })
      .attr("fill", function (d) {
        if (C.settled(d, t)) return "#e9e5db";
        return showField ? "none" : fill(logUpper(d));
      })
      .attr("fill-opacity", function (d) {
        return C.settled(d, t) && showField ? 0.86 : 1;
      })
      .attr("stroke", function (d) {
        return d.born === t ? V.INK : C.settled(d, t) ? "#d6d0c4" : "#5f594f";
      })
      .attr("stroke-width", function (d) {
        return d.born === t ? 1.8 : C.settled(d, t) ? 0.4 : 0.7;
      });

    // The incumbent: where the best certified lower bound sits so far.
    var inc = incumbentAt(ex, t, cellId);
    if (inc) {
      g.append("circle")
        .attr("cx", view.sx(inc.bestTheta[0])).attr("cy", view.sy(inc.bestTheta[1]))
        .attr("r", 6).attr("fill", "none")
        .attr("stroke", V.CLAY).attr("stroke-width", 2);
    }

    var outer = svg.append("g");
    outer.append("rect").attr("x", r.x0).attr("y", r.y0)
      .attr("width", r.x1 - r.x0).attr("height", r.y1 - r.y0)
      .attr("fill", "none").attr("stroke", "#8d867a").attr("stroke-width", 1.2);
    var inView = function (p) {
      var x = view.sx(p[0]), y = view.sy(p[1]);
      return x >= r.x0 && x <= r.x1 && y >= r.y0 && y <= r.y1;
    };
    if (ex.support && ex.support.atoms.length) {
      var wmax = d3.max(ex.support.weights);
      outer.append("g").selectAll("circle")
        .data(ex.support.atoms.map(function (p, i) {
          return { p: p, w: ex.support.weights[i] };
        }).filter(function (d) { return inView(d.p); }))
        .join("circle")
        .attr("cx", function (d) { return view.sx(d.p[0]); })
        .attr("cy", function (d) { return view.sy(d.p[1]); })
        .attr("r", function (d) { return V.atomRadius(d.w, wmax); })
        .attr("fill", "none").attr("stroke", V.COOL).attr("stroke-width", 1.2);
    }
    outer.append("g").selectAll("circle")
      .data(ex.marks.q.filter(inView)).join("circle")
      .attr("cx", function (p) { return view.sx(p[0]); })
      .attr("cy", function (p) { return view.sy(p[1]); })
      .attr("r", 3).attr("fill", V.INK);

    V.planeAxes(outer, view);
    return svg.node();
  }

  // Slack against squared diameter, every node born by t, on log-log axes,
  // with the DC bound's guarantee drawn as a line: slack <= D^2 k / (4(k+1)).
  function drawSlack(ex, t, ci) {
    var W = 420, H = 170, m = { l: 56, r: 10, t: 14, b: 26 };
    var svg = d3.create("svg").attr("viewBox", "0 0 " + W + " " + H)
      .attr("width", "100%").style("height", "auto")
      .style("overflow", "visible");
    var cellId = ex.cellIds[ci];
    var k = ex.cells[ci].vertices.length - 1;
    var all = ex.node.filter(function (d) {
      return d.cell === cellId && d.diam2 > 0;
    }).map(function (d) {
      return { d: d, x: d.diam2, y: Math.max(Math.log(d.upper) - d.best, 1e-16) };
    });
    svg.append("text").attr("x", m.l).attr("y", 9)
      .attr("font-size", 11).attr("fill", V.MUTED)
      .text("slack above best vertex, against squared diameter");
    if (!all.length) return svg.node();
    var c = k / (4 * (k + 1));
    var xext = d3.extent(all, function (p) { return p.x; });
    var ymin = d3.min(all, function (p) { return p.y; });
    var ymax = Math.max(d3.max(all, function (p) { return p.y; }), c * xext[1]);
    var x = d3.scaleLog([xext[0] / 1.5, xext[1] * 1.5], [m.l, W - m.r]);
    var y = d3.scaleLog([Math.max(ymin, 1e-12) / 3, ymax * 3], [H - m.b, m.t]);

    svg.append("g").attr("transform", "translate(0," + (H - m.b) + ")")
      .call(d3.axisBottom(x).ticks(4, "0.0e").tickSize(3));
    svg.append("g").attr("transform", "translate(" + m.l + ",0)")
      .call(d3.axisLeft(y).ticks(3, "0.0e").tickSize(3));
    var xd = x.domain();
    svg.append("line")
      .attr("x1", x(xd[0])).attr("y1", y(Math.max(c * xd[0], y.domain()[0])))
      .attr("x2", x(xd[1])).attr("y2", y(c * xd[1]))
      .attr("stroke", V.MUTED).attr("stroke-dasharray", "3 3");
    svg.append("text").attr("x", m.l + 6).attr("y", m.t + 10)
      .attr("font-size", 10).attr("fill", V.MUTED)
      .text("dashed: the guarantee k D² / (4(k+1))");

    var shown = all.filter(function (p) { return p.d.born <= t; });
    svg.append("g").selectAll("circle").data(shown).join("circle")
      .attr("cx", function (p) { return x(p.x); })
      .attr("cy", function (p) { return y(Math.max(p.y, y.domain()[0])); })
      .attr("r", function (p) { return p.d.born === t ? 3.6 : 2.4; })
      .attr("fill", function (p) {
        return p.d.fate === "split" && p.d.retired <= t ? "#bbb4a6"
          : C.settled(p.d, t) ? "#dcc9b2" : V.CLAY;
      })
      .attr("stroke", function (p) { return p.d.born === t ? V.INK : "none"; });
    V.styleAxes(svg);
    return svg.node();
  }

  var loop = null;

  return {
    renderValue: function (x) {
      if (loop) loop.stop();

      var ex = C.prepare(JSON.parse(x.data));
      if (ex.field) {
        // Contoured once: the bands depend on the grid alone, and every frame
        // only re-projects them.
        var f = ex.field;
        ex.bands = d3.contours().size([f.nx, f.ny])
          .thresholds(d3.range(-1.2, 1.21, 0.1))(f.z);
        ex.level = d3.contours().size([f.nx, f.ny]).thresholds([0])(f.z);
      }

      el.replaceChildren();
      var regions = V.stageLayout(el);
      var planeWrap = V.el("div");
      var readoutWrap = V.el("div");
      regions.left.append(planeWrap, readoutWrap);
      var windowsWrap = V.el("div");
      var slackWrap = V.el("div");
      var treeWrap = V.el("div");
      regions.right.append(windowsWrap, slackWrap, treeWrap);

      var state = { t: 0, ci: 0, zoom: false, field: true };

      function redraw() {
        planeWrap.replaceChildren(drawPlane(ex, state.t, state.ci, state));
        readoutWrap.replaceChildren(C.drawReadout(ex, state.t, state.ci));
        windowsWrap.replaceChildren(C.drawWindows(ex, state.t, state.ci));
        if (ex.dc) {
          slackWrap.replaceChildren(drawSlack(ex, state.t, state.ci));
        }
        treeWrap.replaceChildren(C.drawTree(ex, state.t, state.ci));
      }

      var toggles = [
        { label: "follow live cells", set: function (v) { state.zoom = v; } }
      ];
      if (ex.field) {
        toggles.push({
          label: "show field", initial: true,
          set: function (v) { state.field = v; }
        });
      }
      loop = C.controls(ex, regions, state, redraw, toggles);
      redraw();
    },

    destroy: function () {
      if (loop) loop.stop();
    },

    resize: function (width, height) {
      // Fixed-aspect SVGs scale with their containers.
    }
  };
};
