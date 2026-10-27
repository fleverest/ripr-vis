/* Certifying the fit: the branch-and-bound search. Each cell (a triangulated
 * piece of a declared part of the null; an already-simplicial part is its own
 * single cell) is searched independently, so a tab strip picks which cell's
 * search the rest of the panel follows. Ported from drawSimplex() in
 * search-slides.qmd; the panels shared with the planar view are in
 * riprvis-certify.js. */
window.RiprVis.views.certify_simplex = function (el, width, height) {
  var V = window.RiprVis, d3 = window.d3, C = window.RiprVis.certify;
  var aliveAt = C.aliveAt, settled = C.settled;

  function drawSimplex(ex, t, ci, opts) {
    var zoom = !!(opts && opts.zoom);
    var svg = d3.create("svg").attr("viewBox", "0 0 500 456")
      .attr("width", "100%").style("height", "auto")
      .style("overflow", "visible");

    // Light = low bound = little left to gain; dark = high = still worth
    // splitting. Fixed across the run so frames compare.
    var fill = d3.scaleLinear()
      .domain(d3.extent(ex.node, function (d) { return d.upper; }))
      .range(["#f6f2e8", V.CLAY]).interpolate(d3.interpolateLab).clamp(true);

    var cellId = ex.cellIds[ci];
    var cell = ex.cells[ci];
    var partIdx = cell.part - 1;
    var k = 1;
    var g = svg.append("g");

    // Cells halve in volume at every split, so a fixed view is empty after
    // a handful of iterations. Following the live cells is the only way
    // the later frames carry anything; scale then stops being comparable,
    // so it is reported via the "follow live cells" toggle itself.
    if (zoom) {
      var live = aliveAt(ex, t, cellId).filter(function (d) {
        return !settled(d, t);
      });
      if (live.length) {
        var pts = [];
        live.forEach(function (d) {
          d.V.forEach(function (v) { pts.push(V.toXY(v)); });
        });
        var x0 = d3.min(pts, function (p) { return p[0]; });
        var x1 = d3.max(pts, function (p) { return p[0]; });
        var y0 = d3.min(pts, function (p) { return p[1]; });
        var y1 = d3.max(pts, function (p) { return p[1]; });
        k = 430 / (Math.max(x1 - x0, y1 - y0, 1e-9) * 1.7);
        g.attr("transform",
          "translate(" + (250 - k * (x0 + x1) / 2) + "," +
          (229 - k * (y0 + y1) / 2) + ") scale(" + k + ")");
      }
    }

    g.append("path").attr("d", V.SIMPLEX)
      .attr("fill", "none").attr("stroke", "#cdc6b8")
      .attr("stroke-width", 1 / k);
    // The other parts, faintly, so it is clear this is one cell of several
    // searches and not the whole null. A part with several cells still
    // reads right: only the active cell's own part is left off.
    g.append("g").selectAll("path")
      .data(ex.seeds.filter(function (d, i) { return i !== partIdx; }))
      .join("path").attr("d", V.poly).attr("fill", "none")
      .attr("stroke", "#bfb8aa").attr("stroke-width", 1 / k)
      .attr("stroke-dasharray", (4 / k) + " " + (3 / k));
    g.append("path").attr("d", V.poly(cell.vertices))
      .attr("fill", "#fdfcf9").attr("stroke", "none");

    // Only the selected cell. Cells are searched independently, so drawing
    // several at once shows more than one bisection at iteration 1 and
    // leaves another search's cell edges crossing this one.
    g.append("g").selectAll("path").data(aliveAt(ex, t, cellId)).join("path")
      .attr("d", function (d) { return V.poly(d.V); })
      // A pruned cell is proven not to hold the maximum. Grey says the
      // region is settled, which is the content of a prune; dropping it
      // would leave a hole and hide how much was ruled out.
      .attr("fill", function (d) {
        return settled(d, t) ? "#e9e5db" : fill(d.upper);
      })
      .attr("stroke", function (d) {
        return d.born === t ? V.INK : settled(d, t) ? "#dcd6ca" : "#948d80";
      })
      .attr("stroke-width", function (d) {
        return (d.born === t ? 1.8 : settled(d, t) ? 0.35 : 0.5) / k;
      });

    var wmax = d3.max(ex.marks.weights);
    g.append("g").selectAll("circle").data(ex.marks.q).join("circle")
      .attr("cx", function (p) { return V.toXY(p)[0]; })
      .attr("cy", function (p) { return V.toXY(p)[1]; })
      .attr("r", function (p, i) {
        return V.atomRadius(ex.marks.weights[i], wmax, 3.4, 2) / k;
      })
      .attr("fill", V.INK);

    V.vertexLabels(g, k);
    return svg.node();
  }

  var loop = null;

  return {
    renderValue: function (x) {
      // Kill any loop from a previous render before tearing the DOM down,
      // so a stale interval can never survive a Shiny update.
      if (loop) loop.stop();

      var ex = C.prepare(JSON.parse(x.data));

      el.replaceChildren();
      var regions = V.stageLayout(el);

      var simplexWrap = V.el("div");
      var readoutWrap = V.el("div");
      regions.left.append(simplexWrap, readoutWrap);

      var windowsWrap = V.el("div");
      var treeWrap = V.el("div");
      regions.right.append(windowsWrap, treeWrap);

      var state = { t: 0, ci: 0, zoom: false };

      function redraw() {
        simplexWrap.replaceChildren(
          drawSimplex(ex, state.t, state.ci, { zoom: state.zoom })
        );
        readoutWrap.replaceChildren(C.drawReadout(ex, state.t, state.ci));
        windowsWrap.replaceChildren(C.drawWindows(ex, state.t, state.ci));
        treeWrap.replaceChildren(C.drawTree(ex, state.t, state.ci));
      }

      // The cells are searched independently, so showing several at once
      // makes iteration 1 look like more than one bisection and mixes
      // more than one set of cell boundaries; one at a time is the honest
      // picture.
      loop = C.controls(ex, regions, state, redraw, [
        { label: "follow live cells", set: function (v) { state.zoom = v; } }
      ]);

      redraw();
    },

    destroy: function () {
      if (loop) loop.stop();
    },

    resize: function (width, height) {
      // Every SVG here is fixed-aspect via its viewBox and scales with its
      // container; there is nothing to recompute on resize.
    }
  };
};
