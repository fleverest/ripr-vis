# Static plots: the same views as the widgets, in base graphics, for print.

#' Static plots of a RIPr problem, fit, bound or comparison
#'
#' Base-graphics counterparts of the [vis] widgets. `plot_fit()` and
#' `plot_bound()` lay out one panel per requested step or iteration as small
#' multiples on a shared frame and colour scale, with one colour key and a
#' small trace underneath. They take the same inputs as the `vis_*()` verbs,
#' including a saved payload.
#'
#' * `plot_problem()`: the null region and the alternative's components. A
#'   one-coordinate problem is drawn as a number line.
#' * `plot_fit()`: \eqn{g(\theta) = E_\theta[Q / P]} for the mixture \eqn{P}
#'   at each step, in a diverging palette about 1 (red above, blue below),
#'   with the level \eqn{g = 1}, the mixture's atoms (area proportional to
#'   weight), the oracle's point and, for sliding Frank--Wolfe steps, each
#'   atom's slide.
#' * `plot_bound()`: the branch-and-bound partition at each iteration: every
#'   cell coloured by its upper bound on the same palette, live cells edged
#'   in ink and pruned ones in grey, the best value found marked, and the
#'   closing window between the bound and the value attained. An unbounded
#'   piece of an unbounded null, under the blend bound, is outlined in dots
#'   and runs off the frame.
#' * `plot_compare()`: KL and gap traces of several runs.
#'
#' On a one-parameter problem the panels plot \eqn{g(\theta)} as a curve on a
#' log axis, the palette running along a strip at its foot; the bound's
#' intervals sit above the curve as steps.
#'
#' With a single panel and `key = FALSE`, `trace = FALSE` (or `window =
#' FALSE`) the verbs draw one frame on the current device and leave the layout
#' alone, so they compose under `par(mfrow = )` or `layout()`.
#'
#' @inheritParams vis
#' @param steps Which steps to draw, as numbered in the fit's trace (0 is the
#'   starting mixture). Defaults to up to four spread over the snapshots.
#' @param at Which branch-and-bound iterations to draw (0 is the undivided
#'   null). Defaults to up to four, spaced geometrically.
#' @param fill What colours the live cells: each cell's `"upper"` bound, or
#'   the `"field"` itself with the cells outlined over it.
#' @param key Draw the colour key and the legend of marks?
#' @param trace,window Draw the small traces under the panels: KL and gap
#'   against step, or the bound and attained value against iteration?
#' @param slides Draw the slides of sliding Frank--Wolfe steps?
#' @param ncol Panels per row.
#' @param y Which traces `plot_compare()` draws: `"both"`, `"kl"` or `"gap"`.
#' @param by What `plot_compare()` puts on the horizontal axis: `"step"` or
#'   cumulative `"time"` in seconds.
#' @return The payload drawn, invisibly.
#' @examplesIf requireNamespace("ripr", quietly = TRUE)
#' fam <- ripr::poisson_family(exposure = 5, chart = "log_rate")
#' null <- ripr::null_model(
#'   fam,
#'   ripr::polytope_region(vertices = rbind(-0.5, 0.5))
#' )
#' Q <- fam(ripr::finite_dist(atoms = rbind(-1.2, 1.1), weights = c(0.5, 0.5)))
#' state <- ripr::ripr_init(
#'   Q,
#'   null,
#'   engine = ripr::truncated_engine(),
#'   control = ripr::ripr_control(snapshot = "all")
#' ) |>
#'   ripr::sfw_step(times = 2L, record_gap = TRUE)
#' plot_fit(state, steps = c(0, 1))
#' @name plots
NULL

#' @rdname plots
#' @export
plot_problem <- function(
  x,
  alternative = NULL,
  frame = NULL,
  xlim = NULL,
  ylim = NULL,
  title = "",
  part_labels = NULL
) {
  p <- resolve_problem(x, alternative, frame, xlim, ylim, title, part_labels)
  if (p$geometry == "line") {
    op <- graphics::par(mar = c(3.2, 1, 2.4, 1))
    on.exit(graphics::par(op))
    draw_number_line(p)
  } else if (p$geometry == "ternary") {
    op <- graphics::par(mar = c(0.6, 0.6, 2.4, 0.6))
    on.exit(graphics::par(op))
    open_ternary()
    draw_parts(p, fill = TRUE, col = PART_EDGE)
    close_ternary()
    draw_alt(p)
  } else {
    op <- graphics::par(mar = c(3.2, 3.6, 2.4, 0.8))
    on.exit(graphics::par(op))
    inner <- open_plane(p$frame)
    draw_parts(p, fill = TRUE, col = PART_EDGE)
    draw_alt(p)
    close_plane(p$frame, inner)
  }
  problem_legend(p)
  panel_title(p$title)
  invisible(p)
}

#' @rdname plots
#' @export
plot_fit <- function(
  x,
  steps = NULL,
  key = TRUE,
  trace = TRUE,
  slides = TRUE,
  ncol = NULL,
  n = NULL,
  limit = NULL,
  engine = NULL,
  frame = NULL,
  xlim = NULL,
  ylim = NULL,
  title = "",
  part_labels = NULL
) {
  if (!is_payload(x) && is.null(steps)) {
    steps <- spread_steps(snapshot_steps(x), 4L)
  }
  p <- resolve_fit(
    x,
    steps,
    n,
    limit,
    engine,
    frame,
    xlim,
    ylim,
    title,
    part_labels
  )
  have <- vapply(p$steps, function(s) as.integer(s$step), integer(1L))
  steps <- as.integer(steps %||% spread_steps(have, 4L))
  idx <- match(steps, have)
  stop_unless(
    !anyNA(idx),
    "the payload has no step ",
    paste(steps[is.na(idx)], collapse = ", ")
  )
  infinite <- any(vapply(
    p$steps[idx],
    function(s) any(as.numeric(s$z) >= Z_INF, na.rm = TRUE),
    logical(1L)
  ))
  any_slides <- slides &&
    any(vapply(p$steps[idx], function(s) length(s$slides) > 0L, logical(1L)))
  marks <- c(
    list(
      list(
        label = "g = 1",
        segment = TRUE,
        col = INK,
        lwd = 1.3,
        lty = if (p$geometry == "line") 2 else 1
      ),
      list(label = "alternative", pch = 23, bg = INK, col = "white", cex = 1.2),
      list(
        label = "mixture atom",
        pch = 21,
        bg = "white",
        col = INK,
        lwd = 1.3,
        cex = 1.3
      ),
      list(label = "largest g", pch = 4, col = INK, lwd = 1.6, cex = 1.1)
    ),
    if (any_slides) {
      list(
        list(label = "slide", arrow = TRUE),
        list(label = "atom added", pch = 3, col = INK, lwd = 1.6, cex = 1.1)
      )
    }
  )
  bottom <- function() {
    op <- graphics::par(mar = c(3, 4.6, 0.8, 1))
    on.exit(graphics::par(op))
    draw_trace(
      as.numeric(p$trace$step),
      as.numeric(p$trace$kl),
      steps,
      "KL(Q || P)",
      labels = list(x = "step")
    )
    draw_trace(
      as.numeric(p$trace$step),
      as.numeric(p$trace$gap),
      steps,
      "gap",
      log = TRUE,
      labels = list(x = "step")
    )
  }
  small_multiples(
    n_panels = length(idx),
    panel = function(i) {
      s <- p$steps[[idx[[i]]]]
      fit_panel(p, s, slides = slides)
      panel_title(step_label(s, p$title))
    },
    key = if (key) function() draw_key(p$limit, marks, infinite),
    bottom = if (trace) bottom,
    ncol = ncol,
    geometry = p$geometry,
    aspect = panel_aspect(p)
  )
  invisible(p)
}

step_label <- function(s, title = "") {
  lab <- if (s$step == 0L) {
    "start"
  } else {
    paste0("step ", s$step, " (", s$phase, ")")
  }
  if (nzchar(title)) paste0(title, ": ", lab) else lab
}

# One fit panel on the current device.
fit_panel <- function(p, s, slides = TRUE) {
  if (p$geometry == "line") {
    env <- open_line(p, s$z)
    draw_curve(env, s$z)
    y <- env$atoms_y
    if (slides) {
      draw_slides(p, s$slides, y = y)
    }
    draw_support(p, s$atoms, s$weights, y = y)
    draw_alt(p, y = y)
    if (shows_oracle(s)) {
      draw_oracle(p, s$oracle, y = min(log10(1 + s$gap), env$zr[[2L]]))
    }
    close_line(p)
    return(invisible())
  }
  if (p$geometry == "ternary") {
    open_ternary()
  } else {
    inner <- open_plane(p$frame)
  }
  draw_field(p, s$z, s$contour)
  draw_parts(p)
  if (slides) {
    draw_slides(p, s$slides)
  }
  draw_support(p, s$atoms, s$weights)
  draw_alt(p)
  if (shows_oracle(s)) {
    draw_oracle(p, s$oracle)
  }
  if (p$geometry == "ternary") close_ternary() else close_plane(p$frame, inner)
}

# The oracle's point means something only while the gap is open.
shows_oracle <- function(s) {
  !is.null(s$oracle) && is.finite(s$gap) && s$gap > 1e-8
}

#' @rdname plots
#' @export
plot_bound <- function(
  x,
  at = NULL,
  fill = c("upper", "field"),
  key = TRUE,
  window = TRUE,
  ncol = NULL,
  n = NULL,
  limit = NULL,
  engine = NULL,
  frame = NULL,
  xlim = NULL,
  ylim = NULL,
  title = "",
  part_labels = NULL
) {
  fill <- match.arg(fill)
  p <- resolve_bound(x, n, limit, engine, frame, xlim, ylim, title, part_labels)
  at <- as.integer(at %||% spread_iterations(p$t_max, 4L))
  stop_unless(
    all(at >= 0L & at <= p$t_max),
    "`at` must lie between 0 and ",
    p$t_max
  )
  line <- p$geometry == "line"
  marks <- c(
    list(
      if (line || fill == "field") {
        list(
          label = "g = 1",
          segment = TRUE,
          col = INK,
          lwd = 1.3,
          lty = if (line) 2 else 1
        )
      },
      if (line) {
        list(
          label = "cell bounds",
          segment = TRUE,
          col = INK,
          lwd = 2.6
        )
      } else {
        list(
          label = "live cell",
          rect = TRUE,
          col = if (fill == "field") NA else FIELD_COLS[[5L]],
          border = INK
        )
      },
      if (line) {
        list(label = "pruned cell", segment = TRUE, col = INK, lwd = 1.2)
      } else {
        list(
          label = "pruned cell",
          rect = TRUE,
          col = if (fill == "field") PRUNED_FILL else FIELD_COLS[[3L]],
          border = PRUNED_EDGE
        )
      },
      if (!line && any(as.logical(p$nodes$tail %||% FALSE))) {
        list(
          label = "tail piece",
          arrow = TRUE
        )
      },
      list(label = "best found", pch = 4, col = INK, lwd = 1.6, cex = 1.1),
      list(label = "alternative", pch = 23, bg = INK, col = "white", cex = 1.2)
    ),
    if (length(p$support$atoms)) {
      list(list(
        label = "mixture atom",
        pch = 21,
        bg = "white",
        col = INK,
        lwd = 1.3,
        cex = 1.3
      ))
    }
  )
  infinite <- any(as.numeric(p$z) >= Z_INF, na.rm = TRUE)
  bottom <- function() {
    op <- graphics::par(mar = c(3, 4.6, 0.8, 1))
    on.exit(graphics::par(op))
    t <- seq(0L, p$t_max)
    upper <- as.numeric(p$upper)
    lower <- as.numeric(p$lower)
    draw_trace(
      t,
      upper,
      at,
      "bound, attained",
      y2 = lower,
      labels = list(x = "iteration")
    )
    draw_trace(
      t,
      upper - lower,
      at,
      "window",
      log = TRUE,
      labels = list(x = "iteration")
    )
  }
  small_multiples(
    n_panels = length(at),
    panel = function(i) {
      bound_panel(p, at[[i]], fill)
      ub <- format(signif(as.numeric(p$upper)[[at[[i]] + 1L]], 6L))
      lead <- paste0(
        if (nzchar(p$title)) paste0(p$title, ", "),
        "iteration ",
        at[[i]],
        ":"
      )
      panel_title(paste(lead, "bound", ub))
    },
    key = if (key) {
      function() {
        draw_key(
          p$limit,
          Filter(Negate(is.null), marks),
          infinite,
          title = if (!line && fill == "field") FIELD_EXPR else BOUND_EXPR
        )
      }
    },
    bottom = if (window) bottom,
    ncol = ncol,
    geometry = p$geometry,
    aspect = panel_aspect(p)
  )
  invisible(p)
}

# One bound panel on the current device, at iteration `t`.
bound_panel <- function(p, t, fill = "upper") {
  N <- p$nodes
  state <- nodes_at(N, t)
  upper <- as.numeric(N$upper)
  zu <- suppressWarnings(log10(upper))
  zu[!is.na(upper) & upper == Inf] <- Z_INF
  best <- if (!is.null(p$best)) p$best$theta[[t + 1L]]

  if (p$geometry == "line") {
    env <- open_line(p, p$z)
    draw_curve(env, p$z)
    # A horizontal line over each cell at `z`, in the colour of its value on
    # an ink casing, so that a value near 1 still shows.
    level <- function(i, z, lwd) {
      i <- i[!is.na(z[i])]
      if (!length(i)) {
        return(invisible())
      }
      v <- vapply(N$vertices[i], function(m) range(unlist(m)), numeric(2L))
      h <- pmax(pmin(z[i], env$zr[[2L]]), env$zr[[1L]])
      graphics::segments(
        v[1L, ],
        h,
        v[2L, ],
        h,
        col = INK,
        lwd = lwd + 1.4,
        lend = 1
      )
      graphics::segments(
        v[1L, ],
        h,
        v[2L, ],
        h,
        col = field_colours(pmin(z[i], Z_INF - 1), p$limit),
        lwd = lwd,
        lend = 1
      )
    }
    # Each cell's upper bound and, under it, the best value at its vertices;
    # pruned cells are drawn thinner.
    zl <- rep(NA_real_, length(zu))
    if (!is.null(N$lower)) {
      zl <- suppressWarnings(log10(as.numeric(N$lower)))
    }
    for (z in list(zl, zu)) {
      level(state$pruned, z, 1.2)
      level(state$live, z, 2.6)
    }
    draw_support(p, p$support$atoms, p$support$weights, y = env$atoms_y)
    draw_alt(p, y = env$atoms_y)
    if (!is.null(best)) {
      draw_oracle(
        p,
        best,
        y = min(log10(as.numeric(p$best$value)[[t + 1L]]), env$zr[[2L]])
      )
    }
    close_line(p)
    return(invisible())
  }

  if (p$geometry == "ternary") {
    open_ternary()
  } else {
    inner <- open_plane(p$frame)
  }
  polys <- function(i, ...) {
    if (!length(i)) {
      return(invisible())
    }
    xy <- do.call(
      rbind,
      lapply(N$vertices[i], function(v) {
        rbind(to_xy(unrows(v), p$geometry), c(NA, NA))
      })
    )
    # An unbounded piece's outline runs far past the frame: clip to it.
    if (p$geometry == "plane") {
      fr <- c(as.numeric(p$frame$x), as.numeric(p$frame$y))
      graphics::clip(fr[[1L]], fr[[2L]], fr[[3L]], fr[[4L]])
      on.exit(do.call(graphics::clip, as.list(graphics::par("usr"))))
    }
    graphics::polygon(xy, ...)
  }
  if (fill == "field") {
    draw_field(p, p$z, p$contour)
    polys(
      state$pruned,
      col = grDevices::adjustcolor(PRUNED_FILL, 0.8),
      border = PRUNED_EDGE,
      lwd = 0.4
    )
    polys(state$live, col = NA, border = INK, lwd = 0.6)
  } else {
    # Every cell keeps the colour of its upper bound; the edge tells a pruned
    # cell from a live one.
    # An unbounded piece, under the blend bound, is outlined in dots, live
    # or pruned.
    tail <- which(as.logical(N$tail %||% FALSE))
    polys(
      setdiff(state$pruned, tail),
      col = field_colours(zu[setdiff(state$pruned, tail)], p$limit),
      border = PRUNED_EDGE,
      lwd = 0.4
    )
    polys(
      setdiff(state$live, tail),
      col = field_colours(zu[setdiff(state$live, tail)], p$limit),
      border = INK,
      lwd = 0.6
    )
    here <- intersect(c(state$pruned, state$live), tail)
    polys(here, col = field_colours(zu[here], p$limit), border = NA)
    polys(here, border = INK, lwd = 1.6, lty = 3)
    # A cell with no area (a null that is a line in the plane) is a band in
    # its bound's colour, thinly edged, with a tick at each end; a tail
    # piece's edge is dotted.
    flat <- which(lengths(N$vertices) <= 2L)
    for (i in intersect(c(state$pruned, state$live), flat)) {
      xy <- to_xy(unrows(N$vertices[[i]]), p$geometry)
      if (nrow(xy) < 2L) {
        next
      }
      wide <- if (i %in% state$live) 7 else 4.5
      band <- function(...) {
        graphics::segments(
          xy[1L, 1L],
          xy[1L, 2L],
          xy[2L, 1L],
          xy[2L, 2L],
          lend = 1,
          ...
        )
      }
      band(col = INK, lwd = wide + 1.2, lty = if (i %in% tail) 3 else 1)
      band(col = field_colours(min(zu[[i]], Z_INF - 1), p$limit), lwd = wide)
      # Ticks across the band, in inches so that they are square to it.
      along <- c(
        graphics::grconvertX(xy[, 1L], "user", "inches"),
        graphics::grconvertY(xy[, 2L], "user", "inches")
      )
      d <- c(along[[2L]] - along[[1L]], along[[4L]] - along[[3L]])
      across <- c(-d[[2L]], d[[1L]]) / sqrt(sum(d^2)) * (wide + 1.2) / 144
      for (e in 1:2) {
        cx <- along[[e]]
        cy <- along[[e + 2L]]
        graphics::segments(
          graphics::grconvertX(cx - across[[1L]], "inches", "user"),
          graphics::grconvertY(cy - across[[2L]], "inches", "user"),
          graphics::grconvertX(cx + across[[1L]], "inches", "user"),
          graphics::grconvertY(cy + across[[2L]], "inches", "user"),
          col = EDGE,
          lwd = 0.6
        )
      }
    }
    # A tail piece runs on without end: an arrow along each of its rays.
    for (i in intersect(c(state$pruned, state$live), tail)) {
      draw_tail_arrows(p, N$anchor[[i]], N$rays[[i]])
    }
    # A cell with an infinite bound is hatched, one polygon at a time.
    shown <- c(state$pruned, state$live)
    for (i in shown[zu[shown] >= Z_INF]) {
      hatch_polygon(to_xy(unrows(N$vertices[[i]]), p$geometry))
    }
  }
  draw_parts(p, lwd = 1.2, flat = fill == "field")
  draw_support(p, p$support$atoms, p$support$weights)
  draw_alt(p)
  draw_oracle(p, best)
  if (p$geometry == "ternary") close_ternary() else close_plane(p$frame, inner)
}

#' @rdname plots
#' @export
plot_compare <- function(
  runs,
  labels = NULL,
  y = c("both", "kl", "gap"),
  by = c("step", "time"),
  key = TRUE
) {
  y <- match.arg(y)
  by <- match.arg(by)
  p <- resolve_compare(runs, labels)
  panels <- if (y == "both") c("kl", "gap") else y
  if (length(panels) == 2L) {
    op <- graphics::par(mfrow = c(2L, 1L), mar = c(3.4, 4.6, 0.8, 1))
    on.exit(graphics::par(op))
  }
  colour <- function(i) if (i <= length(RUN_COLOURS)) RUN_COLOURS[[i]] else EDGE
  for (what in panels) {
    xs <- lapply(p$runs, function(r) as.numeric(r[[by]]))
    ys <- lapply(p$runs, function(r) as.numeric(r[[what]]))
    keep <- Map(
      function(a, b) is.finite(a) & is.finite(b) & (what == "kl" | b > 0),
      xs,
      ys
    )
    all_x <- unlist(Map(`[`, xs, keep))
    all_y <- unlist(Map(`[`, ys, keep))
    stop_unless(length(all_y) > 0L, "no finite ", what, " values to draw")
    graphics::plot(
      range(all_x),
      range(all_y),
      type = "n",
      log = if (what == "gap") "y" else "",
      xlab = if (by == "step") "step" else "seconds",
      ylab = if (what == "kl") "KL(Q || P)" else "gap",
      bty = "l",
      las = 1,
      mgp = c(2.2, 0.6, 0)
    )
    for (i in seq_along(p$runs)) {
      graphics::lines(
        xs[[i]][keep[[i]]],
        ys[[i]][keep[[i]]],
        col = colour(i),
        lwd = 1.5
      )
    }
    if (key && what == panels[[1L]] && length(p$runs) > 1L) {
      graphics::legend(
        "topright",
        legend = vapply(p$runs, function(r) r$label, character(1L)),
        col = vapply(seq_along(p$runs), colour, character(1L)),
        lwd = 1.5,
        bty = "n",
        cex = 0.85
      )
    }
  }
  invisible(p)
}

# --- Layout -------------------------------------------------------------------

# Lay out `n_panels` panels, an optional key column and an optional bottom row
# of two small plots. A lone panel with neither is drawn where the device
# stands.
small_multiples <- function(
  n_panels,
  panel,
  key,
  bottom,
  ncol,
  geometry,
  aspect = NULL
) {
  mar <- switch(
    geometry,
    ternary = c(0.6, 0.6, 1.6, 0.6),
    line = c(3.2, 4.2, 1.6, 0.8),
    c(3.2, 3.8, 1.6, 0.8)
  )
  if (n_panels == 1L && is.null(key) && is.null(bottom)) {
    op <- graphics::par(mar = mar)
    on.exit(graphics::par(op))
    panel(1L)
    return(invisible())
  }
  ncol <- as.integer(ncol %||% min(n_panels, 4L))
  nrow <- (n_panels - 1L) %/% ncol + 1L
  # Each panel spans two layout columns, so the bottom row halves evenly.
  cells <- rep(seq_len(nrow * ncol), each = 2L)
  cells[cells > n_panels] <- 0L
  m <- matrix(cells, nrow = nrow, byrow = TRUE)
  nxt <- n_panels
  if (!is.null(key)) {
    m <- cbind(m, nxt + 1L)
    nxt <- nxt + 1L
  }
  if (!is.null(bottom)) {
    # The key runs the full height, alongside the bottom row too.
    last <- c(rep(nxt + 1L, ncol), rep(nxt + 2L, ncol), if (!is.null(key)) nxt)
    m <- rbind(m, last)
  }
  key_cm <- 4.3
  widths <- c(rep(1, 2L * ncol), if (!is.null(key)) graphics::lcm(key_cm))
  heights <- c(rep(1, nrow), if (!is.null(bottom)) 0.52)
  graphics::layout(m, widths = widths, heights = heights)
  on.exit(graphics::layout(1))
  op <- graphics::par(cex = 0.8, mar = mar)
  on.exit(graphics::par(op), add = TRUE, after = FALSE)
  if (!is.null(aspect)) {
    # Fit the panel rows to the panels' shape, so equal-scale panels leave no
    # gap above the bottom row.
    din <- graphics::par("din")
    mai <- graphics::par("mai")
    col_w <- (din[[1L]] - if (!is.null(key)) key_cm / 2.54 else 0) / ncol
    panel_h <- (col_w - mai[[2L]] - mai[[4L]]) * aspect + mai[[1L]] + mai[[3L]]
    # Leave the bottom row at least 1.5 inches.
    room <- if (is.null(bottom)) 0 else 1.5
    panel_h <- min(panel_h, (din[[2L]] - room) / nrow)
    rest <- din[[2L]] - nrow * panel_h
    if (panel_h > 0.8) {
      heights <- c(
        rep(graphics::lcm(panel_h * 2.54), nrow),
        if (!is.null(bottom)) {
          graphics::lcm(min(rest, 0.75 * panel_h, 1.9) * 2.54)
        }
      )
      graphics::layout(m, widths = widths, heights = heights)
      graphics::par(cex = 0.8, mar = mar)
    }
  }
  for (i in seq_len(n_panels)) {
    panel(i)
  }
  if (!is.null(key)) {
    key()
  }
  if (!is.null(bottom)) {
    bottom()
  }
  invisible()
}

# Height over width of a panel's plot region where the frame fixes it.
panel_aspect <- function(p) {
  if (p$geometry == "ternary") {
    return((sqrt(3) / 2 + 0.26) / 1.08)
  }
  if (p$geometry == "plane" && isTRUE(p$frame$equal)) {
    return(diff(as.numeric(p$frame$y)) / diff(as.numeric(p$frame$x)))
  }
  NULL
}

# Up to `k` of `have`, spread evenly and keeping both ends.
spread_steps <- function(have, k) {
  if (length(have) <= k) {
    return(have)
  }
  have[unique(round(seq(1, length(have), length.out = k)))]
}

# Up to `k` iterations from 0 to `t_max`, spaced geometrically.
spread_iterations <- function(t_max, k) {
  if (t_max < k) {
    return(seq(0L, t_max))
  }
  as.integer(unique(round(c(0, exp(seq(0, log(t_max), length.out = k - 1L))))))
}

snapshot_steps <- function(x) {
  x <- unfinish(x)
  stop_unless(
    has_prop(x, "snapshots"),
    "`x` must be a ripr state or fit, or a payload"
  )
  vapply(x@snapshots, function(s) as.integer(s$step), integer(1L))
}
