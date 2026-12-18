# Base-graphics drawing shared by the static plots: one panel of a view, the
# colour key, the small traces.

# plotmath for coordinate `i` of the frame, with its chart.
axis_expr <- function(frame, i) {
  ax <- frame$axes[[i]]
  if (nzchar(ax$sub)) {
    bquote(theta[.(ax$sub)] ~ ~ scriptstyle("(" * .(ax$note) * ")"))
  } else {
    bquote(theta ~ ~ scriptstyle("(" * .(ax$note) * ")"))
  }
}

FIELD_EXPR <- quote(E[theta] * group("[", Q / P, "]"))
BOUND_EXPR <- quote("bound on " * E[theta] * group("[", Q / P, "]"))

panel_title <- function(label) {
  if (is.language(label) || (!is.null(label) && nzchar(label))) {
    graphics::mtext(
      label,
      side = 3,
      line = 0.35,
      adj = 0,
      cex = 0.8 * graphics::par("cex"),
      col = INK
    )
  }
}

# --- Frames -------------------------------------------------------------------

# Open a planar panel on the frame, shrinking the plot region to equal scales
# when the frame asks for them. Returns the `par()` to restore.
open_plane <- function(frame) {
  x <- as.numeric(frame$x)
  y <- as.numeric(frame$y)
  graphics::plot.new()
  op <- NULL
  if (isTRUE(frame$equal)) {
    pin <- graphics::par("pin")
    plt <- graphics::par("plt")
    ratio <- diff(y) / diff(x)
    if (pin[[2L]] / pin[[1L]] > ratio) {
      h <- (plt[[4L]] - plt[[3L]]) * (pin[[1L]] * ratio / pin[[2L]])
      new <- c(plt[1:2], plt[[4L]] - h, plt[[4L]])
    } else {
      w <- (plt[[2L]] - plt[[1L]]) * (pin[[2L]] / ratio / pin[[1L]])
      mid <- mean(plt[1:2])
      new <- c(mid - w / 2, mid + w / 2, plt[3:4])
    }
    op <- graphics::par(plt = new)
  }
  graphics::plot.window(x, y, xaxs = "i", yaxs = "i")
  op
}

close_plane <- function(frame, op) {
  graphics::axis(
    1,
    col = EDGE,
    col.axis = INK,
    lwd = 0,
    lwd.ticks = 0.8,
    tcl = -0.3,
    mgp = c(2, 0.5, 0)
  )
  graphics::axis(
    2,
    col = EDGE,
    col.axis = INK,
    lwd = 0,
    lwd.ticks = 0.8,
    tcl = -0.3,
    las = 1,
    mgp = c(2, 0.6, 0)
  )
  graphics::box(col = EDGE, lwd = 0.8)
  graphics::title(xlab = axis_expr(frame, 1L), line = 1.9, col.lab = INK)
  graphics::title(ylab = axis_expr(frame, 2L), line = 2.3, col.lab = INK)
  if (!is.null(op)) graphics::par(op)
}

open_ternary <- function() {
  graphics::plot.new()
  graphics::plot.window(
    xlim = c(-0.04, 1.04),
    ylim = c(-0.14, sqrt(3) / 2 + 0.12),
    asp = 1,
    xaxs = "i",
    yaxs = "i"
  )
}

close_ternary <- function() {
  graphics::polygon(TERNARY, border = EDGE, lwd = 1)
  lab <- function(i, pos) {
    graphics::text(
      TERNARY[i, 1L],
      TERNARY[i, 2L],
      bquote(theta[.(i)]),
      pos = pos,
      col = INK,
      offset = 0.35
    )
  }
  lab(1L, 3)
  lab(2L, 1)
  lab(3L, 1)
}

# --- The problem ---------------------------------------------------------------

NULL_LABEL <- "null region"
ALT_LABEL <- "alternative components"

# A one-coordinate problem as a number line: the null a band standing on the
# axis, heavy ticks at its ends, the alternative's components on the axis. The
# axis ends in a tick where the coordinate does and an arrow where it goes on.
draw_number_line <- function(p) {
  frame <- as.numeric(p$frame$x)
  graphics::plot.new()
  graphics::plot.window(frame, c(-0.55, 1.5), xaxs = "i", yaxs = "i")
  pad <- 0.03 * diff(frame)
  space <- as.numeric(p$space %||% c(NA, NA))
  space[!is.na(space) & (space < frame[[1L]] | space > frame[[2L]])] <- NA
  ends <- ifelse(is.na(space), frame + c(1, -1) * pad, space)
  bounds <- numeric(0)
  for (part in p$parts) {
    iv <- as.numeric(part$poly)
    shown <- pmin(pmax(iv, ends[[1L]]), ends[[2L]])
    graphics::rect(
      shown[[1L]],
      0,
      shown[[2L]],
      1.25,
      col = PART_FILL,
      border = NA
    )
    if (diff(shown) > 1.15 * graphics::strwidth(NULL_LABEL, cex = 0.95)) {
      graphics::text(mean(shown), 0.72, NULL_LABEL, cex = 0.95, col = INK)
    }
    bounds <- c(bounds, iv[!as.logical(part$open)])
  }
  graphics::segments(ends[[1L]], 0, ends[[2L]], 0, lwd = 2, col = INK, lend = 1)
  for (s in 1:2) {
    if (is.na(space[[s]])) {
      graphics::arrows(
        ends[[s]],
        0,
        ends[[s]] + c(-1, 1)[[s]] * 0.6 * pad,
        0,
        length = 0.07,
        lwd = 2,
        col = INK
      )
    } else {
      graphics::segments(ends[[s]], -0.1, ends[[s]], 0.1, lwd = 1.2, col = INK)
    }
  }
  near <- function(a, b) {
    vapply(a, function(v) any(abs(v - b) < 1e-9 * diff(frame)), logical(1L))
  }
  bounds <- unique(bounds[bounds > ends[[1L]] & bounds < ends[[2L]]])
  ticks <- pretty(ends, 6L)
  ticks <- ticks[ticks >= ends[[1L]] & ticks <= ends[[2L]]]
  ticks <- ticks[!near(ticks, bounds)]
  graphics::segments(ticks, 0, ticks, -0.07, lwd = 0.8, col = EDGE)
  graphics::text(
    ticks,
    -0.27,
    format(ticks, trim = TRUE),
    cex = 0.8,
    col = EDGE,
    xpd = NA
  )
  if (length(bounds)) {
    graphics::segments(
      bounds,
      -0.17,
      bounds,
      0.17,
      lwd = 2.4,
      col = INK,
      lend = 1
    )
    graphics::text(
      bounds,
      -0.27,
      format(signif(bounds, 4L), trim = TRUE),
      cex = 0.85,
      col = INK,
      font = 2,
      xpd = NA
    )
  }
  at <- as.numeric(unlist(p$alt$atoms))
  w <- as.numeric(p$alt$weights)
  graphics::points(
    at,
    rep_len(0, length(at)),
    pch = 23,
    bg = INK,
    col = "white",
    lwd = 1,
    cex = 0.9 + 1.1 * sqrt(w)
  )
  if (length(w) > 1L) {
    graphics::text(
      at,
      0.34,
      format(round(w, 2L), trim = TRUE),
      cex = 0.75,
      col = INK
    )
  }
  graphics::title(xlab = axis_expr(p$frame, 1L), line = 1.9, col.lab = INK)
}

# The problem's legend, in the top margin at the right.
problem_legend <- function(p) {
  usr <- graphics::par("usr")
  graphics::legend(
    x = usr[[2L]],
    y = usr[[4L]],
    xjust = 1,
    legend = c(NULL_LABEL, if (length(p$alt$atoms)) ALT_LABEL),
    pch = c(22, 23),
    pt.bg = c(PART_FILL, INK),
    col = c(PART_EDGE, "white"),
    pt.cex = c(1.9, 1.2),
    horiz = TRUE,
    bty = "n",
    xpd = NA,
    yjust = 0,
    cex = 0.8,
    text.col = INK,
    x.intersp = 0.9
  )
}

# Where an unbounded part's edges leave the frame, an arrow pointing off the
# plot: one for each of its vertices in the frame and each ray.
draw_ray_arrows <- function(p, base, rays, inches = 0.2) {
  if (is.null(base) || is.null(rays) || p$geometry != "plane") {
    return(invisible())
  }
  lo <- c(p$frame$x[[1L]], p$frame$y[[1L]])
  hi <- c(p$frame$x[[2L]], p$frame$y[[2L]])
  to_inches <- function(q) {
    c(
      graphics::grconvertX(q[[1L]], "user", "inches"),
      graphics::grconvertY(q[[2L]], "user", "inches")
    )
  }
  for (v in base) {
    v <- as.numeric(v)
    if (any(v < lo | v > hi)) {
      next
    }
    for (u in rays) {
      u <- as.numeric(u)
      # How far along the ray the frame's edge is.
      t <- min(ifelse(u > 0, (hi - v) / u, ifelse(u < 0, (lo - v) / u, Inf)))
      if (!is.finite(t) || t <= 0) {
        next
      }
      end <- to_inches(v + t * u)
      d <- end - to_inches(v)
      d <- d / sqrt(sum(d^2))
      tip <- end - 0.02 * d
      tail <- tip - inches * d
      graphics::arrows(
        graphics::grconvertX(tail[[1L]], "inches", "user"),
        graphics::grconvertY(tail[[2L]], "inches", "user"),
        graphics::grconvertX(tip[[1L]], "inches", "user"),
        graphics::grconvertY(tip[[2L]], "inches", "user"),
        length = 0.07,
        lwd = 1.8,
        col = INK
      )
    }
  }
}

# --- The field ----------------------------------------------------------------

# Crosshatch a polygon (or, by its corners, a rectangle) in the hatch colour.
hatch_polygon <- function(x, y = NULL) {
  for (angle in c(45, -45)) {
    graphics::polygon(
      x,
      y,
      density = 18,
      angle = angle,
      col = HATCH_COL,
      border = NA,
      lwd = 0.7
    )
  }
}

hatch_rect <- function(x0, y0, x1, y1) {
  hatch_polygon(c(x0, x1, x1, x0), c(y0, y0, y1, y1))
}

# Bilinear resampling of a grid field onto `nx` by `ny` points; infinite and
# missing cells carry over from the nearest grid point.
resample <- function(x, y, z, nx, ny) {
  zm <- matrix(z, nrow = length(x))
  fx <- seq(1, length(x), length.out = nx)
  fy <- seq(1, length(y), length.out = ny)
  i0 <- pmin(floor(fx), length(x) - 1L)
  j0 <- pmin(floor(fy), length(y) - 1L)
  tx <- fx - i0
  ty <- fy - j0
  special <- is.na(zm) | abs(zm) >= Z_INF
  near <- zm[round(fx), round(fy), drop = FALSE]
  zc <- zm
  zc[special] <- NA
  wy0 <- rep(1 - ty, each = nx)
  wy1 <- rep(ty, each = nx)
  blend <- (1 - tx) *
    (zc[i0, j0, drop = FALSE] * wy0 + zc[i0, j0 + 1L, drop = FALSE] * wy1) +
    tx *
      (zc[i0 + 1L, j0, drop = FALSE] *
        wy0 +
        zc[i0 + 1L, j0 + 1L, drop = FALSE] * wy1)
  out <- ifelse(is.na(blend), near, blend)
  list(
    x = seq(x[[1L]], x[[length(x)]], length.out = nx),
    y = seq(y[[1L]], y[[length(y)]], length.out = ny),
    z = out
  )
}

# Paint a planar or ternary field: full colour over the null, washed outside,
# nothing outside the simplex.
draw_field <- function(p, z, contour, res = 420L, wash = 0.7) {
  x <- as.numeric(p$grid$x)
  y <- as.numeric(p$grid$y)
  ny <- max(2L, as.integer(round(res * diff(range(y)) / diff(range(x)))))
  fine <- resample(x, y, as.numeric(z), res, ny)
  theta <- cbind(rep(fine$x, times = ny), rep(fine$y, each = res))
  if (p$geometry == "ternary") {
    theta <- ternary_bary(theta)
    shown <- apply(theta, 1L, min) >= -1e-9
  } else {
    shown <- rep(TRUE, nrow(theta))
  }
  span <- diff(as.numeric(p$frame$x))
  inside <- in_any_part(p$parts, theta, tol = 1e-9 * span)
  cols <- field_colours(
    as.vector(fine$z),
    p$limit,
    wash = ifelse(inside, 0, wash),
    hatch = on_hatch(
      rep(seq_len(res), times = ny),
      rep(seq_len(ny), each = res)
    )
  )
  cols[is.na(cols) & shown] <- NA_COL
  cols[!shown] <- NA
  # Raster rows run top to bottom.
  m <- matrix(cols, nrow = res)[, rev(seq_len(ny)), drop = FALSE]
  hx <- (fine$x[[2L]] - fine$x[[1L]]) / 2
  hy <- (fine$y[[2L]] - fine$y[[1L]]) / 2
  graphics::rasterImage(
    grDevices::as.raster(t(m)),
    x[[1L]] - hx,
    y[[1L]] - hy,
    x[[length(x)]] + hx,
    y[[length(y)]] + hy,
    interpolate = FALSE
  )
  for (cl in contour) {
    cx <- as.numeric(cl$x)
    cy <- as.numeric(cl$y)
    graphics::lines(cx, cy, lwd = 1.3, col = INK)
  }
}

# --- Parts, atoms, slides -----------------------------------------------------

# Outline the parts: solid along facets, nothing along the frame where a part
# continues past it.
draw_parts <- function(p, fill = FALSE, col = INK, lwd = 1, flat = TRUE) {
  for (part in p$parts) {
    poly <- unrows(part$poly)
    if (is.null(poly)) {
      next
    }
    n <- nrow(poly)
    draw_ray_arrows(p, part$base, part$rays)
    # A part that is a line is left to whoever draws over it.
    if (n == 2L && !flat) {
      next
    }
    if (n == 1L) {
      graphics::points(poly, pch = 15, col = col, cex = 0.7)
      next
    }
    if (fill && n > 2L) {
      graphics::polygon(poly, col = PART_FILL, border = NA)
    }
    nxt <- c(seq_len(n)[-1L], 1L)
    open <- as.logical(part$open)
    for (j in seq_len(n)) {
      if (!open[[j]]) {
        graphics::segments(
          poly[j, 1L],
          poly[j, 2L],
          poly[nxt[[j]], 1L],
          poly[nxt[[j]], 2L],
          col = col,
          lwd = lwd,
          lty = if (fill) 1 else 2
        )
      }
    }
  }
}

# Point size with area proportional to weight, floored so light atoms show.
weight_cex <- function(w, scale = 2.1) {
  w <- as.numeric(w)
  if (!length(w)) {
    return(numeric(0))
  }
  scale * sqrt(pmax(w, 0.012))
}

# Drop points outside the frame; base graphics would draw them in the margin.
in_frame <- function(xy, frame, geometry) {
  if (geometry == "ternary") {
    return(rep(TRUE, nrow(xy)))
  }
  ok <- xy[, 1L] >= frame$x[[1L]] & xy[, 1L] <= frame$x[[2L]]
  if (geometry == "plane") {
    ok <- ok & xy[, 2L] >= frame$y[[1L]] & xy[, 2L] <= frame$y[[2L]]
  }
  ok
}

# The alternative's atoms: solid diamonds.
draw_alt <- function(p, y = NULL) {
  if (!length(p$alt$atoms)) {
    return(invisible())
  }
  xy <- to_xy(unrows(p$alt$atoms), p$geometry)
  if (!is.null(y)) {
    xy[, 2L] <- y
  }
  ok <- in_frame(xy, p$frame, p$geometry)
  graphics::points(
    xy[ok, , drop = FALSE],
    pch = 23,
    bg = INK,
    col = "white",
    lwd = 0.8,
    cex = (0.55 * weight_cex(p$alt$weights) + 0.45)[ok]
  )
}

# The mixture's atoms: white discs ringed in ink.
draw_support <- function(p, atoms, weights, y = NULL) {
  if (!length(atoms)) {
    return(invisible())
  }
  xy <- to_xy(unrows(atoms), p$geometry)
  if (!is.null(y)) {
    xy[, 2L] <- y
  }
  ok <- in_frame(xy, p$frame, p$geometry)
  graphics::points(
    xy[ok, , drop = FALSE],
    pch = 21,
    bg = "white",
    col = INK,
    lwd = 1.3,
    cex = weight_cex(weights)[ok]
  )
}

# A step's slides: each atom's path, a ghost where it started at its starting
# weight, and a cross on the atom the oracle added.
draw_slides <- function(p, slides, y = NULL) {
  if (!length(slides)) {
    return(invisible())
  }
  span <- diff(as.numeric(p$frame$x))
  place <- function(theta) {
    xy <- to_xy(unrows(theta), p$geometry)
    if (!is.null(y)) {
      xy[, 2L] <- y
    }
    xy
  }
  for (k in seq_along(slides)) {
    sl <- slides[[k]]
    from <- place(sl$from)
    to <- place(sl$to)
    new <- as.integer(sl$new)
    moved <- sqrt(rowSums((to - from)^2)) > 0.012 * span
    ghost <- if (k == 1L) seq_len(nrow(from)) else new
    ghost <- setdiff(ghost, new)
    if (length(ghost)) {
      graphics::points(
        from[ghost, , drop = FALSE],
        pch = 21,
        bg = grDevices::adjustcolor("white", 0.55),
        col = EDGE,
        lwd = 0.9,
        lty = 3,
        cex = weight_cex(sl$weights_from)[ghost]
      )
    }
    if (any(moved)) {
      graphics::arrows(
        from[moved, 1L],
        from[moved, 2L],
        to[moved, 1L],
        to[moved, 2L],
        length = 0.055,
        angle = 24,
        col = INK,
        lwd = 1.5
      )
    }
    if (length(new)) {
      graphics::points(
        from[new, , drop = FALSE],
        pch = 3,
        col = INK,
        lwd = 1.6,
        cex = 1.25
      )
    }
  }
}

draw_oracle <- function(p, theta, y = NULL) {
  if (is.null(theta) || !length(theta)) {
    return(invisible())
  }
  xy <- to_xy(as.numeric(unlist(theta)), p$geometry)
  if (!is.null(y)) {
    xy[, 2L] <- y
  }
  if (!in_frame(xy, p$frame, p$geometry)) {
    return(invisible())
  }
  graphics::points(xy, pch = 4, col = "white", lwd = 3.4, cex = 1.25)
  graphics::points(xy, pch = 4, col = INK, lwd = 1.6, cex = 1.25)
}

# --- The line -----------------------------------------------------------------

# The vertical range (log10) a 1-D view shares across its panels: what the
# field does over the null (`z`, with any `extra` values), with headroom.
line_zrange <- function(z, extra = NULL) {
  z <- c(z[is.finite(z) & abs(z) < Z_INF], extra, 0)
  r <- range(pmin(pmax(z, -3), 3))
  w <- max(diff(r), 0.08)
  c(r[[1L]] - 0.3 * w, r[[2L]] + 0.25 * w)
}

ratio_axis <- function(zr) {
  top <- max(abs(zr))
  for (cand in list(
    10^seq(-3, 3),
    c(0.01, 0.03, 0.1, 0.3, 1, 3, 10, 30, 100),
    c(0.1, 0.2, 0.5, 1, 2, 5, 10),
    c(0.5, 0.7, 1, 1.5, 2, 3),
    c(0.6, 0.8, 1, 1.2, 1.5),
    seq(0.5, 1.5, by = 0.1),
    seq(0.9, 1.1, by = 0.02)
  )) {
    at <- cand[log10(cand) >= zr[[1L]] & log10(cand) <= zr[[2L]]]
    if (length(at) >= 3L) {
      break
    }
  }
  graphics::axis(
    2,
    at = log10(at),
    labels = format_ratio(at),
    las = 1,
    col = EDGE,
    col.axis = INK,
    lwd = 0,
    lwd.ticks = 0.8,
    tcl = -0.3,
    mgp = c(2, 0.6, 0)
  )
}

# Open a 1-D panel: theta across, log10 E_theta up, the null's parts as bands
# and a strip of the field's colour along the bottom. Returns the height the
# atoms sit at.
open_line <- function(p, z) {
  x <- as.numeric(p$grid$x)
  zr <- as.numeric(p$zrange)
  graphics::plot.new()
  graphics::plot.window(as.numeric(p$frame$x), zr, xaxs = "i", yaxs = "i")
  strip <- zr[[1L]] + c(0, 0.07) * diff(zr)
  for (part in p$parts) {
    iv <- as.numeric(part$poly)
    if (iv[[2L]] < iv[[1L]]) {
      next
    }
    if (iv[[2L]] == iv[[1L]]) {
      graphics::abline(v = iv[[1L]], col = PART_EDGE, lwd = 1.5)
      next
    }
    graphics::rect(
      iv[[1L]],
      zr[[1L]],
      iv[[2L]],
      zr[[2L]],
      col = PART_FILL,
      border = NA
    )
    open <- as.logical(part$open)
    graphics::abline(v = iv[!open], col = PART_EDGE, lwd = 0.8)
  }
  theta <- matrix(x, ncol = 1L)
  inside <- in_any_part(p$parts, theta, tol = 1e-9 * diff(range(x)))
  h <- (x[[2L]] - x[[1L]]) / 2
  cols <- field_colours(z, p$limit, wash = ifelse(inside, 0, 0.7))
  graphics::rect(
    x - h,
    strip[[1L]],
    x + h,
    strip[[2L]],
    col = cols,
    border = NA
  )
  # One hatched box per run of infinite values.
  inf <- !is.na(z) & z >= Z_INF
  runs <- rle(inf)
  ends <- cumsum(runs$lengths)
  for (r in which(runs$values)) {
    from <- ends[[r]] - runs$lengths[[r]] + 1L
    hatch_rect(x[[from]] - h, strip[[1L]], x[[ends[[r]]]] + h, strip[[2L]])
  }
  graphics::abline(h = 0, col = INK, lwd = 0.8, lty = 2)
  list(x = x, inside = inside, atoms_y = strip[[2L]], zr = zr)
}

# The curve of log10 E_theta: ink over the null, grey outside, broken where
# it is not finite.
draw_curve <- function(env, z) {
  z <- as.numeric(z)
  z[!is.na(z) & abs(z) >= Z_INF] <- NA
  z <- pmin(z, env$zr[[2L]] + 1)
  graphics::lines(env$x, z, col = EDGE, lwd = 1.2)
  graphics::lines(env$x, ifelse(env$inside, z, NA), col = INK, lwd = 1.8)
}

close_line <- function(p) {
  graphics::axis(
    1,
    col = EDGE,
    col.axis = INK,
    lwd = 0,
    lwd.ticks = 0.8,
    tcl = -0.3,
    mgp = c(2, 0.5, 0)
  )
  ratio_axis(as.numeric(p$zrange))
  graphics::box(col = EDGE, lwd = 0.8)
  graphics::title(xlab = axis_expr(p$frame, 1L), line = 1.9, col.lab = INK)
  graphics::title(ylab = FIELD_EXPR, line = 2.5, col.lab = INK)
}

# --- Key and traces -----------------------------------------------------------

# The colour key (a vertical bar, 1 marked) with the marks' legend under it.
# `marks` is a list of `list(label, pch, ...)` passed to `points()`.
draw_key <- function(
  limit,
  marks = list(),
  infinite = FALSE,
  title = FIELD_EXPR
) {
  op <- graphics::par(mar = c(0.5, 0.4, 2.2, 0.4))
  on.exit(graphics::par(op))
  graphics::plot.new()
  graphics::plot.window(c(0, 1), c(0, 1), xaxs = "i", yaxs = "i")
  # Legend rows are a fixed height on paper; the bar takes what is left, up
  # to a limit.
  pin_h <- graphics::par("pin")[[2L]]
  n_rows <- length(marks) + infinite
  row <- min(0.2 / pin_h, 0.5 / max(1, n_rows))
  bar_h <- min(1.5 / pin_h, 0.93 - row * (n_rows + 1.2))
  bar <- c(0.93 - bar_h, 0.93)
  zs <- seq(-limit, limit, length.out = 128L)
  ys <- bar[[1L]] + (zs + limit) / (2 * limit) * diff(bar)
  hy <- (ys[[2L]] - ys[[1L]]) / 2
  graphics::rect(
    0.08,
    ys - hy,
    0.26,
    ys + hy,
    col = field_colours(zs, limit),
    border = NA
  )
  graphics::rect(
    0.08,
    bar[[1L]] - hy,
    0.26,
    bar[[2L]] + hy,
    border = EDGE,
    lwd = 0.6
  )
  up <- key_ticks(limit)
  ticks <- c(rev(1 / up), 1, up)
  ty <- bar[[1L]] + (log10(ticks) + limit) / (2 * limit) * diff(bar)
  one <- ticks == 1
  graphics::segments(0.26, ty, 0.31, ty, col = INK, lwd = ifelse(one, 1.6, 0.7))
  graphics::segments(0.08, ty[one], 0.26, ty[one], col = INK, lwd = 1.2)
  lab <- c(paste0("1/", format_ratio(rev(up))), "1", format_ratio(up))
  graphics::text(
    0.35,
    ty,
    lab,
    adj = c(0, 0.5),
    col = INK,
    font = ifelse(one, 2, 1)
  )
  graphics::mtext(
    title,
    side = 3,
    line = 0.5,
    adj = 0,
    at = 0.06,
    cex = 0.85 * graphics::par("cex"),
    col = INK
  )
  y <- bar[[1L]] - 1.2 * row
  half <- 0.3 * row
  if (infinite) {
    graphics::rect(0.1, y - half, 0.24, y + half, col = HATCH_BG, border = EDGE)
    hatch_rect(0.1, y - half, 0.24, y + half)
    graphics::text(0.35, y, "infinite", adj = c(0, 0.5), col = INK)
    y <- y - row
  }
  for (m in marks) {
    label <- m$label
    m$label <- NULL
    if (!is.null(m$segment)) {
      graphics::segments(
        0.08,
        y,
        0.26,
        y,
        col = m$col,
        lwd = m$lwd,
        lty = m$lty %||% 1
      )
    } else if (!is.null(m$arrow)) {
      graphics::arrows(
        0.08,
        y,
        0.26,
        y,
        length = 0.05,
        angle = 24,
        col = INK,
        lwd = 1.5
      )
    } else if (!is.null(m$rect)) {
      graphics::rect(
        0.1,
        y - half,
        0.24,
        y + half,
        col = m$col,
        border = m$border
      )
    } else {
      do.call(graphics::points, c(list(x = 0.17, y = y), m))
    }
    graphics::text(0.35, y, label, adj = c(0, 0.5), col = INK)
    y <- y - row
  }
}

# A small trace of `y` against `x`, with the drawn steps marked.
draw_trace <- function(x, y, at, ylab, log = FALSE, y2 = NULL, labels = NULL) {
  # A gap or window at rounding level can be zero or negative: floor it.
  if (log) {
    y <- pmax(y, 1e-16)
  }
  ok <- is.finite(x) & is.finite(y)
  all_y <- c(y[ok], if (!is.null(y2)) y2[is.finite(y2) & (!log | y2 > 0)])
  graphics::plot.new()
  if (!length(all_y)) {
    return(invisible())
  }
  yr <- range(all_y)
  if (diff(yr) <= 0) {
    # On a log axis the range must stay positive.
    yr <- if (log) yr * c(0.5, 2) else yr * c(0.9, 1.1) + c(-1e-12, 1e-12)
  }
  graphics::plot.window(range(x), yr, log = if (log) "y" else "")
  xt <- unique(round(pretty(range(x), n = 6L)))
  graphics::axis(
    1,
    at = xt[xt >= min(x) & xt <= max(x)],
    col = EDGE,
    col.axis = INK,
    lwd = 0,
    lwd.ticks = 0.8,
    tcl = -0.3,
    mgp = c(2, 0.5, 0)
  )
  graphics::axis(
    2,
    col = EDGE,
    col.axis = INK,
    lwd = 0,
    lwd.ticks = 0.8,
    tcl = -0.3,
    las = 1,
    mgp = c(2, 0.6, 0),
    at = if (log) log_ticks(yr),
    labels = if (log) log_labels(log_ticks(yr)) else TRUE
  )
  graphics::box(bty = "l", col = EDGE, lwd = 0.8)
  graphics::abline(v = at, col = PART_EDGE, lwd = 0.7, lty = 3)
  graphics::lines(x[ok], y[ok], col = INK, lwd = 1.4)
  if (!is.null(y2)) {
    ok2 <- is.finite(y2) & (!log | y2 > 0)
    graphics::lines(x[ok2], y2[ok2], col = INK, lwd = 1.4, lty = 2)
  }
  sel <- ok & x %in% at
  graphics::points(
    x[sel],
    y[sel],
    pch = 21,
    bg = "white",
    col = INK,
    cex = 0.9,
    lwd = 1.2
  )
  graphics::title(xlab = labels$x, line = 1.7, col.lab = INK)
  graphics::title(ylab = ylab, line = 3.1, col.lab = INK)
}

log_ticks <- function(yr) {
  lo <- floor(log10(yr[[1L]]))
  hi <- ceiling(log10(yr[[2L]]))
  10^seq(hi, lo, by = -max(1, ceiling((hi - lo) / 3)))
}

log_labels <- function(at) {
  as.expression(lapply(log10(at), function(e) bquote(10^.(round(e)))))
}
