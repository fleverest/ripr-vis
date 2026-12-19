# Geometry and framing: which view a family gets, the axis ranges, and the
# null's parts clipped to them.

# theta_1 at the apex, theta_2 bottom left, theta_3 bottom right.
TERNARY <- rbind(c(0.5, sqrt(3) / 2), c(0, 0), c(1, 0))

# "ternary" for a parameter space that is the 2-simplex in three coordinates,
# else "line" or "plane" by dimension.
geometry_of <- function(family) {
  space <- family@parameter_space
  d <- ripr::space_dim(space)
  v <- space@generators$v
  if (
    d == 3L &&
      ripr::is_bounded(space) &&
      nrow(v) == 3L &&
      isTRUE(all.equal(unname(v[order(-v[, 1L], -v[, 2L]), ]), diag(nrow = 3L)))
  ) {
    return("ternary")
  }
  if (d == 1L) {
    return("line")
  }
  if (d == 2L) {
    return("plane")
  }
  stop(
    "riprvis draws one- and two-parameter problems, and the three-category ",
    "multinomial in its `probabilities` chart; this family has ",
    d,
    " parameters",
    call. = FALSE
  )
}

# Theta (one point per row) to drawing coordinates.
to_xy <- function(theta, geometry) {
  theta <- as_points(theta)
  switch(
    geometry,
    ternary = theta %*% TERNARY,
    plane = theta,
    line = cbind(theta[, 1L], 0)
  )
}

# Barycentric coordinates of ternary drawing points.
ternary_bary <- function(xy) {
  b1 <- xy[, 2L] * 2 / sqrt(3)
  b3 <- xy[, 1L] - b1 / 2
  cbind(b1, 1 - b1 - b3, b3)
}

# One axis label per coordinate: a subscript and the chart it is in.
axis_labels <- function(family, geometry) {
  factors <- family@params$factors
  if (!is.null(factors) && length(factors) == 2L && geometry == "plane") {
    return(lapply(seq_along(factors), function(i) {
      f <- factors[[i]]
      list(sub = as.character(i), note = chart_note(f@name, f@chart))
    }))
  }
  note <- chart_note(family@name, family@chart)
  if (geometry == "line") {
    return(list(list(sub = "", note = note)))
  }
  lapply(seq_len(2L), function(i) list(sub = as.character(i), note = note))
}

chart_note <- function(name, chart) gsub("_", " ", chart)

family_label <- function(family) {
  factors <- family@params$factors
  if (!is.null(factors)) {
    names <- vapply(factors, function(f) f@name, character(1L))
    return(paste(gsub("_", " ", names), collapse = " \u00d7 "))
  }
  gsub("_", " ", family@name)
}

# The frame: ranges covering every part's vertices and every atom in `pts`
# (theta, one per row), padded; `xlim`/`ylim` override. The ternary frame is
# fixed.
make_frame <- function(
  family,
  parts,
  pts,
  xlim = NULL,
  ylim = NULL,
  pad = 0.08
) {
  geometry <- geometry_of(family)
  axes <- axis_labels(family, geometry)
  if (geometry == "ternary") {
    return(list(
      geometry = geometry,
      x = c(0, 1),
      y = c(0, sqrt(3) / 2),
      equal = TRUE,
      axes = axes
    ))
  }
  all_pts <- rbind(
    do.call(rbind, lapply(parts, function(p) p@generators$v)),
    pts
  )
  span <- function(v, lim) {
    if (!is.null(lim)) {
      stop_unless(
        is.numeric(lim) && length(lim) == 2L && lim[[1L]] < lim[[2L]],
        "an axis range must be two increasing numbers"
      )
      return(as.numeric(lim))
    }
    r <- range(v)
    w <- diff(r)
    # A single point (one vertex of an unbounded part): a unit-ish window.
    if (w <= 0) {
      w <- max(1, abs(r[[1L]]))
    }
    r + c(-1, 1) * pad * w + if (diff(r) <= 0) c(-w, w) / 2 else 0
  }
  x <- span(all_pts[, 1L], xlim)
  if (geometry == "line") {
    return(list(
      geometry = geometry,
      x = x,
      y = NULL,
      equal = FALSE,
      axes = axes
    ))
  }
  y <- span(all_pts[, 2L], ylim)
  ratio <- diff(x) / diff(y)
  list(
    geometry = geometry,
    x = x,
    y = y,
    equal = ratio < 4 && ratio > 1 / 4,
    axes = axes
  )
}

# A part as the payload carries it: its H-representation (for masks) and what
# to draw of it inside the frame.
part_payload <- function(part, frame, label) {
  f <- part@facets
  a <- f$a
  b <- f$b
  if (any(f$eq)) {
    a <- rbind(a, -a[f$eq, , drop = FALSE])
    b <- c(b, -b[f$eq])
  }
  out <- list(label = label, a = rows(a), b = I(as.numeric(b)))
  # An unbounded part on the plane: its vertices and rays, a line both ways.
  g <- part@generators
  if (frame$geometry == "plane" && nrow(g$r) + nrow(g$l) > 0L) {
    out$base <- rows(g$v)
    out$rays <- rows(rbind(g$r, g$l, -g$l))
  }
  if (frame$geometry == "line") {
    g <- part@generators
    lo <- min(g$v)
    hi <- max(g$v)
    if (nrow(g$l) > 0L || any(g$r < 0)) {
      lo <- -Inf
    }
    if (nrow(g$l) > 0L || any(g$r > 0)) {
      hi <- Inf
    }
    out$poly <- I(c(max(lo, frame$x[[1L]]), min(hi, frame$x[[2L]])))
    out$open <- I(c(lo < frame$x[[1L]], hi > frame$x[[2L]]))
    return(out)
  }
  if (frame$geometry == "ternary") {
    stop_unless(
      ripr::is_bounded(part),
      "every part of a simplex null must be bounded"
    )
    xy <- to_xy(part@generators$v, "ternary")
    xy <- xy[grDevices::chull(xy), , drop = FALSE]
    out$poly <- rows(xy)
    out$open <- I(rep(FALSE, nrow(xy)))
    return(out)
  }
  clipped <- clip_to_frame(a, b, frame)
  out$poly <- rows(clipped$poly)
  out$open <- I(clipped$open)
  out
}

# Sutherland-Hodgman: the frame rectangle cut by each half-plane a.x <= b.
# `open[i]` says edge i (vertex i to i + 1) lies on the frame's edge rather
# than on a facet, so the part continues past it.
clip_to_frame <- function(a, b, frame) {
  x <- frame$x
  y <- frame$y
  poly <- rbind(
    c(x[[1L]], y[[1L]]),
    c(x[[2L]], y[[1L]]),
    c(x[[2L]], y[[2L]]),
    c(x[[1L]], y[[2L]])
  )
  scale <- max(diff(x), diff(y))
  for (i in seq_len(nrow(a))) {
    if (nrow(poly) == 0L) {
      break
    }
    norm <- sqrt(sum(a[i, ]^2))
    s <- (as.vector(poly %*% a[i, ]) - b[[i]]) / norm
    inside <- s <= 1e-12 * scale
    nxt <- c(seq_len(nrow(poly))[-1L], 1L)
    keep <- list()
    for (j in seq_len(nrow(poly))) {
      k <- nxt[[j]]
      if (inside[[j]]) {
        keep[[length(keep) + 1L]] <- poly[j, ]
      }
      if (inside[[j]] != inside[[k]]) {
        t <- s[[j]] / (s[[j]] - s[[k]])
        keep[[length(keep) + 1L]] <- poly[j, ] + t * (poly[k, ] - poly[j, ])
      }
    }
    poly <- if (length(keep)) do.call(rbind, keep) else poly[0L, , drop = FALSE]
  }
  if (nrow(poly) > 1L) {
    nxt <- c(seq_len(nrow(poly))[-1L], 1L)
    gap <- sqrt(rowSums((poly - poly[nxt, , drop = FALSE])^2))
    poly <- poly[gap > 1e-9 * scale, , drop = FALSE]
  }
  n <- nrow(poly)
  if (n == 0L) {
    return(list(poly = poly, open = logical()))
  }
  nxt <- c(seq_len(n)[-1L], 1L)
  tol <- 1e-9 * scale
  on_frame <- function(p, q) {
    (abs(p[[1L]] - x[[1L]]) < tol && abs(q[[1L]] - x[[1L]]) < tol) ||
      (abs(p[[1L]] - x[[2L]]) < tol && abs(q[[1L]] - x[[2L]]) < tol) ||
      (abs(p[[2L]] - y[[1L]]) < tol && abs(q[[2L]] - y[[1L]]) < tol) ||
      (abs(p[[2L]] - y[[2L]]) < tol && abs(q[[2L]] - y[[2L]]) < tol)
  }
  on_facet <- function(p, q) {
    any(vapply(
      seq_len(nrow(a)),
      function(i) {
        norm <- sqrt(sum(a[i, ]^2))
        abs(sum(a[i, ] * p) - b[[i]]) / norm < tol &&
          abs(sum(a[i, ] * q) - b[[i]]) / norm < tol
      },
      logical(1L)
    ))
  }
  open <- vapply(
    seq_len(n),
    function(j) {
      p <- poly[j, ]
      q <- poly[nxt[[j]], ]
      on_frame(p, q) && !on_facet(p, q)
    },
    logical(1L)
  )
  list(poly = poly, open = open)
}

# Is each theta (rows) in the part with H-representation `a`, `b`?
in_part <- function(part, theta, tol = 1e-9) {
  a <- unrows(part$a)
  if (is.null(a)) {
    return(rep(TRUE, nrow(theta)))
  }
  slack <- theta %*% t(a) - rep(as.numeric(part$b), each = nrow(theta))
  rowSums(slack > tol) == 0L
}

in_any_part <- function(parts, theta, tol = 1e-9) {
  inside <- rep(FALSE, nrow(theta))
  for (p in parts) {
    inside <- inside | in_part(p, theta, tol)
  }
  inside
}
