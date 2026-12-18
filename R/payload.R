# Payloads: the plain lists every view draws from, built from ripr objects.
#
# A payload has a `kind` ("problem", "fit", "bound" or "compare") and, bar the
# comparison, a `geometry` ("line", "plane" or "ternary"), a `frame` and the
# null's `parts`. Fields are log10 E_theta[Q / P] on the frame's grid, with
# `Z_INF` for an infinite expectation and `NA` where it could not be computed.

new_payload <- function(kind, ...) {
  structure(list(kind = kind, ...), class = "riprvis_payload")
}

is_payload <- function(x, kinds = NULL) {
  inherits(x, "riprvis_payload") && (is.null(kinds) || x$kind %in% kinds)
}

#' @export
print.riprvis_payload <- function(x, ...) {
  cat("<riprvis_payload> ", x$kind, sep = "")
  if (!is.null(x$geometry)) {
    cat(" on the ", x$geometry, sep = "")
  }
  if (!is.null(x$family)) {
    cat(" (", x$family, ")", sep = "")
  }
  cat("\n")
  if (x$kind == "fit") {
    steps <- vapply(x$steps, function(s) s$step, integer(1L))
    cat("  steps: ", paste(steps, collapse = ", "), "\n", sep = "")
  }
  if (x$kind == "bound") {
    cat(
      "  iterations: 0 to ",
      x$t_max,
      "; sup <= ",
      format(x$summary$sup_ub, digits = 7L),
      "\n",
      sep = ""
    )
  }
  invisible(x)
}

# --- The problem --------------------------------------------------------------

# Atoms and weights of a mixture with a finite mixing measure; empty otherwise.
marks_of <- function(dist) {
  none <- list(atoms = list(), weights = I(numeric(0)))
  if (!has_prop(dist, "mixing") || !has_prop(dist@mixing, "atoms")) {
    return(none)
  }
  list(
    atoms = rows(dist@mixing@atoms),
    weights = I(as.numeric(dist@mixing@weights))
  )
}

# What every view shares: geometry, frame, parts and the alternative's atoms.
# `extra` holds further points (theta) the frame must cover.
base_payload <- function(
  null,
  alternative,
  extra = NULL,
  frame = NULL,
  xlim = NULL,
  ylim = NULL,
  title = "",
  part_labels = NULL
) {
  need_ripr()
  stop_unless(is_s7(null, ripr::null_model), "`null` must be a ripr null_model")
  family <- null@family
  parts <- ripr::parts(null@region)
  part_labels <- part_labels %||% paste("part", seq_along(parts))
  stop_unless(
    length(part_labels) == length(parts),
    "`part_labels` must have one entry per part of the null"
  )
  alt <- marks_of(alternative)
  if (is.null(frame)) {
    frame <- make_frame(
      family,
      parts,
      rbind(unrows(alt$atoms), extra),
      xlim = xlim,
      ylim = ylim
    )
  } else {
    frame <- as_frame(frame)
    stop_unless(
      identical(frame$geometry, geometry_of(family)),
      "`frame` is for a different geometry"
    )
  }
  list(
    geometry = frame$geometry,
    title = as.character(title),
    family = family_label(family),
    frame = frame,
    # On the line, where the chart's coordinate ends: `NA` where it does not.
    space = if (frame$geometry == "line") I(space_ends(family)),
    parts = Map(
      function(p, l) part_payload(p, frame, l),
      parts,
      as.character(part_labels)
    ),
    alt = alt
  )
}

# The two ends of a one-coordinate chart's space, `NA` for an unbounded one.
space_ends <- function(family) {
  g <- tryCatch(
    family@charts[[family@chart]]$space@generators,
    error = function(e) NULL
  )
  if (is.null(g) || nrow(g$l) > 0L || nrow(g$v) == 0L) {
    return(c(NA_real_, NA_real_))
  }
  c(
    if (any(g$r < 0)) NA_real_ else min(g$v),
    if (any(g$r > 0)) NA_real_ else max(g$v)
  )
}

# A frame from a payload, or a frame as is.
as_frame <- function(x) {
  if (is_payload(x)) {
    x <- x$frame
  }
  stop_unless(
    is.list(x) && !is.null(x$geometry) && !is.null(x$x),
    "`frame` must be a riprvis payload or its `frame`"
  )
  x
}

problem_payload <- function(null, alternative = NULL, ...) {
  do.call(new_payload, c(list("problem"), base_payload(null, alternative, ...)))
}

# --- The field ----------------------------------------------------------------

# The grid a field is computed on: `theta` (one row per point to evaluate),
# `at` (their positions in the full grid) and the axes in drawing coordinates.
# `n` is the number of columns.
field_grid <- function(frame, family, n) {
  x <- seq(frame$x[[1L]], frame$x[[2L]], length.out = n)
  if (frame$geometry == "line") {
    theta <- matrix(x, ncol = 1L)
    y <- NULL
  } else {
    ny <- max(2L, as.integer(round(n * diff(frame$y) / diff(frame$x))))
    y <- seq(frame$y[[1L]], frame$y[[2L]], length.out = ny)
    theta <- cbind(rep(x, times = ny), rep(y, each = n))
  }
  if (frame$geometry == "ternary") {
    # Points just outside the simplex take the value at the nearest point of
    # it, so the drawn field runs cleanly to the edge.
    b <- ternary_bary(theta)
    near <- apply(b, 1L, min) > -2.5 / n
    at <- which(near)
    theta <- t(apply(b[at, , drop = FALSE], 1L, project_simplex))
  } else {
    space <- family@parameter_space@facets
    slack <- theta %*% t(space$a) - rep(space$b, each = nrow(theta))
    at <- which(rowSums(slack > 0) == 0L)
    theta <- theta[at, , drop = FALSE]
  }
  list(x = x, y = y, theta = theta, at = at, size = n * max(1L, length(y)))
}

# Euclidean projection onto the probability simplex, kept off its faces.
project_simplex <- function(b, eps = 1e-9) {
  u <- sort(b, decreasing = TRUE)
  css <- cumsum(u)
  k <- max(which(u * seq_along(u) > css - 1))
  out <- pmax(b - (css[[k]] - 1) / k, eps)
  out / sum(out)
}

# log10 E_theta[x] at each row of `theta`: `Z_INF` where infinite, `NA` where
# it is undefined or its computation fails.
log10_expectation <- function(family, x, theta, engine = NULL, digits = 6L) {
  if (nrow(theta) == 0L) {
    return(numeric(0))
  }
  one <- function(th) {
    tryCatch(
      suppressWarnings(ripr::expectation_at(family, x, th, engine = engine)),
      error = function(e) rep(NA_real_, nrow(th))
    )
  }
  g <- one(theta)
  if (anyNA(g) && nrow(theta) > 1L) {
    bad <- which(is.na(g))
    g[bad] <- vapply(
      bad,
      function(i) one(theta[i, , drop = FALSE]),
      numeric(1L)
    )
  }
  z <- suppressWarnings(log10(g))
  z[is.nan(z)] <- NA_real_
  z[!is.na(z) & z == Inf] <- Z_INF
  z[!is.na(z) & z == -Inf] <- -Z_INF
  ifelse(abs(z) < Z_INF, signif(z, digits), z)
}

field_on <- function(grid, family, x, engine) {
  z <- rep(NA_real_, grid$size)
  z[grid$at] <- log10_expectation(family, x, grid$theta, engine)
  z
}

# The g = 1 level of a planar field as polylines; none on the line.
level_one <- function(grid, z, ternary = FALSE) {
  if (is.null(grid$y)) {
    return(list())
  }
  zm <- matrix(pmin(pmax(z, -30), 30), nrow = length(grid$x))
  if (
    sum(!is.na(zm)) < 4L ||
      all(zm >= 0, na.rm = TRUE) ||
      all(zm <= 0, na.rm = TRUE)
  ) {
    return(list())
  }
  lines <- grDevices::contourLines(grid$x, grid$y, zm, levels = 0)
  if (ternary) {
    lines <- unlist(lapply(lines, clip_to_simplex), recursive = FALSE)
  }
  lapply(lines, function(cl) {
    list(x = I(signif(cl$x, 6L)), y = I(signif(cl$y, 6L)))
  })
}

# Cut a polyline in ternary drawing coordinates at the simplex's edge.
clip_to_simplex <- function(cl) {
  xy <- cbind(cl$x, cl$y)
  m <- apply(ternary_bary(xy), 1L, min)
  out <- list()
  run <- NULL
  flush <- function() {
    if (!is.null(run) && nrow(run) > 1L) {
      out[[length(out) + 1L]] <<- list(x = run[, 1L], y = run[, 2L])
    }
    run <<- NULL
  }
  for (i in seq_len(nrow(xy))) {
    if (i > 1L && (m[[i]] >= 0) != (m[[i - 1L]] >= 0)) {
      t <- m[[i - 1L]] / (m[[i - 1L]] - m[[i]])
      run <- rbind(run, xy[i - 1L, ] + t * (xy[i, ] - xy[i - 1L, ]))
      if (m[[i]] < 0) flush()
    }
    if (m[[i]] >= 0) run <- rbind(run, xy[i, ])
  }
  flush()
  out
}

likelihood_ratio_of <- function(Q, P) ripr::likelihood(Q) / ripr::likelihood(P)

# --- The fit ------------------------------------------------------------------

fit_payload <- function(
  state,
  steps = NULL,
  n = NULL,
  limit = NULL,
  engine = NULL,
  frame = NULL,
  xlim = NULL,
  ylim = NULL,
  title = "",
  part_labels = NULL
) {
  need_ripr()
  state <- unfinish(state)
  stop_unless(
    has_prop(state, "snapshots") && has_prop(state, "trace"),
    "`x` must be a ripr state (from ripr_init() and the step verbs) or fit"
  )
  snapshots <- state@snapshots
  stop_unless(
    length(snapshots) > 0L,
    "the state carries no snapshots; fit with ",
    "ripr_control(snapshot = \"all\")"
  )
  snap_step <- vapply(snapshots, function(s) as.integer(s$step), integer(1L))
  if (!is.null(steps)) {
    keep <- match(as.integer(steps), snap_step)
    stop_unless(
      !anyNA(keep),
      "no snapshot at step ",
      paste(steps[is.na(keep)], collapse = ", "),
      "; snapshots were taken at steps ",
      paste(snap_step, collapse = ", ")
    )
    snapshots <- snapshots[keep]
    snap_step <- snap_step[keep]
  }
  family <- state@null@family
  Q <- state@alternative

  moved <- lapply(snapshots, function(s) {
    rbind(
      s$mixing@atoms,
      do.call(rbind, lapply(s$slides, function(sl) rbind(sl$from, sl$to)))
    )
  })
  base <- base_payload(
    state@null,
    Q,
    extra = do.call(rbind, moved),
    frame = frame,
    xlim = xlim,
    ylim = ylim,
    title = title,
    part_labels = part_labels
  )
  n <- as.integer(n %||% default_n(base$geometry))
  grid <- field_grid(base$frame, family, n)
  trace <- state@trace
  row <- match(snap_step, as.integer(trace$step))
  stop_unless(!anyNA(row), "a snapshot has no matching trace row")

  out_steps <- lapply(seq_along(snapshots), function(i) {
    s <- snapshots[[i]]
    r <- row[[i]]
    z <- field_on(
      grid,
      family,
      likelihood_ratio_of(Q, family(s$mixing)),
      engine
    )
    oracle <- trace$gap_after_theta[[r]]
    list(
      step = snap_step[[i]],
      phase = as.character(s$phase),
      atoms = rows(s$mixing@atoms),
      weights = I(as.numeric(s$mixing@weights)),
      part = I(as.integer(s$part)),
      z = I(z),
      contour = level_one(grid, z, base$geometry == "ternary"),
      oracle = if (is.null(oracle) || anyNA(oracle)) {
        NULL
      } else {
        I(as.numeric(oracle))
      },
      kl = trace$kl[[r]],
      gap = trace$gap_after[[r]],
      slides = lapply(s$slides, function(sl) {
        list(
          from = rows(sl$from),
          to = rows(sl$to),
          weights_from = I(as.numeric(sl$weights_from)),
          weights_to = I(as.numeric(sl$weights_to)),
          new = I(as.integer(sl$new))
        )
      })
    )
  })

  inside <- grid_inside(base, grid)
  limit <- limit_decades(limit) %||%
    nice_limit(unlist(lapply(out_steps, function(s) s$z[inside])))
  do.call(
    new_payload,
    c(
      list("fit"),
      base,
      list(
        grid = list(x = I(grid$x), y = if (!is.null(grid$y)) I(grid$y)),
        limit = limit,
        zrange = if (base$geometry == "line") {
          I(line_zrange(unlist(lapply(out_steps, function(s) s$z[inside]))))
        },
        steps = out_steps,
        trace = list(
          step = I(as.integer(trace$step)),
          phase = I(as.character(trace$phase)),
          kl = I(as.numeric(trace$kl)),
          gap = I(as.numeric(trace$gap_after))
        )
      )
    )
  )
}

default_n <- function(geometry) {
  switch(geometry, line = 241L, plane = 41L, ternary = 61L)
}

# `limit` is given as a ratio (10 for a key from 1/10 to 10).
limit_decades <- function(limit) {
  if (is.null(limit)) {
    return(NULL)
  }
  stop_unless(
    is.numeric(limit) && length(limit) == 1L && limit > 1,
    "`limit` must be a single ratio above 1"
  )
  log10(limit)
}

# Which grid points lie in the null.
grid_inside <- function(p, grid = p$grid) {
  x <- as.numeric(grid$x)
  if (is.null(grid$y)) {
    theta <- matrix(x, ncol = 1L)
  } else {
    y <- as.numeric(grid$y)
    theta <- cbind(rep(x, times = length(y)), rep(y, each = length(x)))
    if (p$geometry == "ternary") theta <- ternary_bary(theta)
  }
  span <- max(diff(as.numeric(p$frame$x)), 1e-12)
  in_any_part(p$parts, theta, tol = 1e-9 * span)
}

# --- The bound ----------------------------------------------------------------

bound_payload <- function(
  nodes,
  n = NULL,
  limit = NULL,
  engine = NULL,
  frame = NULL,
  xlim = NULL,
  ylim = NULL,
  title = "",
  part_labels = NULL,
  max_vertices = 4000L
) {
  need_ripr()
  bound <- attr(nodes, "bound")
  stop_unless(
    is.data.frame(nodes) && is_s7(bound, ripr::ripr_bound),
    "`x` must be the result of ripr::bound_sup_trace()"
  )
  null <- bound@null
  family <- null@family
  x <- bound@random_variable
  Q <- if (has_prop(x, "numerator")) x@numerator
  P <- if (has_prop(x, "denominator")) x@denominator
  support <- marks_of(P)
  born <- ifelse(is.na(nodes$born), 0L, nodes$born)
  # An unbounded piece: its vertices plus the cone of its rays.
  rays <- nodes$rays %||% vector("list", nrow(nodes))
  tail <- lengths(rays) > 0L
  base <- base_payload(
    null,
    Q,
    # With tails, the first cut along each ray is in view.
    extra = rbind(
      unrows(support$atoms),
      if (any(tail)) do.call(rbind, nodes$vertices[born == 0L])
    ),
    frame = frame,
    xlim = xlim,
    ylim = ylim,
    title = title,
    part_labels = part_labels
  )
  n <- as.integer(n %||% default_n(base$geometry))
  grid <- field_grid(base$frame, family, n)
  z <- field_on(grid, family, x, engine)

  # Each cell is its own run: at global iteration t it stands where it stood
  # at min(t, its last iteration).
  traces <- attr(nodes, "trace")
  incumbents <- attr(nodes, "incumbent_trace")
  cells <- sort(unique(nodes$cell))
  t_max <- max(c(0L, lengths(traces), born, nodes$retired), na.rm = TRUE)
  root_upper <- vapply(
    cells,
    function(ci) nodes$upper[nodes$cell == ci & born == 0L][[1L]],
    numeric(1L)
  )
  at_iteration <- function(series, start) {
    vapply(
      seq(0L, t_max),
      function(t) {
        per_cell <- vapply(
          seq_along(cells),
          function(i) {
            s <- series[[cells[[i]]]]
            if (t == 0L || !length(s)) start[[i]] else s[[min(t, length(s))]]
          },
          numeric(1L)
        )
        max(per_cell)
      },
      numeric(1L)
    )
  }
  first_lower <- vapply(
    cells,
    function(ci) {
      s <- incumbents[[ci]]
      if (length(s)) s[[1L]] else bound@sup_lb
    },
    numeric(1L)
  )
  best <- best_vertices(nodes, born, t_max, family, x, engine, max_vertices)
  inside <- grid_inside(base, grid)
  finite_upper <- log10(nodes$upper[is.finite(nodes$upper) & nodes$upper > 0])
  # The bound's business is near and above 1: the key reaches the largest
  # upper bound, not the field's depths.
  limit <- limit_decades(limit) %||% nice_limit(pmax(finite_upper, 0))

  do.call(
    new_payload,
    c(
      list("bound"),
      base,
      list(
        grid = list(x = I(grid$x), y = if (!is.null(grid$y)) I(grid$y)),
        limit = limit,
        zrange = if (base$geometry == "line") {
          I(line_zrange(z[inside], finite_upper))
        },
        z = I(z),
        contour = level_one(grid, z, base$geometry == "ternary"),
        support = support,
        nodes = list(
          part = I(as.integer(nodes$part)),
          cell = I(as.integer(nodes$cell)),
          id = I(as.integer(nodes$id)),
          parent = I(as.integer(nodes$parent)),
          depth = I(as.integer(nodes$depth)),
          born = I(as.integer(born)),
          retired = I(as.integer(nodes$retired)),
          fate = I(as.character(nodes$fate)),
          upper = I(as.numeric(nodes$upper)),
          tail = I(tail),
          # Where a tail piece's arrows start, and the rays they run along.
          anchor = lapply(seq_along(rays), function(i) {
            if (tail[[i]]) colMeans(nodes$vertices[[i]])
          }),
          rays = lapply(rays, function(r) if (length(r)) rows(r)),
          # The largest value at each node's own vertices, when evaluated.
          lower = if (!is.null(best)) I(best$node_lower),
          vertices = lapply(
            Map(
              shown_vertices,
              nodes$vertices,
              rays,
              MoreArgs = list(frame = base$frame)
            ),
            rows
          )
        ),
        t_max = as.integer(t_max),
        # A bound stays valid once found, though a child's can exceed its
        # parent's: carry the running minimum.
        upper = I(cummin(at_iteration(traces, root_upper))),
        lower = I(at_iteration(incumbents, first_lower)),
        best = if (!is.null(best)) best[c("theta", "value")],
        summary = list(
          sup_ub = bound@sup_ub,
          sup_lb = bound@sup_lb,
          method = I(as.character(bound@method)),
          status = I(as.character(bound@status))
        )
      )
    )
  )
}

# A node's outline: a bounded one's vertices; an unbounded one's run out far
# past the frame along its rays, in hull order on the plane.
shown_vertices <- function(V, rays, frame) {
  if (!length(rays)) {
    return(V)
  }
  far <- 40 * max(diff(as.numeric(frame$x)), diff(as.numeric(frame$y %||% 0)))
  steps <- rbind(0, far * rays, far * colSums(rays))
  pts <- do.call(
    rbind,
    lapply(seq_len(nrow(V)), function(k) sweep(steps, 2L, V[k, ], `+`))
  )
  if (ncol(pts) == 2L) {
    pts <- pts[grDevices::chull(pts), , drop = FALSE]
  }
  unname(pts)
}

# Where the largest vertex value seen by each iteration sits: the bound does
# not record where its incumbent is attained, so the vertices of the nodes
# born so far stand in. `NULL` when there are too many vertices to evaluate.
best_vertices <- function(nodes, born, t_max, family, x, engine, max_vertices) {
  d <- ncol(nodes$vertices[[1L]])
  all_v <- do.call(rbind, nodes$vertices)
  first_seen <- rep(born, vapply(nodes$vertices, nrow, integer(1L)))
  key <- apply(signif(all_v, 12L), 1L, paste, collapse = " ")
  first_seen <- tapply(first_seen, key, min)
  uniq <- all_v[match(names(first_seen), key), , drop = FALSE]
  if (nrow(uniq) > max_vertices) {
    return(NULL)
  }
  # Unrounded: these are set against each node's bound.
  value <- log10_expectation(family, x, uniq, engine, digits = 16L)
  value[is.na(value)] <- -Inf
  order_seen <- order(first_seen, -value)
  running <- order_seen[cummax_index(value[order_seen])]
  seen_at <- as.integer(first_seen[order_seen])
  pick <- vapply(
    seq(0L, t_max),
    function(t) running[[max(1L, sum(seen_at <= t))]],
    integer(1L)
  )
  at_vertex <- 10^value[match(key, names(first_seen))]
  node <- rep(seq_along(nodes$vertices), vapply(nodes$vertices, nrow, 1L))
  list(
    theta = rows(matrix(uniq[pick, ], ncol = d)),
    value = I(10^value[pick]),
    node_lower = as.numeric(tapply(at_vertex, node, max))
  )
}

# Index of the running maximum of `v`.
cummax_index <- function(v) {
  out <- integer(length(v))
  top <- 1L
  for (i in seq_along(v)) {
    if (v[[i]] > v[[top]]) {
      top <- i
    }
    out[[i]] <- top
  }
  out
}

# Which nodes stand at iteration `t`, and which of those are pruned.
nodes_at <- function(nodes, t) {
  retired <- nodes$retired
  gone <- nodes$fate == "split" & !is.na(retired) & retired <= t
  present <- nodes$born <= t & !gone
  pruned <- present & nodes$fate == "pruned" & !is.na(retired) & retired <= t
  list(live = which(present & !pruned), pruned = which(pruned))
}

# --- Comparing runs -----------------------------------------------------------

compare_payload <- function(runs, labels = NULL) {
  if (is.data.frame(runs) || inherits(runs, "S7_object")) {
    runs <- list(runs)
  }
  stop_unless(
    is.list(runs) && length(runs) > 0L,
    "`runs` must be a ripr state or fit, or a list of them"
  )
  if (is.null(labels)) {
    labels <- names(runs) %||% rep("", length(runs))
    blank <- !nzchar(labels)
    labels[blank] <- paste("run", which(blank))
  }
  stop_unless(
    length(labels) == length(runs),
    "`labels` must have one entry per run"
  )
  if (length(runs) > length(RUN_COLOURS)) {
    warning(
      "riprvis distinguishes at most five runs by colour; the rest are grey",
      call. = FALSE
    )
  }
  out <- Map(
    function(run, label) {
      trace <- run_trace(run)
      stop_unless(nrow(trace) > 0L, "a run has an empty trace")
      list(
        label = label,
        step = I(as.integer(trace$step)),
        phase = I(as.character(trace$phase)),
        kl = I(as.numeric(trace$kl)),
        gap = I(as.numeric(trace$gap_after)),
        time = I(cumsum(as.numeric(trace$elapsed)))
      )
    },
    runs,
    labels
  )
  new_payload("compare", runs = unname(out))
}

# A run's trace: a state's, a fit's, or a trace data frame as is.
run_trace <- function(run) {
  run <- unfinish(run)
  if (has_prop(run, "trace")) {
    run <- run@trace
  }
  stop_unless(
    is.data.frame(run) &&
      all(c("step", "phase", "kl", "gap_after", "elapsed") %in% names(run)),
    "each run must be a ripr state, a ripr fit or a trace"
  )
  run
}
