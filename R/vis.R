# The interactive verbs: one htmlwidget, `riprvis`, whose view follows the
# payload's kind and geometry.

#' Draw a RIPr problem, fit, bound or comparison
#'
#' Interactive views of what \pkg{ripr} computes, as self-contained
#' htmlwidgets. Each verb takes the ripr object, or a saved payload (see
#' [riprvis_payload()]), which draws without ripr installed. [plot_problem()]
#' and friends draw the same views as static plots.
#'
#' The view follows the parameter space, not the family: a one-parameter
#' problem is drawn on the line, a two-parameter one on the plane, and the
#' three-category multinomial in its `probabilities` chart on the ternary
#' simplex. The frame covers every vertex of the null's parts, the
#' alternative's atoms and the fitted atoms; unbounded parts are clipped to it.
#' The fit and the bound of a problem with a bounded null get the same frame;
#' pass one view's payload as the other's `frame` to force it.
#'
#' * `vis_problem()`: the null's parts and the alternative's atoms.
#' * `vis_fit()`: the fit step by step: \eqn{g(\theta) = E_\theta[Q / P]} for
#'   the current mixture \eqn{P} in a diverging palette about 1, the level
#'   \eqn{g = 1}, the mixture's atoms, the oracle's point, the slides of
#'   sliding Frank--Wolfe steps, and the KL and gap traces. The fit must have
#'   been run with `ripr::ripr_control(snapshot = "all")`.
#' * `vis_bound()`: the branch and bound of `ripr::bound_sup_trace()` by
#'   iteration: the partition coloured by upper bound, pruned cells, the best
#'   value found, and the closing window.
#' * `vis_compare()`: KL and gap traces of several runs.
#'
#' @param x For `vis_problem()`, a `ripr::null_model()`, or a ripr state or
#'   fit. For `vis_fit()`, a ripr state or fit. For `vis_bound()`, the result
#'   of `ripr::bound_sup_trace()`. Or, for each, a payload of that kind.
#' @param alternative The alternative \eqn{Q}, whose atoms are marked; taken
#'   from `x` where it carries one.
#' @param steps Which steps to include, as numbered in the fit's trace;
#'   defaults to every snapshot. The field is computed once per step.
#' @param n Grid columns for the field. Defaults to 241 on the line, 41 on
#'   the plane and 61 on the simplex; each point is one `ripr::expectation_at()`.
#' @param limit The colour key's reach as a ratio: `limit = 10` spans 1/10 to
#'   10. Defaults to a round value covering the field over the null, at most
#'   10.
#' @param engine Passed to `ripr::expectation_at()`; `NULL` for the family's
#'   default.
#' @param frame A payload (or its `frame`) whose frame to reuse.
#' @param xlim,ylim Axis ranges, overriding the automatic frame.
#' @param title Short title, prefixed to panel labels.
#' @param part_labels Labels for the null's parts; defaults to "part 1", ...
#' @param runs A ripr state or fit, or a (named) list of them, or a payload.
#' @param labels Labels for the runs; defaults to `names(runs)`.
#' @param width,height,elementId Passed to [htmlwidgets::createWidget()].
#' @return An htmlwidget.
#' @examplesIf requireNamespace("ripr", quietly = TRUE)
#' fam <- ripr::multinomial_family(n_trials = 10L, k = 3L)
#' part <- function(j) {
#'   v <- diag(nrow = 3L)
#'   v[1L, ] <- replace(numeric(3), c(1L, j), 0.5)
#'   ripr::simplex_region(vertices = v)
#' }
#' null <- ripr::null_model(fam, list(part(2L), part(3L)))
#' state <- ripr::ripr_init(
#'   fam(c(0.4, 0.34, 0.26)),
#'   null,
#'   control = ripr::ripr_control(snapshot = "all")
#' ) |>
#'   ripr::sfw_step(times = 2L, record_gap = TRUE)
#' vis_problem(state)
#' vis_fit(state, n = 31L)
#' @name vis
NULL

#' @rdname vis
#' @export
vis_problem <- function(
  x,
  alternative = NULL,
  frame = NULL,
  xlim = NULL,
  ylim = NULL,
  title = "",
  part_labels = NULL,
  width = NULL,
  height = NULL,
  elementId = NULL
) {
  p <- resolve_problem(x, alternative, frame, xlim, ylim, title, part_labels)
  riprvis_widget(p, 380, width, height, elementId)
}

#' @rdname vis
#' @export
vis_fit <- function(
  x,
  steps = NULL,
  n = NULL,
  limit = NULL,
  engine = NULL,
  frame = NULL,
  xlim = NULL,
  ylim = NULL,
  title = "",
  part_labels = NULL,
  width = NULL,
  height = NULL,
  elementId = NULL
) {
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
  riprvis_widget(p, 520, width, height, elementId)
}

#' @rdname vis
#' @export
vis_bound <- function(
  x,
  n = NULL,
  limit = NULL,
  engine = NULL,
  frame = NULL,
  xlim = NULL,
  ylim = NULL,
  title = "",
  part_labels = NULL,
  width = NULL,
  height = NULL,
  elementId = NULL
) {
  p <- resolve_bound(x, n, limit, engine, frame, xlim, ylim, title, part_labels)
  riprvis_widget(p, 520, width, height, elementId)
}

#' @rdname vis
#' @export
vis_compare <- function(
  runs,
  labels = NULL,
  width = NULL,
  height = NULL,
  elementId = NULL
) {
  riprvis_widget(resolve_compare(runs, labels), 420, width, height, elementId)
}

#' The payload behind a riprvis view
#'
#' The plain list a view draws: geometry, frame, parts, atoms and the field,
#' all computed. Save it with [saveRDS()] and pass it to the `vis_*()` or
#' `plot_*()` verb of its kind to draw it again, with or without ripr
#' installed.
#'
#' @param x A `vis_*()` widget or a payload; or a ripr state or fit (a fit
#'   payload), the result of `ripr::bound_sup_trace()` (a bound payload) or a
#'   `ripr::null_model()` (a problem payload).
#' @param ... Arguments of the matching `vis_*()` verb, such as `steps`, `n`,
#'   `limit`, `xlim` or `frame`.
#' @return A `riprvis_payload`.
#' @examplesIf requireNamespace("ripr", quietly = TRUE)
#' fam <- ripr::gamma_family(shape = 2)
#' null <- ripr::null_model(fam, ripr::polytope_region(vertices = rbind(1, 2)))
#' p <- riprvis_payload(null, alternative = fam(3))
#' plot_problem(p)
#' @export
riprvis_payload <- function(x, ...) {
  if (is_payload(x)) {
    return(x)
  }
  if (!is.null(attr(x, "riprvis_payload"))) {
    return(attr(x, "riprvis_payload"))
  }
  if (is.data.frame(x) && !is.null(attr(x, "bound"))) {
    return(bound_payload(x, ...))
  }
  if (has_prop(unfinish(x), "snapshots")) {
    return(fit_payload(x, ...))
  }
  need_ripr()
  if (is_s7(x, ripr::null_model)) {
    return(problem_payload(x, ...))
  }
  stop("`x` is not something riprvis draws", call. = FALSE)
}

#' Shiny bindings for riprvis
#'
#' One output and one render function serve every `vis_*()` verb.
#'
#' @param outputId Output variable to read from.
#' @param width,height Size of the output, as valid CSS units.
#' @param expr An expression returning a `vis_*()` widget.
#' @param env The environment in which to evaluate `expr`.
#' @param quoted Is `expr` a quoted expression?
#' @return A Shiny output or render function.
#' @export
riprvisOutput <- function(outputId, width = "100%", height = "520px") {
  htmlwidgets::shinyWidgetOutput(
    outputId,
    "riprvis",
    width,
    height,
    package = "riprvis"
  )
}

#' @rdname riprvisOutput
#' @export
renderRiprvis <- function(expr, env = parent.frame(), quoted = FALSE) {
  if (!quoted) {
    expr <- substitute(expr)
  }
  htmlwidgets::shinyRenderWidget(expr, riprvisOutput, env, quoted = TRUE)
}

# --- Internals ----------------------------------------------------------------

check_kind <- function(x, kind) {
  stop_unless(
    is_payload(x, kind),
    "`x` is a ",
    x$kind,
    " payload, not a ",
    kind
  )
  x
}

# Each verb takes a ripr object or an already-built payload of its kind.
resolve_problem <- function(
  x,
  alternative,
  frame,
  xlim,
  ylim,
  title,
  part_labels
) {
  if (is_payload(x)) {
    return(check_kind(x, "problem"))
  }
  need_ripr()
  x <- unfinish(x)
  if (has_prop(x, "null") && !is_s7(x, ripr::null_model)) {
    alternative <- alternative %||% x@alternative
    x <- x@null
  }
  problem_payload(
    x,
    alternative,
    frame = frame,
    xlim = xlim,
    ylim = ylim,
    title = title,
    part_labels = part_labels
  )
}

resolve_fit <- function(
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
) {
  if (is_payload(x)) {
    return(check_kind(x, "fit"))
  }
  fit_payload(
    x,
    steps = steps,
    n = n,
    limit = limit,
    engine = engine,
    frame = frame,
    xlim = xlim,
    ylim = ylim,
    title = title,
    part_labels = part_labels
  )
}

resolve_bound <- function(
  x,
  n,
  limit,
  engine,
  frame,
  xlim,
  ylim,
  title,
  part_labels
) {
  if (is_payload(x)) {
    return(check_kind(x, "bound"))
  }
  bound_payload(
    x,
    n = n,
    limit = limit,
    engine = engine,
    frame = frame,
    xlim = xlim,
    ylim = ylim,
    title = title,
    part_labels = part_labels
  )
}

resolve_compare <- function(runs, labels) {
  if (is_payload(runs)) {
    return(check_kind(runs, "compare"))
  }
  compare_payload(runs, labels)
}

# The payload crosses as one pre-serialised string the JS side parses:
# htmlwidgets' own serialiser unboxes differently and has no `na = "null"`.
riprvis_widget <- function(payload, default_height, width, height, elementId) {
  w <- htmlwidgets::createWidget(
    "riprvis",
    x = list(data = payload_json(payload)),
    width = width,
    height = height,
    package = "riprvis",
    elementId = elementId,
    sizingPolicy = htmlwidgets::sizingPolicy(
      defaultWidth = "100%",
      defaultHeight = default_height,
      viewer.fill = FALSE,
      browser.fill = FALSE,
      knitr.figure = FALSE,
      knitr.defaultWidth = "100%",
      knitr.defaultHeight = default_height,
      padding = 0
    )
  )
  attr(w, "riprvis_payload") <- payload
  w
}
