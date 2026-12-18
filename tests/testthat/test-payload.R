test_that("a fit payload carries one field per step, shaped like its grid", {
  skip_if_not_installed("ripr")
  for (p in list(line_fit(), plane_fit(), ternary_fit())) {
    expect_s3_class(p, "riprvis_payload")
    expect_equal(p$kind, "fit")
    size <- length(p$grid$x) * max(1L, length(p$grid$y))
    expect_length(p$steps, 3L)
    for (s in p$steps) {
      expect_length(s$z, size)
      expect_equal(length(s$atoms), length(s$weights))
      expect_equal(sum(s$weights), 1, tolerance = 1e-8)
    }
    expect_gt(p$limit, 0)
    expect_equal(p$trace$step, 0:2, ignore_attr = TRUE)
  }
  expect_null(line_fit()$grid$y)
  expect_length(line_fit()$zrange, 2L)
})

test_that("the field is 1 at the atoms of a converged fit", {
  skip_if_not_installed("ripr")
  f <- line_fixture()
  P <- f$fam(f$state@mixing)
  z <- log10_expectation(
    f$fam,
    likelihood_ratio_of(f$Q, P),
    f$state@mixing@atoms
  )
  expect_equal(z, c(0, 0), tolerance = 1e-5)
  # And the payload's field agrees with ripr on its grid.
  p <- line_fit()
  last <- p$steps[[3L]]
  direct <- ripr::expectation_at(
    f$fam,
    likelihood_ratio_of(f$Q, P),
    matrix(p$grid$x[c(5L, 20L)], ncol = 1L)
  )
  expect_equal(
    10^last$z[c(5L, 20L)],
    direct,
    tolerance = 1e-5,
    ignore_attr = TRUE
  )
})

test_that("sfw steps carry their slides, row for row", {
  skip_if_not_installed("ripr")
  p <- plane_fit()
  expect_length(p$steps[[1L]]$slides, 0L)
  slides <- p$steps[[2L]]$slides
  expect_gt(length(slides), 0L)
  for (sl in slides) {
    expect_equal(length(sl$from), length(sl$to))
    expect_equal(length(sl$from), length(sl$weights_from))
    expect_equal(length(sl$to), length(sl$weights_to))
  }
  added <- unlist(lapply(p$steps, function(s) lapply(s$slides, `[[`, "new")))
  expect_true(length(added) > 0L)
})

test_that("`steps` picks snapshots by their step number", {
  skip_if_not_installed("ripr")
  p <- riprvis_payload(line_fixture()$state, steps = c(0, 2), n = 11L)
  expect_equal(vapply(p$steps, `[[`, 1L, "step"), c(0L, 2L))
  expect_error(
    riprvis_payload(line_fixture()$state, steps = 7),
    "no snapshot at step 7"
  )
})

test_that("non-finite expectations survive as sentinels and missing values", {
  skip_if_not_installed("ripr")
  fam <- ripr::gamma_family(shape = 3)
  x <- likelihood_ratio_of(fam(0.4), fam(3.5))
  # E_theta[Q / P] diverges once theta <= 3.1; below zero is off the family.
  z <- log10_expectation(fam, x, rbind(2, 3.3, -1))
  expect_equal(z[[1L]], Z_INF)
  expect_true(is.finite(z[[2L]]) && z[[2L]] < Z_INF)
  expect_true(is.na(z[[3L]]))

  null <- ripr::null_model(fam, ripr::polytope_region(vertices = rbind(2.5, 4)))
  state <- ripr::ripr_init(
    fam(0.4),
    null,
    engine = ripr::gl_engine(20L),
    control = snap()
  )
  p <- riprvis_payload(state, n = 21L, xlim = c(-0.5, 4.5))
  z <- p$steps[[1L]]$z
  expect_true(any(is.na(z)))
  expect_true(any(z >= Z_INF, na.rm = TRUE))
  expect_no_error(draws(plot_fit(p)))
  expect_match(payload_json(p), "null", fixed = TRUE)
  expect_false(grepl("Inf|NaN|\"NA\"", payload_json(p)))
})

test_that("a bound payload tracks the tree, the window and the best point", {
  skip_if_not_installed("ripr")
  for (p in list(line_bound(), plane_bound(), ternary_bound())) {
    expect_equal(p$kind, "bound")
    expect_length(p$upper, p$t_max + 1L)
    expect_length(p$lower, p$t_max + 1L)
    expect_true(all(diff(p$upper) <= 1e-12))
    expect_true(all(p$upper >= p$lower - 1e-9))
    expect_equal(p$upper[[p$t_max + 1L]], p$summary$sup_ub, tolerance = 1e-8)
    expect_length(p$best$theta, p$t_max + 1L)
    expect_true(all(diff(p$best$value) >= -1e-12))
    # Each node's best vertex value sits under its own bound and under the
    # best value found by the end.
    expect_length(p$nodes$lower, length(p$nodes$upper))
    expect_true(all(p$nodes$lower <= p$nodes$upper * (1 + 1e-9)))
    expect_true(all(p$nodes$lower <= max(p$best$value) * (1 + 1e-9)))
    expect_length(p$z, length(p$grid$x) * max(1L, length(p$grid$y)))
    # The roots stand at iteration 0; nothing is split away at the end.
    start <- nodes_at(p$nodes, 0L)
    expect_true(all(p$nodes$born[start$live] == 0L))
    end <- nodes_at(p$nodes, p$t_max)
    expect_false(any(p$nodes$fate[c(end$live, end$pruned)] == "split"))
  }
})

test_that("payloads print and are told apart by kind", {
  skip_if_not_installed("ripr")
  expect_output(print(line_fit()), "fit on the line \\(poisson\\)")
  expect_output(print(plane_bound()), "bound on the plane")
  expect_error(plot_bound(line_fit()), "fit payload, not a bound")
  expect_error(vis_fit(plane_bound()), "bound payload, not a fit")
  expect_error(riprvis_payload(1), "not something riprvis draws")
})

test_that("a comparison takes states, fits and traces", {
  skip_if_not_installed("ripr")
  s <- line_fixture()$state
  p <- compare_payload(list(a = s, b = s@trace))
  expect_equal(vapply(p$runs, `[[`, "", "label"), c("a", "b"))
  expect_equal(p$runs[[1L]]$step, 0:2, ignore_attr = TRUE)
  expect_error(compare_payload(list(1)), "ripr state")
})


test_that("a line payload records where its coordinate ends", {
  skip_if_not_installed("ripr")
  expect_equal(space_ends(ripr::gamma_family(shape = 2)), c(0, NA))
  expect_equal(space_ends(ripr::binomial_family(4L)), c(0, 1))
  expect_equal(
    space_ends(ripr::poisson_family(1, chart = "log_rate")),
    c(NA_real_, NA_real_)
  )
  expect_length(line_fit()$space, 2L)
  expect_null(plane_fit()$space)
})


test_that("an unbounded piece is outlined past the frame, in hull order", {
  frame <- list(x = c(0, 2), y = c(0, 1))
  V <- rbind(c(1, 1))
  rays <- rbind(c(0, 1), c(1, 1) / sqrt(2))
  out <- shown_vertices(V, rays, frame)
  expect_equal(nrow(out), 4L)
  expect_true(any(out[, 2L] > 50))
  # A bounded node keeps its vertices.
  expect_identical(shown_vertices(V, NULL, frame), V)
  # On the line the far end is one more point.
  line <- shown_vertices(rbind(0.8), rbind(1), list(x = c(0, 2), y = NULL))
  expect_equal(range(line), c(0.8, 80.8))
})

test_that("a bound over an unbounded null carries its tail pieces", {
  skip_if_not_installed("ripr")
  fam <- ripr::gamma_family(shape = 3)
  null <- ripr::null_model(fam, ripr::h_region(a = matrix(-1), b = -0.8))
  x <- ripr::likelihood(fam(0.4)) / ripr::likelihood(fam(0.8))
  nodes <- tryCatch(
    ripr::bound_sup_trace(x, null, tol = 1e-6),
    error = function(e) testthat::skip(conditionMessage(e))
  )
  skip_if(is.null(nodes$rays), "this ripr has no tail bound")
  p <- riprvis_payload(nodes)
  expect_true(any(p$nodes$tail))
  expect_length(p$nodes$tail, length(p$nodes$upper))
  far <- vapply(p$nodes$vertices, function(v) max(unlist(v)), numeric(1L))
  expect_true(all(far[p$nodes$tail] > 10 * max(p$frame$x)))
  expect_no_error(draws(plot_bound(p)))
})
