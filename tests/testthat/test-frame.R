test_that("the geometry follows the parameter space, not the family", {
  skip_if_not_installed("ripr")
  expect_equal(geometry_of(ripr::gamma_family(shape = 2)), "line")
  expect_equal(geometry_of(ripr::binomial_family(n_trials = 5L)), "line")
  expect_equal(geometry_of(ripr::gaussian_location_family(d = 2L)), "plane")
  expect_equal(
    geometry_of(ripr::product_family(
      ripr::gamma_family(shape = 2),
      ripr::poisson_family(exposure = 1)
    )),
    "plane"
  )
  m <- ripr::multinomial_family(n_trials = 4L, k = 3L)
  expect_equal(geometry_of(m), "ternary")
  expect_equal(geometry_of(ripr::in_chart(m, "log_odds")), "plane")
  expect_error(
    geometry_of(ripr::gaussian_location_family(d = 3L)),
    "one- and two-parameter"
  )
})

test_that("the frame contains every vertex and every atom", {
  skip_if_not_installed("ripr")
  inside <- function(v, r) all(v > r[[1L]] & v < r[[2L]])
  p <- plane_fit()
  pts <- rbind(
    ripr::parts(plane_fixture()$null@region)[[1L]]@generators$v,
    unrows(p$alt$atoms),
    do.call(rbind, lapply(p$steps, function(s) unrows(s$atoms))),
    do.call(
      rbind,
      lapply(p$steps, function(s) {
        do.call(
          rbind,
          lapply(s$slides, function(sl) {
            rbind(unrows(sl$from), unrows(sl$to))
          })
        )
      })
    )
  )
  expect_true(inside(pts[, 1L], p$frame$x))
  expect_true(inside(pts[, 2L], p$frame$y))

  l <- line_fit()
  pts <- c(
    -0.5,
    0.5,
    unlist(l$alt$atoms),
    unlist(lapply(l$steps, `[[`, "atoms"))
  )
  expect_true(inside(pts, l$frame$x))
  expect_null(l$frame$y)
})

test_that("axis ranges can be overridden and frames shared", {
  skip_if_not_installed("ripr")
  f <- plane_fixture()
  p <- riprvis_payload(
    f$null,
    alternative = f$Q,
    xlim = c(-5, 5),
    ylim = c(-4, 4)
  )
  expect_equal(p$frame$x, c(-5, 5))
  expect_equal(p$frame$y, c(-4, 4))
  q <- riprvis_payload(f$null, alternative = f$Q, frame = p)
  expect_identical(q$frame, p$frame)
  expect_error(
    riprvis_payload(f$null, xlim = c(1, 0)),
    "two increasing numbers"
  )
  expect_error(
    riprvis_payload(line_fixture()$null, frame = p),
    "different geometry"
  )
})

test_that("the fit and the bound of a bounded problem share a frame", {
  skip_if_not_installed("ripr")
  expect_equal(plane_bound()$frame, plane_fit()$frame)
  expect_equal(line_bound()$frame, line_fit()$frame)
  expect_equal(ternary_bound()$frame, ternary_fit()$frame)
})

test_that("unbounded parts are clipped to the frame and flagged as continuing", {
  skip_if_not_installed("ripr")
  fam <- ripr::gaussian_location_family(d = 2L)
  null <- ripr::null_model(
    fam,
    ripr::halfspace_region(normal = c(1, 1), offset = 0)
  )
  p <- riprvis_payload(null, alternative = fam(c(1, 1)))
  part <- p$parts[[1L]]
  poly <- unrows(part$poly)
  expect_gte(nrow(poly), 3L)
  expect_true(all(poly[, 1L] >= p$frame$x[[1L]] - 1e-9))
  expect_true(all(poly[, 1L] <= p$frame$x[[2L]] + 1e-9))
  expect_true(all(poly %*% c(1, 1) <= 1e-9))
  # One facet is real; the rest of the outline is the frame.
  expect_equal(sum(!part$open), 1L)
  expect_true(any(part$open))
  expect_no_error(draws(plot_problem(p)))

  ray <- ripr::null_model(
    ripr::poisson_family(exposure = 2, chart = "log_rate"),
    ripr::h_region(a = rbind(1), b = 0)
  )
  q <- riprvis_payload(ray)
  expect_equal(as.logical(q$parts[[1L]]$open), c(TRUE, FALSE))
  expect_equal(q$parts[[1L]]$poly[[1L]], q$frame$x[[1L]])
  expect_no_error(draws(plot_problem(q)))
})

test_that("clip_to_frame() handles lower-dimensional and empty parts", {
  frame <- list(x = c(0, 1), y = c(0, 1))
  seg <- clip_to_frame(rbind(c(1, -1), c(-1, 1)), c(0, 0), frame)
  expect_equal(nrow(seg$poly), 2L)
  none <- clip_to_frame(rbind(c(1, 0)), -1, frame)
  expect_equal(nrow(none$poly), 0L)
})
