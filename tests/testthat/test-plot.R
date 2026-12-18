test_that("every static verb draws a line, a plane and a ternary problem", {
  skip_if_not_installed("ripr")
  fits <- list(line_fit(), plane_fit(), ternary_fit())
  fixtures <- list(line_fixture(), plane_fixture(), ternary_fixture())
  for (i in seq_along(fits)) {
    expect_no_error(draws(plot_problem(fixtures[[i]]$state)))
    expect_no_error(draws(plot_fit(fits[[i]])))
    expect_no_error(draws(plot_fit(fits[[i]], steps = c(0, 2), ncol = 1L)))
    expect_no_error(draws(plot_fit(
      fits[[i]],
      steps = 1,
      key = FALSE,
      trace = FALSE
    )))
  }
  for (p in list(line_bound(), plane_bound(), ternary_bound())) {
    expect_no_error(draws(plot_bound(p)))
    expect_no_error(draws(plot_bound(p, at = c(0, p$t_max), fill = "field")))
    expect_no_error(draws(plot_bound(p, at = 1, key = FALSE, window = FALSE)))
  }
  expect_no_error(draws(plot_compare(list(
    a = fixtures[[1L]]$state,
    b = fixtures[[2L]]$state
  ))))
})

test_that("pre-specified steps and iterations are checked", {
  skip_if_not_installed("ripr")
  expect_error(draws(plot_fit(line_fit(), steps = 9)), "no step 9")
  expect_error(draws(plot_bound(line_bound(), at = 1e6)), "between 0 and")
})

test_that("plots work on svg and png devices and return the payload", {
  skip_if_not_installed("ripr")
  dir <- withr::local_tempdir()
  p <- plane_fit()
  grDevices::svg(file.path(dir, "a.svg"), width = 8, height = 4)
  out <- plot_fit(p)
  grDevices::dev.off()
  expect_identical(out, p)
  grDevices::png(file.path(dir, "a.png"), width = 800, height = 400)
  plot_bound(plane_bound())
  grDevices::dev.off()
  expect_gt(file.size(file.path(dir, "a.svg")), 1000)
  expect_gt(file.size(file.path(dir, "a.png")), 1000)
})

test_that("a saved payload draws without ripr", {
  skip_if_not_installed("ripr")
  path <- withr::local_tempfile(fileext = ".rds")
  saveRDS(list(plane_fit(), plane_bound(), ternary_fit(), line_bound()), path)
  saved <- readRDS(path)
  local_mocked_bindings(need_ripr = function() stop("ripr was asked for"))
  expect_no_error(draws(plot_fit(saved[[1L]])))
  expect_no_error(draws(plot_bound(saved[[2L]])))
  expect_no_error(draws(plot_fit(saved[[3L]])))
  expect_no_error(draws(plot_bound(saved[[4L]])))
  expect_s3_class(vis_fit(saved[[1L]]), "htmlwidget")
  expect_s3_class(vis_bound(saved[[2L]]), "htmlwidget")
})

test_that("the drawing code never calls ripr", {
  for (f in c("draw.R", "plot.R", "palette.R")) {
    path <- test_path("..", "..", "R", f)
    skip_if_not(file.exists(path))
    code <- grep("^\\s*#", readLines(path), value = TRUE, invert = TRUE)
    expect_false(any(grepl("ripr::", code, fixed = TRUE)))
  }
})

test_that("the palette is neutral at 1 and diverges either side", {
  mid <- grDevices::col2rgb(field_colours(0, 1))
  expect_true(all(mid > 230))
  hot <- grDevices::col2rgb(field_colours(1, 1))
  cold <- grDevices::col2rgb(field_colours(-1, 1))
  expect_gt(hot[["red", 1L]], hot[["blue", 1L]])
  expect_gt(cold[["blue", 1L]], cold[["red", 1L]])
  expect_equal(field_colours(5, 1), field_colours(1, 1))
  # Infinite values are hatched: line colour on the lines, background off.
  expect_equal(field_colours(Z_INF, 1), HATCH_BG)
  expect_equal(field_colours(Z_INF, 1, hatch = TRUE), HATCH_COL)
  expect_equal(
    field_colours(c(0, Z_INF), 1, hatch = TRUE)[[1L]],
    field_colours(0, 1)
  )
  expect_true(on_hatch(0L, 0L))
  expect_false(on_hatch(5L, 0L))
  expect_true(is.na(field_colours(NA, 1)))
  expect_equal(nice_limit(log10(c(0.5, 1.4))), log10(2))
  expect_equal(nice_limit(c(-5, 7)), 1)
  expect_equal(key_ticks(1), c(3, 10))
})
