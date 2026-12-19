test_that("each widget verb ships its payload as parseable JSON", {
  skip_if_not_installed("ripr")
  w <- vis_fit(plane_fit())
  expect_s3_class(w, "htmlwidget")
  expect_identical(riprvis_payload(w), plane_fit())
  got <- shipped(w)
  expect_equal(got$kind, "fit")
  expect_equal(got$geometry, "plane")
  expect_length(got$steps, 3L)
  expect_length(got$steps[[2L]]$z, length(got$grid$x) * length(got$grid$y))
  # Vectors stay arrays even at length one.
  expect_type(got$steps[[1L]]$weights, "list")
  expect_type(got$parts[[1L]]$b, "list")

  b <- shipped(vis_bound(ternary_bound()))
  expect_equal(b$geometry, "ternary")
  expect_length(b$nodes$vertices, length(b$nodes$upper))
  expect_length(b$nodes$vertices[[1L]][[1L]], 3L)

  l <- shipped(vis_bound(line_bound()))
  expect_equal(l$geometry, "line")
  expect_length(l$zrange, 2L)

  expect_equal(shipped(vis_problem(line_fixture()$state))$kind, "problem")
  expect_equal(shipped(vis_compare(line_fixture()$state))$kind, "compare")
})

test_that("the widget's dependencies are local files", {
  yaml <- readLines(system.file(
    "htmlwidgets",
    "riprvis.yaml",
    package = "riprvis"
  ))
  expect_false(any(grepl("http", yaml)))
  lib <- system.file("htmlwidgets", "lib", "riprvis", package = "riprvis")
  for (f in c("riprvis-core.js", "riprvis-views.js", "riprvis.css")) {
    expect_true(file.exists(file.path(lib, f)))
    expect_false(any(grepl(
      "https?://(?!www\\.w3\\.org)",
      readLines(file.path(lib, f)),
      perl = TRUE
    )))
  }
})

test_that("the JS core agrees with R on colours and on which nodes stand", {
  skip_if_not_installed("ripr")
  skip_if(Sys.which("node") == "", "node is not available")
  core <- system.file(
    "htmlwidgets",
    "lib",
    "riprvis",
    "riprvis-core.js",
    package = "riprvis"
  )
  p <- plane_bound()
  t <- min(2L, p$t_max)
  input <- withr::local_tempfile(fileext = ".json")
  writeLines(payload_json(p), input)
  script <- withr::local_tempfile(fileext = ".js")
  writeLines(
    c(
      sprintf(
        "const R = require(%s);",
        jsonlite::toJSON(core, auto_unbox = TRUE)
      ),
      sprintf(
        "const p = JSON.parse(require('fs').readFileSync(%s));",
        jsonlite::toJSON(input, auto_unbox = TRUE)
      ),
      sprintf("const st = R.nodesAt(p.nodes, %d);", t),
      "const hex = c => '#' + c.map(v => v.toString(16).padStart(2, '0')).join('');",
      "console.log(JSON.stringify({live: st.live, pruned: st.pruned,",
      "  cols: [-2, -0.4, 0, 0.13, 0.7, 999].map(z => hex(R.fieldRGB(z, 1, 0))),",
      "  washed: hex(R.fieldRGB(0.5, 1, 0.7)), ticks: R.keyTicks(p.limit),",
      "  hatched: hex(R.fieldRGB(999, 1, 0, true)),",
      "  on: [[0, 0], [5, 0], [13, 1], [7, 9]].map(q => R.onHatch(q[0], q[1])),",
      "  inside: R.inAnyPart(p.parts, [0, 0], 1e-9), outside: R.inAnyPart(p.parts, [3, 3], 1e-9)}));"
    ),
    script
  )
  out <- jsonlite::fromJSON(system2("node", script, stdout = TRUE))
  mine <- nodes_at(p$nodes, t)
  expect_equal(out$live + 1L, mine$live)
  expect_equal(as.integer(out$pruned) + 1L, mine$pruned)
  expect_equal(out$cols, field_colours(c(-2, -0.4, 0, 0.13, 0.7, Z_INF), 1))
  expect_equal(out$hatched, field_colours(Z_INF, 1, hatch = TRUE))
  expect_equal(out$on, on_hatch(c(0L, 5L, 13L, 7L), c(0L, 0L, 1L, 9L)))
  expect_equal(out$washed, field_colours(0.5, 1, wash = 0.7))
  expect_equal(out$ticks, key_ticks(p$limit))
  expect_true(out$inside)
  expect_false(out$outside)
})
