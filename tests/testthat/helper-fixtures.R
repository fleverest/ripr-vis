# Small real ripr problems, built once per test run and shared.

fixtures <- new.env()

cached <- function(name, build) {
  if (is.null(fixtures[[name]])) {
    fixtures[[name]] <- build()
  }
  fixtures[[name]]
}

snap <- function() ripr::ripr_control(snapshot = "all")

# The bound's node table, or a skip where ripr cannot record it.
trace_or_skip <- function(Q, state, null, tol) {
  x <- ripr::likelihood(Q) / ripr::likelihood(null@family(state@mixing))
  tryCatch(
    ripr::bound_sup_trace(x, null, tol = tol),
    error = function(e) {
      testthat::skip(paste(
        "ripr::bound_sup_trace() failed:",
        conditionMessage(e)
      ))
    }
  )
}

# A Poisson log-rate interval with an alternative on both sides.
line_fixture <- function() {
  cached("line", function() {
    fam <- ripr::poisson_family(exposure = 5, chart = "log_rate")
    null <- ripr::null_model(
      fam,
      ripr::polytope_region(vertices = rbind(-0.5, 0.5))
    )
    Q <- fam(ripr::finite_dist(atoms = rbind(-1.2, 1.1), weights = c(0.5, 0.5)))
    state <- ripr::ripr_init(
      Q,
      null,
      engine = ripr::truncated_engine(),
      control = snap()
    ) |>
      ripr::sfw_step(times = 2L, record_gap = TRUE)
    list(fam = fam, null = null, Q = Q, state = state)
  })
}

# A Gaussian triangle with a three-atom alternative, which inserts and slides.
plane_fixture <- function() {
  cached("plane", function() {
    fam <- ripr::gaussian_location_family(d = 2L)
    null <- ripr::null_model(
      fam,
      ripr::polytope_region(
        vertices = rbind(c(-1, -1), c(1.5, -0.5), c(0, 1.5))
      )
    )
    Q <- fam(ripr::finite_dist(
      atoms = rbind(c(2.5, 1.5), c(-2, 1), c(0.5, -2.5)),
      weights = c(0.4, 0.3, 0.3)
    ))
    state <- ripr::ripr_init(
      Q,
      null,
      engine = ripr::gh_engine(8L),
      control = snap()
    ) |>
      ripr::sfw_step(times = 2L, record_gap = TRUE)
    list(fam = fam, null = null, Q = Q, state = state)
  })
}

# The three-category plurality null: candidate 1 does not win outright.
ternary_fixture <- function() {
  cached("ternary", function() {
    fam <- ripr::multinomial_family(n_trials = 6L, k = 3L)
    part <- function(j) {
      v <- diag(nrow = 3L)
      v[1L, ] <- replace(numeric(3), c(1L, j), 0.5)
      ripr::simplex_region(vertices = v)
    }
    null <- ripr::null_model(fam, list(part(2L), part(3L)))
    Q <- fam(c(0.45, 0.33, 0.22))
    state <- ripr::ripr_init(Q, null, control = snap()) |>
      ripr::sfw_step(times = 2L, record_gap = TRUE)
    list(fam = fam, null = null, Q = Q, state = state)
  })
}

fit_payload_of <- function(fixture, name, n) {
  cached(paste0(name, "_fit"), function() riprvis_payload(fixture$state, n = n))
}

bound_payload_of <- function(fixture, name, n, tol) {
  cached(paste0(name, "_bound"), function() {
    nodes <- trace_or_skip(fixture$Q, fixture$state, fixture$null, tol)
    riprvis_payload(nodes, n = n)
  })
}

line_fit <- function() fit_payload_of(line_fixture(), "line", 41L)
plane_fit <- function() fit_payload_of(plane_fixture(), "plane", 9L)
ternary_fit <- function() fit_payload_of(ternary_fixture(), "ternary", 15L)
line_bound <- function() bound_payload_of(line_fixture(), "line", 41L, 1e-4)
plane_bound <- function() bound_payload_of(plane_fixture(), "plane", 9L, 1e-2)
ternary_bound <- function() {
  bound_payload_of(ternary_fixture(), "ternary", 15L, 1e-4)
}

# The payload a widget ships, parsed back the way the browser reads it.
shipped <- function(w) jsonlite::fromJSON(w$x$data, simplifyVector = FALSE)

# Draw to a null device.
draws <- function(code) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  force(code)
}
