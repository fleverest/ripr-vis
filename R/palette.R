# Colours shared by the static plots and the widgets (riprvis-core.js holds
# the same constants).

INK <- "#1f1d1a"
CLAY <- "#b8452f"
COOL <- "#2c6e8f"
COOL <- "#2c6e8f"
EDGE <- "#8d867a"
PART_FILL <- "#dedad0"
PART_EDGE <- "#9c9488"
PRUNED_FILL <- "#e6e2d8"
PRUNED_EDGE <- "#c9c3b6"
# An infinite expectation is crosshatched: lines of `HATCH_COL` on `HATCH_BG`.
HATCH_COL <- "#6e665a"
HATCH_BG <- "#f4f1ea"
HATCH_EVERY <- 12L
HATCH_WIDE <- 2L
NA_COL <- "#cfcabf"
RUN_COLOURS <- c("#2a6aa8", "#b8452f", "#2f8f6f", "#8455b0", "#b5820a")
RUN_DASHES <- c(
  dotted = "13",
  dashed = "63",
  solid = "solid",
  "dash-dot" = "8323"
)

# The diverging ramp for log10 E_theta[Q / P], as a fraction of the colour
# limit: blue below 1, neutral at 1, red above.
FIELD_STOPS <- c(-1, -0.6, -0.25, 0, 0.25, 0.6, 1)
FIELD_COLS <- c(
  "#1d4a63",
  "#2c6e8f",
  "#a9c8d8",
  "#f4f1ea",
  "#e3ae9a",
  "#b8452f",
  "#7a2415"
)
# Sentinel for an infinite expectation in a payload's field.
Z_INF <- 999

# RGB (rows) in [0, 1] for log10 values `z` under the colour limit `limit`.
field_rgb <- function(z, limit) {
  u <- pmin(pmax(z / limit, -1), 1)
  cols <- grDevices::col2rgb(FIELD_COLS) / 255
  out <- vapply(
    seq_len(3L),
    function(ch) stats::approx(FIELD_STOPS, cols[ch, ], u)$y,
    numeric(length(u))
  )
  matrix(out, ncol = 3L)
}

# Is raster pixel `(i, j)` on a line of the crosshatch?
on_hatch <- function(i, j) {
  (i + j) %% HATCH_EVERY < HATCH_WIDE | (i - j) %% HATCH_EVERY < HATCH_WIDE
}

# Colours for `z`: infinite values get the hatch's line colour where `hatch`
# and its background elsewhere, missing ones `NA`. `wash` (0 to 1) mixes
# towards white.
field_colours <- function(z, limit, wash = 0, hatch = FALSE) {
  z <- as.numeric(z)
  out <- rep(NA_character_, length(z))
  inf <- !is.na(z) & z >= Z_INF
  ok <- !is.na(z) & !inf
  wash <- rep_len(wash, length(z))
  if (any(ok)) {
    rgb <- field_rgb(z[ok], limit)
    rgb <- rgb + (1 - rgb) * wash[ok]
    out[ok] <- grDevices::rgb(rgb[, 1L], rgb[, 2L], rgb[, 3L])
  }
  if (any(inf)) {
    hatch <- rep_len(hatch, length(z))[inf]
    rgb <- t(grDevices::col2rgb(ifelse(hatch, HATCH_COL, HATCH_BG))) / 255
    rgb <- rgb + (1 - rgb) * wash[inf]
    out[inf] <- grDevices::rgb(rgb[, 1L], rgb[, 2L], rgb[, 3L])
  }
  tolower(out)
}

# Round colour limits, as ratios, each with the intermediate key tick it gets.
LIMITS <- c(1.1, 1.2, 1.5, 2, 3, 5, 10, 30, 100, 1000)
LIMIT_MID <- c(1.05, 1.1, 1.2, 1.4, 1.7, 2, 3, 5, 10, 30)

# The smallest round limit (in decades) covering `z`, at most `cap` (a ratio).
nice_limit <- function(z, cap = 10) {
  z <- abs(z[is.finite(z) & abs(z) < Z_INF])
  top <- if (length(z)) 10^max(z) else cap
  ok <- LIMITS[LIMITS <= cap]
  pick <- ok[ok >= top * (1 - 1e-9)]
  log10(if (length(pick)) pick[[1L]] else max(ok))
}

# Ratio ticks above 1 for a key reaching 10^limit; mirrored below by the key.
key_ticks <- function(limit) {
  top <- 10^limit
  i <- which.min(abs(LIMITS - top))
  if (abs(LIMITS[[i]] - top) < 1e-6 * top) {
    c(LIMIT_MID[[i]], LIMITS[[i]])
  } else {
    signif(c(sqrt(top), top), 2L)
  }
}

format_ratio <- function(r) format(r, digits = 3L, drop0trailing = TRUE)
