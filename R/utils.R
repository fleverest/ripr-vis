# Shared internal helpers.

# Points as a matrix, one per row; a bare vector is a single point.
as_points <- function(x) {
  if (is.null(dim(x))) matrix(x, nrow = 1L) else as.matrix(x)
}

# A matrix of points as a list of points, the form JSON wants.
rows <- function(m) {
  m <- as_points(m)
  lapply(seq_len(nrow(m)), function(i) as.vector(m[i, ]))
}

# The inverse of `rows()`; `NULL` for no points.
unrows <- function(l) {
  if (length(l) == 0L) {
    return(NULL)
  }
  do.call(rbind, lapply(l, as.numeric))
}

stop_unless <- function(ok, ...) {
  if (!isTRUE(ok)) stop(..., call. = FALSE)
}

need_ripr <- function() {
  stop_unless(
    requireNamespace("ripr", quietly = TRUE),
    "building a payload from ripr objects needs the ripr package; ",
    "a saved payload (see riprvis_payload()) draws without it"
  )
}

is_s7 <- function(x, class) {
  inherits(x, "S7_object") && S7::S7_inherits(x, class)
}

has_prop <- function(x, name) {
  inherits(x, "S7_object") && name %in% S7::prop_names(x)
}

# A ripr fit's state; anything else as is.
unfinish <- function(x) if (has_prop(x, "state")) x@state else x

`%||%` <- function(a, b) if (is.null(a)) b else a

# The one serialisation the JS side reads. `na = "null"` matters: the default
# writes NA as the string "NA".
payload_json <- function(x) {
  as.character(
    jsonlite::toJSON(unclass(x), auto_unbox = TRUE, digits = 8, na = "null")
  )
}
