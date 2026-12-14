.numeric_vector <- function(x, name, min_length = 1L) {
  if (!is.numeric(x) || !is.null(dim(x)) || length(x) < min_length ||
      anyNA(x) || any(!is.finite(x))) {
    stop(sprintf("`%s` must be a finite numeric vector of length at least %d.",
                 name, min_length), call. = FALSE)
  }
  as.numeric(x)
}

.scalar_number <- function(x, name, lower = -Inf, upper = Inf,
                           lower_open = FALSE, upper_open = FALSE) {
  if (!is.numeric(x) || length(x) != 1L || is.na(x) || !is.finite(x) ||
      (lower_open && x <= lower) || (!lower_open && x < lower) ||
      (upper_open && x >= upper) || (!upper_open && x > upper)) {
    stop(sprintf("`%s` must be a finite scalar in the required range.", name),
         call. = FALSE)
  }
  as.numeric(x)
}

.integer_scalar <- function(x, name, lower = 1L) {
  value <- .scalar_number(x, name, lower = lower)
  if (value != floor(value) || value > .Machine$integer.max) {
    stop(sprintf("`%s` must be an integer no larger than %d.",
                 name, .Machine$integer.max), call. = FALSE)
  }
  as.integer(value)
}

.alpha <- function(alpha) {
  .scalar_number(alpha, "alpha", lower = 0, upper = 1,
                 lower_open = TRUE, upper_open = TRUE)
}
