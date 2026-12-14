sample_summary <- function(x) {
  x <- .numeric_vector(x, "x", min_length = 2L)
  variance <- stats::var(x)
  c(n = length(x), mean = mean(x), variance = variance,
    se = sqrt(variance / length(x)))
}

effect_size <- function(x, y) {
  x <- .numeric_vector(x, "x", min_length = 2L)
  y <- .numeric_vector(y, "y", min_length = 2L)
  pooled_variance <- ((length(x) - 1) * stats::var(x) +
                        (length(y) - 1) * stats::var(y)) /
    (length(x) + length(y) - 2)
  if (!is.finite(pooled_variance) || pooled_variance <= 0) {
    stop("Cohen's d is undefined when the pooled standard deviation is zero.",
         call. = FALSE)
  }
  (mean(x) - mean(y)) / sqrt(pooled_variance)
}

mean_test <- function(x, y = NULL, paired = FALSE, mu = 0, alpha = 0.05) {
  x <- .numeric_vector(x, "x", min_length = 2L)
  mu <- .scalar_number(mu, "mu")
  alpha <- .alpha(alpha)
  if (!is.logical(paired) || length(paired) != 1L || is.na(paired)) {
    stop("`paired` must be TRUE or FALSE.", call. = FALSE)
  }

  if (is.null(y)) {
    if (paired) stop("`paired` requires `y`.", call. = FALSE)
    estimate <- mean(x)
    se <- stats::sd(x) / sqrt(length(x))
    df <- length(x) - 1
  } else {
    y <- .numeric_vector(y, "y", min_length = 2L)
    if (paired) {
      if (length(x) != length(y)) {
        stop("Paired samples must have equal lengths.", call. = FALSE)
      }
      differences <- x - y
      estimate <- mean(differences)
      se <- stats::sd(differences) / sqrt(length(differences))
      df <- length(differences) - 1
    } else {
      estimate <- mean(x) - mean(y)
      a <- stats::var(x) / length(x)
      b <- stats::var(y) / length(y)
      se <- sqrt(a + b)
      denominator <- a^2 / (length(x) - 1) + b^2 / (length(y) - 1)
      if (denominator == 0) {
        stop("Welch degrees of freedom are undefined for zero-variance samples.",
             call. = FALSE)
      }
      df <- (a + b)^2 / denominator
    }
  }
  if (!is.finite(se) || se <= 0) {
    stop("The standard error is zero or undefined for these data.",
         call. = FALSE)
  }
  statistic <- (estimate - mu) / se
  critical <- stats::qt(1 - alpha / 2, df)
  list(estimate = estimate, se = se, df = df, statistic = statistic,
       p.value = 2 * stats::pt(-abs(statistic), df),
       lower = estimate - critical * se, upper = estimate + critical * se)
}

prop_test <- function(x, n, alpha = 0.05) {
  if (!is.numeric(x) || length(x) != 2L || anyNA(x) || any(!is.finite(x)) ||
      any(x != floor(x)) || any(x < 0)) {
    stop("`x` must contain two finite nonnegative integer success counts.",
         call. = FALSE)
  }
  if (!is.numeric(n) || length(n) != 2L || anyNA(n) ||
      any(!is.finite(n)) || any(n != floor(n)) || any(n <= 0) ||
      any(n > .Machine$integer.max) || any(x > n)) {
    stop("`n` must contain two positive integer totals no smaller than `x`.",
         call. = FALSE)
  }
  alpha <- .alpha(alpha)
  proportions <- x / n
  pooled <- sum(x) / sum(n)
  pooled_se <- sqrt(pooled * (1 - pooled) * sum(1 / n))
  if (!is.finite(pooled_se) || pooled_se == 0) {
    stop("The pooled z statistic is degenerate.", call. = FALSE)
  }
  estimate <- proportions[1] - proportions[2]
  se <- sqrt(sum(proportions * (1 - proportions) / n))
  statistic <- estimate / pooled_se
  critical <- stats::qnorm(1 - alpha / 2)
  list(estimate = estimate, se = se, df = NA_real_, statistic = statistic,
       p.value = 2 * stats::pnorm(-abs(statistic)),
       lower = estimate - critical * se, upper = estimate + critical * se)
}

permutation_test <- function(x, y, B = 999) {
  x <- .numeric_vector(x, "x")
  y <- .numeric_vector(y, "y")
  B <- .integer_scalar(B, "B")
  pooled <- c(x, y)
  nx <- length(x)
  observed <- abs(mean(x) - mean(y))
  exceedances <- 0L
  for (iteration in seq_len(B)) {
    order <- sample.int(length(pooled), length(pooled), replace = FALSE)
    difference <- abs(mean(pooled[order[seq_len(nx)]]) -
                        mean(pooled[order[-seq_len(nx)]]))
    if (difference >= observed) exceedances <- exceedances + 1L
  }
  list(estimate = mean(x) - mean(y),
       p.value = (exceedances + 1) / (B + 1), permutations = B)
}

bootstrap_ci <- function(x, B = 999, method = "percentile", alpha = 0.05) {
  x <- .numeric_vector(x, "x", min_length = 2L)
  B <- .integer_scalar(B, "B")
  alpha <- .alpha(alpha)
  if (!is.character(method) || length(method) != 1L || is.na(method) ||
      !method %in% c("percentile", "basic")) {
    stop("`method` must be 'percentile' or 'basic'.", call. = FALSE)
  }
  estimates <- replicate(B, mean(sample(x, length(x), replace = TRUE)))
  quantiles <- as.numeric(stats::quantile(
    estimates, probs = c(alpha / 2, 1 - alpha / 2), names = FALSE,
    type = 7
  ))
  if (method == "basic") {
    observed <- mean(x)
    quantiles <- 2 * observed - rev(quantiles)
  }
  stats::setNames(quantiles, c("lower", "upper"))
}

adjust_p <- function(p, method = "holm") {
  if (!is.numeric(p) || !is.null(dim(p)) || length(p) < 1L ||
      anyNA(p) || any(!is.finite(p)) || any(p < 0 | p > 1)) {
    stop("`p` must be a nonempty finite numeric vector in [0, 1].",
         call. = FALSE)
  }
  methods <- c("bonferroni", "holm", "BH")
  if (!is.character(method) || length(method) != 1L || is.na(method) ||
      !method %in% methods) {
    stop("`method` must be 'bonferroni', 'holm', or 'BH'.",
         call. = FALSE)
  }
  p <- as.numeric(p)
  n <- length(p)
  if (method == "bonferroni") {
    adjusted <- pmin(1, n * p)
  } else {
    ordering <- order(p)
    ranked <- p[ordering]
    if (method == "holm") {
      sorted_adjusted <- cummax((n - seq_len(n) + 1) * ranked)
    } else {
      sorted_adjusted <- rev(cummin(rev(n * ranked / seq_len(n))))
    }
    adjusted <- numeric(n)
    adjusted[ordering] <- pmin(1, sorted_adjusted)
  }
  names(adjusted) <- names(p)
  adjusted
}

two_arm_power <- function(n, delta, sd = 1, alpha = 0.05) {
  n <- .integer_scalar(n, "n", lower = 2L)
  delta <- .scalar_number(delta, "delta")
  sd <- .scalar_number(sd, "sd", lower = 0, lower_open = TRUE)
  alpha <- .alpha(alpha)
  df <- 2 * n - 2
  critical <- stats::qt(1 - alpha / 2, df)
  noncentrality <- delta / (sd * sqrt(2 / n))
  stats::pt(-critical, df, ncp = noncentrality) +
    stats::pt(critical, df, ncp = noncentrality, lower.tail = FALSE)
}

arm_size <- function(delta, sd = 1, power = 0.8, alpha = 0.05) {
  delta <- .scalar_number(delta, "delta")
  sd <- .scalar_number(sd, "sd", lower = 0, lower_open = TRUE)
  power <- .scalar_number(power, "power", lower = 0, upper = 1,
                          lower_open = TRUE, upper_open = TRUE)
  alpha <- .alpha(alpha)
  if (delta == 0 && power > alpha) {
    stop("The requested power is unattainable when `delta` is zero.",
         call. = FALSE)
  }
  high <- 2L
  while (two_arm_power(high, delta, sd, alpha) < power &&
         high < .Machine$integer.max %/% 2L) {
    high <- high * 2L
  }
  if (two_arm_power(high, delta, sd, alpha) < power) {
    stop("The requested power was not reached within the bounded search.",
         call. = FALSE)
  }
  low <- 2L
  while (low < high) {
    middle <- low + (high - low) %/% 2L
    if (two_arm_power(middle, delta, sd, alpha) >= power) {
      high <- middle
    } else {
      low <- middle + 1L
    }
  }
  low
}
