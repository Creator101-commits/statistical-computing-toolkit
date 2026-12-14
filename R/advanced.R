bca_mean <- function(x, replicates, alpha = 0.05) {
  x <- .numeric_vector(x, "x", min_length = 2L)
  replicates <- .numeric_vector(replicates, "replicates", min_length = 2L)
  alpha <- .alpha(alpha)
  if (length(unique(replicates)) == 1L) {
    stop("BCa intervals are undefined for constant bootstrap replicates.",
         call. = FALSE)
  }

  estimate <- mean(x)
  influence <- x - estimate
  squared_influence <- sum(influence^2)
  acceleration_denominator <- 6 * squared_influence^1.5
  if (!is.finite(estimate) || !is.finite(acceleration_denominator) ||
      acceleration_denominator <= 0) {
    stop("BCa acceleration is undefined for these observations.",
         call. = FALSE)
  }
  acceleration <- sum(influence^3) / acceleration_denominator
  bias_probability <- mean(replicates < estimate)
  if (bias_probability <= 0 || bias_probability >= 1) {
    stop("BCa bias correction is outside the supported bootstrap range.",
         call. = FALSE)
  }
  bias <- stats::qnorm(bias_probability)
  normal_limits <- stats::qnorm(c(alpha / 2, 1 - alpha / 2))
  adjustment_denominator <- 1 - acceleration * (bias + normal_limits)
  if (any(!is.finite(adjustment_denominator)) ||
      any(adjustment_denominator == 0)) {
    stop("BCa adjusted probabilities are undefined.", call. = FALSE)
  }
  adjusted <- stats::pnorm(
    bias + (bias + normal_limits) / adjustment_denominator
  )
  if (any(!is.finite(adjusted))) {
    stop("BCa adjusted probabilities are non-finite.", call. = FALSE)
  }
  if (adjusted[1] >= adjusted[2]) {
    stop("BCa adjusted probabilities are not ordered.", call. = FALSE)
  }

  sorted_replicates <- sort(replicates)
  count <- length(sorted_replicates)
  interpolate <- function(probability) {
    scaled_rank <- (count + 1) * probability
    if (scaled_rank < 1 || scaled_rank > count) {
      stop("BCa quantile lies beyond the supported bootstrap range.",
           call. = FALSE)
    }
    nearest_rank <- round(scaled_rank)
    if (abs(scaled_rank - nearest_rank) <=
        .Machine$double.eps * max(1, abs(scaled_rank)) * 4) {
      return(sorted_replicates[as.integer(nearest_rank)])
    }
    lower_rank <- floor(scaled_rank)
    upper_rank <- lower_rank + 1
    lower_normal <- stats::qnorm(lower_rank / (count + 1))
    upper_normal <- stats::qnorm(upper_rank / (count + 1))
    probability_normal <- stats::qnorm(probability)
    fraction <- (probability_normal - lower_normal) /
      (upper_normal - lower_normal)
    sorted_replicates[lower_rank] +
      fraction * (sorted_replicates[upper_rank] -
                    sorted_replicates[lower_rank])
  }

  bounds <- vapply(adjusted, interpolate, numeric(1))
  if (any(!is.finite(bounds))) {
    stop("BCa interval bounds are non-finite.", call. = FALSE)
  }
  list(lower = bounds[1], upper = bounds[2], bias = bias,
       acceleration = acceleration)
}

posterior_groups <- function(means, n, sigma, mu_draws, tau_draws) {
  means <- .numeric_vector(means, "means")
  if (!is.numeric(n) || !is.null(dim(n)) || length(n) < 1L || anyNA(n) ||
      any(!is.finite(n)) || any(n <= 0) ||
      !(length(n) == 1L || length(n) == length(means)) ||
      any(n != floor(n)) || any(n > .Machine$integer.max)) {
    stop("`n` must be positive integer sample sizes, scalar or matching means.",
         call. = FALSE)
  }
  sigma <- .scalar_number(sigma, "sigma", lower = 0, lower_open = TRUE)
  mu_draws <- .numeric_vector(mu_draws, "mu_draws")
  tau_draws <- .numeric_vector(tau_draws, "tau_draws")
  if (length(mu_draws) != length(tau_draws)) {
    stop("`mu_draws` and `tau_draws` must have equal lengths.",
         call. = FALSE)
  }
  if (any(tau_draws <= 0)) {
    stop("`tau_draws` must contain positive standard deviations.",
         call. = FALSE)
  }

  n <- rep(as.numeric(n), length.out = length(means))
  posterior_mean <- numeric(length(means))
  posterior_variance <- numeric(length(means))
  for (group in seq_along(means)) {
    prior_precision <- 1 / tau_draws^2
    sampling_precision <- n[group] / sigma^2
    conditional_variance <- 1 / (prior_precision + sampling_precision)
    conditional_mean <- conditional_variance *
      (mu_draws * prior_precision + sampling_precision * means[group])
    if (any(!is.finite(conditional_mean)) ||
        any(!is.finite(conditional_variance)) ||
        any(conditional_variance <= 0)) {
      stop("Conditional posterior moments are non-finite or unrepresentable.",
           call. = FALSE)
    }
    mixed_mean <- mean(conditional_mean)
    mixed_variance <- mean(conditional_variance) +
      mean((conditional_mean - mixed_mean)^2)
    if (!is.finite(mixed_mean) || !is.finite(mixed_variance) ||
        mixed_variance <= 0) {
      stop("Mixed posterior moments are non-finite or unrepresentable.",
           call. = FALSE)
    }
    posterior_mean[group] <- mixed_mean
    posterior_variance[group] <- mixed_variance
  }
  data.frame(mean = posterior_mean, variance = posterior_variance)
}
