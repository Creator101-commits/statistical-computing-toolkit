beta_posterior <- function(successes, trials, a = 1, b = 1, alpha = 0.05) {
  successes <- .integer_scalar(successes, "successes", lower = 0L)
  trials <- .integer_scalar(trials, "trials", lower = 0L)
  if (successes > trials) {
    stop("`successes` cannot exceed `trials`.", call. = FALSE)
  }
  a <- .scalar_number(a, "a", lower = 0, lower_open = TRUE)
  b <- .scalar_number(b, "b", lower = 0, lower_open = TRUE)
  alpha <- .alpha(alpha)
  posterior_a <- a + successes
  posterior_b <- b + trials - successes
  total <- posterior_a + posterior_b
  list(a = posterior_a, b = posterior_b,
       mean = posterior_a / total,
       variance = posterior_a * posterior_b / (total^2 * (total + 1)),
       lower = stats::qbeta(alpha / 2, posterior_a, posterior_b),
       upper = stats::qbeta(1 - alpha / 2, posterior_a, posterior_b))
}

beta_predict <- function(successes, trials, future, draws = 1000,
                         a = 1, b = 1) {
  posterior <- beta_posterior(successes, trials, a, b)
  future <- .integer_scalar(future, "future", lower = 0L)
  draws <- .integer_scalar(draws, "draws")
  probabilities <- stats::rbeta(draws, posterior$a, posterior$b)
  stats::rbinom(draws, size = future, prob = probabilities)
}

shrink_normal <- function(means, n, sigma = 1, mu = 0, tau = 1) {
  means <- .numeric_vector(means, "means")
  if (!is.numeric(n) || !is.null(dim(n)) || anyNA(n) ||
      any(!is.finite(n)) || any(n <= 0) ||
      !(length(n) == 1L || length(n) == length(means))) {
    stop("`n` must be positive finite scalar or match `means` in length.",
         call. = FALSE)
  }
  if (any(n != floor(n))) stop("`n` must contain integer sample sizes.",
                                call. = FALSE)
  sigma <- .scalar_number(sigma, "sigma", lower = 0, lower_open = TRUE)
  mu <- .scalar_number(mu, "mu")
  tau <- .scalar_number(tau, "tau", lower = 0, lower_open = TRUE)
  n <- rep(as.numeric(n), length.out = length(means))
  variance <- 1 / (1 / tau^2 + n / sigma^2)
  posterior_mean <- variance * (mu / tau^2 + n * means / sigma^2)
  data.frame(mean = posterior_mean, variance = variance)
}
