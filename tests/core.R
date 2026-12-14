library(statcraft)

close_to <- function(x, y, tolerance = 1e-10) {
  stopifnot(isTRUE(all.equal(unname(x), unname(y), tolerance = tolerance)))
}

expect_error <- function(expr) {
  failed <- FALSE
  tryCatch(force(expr), error = function(error) failed <<- TRUE)
  stopifnot(failed)
}

summary <- sample_summary(c(1, 2, 3))
stopifnot(identical(unname(summary["n"]), 3))
close_to(summary["mean"], 2)
close_to(summary["variance"], 1)
close_to(summary["se"], sqrt(1 / 3))
close_to(effect_size(c(1, 2, 3), c(0, 1, 2)), 1)

one_sample <- mean_test(c(1, 2, 3), mu = 2)
close_to(one_sample$estimate, 2)
close_to(one_sample$statistic, 0)
welch <- mean_test(c(1, 2, 3), c(0, 1, 2))
close_to(welch$estimate, 1)
stopifnot(welch$df > 0, welch$p.value > 0, welch$p.value <= 1)
paired <- mean_test(c(2, 4, 6), c(1, 2, 3), paired = TRUE)
close_to(paired$estimate, 2)
close_to(prop_test(c(5, 3), c(10, 10))$estimate, 0.2)
stopifnot(permutation_test(c(1, 2), c(3, 4), B = 49)$p.value > 0)

set.seed(42)
percentile <- bootstrap_ci(c(1, 2, 3), B = 99)
stopifnot(identical(names(percentile), c("lower", "upper")),
          percentile["lower"] <= percentile["upper"])
basic <- bootstrap_ci(c(1, 2, 3), B = 99, method = "basic")
stopifnot(basic["lower"] <= basic["upper"])
close_to(adjust_p(c(0.01, 0.04, 0.03), "bonferroni"),
         c(0.03, 0.12, 0.09))
holm <- adjust_p(c(0.01, 0.04, 0.03), "holm")
stopifnot(all(holm >= c(0.01, 0.04, 0.03)))
bh <- adjust_p(c(0.01, 0.04, 0.03), "BH")
stopifnot(all(bh >= c(0.01, 0.04, 0.03)))
stopifnot(two_arm_power(20, 0.5) > 0.05,
          arm_size(0.5, power = 0.8) >= 2)

km <- kaplan_meier(c(1, 2, 2, 3), c(1, 1, 0, 1))
stopifnot(identical(km$time, c(1, 2, 3)),
          identical(km$risk, c(4L, 3L, 1L)),
          identical(km$events, c(1L, 1L, 1L)))
close_to(km$survival, c(0.75, 0.5, 0))
stopifnot(is.na(km$variance[3]))
all_censored <- kaplan_meier(c(1, 2), c(0, 0))
stopifnot(nrow(all_censored) == 0L, rmst(c(1, 2), c(0, 0), 1.5) == 1.5)
close_to(rmst(c(1, 2, 2), c(1, 1, 0), 2), 1 + 2 / 3)

posterior <- beta_posterior(3, 5)
close_to(posterior$mean, 4 / 7)
close_to(posterior$variance, 12 / 392)
set.seed(7)
predictive <- beta_predict(3, 5, future = 4, draws = 50)
stopifnot(length(predictive) == 50L, all(predictive >= 0 & predictive <= 4))
shrinkage <- shrink_normal(c(0, 2), n = c(1, 4))
stopifnot(nrow(shrinkage) == 2L, shrinkage$variance[2] < shrinkage$variance[1])

expect_error(sample_summary(c(1, NA)))
expect_error(sample_summary(1))
expect_error(effect_size(c(1, 1), c(2, 2)))
expect_error(mean_test(c(1, 1, 1)))
expect_error(mean_test(c(1, 2, 3), alpha = 1))
expect_error(mean_test(c(1, 2), c(1), paired = TRUE))
expect_error(prop_test(c(2, 3), c(1, 4)))
expect_error(prop_test(c(0, 0), c(10, 10)))
expect_error(bootstrap_ci(c(1, 2), method = "BCa"))
expect_error(bootstrap_ci(c(1, 2), B = 0))
expect_error(adjust_p(c(0.1, 1.1)))
expect_error(two_arm_power(1, 0.5))
expect_error(two_arm_power(2, 0.5, sd = 0))
expect_error(kaplan_meier(c(1, 2), c(1, 2)))
expect_error(kaplan_meier(c(1, 2), c(1, NA)))
expect_error(rmst(c(1, 2), c(1, 0), 3))
expect_error(beta_posterior(3, 2))
expect_error(beta_posterior(-1, 2))
expect_error(beta_predict(0, 0, future = -1))
expect_error(shrink_normal(c(1, 2), n = c(1, 2, 3)))
expect_error(shrink_normal(1, n = 0))

bca <- bca_mean(c(-1, 0, 1), seq(-100, 100, length.out = 101))
close_to(bca$acceleration, 0)
stopifnot(is.finite(bca$lower), is.finite(bca$upper),
          bca$lower <= bca$upper)
expect_error(bca_mean(c(1, 1, 1), c(0, 1, 2)))
expect_error(bca_mean(c(-1, 0, 1), c(1, 1, 1)))
expect_error(bca_mean(c(-1, 0, 1), c(1, 2, 3), alpha = 0.5))

mixed <- posterior_groups(c(0, 2), n = c(1, 4), sigma = 2,
                          mu_draws = c(-1, -1), tau_draws = c(1.5, 1.5))
conditional <- shrink_normal(c(0, 2), n = c(1, 4), sigma = 2,
                             mu = -1, tau = 1.5)
close_to(mixed$mean, conditional$mean)
close_to(mixed$variance, conditional$variance)
expect_error(posterior_groups(c(1, 2), n = 1, sigma = 1,
                              mu_draws = c(0, 1), tau_draws = c(1, 2, 3)))
expect_error(posterior_groups(1, n = 1, sigma = 1,
                              mu_draws = 0, tau_draws = 0))
