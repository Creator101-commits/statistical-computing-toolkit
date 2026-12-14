#!/usr/bin/env Rscript
# Run with the installed package. Only the optional argument reads private exports.
library(statcraft)
library(survival)
args <- commandArgs(trailingOnly = TRUE)
out <- Sys.getenv("STUDY_RESULTS", "build/study")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
write_result <- function(x, file) write.csv(x, file.path(out, file), row.names = FALSE)
near <- function(x, y, tol = 1e-9) {
  stopifnot(length(x) == length(y), all(is.finite(x)), all(abs(x - y) <= tol * (1 + abs(y))))
}
RNGkind("L'Ecuyer-CMRG")
set.seed(2718)
seed <- .Random.seed
stream <- function() {
  assign(".Random.seed", seed, envir = .GlobalEnv)
  seed <<- parallel::nextRNGStream(seed)
}

# Two-sided, fixed-horizon comparisons, including negatives, ties and unequal n.
x <- c(-3, 1, 2, 8, 4, 3)
y <- c(0, 4, -1, 1, 1, 0)
for (pair in list(list(x, NULL, FALSE), list(x, y[-1], FALSE), list(x, y, TRUE))) {
  ans <- mean_test(pair[[1]], pair[[2]], paired = pair[[3]], mu = .2)
  ref <- t.test(pair[[1]], pair[[2]], paired = pair[[3]], mu = .2)
  near(c(ans$statistic, ans$df, ans$p.value, ans$lower, ans$upper),
       c(ref$statistic, ref$parameter, ref$p.value, ref$conf.int))
}
p <- c(.003, .01, .01, .06, .48, .04, 1, 0)
for (m in c("bonferroni", "holm", "BH")) near(adjust_p(p, m), p.adjust(p, m))
near(prop_test(c(23, 17), c(73, 90))$p.value,
     prop.test(c(23, 17), c(73, 90), correct = FALSE)$p.value)
near(two_arm_power(42, .5), power.t.test(n = 42, delta = .5, strict = TRUE)$power)
stopifnot(arm_size(.5) == ceiling(power.t.test(power = .8, delta = .5, strict = TRUE)$n))
post <- beta_posterior(7, 12, 2, 3)
near(c(post$mean, post$variance), c(9 / 17, 9 * 8 / (17^2 * 18)))
stream()
predictive <- beta_predict(7, 12, 8, 50000, 2, 3)
exact <- exp(lchoose(8, 0:8) + lbeta(9 + 0:8, 8 + 8 - (0:8)) - lbeta(9, 8))
freq <- tabulate(predictive + 1, 9) / length(predictive)
stopifnot(all(abs(freq - exact) < 5 * sqrt(exact * (1 - exact) / length(predictive))))
write_result(data.frame(successes = 0:8, exact, freq), "predictive.csv")

rate <- function(v, name) {
  n <- length(v)
  p <- mean(v)
  z <- qnorm(.975)
  half <- z * sqrt((p * (1 - p) + z^2 / (4 * n)) / n) / (1 + z^2 / n)
  mid <- (p + z^2 / (2 * n)) / (1 + z^2 / n)
  setNames(list(p, sqrt(p * (1 - p) / n), mid - half, mid + half),
           paste0(name, c("", "_mcse", "_lo", "_hi")))
}
noise <- function(n, family) switch(family, normal = rnorm(n),
                                    skew = rexp(n) - 1, heavy = rt(n, 3) / sqrt(3))
trial <- function(n, ratio, family, delta, sd, missing, method) {
  t0 <- proc.time()[3]
  arm <- function(k, shift) {
    z <- rnorm(k)
    e <- noise(k, family)
    if (missing == "none") return(shift + sd * e)
    # z is observed before treatment. MNAR also depends on the unobserved outcome.
    v <- shift + sd * (.6 * z + .8 * e)
    pr <- switch(missing, MCAR = rep(.8, k), MAR = plogis(1 + z * (1 + shift)),
                 MNAR = plogis(1 - v))
    v[runif(k) < pr]
  }
  a <- arm(n, delta)
  b <- arm(n * ratio, 0)
  if (method == "welch") {
    test <- mean_test(a, b)
    est <- test$estimate
    lo <- test$lower
    hi <- test$upper
    rejected <- test$p.value < .05
  } else {
    # One-sample mean; independent of the two-arm test comparisons.
    ci <- bootstrap_ci(a, B = 199, method = method)
    est <- mean(a)
    lo <- ci[[1]]
    hi <- ci[[2]]
    rejected <- lo > 0 || hi < 0
  }
  c(estimate = unname(est), lower = unname(lo), upper = unname(hi),
    reject = unname(rejected), covered = unname(lo <= delta && hi >= delta),
    seconds = unname(proc.time()[3] - t0))
}
design <- rbind(
  expand.grid(n = c(24, 96), ratio = c(1, 2), family = c("normal", "skew", "heavy"),
              delta = 0, sd = 1, missing = "none", method = "welch", stringsAsFactors = FALSE),
  expand.grid(n = c(24, 96), ratio = 1, family = "normal", delta = c(.2, .4, .6, .8),
              sd = 1, missing = "none", method = "welch", stringsAsFactors = FALSE),
  expand.grid(n = 96, ratio = 1, family = "normal", delta = .4, sd = 1,
              missing = c("MCAR", "MAR", "MNAR"), method = "welch", stringsAsFactors = FALSE),
  expand.grid(n = c(24, 96), ratio = 1, family = c("normal", "skew", "heavy"), delta = 0,
              sd = 1, missing = "none", method = c("basic", "percentile"), stringsAsFactors = FALSE))
B <- 1000L
simulate <- function(row, reps) as.data.frame(t(replicate(reps, do.call(trial, as.list(row)))))
stream()
initial <- .Random.seed
check <- simulate(design[1, ], 5)
.Random.seed <- initial
stopifnot(identical(check[1:5], simulate(design[1, ], 5)[1:5]))
runs <- lapply(seq_len(nrow(design)), function(i) {
  stream()
  cbind(scenario = i, repetition = seq_len(B), simulate(design[i, ], B))
})
con <- gzfile(file.path(out, "repetitions.csv.gz"), "wt")
write.csv(do.call(rbind, runs), con, row.names = FALSE)
close(con)
summary_rows <- lapply(seq_along(runs), function(i) {
  d <- design[i, ]
  s <- runs[[i]]
  theoretical <- if (d$family == "normal" && d$missing == "none" &&
                     d$method == "welch" && d$ratio == 1) two_arm_power(d$n, d$delta) else NA
  data.frame(scenario = i, d, repetitions = B, bias = mean(s$estimate) - d$delta,
             width = mean(s$upper - s$lower), rate(s$reject, "rejection"), rate(s$covered, "coverage"),
             equal_variance_power = theoretical)
})
sim <- do.call(rbind, summary_rows)
write_result(sim, "calibration.csv")
null <- subset(sim, family == "normal" & ratio == 1 & method == "welch" & delta == 0)
stopifnot(nrow(null) == 2, all(abs(null$rejection - .05) < 4 * sqrt(.05 * .95 / B)))

# First five alternatives out of twenty, one shared Normal factor for correlation.
multiple <- lapply(c(0, .5), function(rho) {
  stream()
  z <- matrix(rnorm(20 * B), 20) * sqrt(1 - rho) +
    rep(rnorm(B), each = 20) * sqrt(rho) + c(rep(3, 5), rep(0, 15))
  do.call(rbind, lapply(c("bonferroni", "holm", "BH"), function(m) {
    rejected <- apply(2 * pnorm(-abs(z)), 2, adjust_p, method = m) <= .05
    false <- colSums(rejected[6:20, ])
    fdp <- false / pmax(colSums(rejected), 1)
    power <- colMeans(rejected[1:5, ])
    data.frame(rho, m, rate(false > 0, "fwer"), fdr = mean(fdp), power = mean(power),
               fdr_mcse = sd(fdp) / sqrt(B), power_mcse = sd(power) / sqrt(B))
  }))
})
write_result(do.call(rbind, multiple), "multiplicity.csv")

stream()
fail <- rexp(1500, .1)
censor <- rexp(1500, .06)
check_survival <- function(time, event, horizon) {
  km <- kaplan_meier(time, event)
  ref <- survfit(Surv(time, event) ~ 1)
  i <- match(km$time, ref$time)
  near(km$survival, ref$surv[i])
  valid <- km$risk > km$events
  near(km$variance[valid], ((ref$std.err[i] * ref$surv[i])^2)[valid])
  near(rmst(time, event, horizon), unname(summary(ref, rmean = horizon)$table["rmean"]))
  km
}
synthetic <- check_survival(pmin(fail, censor), as.integer(fail <= censor), 10)
write_result(data.frame(time = synthetic$time, estimate = synthetic$survival,
                        truth = exp(-.1 * synthetic$time)), "exponential.csv")
patients <- survival::lung
patients$observed <- as.integer(patients$status == 2)
lung_km <- check_survival(patients$time, patients$observed, 365)
write_result(lung_km, "survival.csv")
fit <- coxph(Surv(time, observed) ~ age + sex + ph.ecog, data = patients, x = TRUE)
ph <- cox.zph(fit)$table
write_result(data.frame(term = rownames(ph), ph, row.names = NULL), "proportional_hazards.csv")
write_result(data.frame(n = nrow(patients), complete = fit$n, rmst365 = rmst(patients$time, patients$observed, 365)),
             "lung_summary.csv")

stream()
groups <- 600
theta <- rnorm(groups, 0, .5)
n <- sample(c(2, 5, 20), groups, replace = TRUE)
train <- rnorm(groups, theta, 1 / sqrt(n))
test <- rnorm(groups, theta, 1)
post <- shrink_normal(train, n, tau = .5)
pool <- weighted.mean(train, n)
compare <- function(method, pred, se) {
  data.frame(method, rmse = sqrt(mean((test - pred)^2)),
             rate(abs(test - pred) <= qnorm(.975) * se, "coverage"))
}
write_result(rbind(compare("complete", pool, sqrt(1 + 1 / sum(n))),
                   compare("none", train, sqrt(1 + 1 / n)),
                   compare("partial", post$mean, sqrt(1 + post$variance))), "pooling.csv")
write_result(data.frame(n, train, partial = post$mean, theta, test), "groups.csv")

# Matrix is written row by row with 17 significant digits, avoiding JSON column-order ambiguity.
A <- cbind(1, -3:4, c(0, 2, 1, 4, -1, 2, 0, 1))
b <- c(3, 6, 5, 8, 2, 4, 3, 7)
vec <- function(x) paste0("[", paste(sprintf("%.17g", x), collapse = ","), "]")
writeLines(sprintf(paste0('{"schema_version":1,"problem_type":"least_squares","precision":"float64",',
                          '"dimensions":[8,3],"regularization":0,"objective":"sum((Ax-b)^2)",',
                          '"A":[%s],"b":%s,"expected":%s}'),
                   paste(apply(A, 1, vec), collapse = ","), vec(b), vec(qr.solve(A, b))),
           file.path(out, "numerical_fixture.json"))
if (length(args)) source("experiments/integrations.R", local = TRUE)
source("experiments/report.R", local = TRUE)
capture.output(sessionInfo(), file = file.path(out, "session.txt"))
cat("R comparison, calibration and survival checks passed\n")
