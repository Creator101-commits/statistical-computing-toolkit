#!/usr/bin/env Rscript
# The likelihood uses group means and their known sampling errors. No test outcome enters a fit.
library(statcraft)
library(brms)
library(posterior)
library(lme4)
library(boot)
options(mc.cores = 2, contrasts = c("contr.treatment", "contr.poly"))
RNGkind("L'Ecuyer-CMRG")
set.seed(4201)
out <- Sys.getenv("STUDY_RESULTS", "build/study")
dir.create(out, recursive = TRUE, showWarnings = FALSE)
save_table <- function(x, file) write.csv(x, file.path(out, file), row.names = FALSE)

check_bca <- function(x, label) {
  replicates <- boot::boot(x, function(v, i) mean(v[i]), R = 3999)
  ours <- bca_mean(x, as.numeric(replicates$t))
  ref <- boot::boot.ci(replicates, conf = .95, type = "bca", L = x - mean(x))$bca[1, 4:5]
  error <- max(abs(c(ours$lower, ours$upper) - ref))
  stopifnot(is.finite(error), error < 1e-9)
  data.frame(distribution = label, lower = ours$lower, upper = ours$upper, bias = ours$bias,
             acceleration = ours$acceleration, boot_lower = ref[1], boot_upper = ref[2], error)
}
bca <- rbind(check_bca(rnorm(80), "normal"), check_bca(rexp(60), "skew"),
             check_bca(rt(90, 4), "heavy"))
save_table(bca, "bca.csv")

# Distinct streams, deterministic task assignment even if the number of workers changes.
power_grid <- expand.grid(n = c(24L, 48L, 96L), delta = c(0, .25, .50))
initial <- .Random.seed
seeds <- vector("list", nrow(power_grid))
for (i in seq_len(nrow(power_grid))) {
  seeds[[i]] <- initial
  initial <- parallel::nextRNGStream(initial)
}
power_cell <- function(i) {
  assign(".Random.seed", seeds[[i]], envir = .GlobalEnv)
  n <- power_grid$n[i]
  delta <- power_grid$delta[i]
  rate <- mean(replicate(1000, mean_test(rnorm(n, delta), rnorm(n))$p.value < .05))
  data.frame(n, delta, analytical = two_arm_power(n, delta), empirical = rate,
             mcse = sqrt(rate * (1 - rate) / 1000))
}
serial <- lapply(seq_len(nrow(power_grid)), power_cell)
parallel_result <- parallel::mclapply(seq_len(nrow(power_grid)), power_cell,
                                      mc.cores = 2, mc.set.seed = FALSE)
stopifnot(identical(serial, parallel_result))
save_table(do.call(rbind, serial), "parallel_power.csv")

set.seed(4211)
# A power target is a design constraint, not a significance stopping rule.
target <- .8
analytical_n <- arm_size(.5, power = target)
pilot <- seq(analytical_n - 12L, analytical_n + 20L, by = 4L)
size_curve <- do.call(rbind, lapply(pilot, function(n) {
  reps <- 2500L
  detected <- sum(replicate(reps, mean_test(rnorm(n, .5), rnorm(n))$p.value < .05))
  ci <- binom.test(detected, reps)$conf.int
  data.frame(n, reps, power = detected / reps, lower = ci[1], upper = ci[2])
}))
proposed <- min(size_curve$n[size_curve$lower >= target])
stopifnot(is.finite(proposed))
confirm <- mean(replicate(5000L, mean_test(rnorm(proposed, .5), rnorm(proposed))$p.value < .05))
save_table(size_curve, "sample_size.csv")
save_table(data.frame(target, delta = .5, analytical_n, proposed, independent_power = confirm,
                      mcse = sqrt(confirm * (1 - confirm) / 5000)), "sample_size_confirmation.csv")
fail <- rweibull(1500L, shape = 1.7, scale = 10)
censor <- rexp(length(fail), rate = .06)
event <- as.integer(fail <= censor)
time <- pmin(fail, censor)
km <- kaplan_meier(time, event)
reference <- survival::survfit(survival::Surv(time, event) ~ 1)
idx <- match(km$time, reference$time)
stopifnot(max(abs(km$survival - reference$surv[idx])) < 1e-10,
          abs(rmst(time, event, 10) - summary(reference, rmean = 10)$table["rmean"]) < 1e-9)
save_table(data.frame(km, truth = pweibull(km$time, 1.7, 10, lower.tail = FALSE)), "weibull.csv")

set.seed(4202)
groups <- 64L
sizes <- sample(3:10, groups, replace = TRUE)
theta <- rnorm(groups, .25, .65)
ids <- factor(rep(seq_len(groups), times = sizes))
train <- data.frame(id = ids, y = rnorm(length(ids), rep(theta, sizes), 1))
observed <- data.frame(id = factor(seq_len(groups)), y = as.numeric(tapply(train$y, ids, mean)),
                       known = 1 / sqrt(sizes))
held <- rnorm(groups, theta, 1)
new_held <- rnorm(groups, rnorm(groups, .25, .65), 1)
mixed <- lme4::lmer(y ~ 1 + (1 | id), data = train, REML = TRUE)
stopifnot(!lme4::isSingular(mixed), is.null(mixed@optinfo$conv$lme4$messages))
priors <- c(brms::set_prior("normal(0, 1)", class = "Intercept"),
            brms::set_prior("normal(0, 0.8)", class = "sd"))
fit <- brms::brm(y | se(known, sigma = FALSE) ~ 1 + (1 | id), data = observed,
                 family = gaussian(), prior = priors, backend = "rstan",
                 chains = 4, iter = 2000, warmup = 1000, cores = 2, seed = 4203,
                 control = list(adapt_delta = .97, max_treedepth = 12), refresh = 0)
draws <- posterior::as_draws_array(fit)
variables <- c("b_Intercept", "sd_id__Intercept", grep("^r_id\\[", posterior::variables(draws), value = TRUE))
stopifnot(length(variables) == groups + 2L)
pars <- posterior::subset_draws(draws, variable = variables)
diag_table <- posterior::summarise_draws(pars, "mean", "sd", "rhat", "ess_bulk", "ess_tail")
save_table(as.data.frame(diag_table), "chain_diagnostics.csv")
sampler <- rstan::get_sampler_params(fit$fit, inc_warmup = FALSE)
chains <- do.call(rbind, lapply(seq_along(sampler), function(i) {
  s <- sampler[[i]]
  data.frame(chain = i, draws = nrow(s), divergences = sum(s[, "divergent__"]),
             depth_hits = sum(s[, "treedepth__"] >= 12),
             ebfmi = mean(diff(s[, "energy__"])^2) / var(s[, "energy__"]))
}))
save_table(chains, "sampler.csv")
stopifnot(nrow(chains) == 4L, sum(chains$draws) == 4000L, all(chains$divergences == 0),
          all(chains$depth_hits == 0), all(chains$ebfmi > .3),
          all(diag_table$rhat < 1.01), all(diag_table$ess_bulk > 400), all(diag_table$ess_tail > 400))
hyper <- posterior::as_draws_df(posterior::subset_draws(pars, variable = variables[1:2]))
save_table(as.data.frame(hyper), "hyperdraws.csv")
moments <- posterior_groups(observed$y, sizes, 1, hyper$b_Intercept, hyper$sd_id__Intercept)
conditional <- brms::posterior_epred(fit)
mean_gap <- max(abs(colMeans(conditional) - moments$mean))
variance_gap <- max(abs(apply(conditional, 2, var) - moments$variance))
stopifnot(mean_gap < .05, variance_gap < .04)
set.seed(4204)
replicas <- brms::posterior_predict(fit)
seen <- brms::posterior_predict(fit, newdata = transform(observed, known = 1))
unseen <- brms::posterior_predict(fit, newdata = data.frame(id = as.character(groups + seq_len(groups)),
                                       known = 1), allow_new_levels = TRUE, sample_new_levels = "gaussian")
score <- function(method, cohort, pred, actual, samples = NULL) {
  covered <- width <- NA_real_
  if (!is.null(samples)) {
    limits <- apply(samples, 2, quantile, probs = c(.025, .975))
    covered <- mean(limits[1, ] <= actual & actual <= limits[2, ])
    width <- mean(limits[2, ] - limits[1, ])
  }
  data.frame(method, cohort, groups = length(actual), rmse = sqrt(mean((pred - actual)^2)),
             coverage = covered, width)
}
scores <- rbind(score("complete", "seen", mean(train$y), held),
                score("unpooled", "seen", observed$y, held),
                score("lme4_REML", "seen", predict(mixed, newdata = observed), held),
                score("brms", "seen", moments$mean, held, seen),
                score("complete", "new", mean(train$y), new_held),
                score("lme4_REML", "new", lme4::fixef(mixed)[1], new_held),
                score("brms", "new", mean(hyper$b_Intercept), new_held, unseen))
save_table(scores, "hierarchical_test.csv")
save_table(data.frame(id = observed$id, sizes, train = observed$y, posterior = moments$mean,
                      latent_var = moments$variance, reference = colMeans(conditional), held),
           "posterior_groups.csv")
ppc <- data.frame(draw = seq_len(nrow(replicas)), mean = rowMeans(replicas),
                  sd = apply(replicas, 1, sd))
save_table(ppc, "posterior_predictive.csv")
png(file.path(out, "hierarchy.png"), width = 1750, height = 1100, res = 165)
par(mfrow = c(2, 2), mar = c(4, 4, 3, 1), las = 1, bty = "l", col.main = "#163348")
colors <- c("#087F75", "#BC502E", "#254675", "#B17F0E")
for (v in variables[1:2]) {
  matplot(matrix(hyper[[v]], ncol = 4), type = "l", lty = 1, lwd = .65, col = colors,
          main = if (v == variables[1]) "Overall mean" else "Between-group SD",
          xlab = "Draw after warmup", ylab = "Parameter")
}
for (v in c("mean", "sd")) {
  value <- if (v == "mean") mean(observed$y) else sd(observed$y)
  hist(ppc[[v]], breaks = 32, col = "#087F75", border = "white", xlab = v,
       main = paste("Replicated group", v), xlim = range(ppc[[v]], value))
  abline(v = value, lwd = 2, col = "#BC502E")
}
invisible(dev.off())
report <- file(file.path(out, "REPORT.md"), open = "a")
writeLines(c("", "## Estimated hierarchy and reference checks", "",
  "![Traces and posterior predictive diagnostics](hierarchy.png)", "",
  sprintf("Four Stan chains, 1,000 warmup and 1,000 retained per chain. Across %d parameters, maximum rank-normalized R-hat %.4f; minimum bulk/tail ESS %.0f/%.0f. Divergences %d; depth hits %d. These diagnostics do not prove model adequacy.",
          nrow(diag_table), max(diag_table$rhat), min(diag_table$ess_bulk), min(diag_table$ess_tail),
          sum(chains$divergences), sum(chains$depth_hits)), "",
  "Training: 64 simulated groups, 3-10 observations per group. Known observation SD 1; unknown shared mean and between-group SD. Normal(0, 1) mean prior and half-normal(0, 0.8) SD prior. The lower red lines mark observed summaries against replicated group means. lme4 estimates the residual variance instead of fixing it.", "",
  sprintf("Native conditional moment integration vs brms draws: max mean gap %.4f, max variance gap %.4f. Held out one future outcome per known group and one from each of 64 additional groups. For unseen groups draw new effects from the population, not previously fitted intercepts.", mean_gap, variance_gap), "",
  sprintf("- %s / %s: RMSE %.3f%s.", scores$cohort, scores$method, scores$rmse,
          ifelse(is.na(scores$coverage), "", sprintf(", 95%% predictive coverage %.3f", scores$coverage))), "",
  sprintf("BCa mean intervals agreed with boot::boot.ci within %.3g over three distributions. Nine independent power cells were bit-identical with one and two workers.", max(bca$error)), "",
  sprintf("For a half-SD shift and target power 80%%, the equal-variance calculation gave %d per arm. The first pilot grid point with a 95%% binomial lower bound above the target was %d per arm. Fresh Welch simulations (5,000) estimated power %.3f there. This is a conservative grid rule, not a confidence bound after selection.", analytical_n, proposed, confirm), "",
  "Additional checks: Weibull failures (shape 1.7, scale 10) under independent exponential censoring, compared to survival::survfit including RMST through 10."),
  con = report)
close(report)
capture.output(sessionInfo(), file = file.path(out, "advanced_session.txt"))
cat("BCa, independent streams, REML, Stan diagnostics and predictive comparisons passed\n")
