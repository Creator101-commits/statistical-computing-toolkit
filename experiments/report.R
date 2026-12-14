read_result <- function(name) read.csv(file.path(out, paste0(name, ".csv")))
cal <- read_result("calibration")
partial <- read_result("pooling")
patients <- read_result("survival")
groups <- read_result("groups")
power <- subset(cal, !is.na(equal_variance_power))
null <- subset(cal, delta == 0 & ratio == 1 & n == 24)
ink <- "#163348"
teal <- "#087F75"
rust <- "#BB4929"
png(file.path(out, "studies.png"), width = 1800, height = 1230, res = 160)
par(mfrow = c(2, 2), mar = c(4, 4, 3, 1), fg = ink, col.axis = ink, col.lab = ink,
    col.main = ink, las = 1, bty = "l", family = "sans")
plot(NA, xlim = c(0, .8), ylim = c(0, 1), xlab = "True difference (SD units)",
     ylab = "Rejection rate", main = "01   Fixed-horizon power")
for (i in 1:2) {
  rows <- power[power$n == c(24, 96)[i], ]
  color <- c(teal, rust)[i]
  lines(rows$delta, rows$equal_variance_power, col = color, lwd = 2)
  segments(rows$delta, rows$rejection_lo, rows$delta, rows$rejection_hi, col = color)
  points(rows$delta, rows$rejection, col = color, pch = 16)
}
legend("bottomright", c("24 per arm", "96 per arm"), col = c(teal, rust), lty = 1, pch = 16, bty = "n")
plot(NA, xlim = range(c(null$coverage_lo, .95), c(null$coverage_hi, .95)), ylim = c(.5, 9.5),
     yaxt = "n", ylab = "", xlab = "Coverage with 95% Wilson intervals", main = "02   Calibration at n = 24")
axis(2, at = 1:9, labels = paste(null$family, substr(null$method, 1, 1)), cex.axis = .76)
abline(v = .95, lty = 2, col = rust)
segments(null$coverage_lo, 1:9, null$coverage_hi, 1:9, col = teal, lwd = 2)
points(null$coverage, 1:9, pch = 16, col = ink)
plot(c(0, patients$time), c(1, patients$survival), type = "s", col = teal, lwd = 2,
     main = "03   Kaplan-Meier / lung", xlab = "Days", ylab = "Survival")
abline(v = 365, col = rust, lty = 2)
plot(groups$train, groups$partial, pch = 16, cex = .7, col = adjustcolor(teal, .45),
     main = "04   Known-prior shrinkage", xlab = "Group sample mean", ylab = "Posterior mean")
abline(0, 1, col = rust, lty = 2)
invisible(dev.off())
lines <- c("# Inference under repeated sampling", "", "![Study panels](studies.png)", "",
  "Each design uses 1,000 independent repetitions. Lines in panel 1 are the pooled Gaussian noncentral-t reference; dots are Welch rejection rates. In panel 2, w is a two-arm Welch difference, b and p are one-sample basic and percentile mean intervals (199 resamples). Widths are not directly comparable across estimands.", "",
  sprintf("At n = %d per arm, normal-null rejection was %.3f (MCSE %.3f); at a 0.4 SD effect, power was %.3f.",
          24, power$rejection[1], power$rejection_mcse[1], subset(power, n == 24 & delta == .4)$rejection),
  sprintf("Complete-case bias with MNAR dropout: %+.3f. MCAR/MAR/MNAR are controlled sensitivity scenarios, not missing-data corrections.",
          subset(cal, missing == "MNAR")$bias), "",
  sprintf("The lung cohort's 365-day restricted mean was %.1f days. Status 2 denotes death. Tied failures precede censoring. Greenwood variance is undefined at exhaustion. Global Schoenfeld diagnostic p = %.3g (complete cases, age, sex and ECOG); a nonsignificant diagnostic does not establish proportional hazards.",
          read_result("lung_summary")$rmst365, tail(read_result("proportional_hazards")$p, 1)), "",
  "The synthetic groups share a known N(0, 0.5^2) prior and unit observation noise. One new observation per seen group was withheld. New groups would use the prior, not a fitted group mean. Coverage refers to future observations, not latent means.", "",
  sprintf("- %s pooling: RMSE %.3f; predictive coverage %.3f.", partial$method, partial$rmse, partial$coverage))
if (length(args)) {
  ctest <- read_result("causal")
  ftest <- read_result("forecast_horizon")
  etest <- read_result("eta")
  lines <- c(lines, "", "## Frozen upstream exports", "",
    sprintf("- Criteo: %d observed. Treated minus control risk %+.5f (approximate 95%% Wald interval [%+.5f, %+.5f]); mean logistic T-learner prediction %+.5f. Constant design propensity 0.85 cancels in normalized arm means. Duplicates and outcome-stratified splitting limit iid inference. No SRM or individual-effect accuracy claim.",
            ctest$observed, ctest$risk_difference, ctest$lower, ctest$upper, ctest$mean_estimated_effect),
    sprintf("- M5: %d rolling predictions, 90%% empirical-band coverage %.3f, MAE %.3f units. Descriptive only: serial dependence and discrete demand preclude a simple iid interval.",
            sum(ftest$measured), weighted.mean(ftest$covered, ftest$measured), weighted.mean(ftest$error, ftest$measured)),
    sprintf("- NYC January 2022: %d trips, MAE %.1f seconds; nominal 80%% coverage %.3f. This is a sampled cross-zone cohort, not all trips.",
            etest$measured, etest$error, etest$covered))
}
writeLines(lines, file.path(out, "REPORT.md"))
