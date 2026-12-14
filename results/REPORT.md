# Inference under repeated sampling

![Study panels](studies.png)

Each design uses 1,000 independent repetitions. Lines in panel 1 are the pooled Gaussian noncentral-t reference; dots are Welch rejection rates. In panel 2, w is a two-arm Welch difference, b and p are one-sample basic and percentile mean intervals (199 resamples). Widths are not directly comparable across estimands.

At n = 24 per arm, normal-null rejection was 0.045 (MCSE 0.007); at a 0.4 SD effect, power was 0.273.
Complete-case bias with MNAR dropout: -0.057. MCAR/MAR/MNAR are controlled sensitivity scenarios, not missing-data corrections.

The lung cohort's 365-day restricted mean was 263.2 days. Status 2 denotes death. Tied failures precede censoring. Greenwood variance is undefined at exhaustion. Global Schoenfeld diagnostic p = 0.216 (complete cases, age, sex and ECOG); a nonsignificant diagnostic does not establish proportional hazards.

The synthetic groups share a known N(0, 0.5^2) prior and unit observation noise. One new observation per seen group was withheld. New groups would use the prior, not a fitted group mean. Coverage refers to future observations, not latent means.

- complete pooling: RMSE 1.057; predictive coverage 0.942.
- none pooling: RMSE 1.096; predictive coverage 0.955.
- partial pooling: RMSE 1.009; predictive coverage 0.963.

## Frozen upstream exports

- Criteo: 50000 observed. Treated minus control risk +0.00146 (approximate 95% Wald interval [+0.00030, +0.00263]); mean logistic T-learner prediction +0.00094. Constant design propensity 0.85 cancels in normalized arm means. Duplicates and outcome-stratified splitting limit iid inference. No SRM or individual-effect accuracy claim.
- M5: 1792 rolling predictions, 90% empirical-band coverage 0.959, MAE 1.518 units. Descriptive only: serial dependence and discrete demand preclude a simple iid interval.
- NYC January 2022: 512 trips, MAE 209.8 seconds; nominal 80% coverage 0.781. This is a sampled cross-zone cohort, not all trips.

## Estimated hierarchy and reference checks

![Traces and posterior predictive diagnostics](hierarchy.png)

Four Stan chains, 1,000 warmup and 1,000 retained per chain. Across 66 parameters, maximum rank-normalized R-hat 1.0045; minimum bulk/tail ESS 1377/2094. Divergences 0; depth hits 0. These diagnostics do not prove model adequacy.

Training: 64 simulated groups, 3-10 observations per group. Known observation SD 1; unknown shared mean and between-group SD. Normal(0, 1) mean prior and half-normal(0, 0.8) SD prior. The lower red lines mark observed summaries against replicated group means. lme4 estimates the residual variance instead of fixing it.

Native conditional moment integration vs brms draws: max mean gap 0.0113, max variance gap 0.0185. Held out one future outcome per known group and one from each of 64 additional groups. For unseen groups draw new effects from the population, not previously fitted intercepts.

- seen / complete: RMSE 1.307.
- seen / unpooled: RMSE 1.160.
- seen / lme4_REML: RMSE 1.135.
- seen / brms: RMSE 1.135, 95% predictive coverage 0.938.
- new / complete: RMSE 1.139.
- new / lme4_REML: RMSE 1.142.
- new / brms: RMSE 1.141, 95% predictive coverage 0.969.

BCa mean intervals agreed with boot::boot.ci within 1.67e-16 over three distributions. Nine independent power cells were bit-identical with one and two workers.

For a half-SD shift and target power 80%, the equal-variance calculation gave 64 per arm. The first pilot grid point with a 95% binomial lower bound above the target was 68 per arm. Fresh Welch simulations (5,000) estimated power 0.820 there. This is a conservative grid rule, not a confidence bound after selection.

Additional checks: Weibull failures (shape 1.7, scale 10) under independent exponential censoring, compared to survival::survfit including RMST through 10.
