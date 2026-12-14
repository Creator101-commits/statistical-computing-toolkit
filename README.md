# Statistical Computing Toolkit

> Repeated-sampling inference, survival analysis and Bayesian partial pooling in R

How often does a nominal 5% test reject when there is no effect? How much data does it need to detect a real one? **`statcraft`** checks these questions across **35,000 simulated trials**. In the balanced Gaussian design with 24 observations per arm, the Welch test rejected a true null 4.5% of the time, but detected a 0.4 SD shift only 27.3% of the time.

![Welch power at two sample sizes, interval coverage, Kaplan-Meier survival and shrinkage of group means](results/studies.png)

[Full report](results/REPORT.md) | [Run manifest](results/run_manifest.json) | [Test log](results/run.log) | [Data provenance](results/input_provenance.json)

## Verified results (Colab CPU)

### 1. Calibration and sample size

Each of the [35 designs](results/calibration.csv) uses 1,000 repetitions. The null estimate has a Monte Carlo standard error of 0.66 percentage points. In the figure, `w` estimates a two-arm difference while `b` and `p` cover one mean with basic and percentile bootstrap intervals. Their widths answer different questions.

| Design | Result | Reference |
| :--- | ---: | :--- |
| Normal null, 24 per arm | 4.5% rejection | 5% nominal |
| Normal null, 24 per arm | 95.5% coverage | 95% nominal |
| Half-SD shift, 68 per arm | **82.0% power** | 80% target, 5,000 fresh trials |
| BCa mean intervals, three distributions | 1.67e-16 max endpoint gap | `boot::boot.ci` on identical draws |

The equal-variance formula suggested 64 per arm. The [pilot grid](results/sample_size.csv) first cleared the target with its lower confidence bound at 68. The [confirmation](results/sample_size_confirmation.csv) used fresh draws. Nine [power cells](results/parallel_power.csv) reproduced exactly with one and two workers.

### 2. Survival and hierarchical prediction

Kaplan-Meier and Greenwood calculations were checked against `survival::survfit`. In the [228-person NCCTG lung cohort](results/lung_summary.csv), restricted mean survival through day 365 was **263.2 days**. Death is status 2; failures precede censoring at ties. The Cox fit is a reference model from `survival`.

With a known prior, each of 600 simulated groups contributed one held-out outcome:

| Pooling | Test RMSE | 95% predictive coverage |
| :--- | ---: | ---: |
| None | 1.096 | 95.5% |
| Complete | 1.057 | 94.2% |
| Partial | **1.009** | 96.3% |

A separate `brms` fit estimated the population parameters from 64 groups. Four chains retained 4,000 draws, with [maximum R-hat 1.0045 and minimum bulk/tail ESS 1377/2094](results/chain_diagnostics.csv) and [zero divergences](results/sampler.csv). Predictive coverage was 93.8% for [known groups and 96.9% for new groups](results/hierarchical_test.csv). These diagnostics do not prove the model fits every population.

### 3. Frozen prediction exports

The study also checks [50,000 Criteo predictions](results/causal.csv), [1,792 M5 rolling forecasts](results/forecast_horizon.csv) and [512 NYC taxi trips](results/eta.csv). The nominal 90% M5 bands covered 95.9% of observations; the nominal 80% taxi intervals covered 78.1%. These are subset checks, not leaderboard scores. Private exports are not needed for the standalone study.

## Architecture

```text
Seeded R streams -> t and proportion tests, permutation, bootstrap, multiplicity
                 -> calibration, power, missingness and coverage tables
Censored times   -> risk sets -> Kaplan-Meier, Greenwood variance and RMST
Group means      -> conjugate updates or Stan draws -> predictive checks
Saved CSVs       -> figures, report and Shiny dashboard
```

## Run It

The base package requires R 3.6 or newer and imports only `stats`. Install and check it from the project root:

```sh
R CMD INSTALL .
Rscript tests/core.R
R CMD build .
R CMD check --no-manual statcraft_0.1.0.tar.gz
```

Example base API:

```r
library(statcraft)

sample_summary(c(1, 2, 3, 4))
mean_test(c(4.2, 5.1, 4.8), mu = 4)
kaplan_meier(c(2, 3, 3, 5), c(1, 1, 0, 1))
beta_posterior(successes = 7, trials = 10)
```

`bca_mean(x, replicates)` takes caller-generated bootstrap means and performs no resampling. `posterior_groups(means, n, sigma, mu_draws, tau_draws)` combines analytic conditional moments across hyperparameter draws. `prop_test` uses an unpooled Wald interval. RMST is fixed-horizon and requires a horizon within observed follow-up. Permutation tests require exchangeable labels; complete-case inference does not guarantee missing-data correction. Resampling uses the caller's R RNG stream.

The base study requires `survival` for `survival::lung`; the package itself has no runtime dependency on `survival`. Run the studies from the project root:

```sh
Rscript experiments/study.R
Rscript experiments/advanced.R
```

The extended study additionally uses `boot`, `brms`, `rstan`, `lme4` and `posterior`, two workers, and a Stan-compatible C++ compiler. `results/renv.lock` records the optional R dependency set. Both scripts default to `build/study/`, preserving frozen results. Standalone studies do not need the private prediction exports.

### Explore the studies

The optional Shiny dashboard reads saved CSVs without refitting. Run it with `Rscript -e 'shiny::runApp("dashboard")'`. Set `STATCRAFT_RESULTS` to an absolute result directory to inspect a rerun. The browser check covers desktop and phone widths, study selection and CSV exports. [Desktop](results/dashboard_desktop.png) | [Phone](results/dashboard_mobile.png). Install Python Playwright and its Chromium headless shell, then run `python3 experiments/dashboard_check.py` after the base study.

The applied survival data are the NCCTG lung records distributed with `survival`; status 2 denotes death. Simulation and prediction results are not treatment recommendations.

Implementation and experiments were AI-assisted.
