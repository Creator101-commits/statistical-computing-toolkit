# Statistical Computing Toolkit

`statcraft` is an R package for hypothesis tests, bootstrap intervals, Kaplan-Meier survival curves and Bayesian partial pooling. The core package uses only base R and `stats`.

## Benchmarks

The [simulation study](results/calibration.csv) ran 35,000 trials across 35 designs. The table shows two balanced Gaussian designs, each tested with a two-sided Welch test at the 5% level and 1,000 trials per condition.

| Observations per group | False positive rate | Power for a 0.4 SD effect |
| ---: | ---: | ---: |
| 24 | 4.5% | 27.3% |
| 96 | 4.5% | **80.1%** |

With 96 observations per group, the test detected the simulated shift about four times in five. In a separate study, [partial pooling](results/pooling.csv) reduced prediction RMSE from 1.096 to 1.009 by shrinking noisy group means toward the population mean.

<details>
<summary>View power, coverage, survival and shrinkage charts</summary>

![Welch power, interval coverage, Kaplan-Meier survival and partial pooling](results/studies.png)

</details>

## Explore the studies

Run from the project root with R 3.6 or newer. The optional Shiny dashboard reads saved results without refitting models.

```sh
R CMD INSTALL .
Rscript tests/core.R
Rscript -e 'shiny::runApp("dashboard")'  # Requires shiny
```

[Full report](results/REPORT.md) | [Dashboard preview](results/dashboard_desktop.png) | [Run manifest](results/run_manifest.json)

Implementation and experiments were AI-assisted.
