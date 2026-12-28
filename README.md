# Statistical Computing Toolkit

`statcraft` is a lightweight R package for checking whether differences in data are real or just luck. It covers group-comparison tests, bootstrap confidence ranges, survival curves, and sharing strength across small groups (partial pooling).

The core package uses only built-in R (`base` and `stats`) with no extra dependencies.

![Power, coverage, survival, and partial pooling charts](results/studies.png)

## Benchmarks

The [simulation study](results/calibration.csv) ran **35,000** tests across 35 setups (1,000 repeats each, two-sided Welch test at a 5% cutoff):

| Samples per group | False alarms (when no real difference) | Chance of spotting a real 0.4 SD difference |
| ---: | ---: | ---: |
| 24 | 4.5% | 27.3% |
| 96 | 4.5% | **80.1%** |

- **Sample size matters:** Both setups kept false alarms near the target 5%, but jumping from 24 to 96 samples per group raised the chance of catching a real effect from about 1-in-4 to 4-in-5.
- **Sharing info across small groups:** In a separate [pooling study](results/pooling.csv), shrinking noisy small-group averages toward the overall average lowered prediction error (RMSE) from **1.096** to **1.009**.

## Run it

Requires R 3.6 or newer. The optional Shiny web app explores the saved study results without re-running models.

```sh
# Install straight from GitHub in R
Rscript -e 'remotes::install_github("Creator101-commits/statistical-computing-toolkit")'

# Or run from a local clone
R CMD INSTALL .
Rscript tests/core.R
Rscript -e 'shiny::runApp("dashboard")'  # Optional: requires shiny

# Or launch the prebuilt package + dashboard via Docker (GitHub Packages)
docker run -p 3838:3838 ghcr.io/creator101-commits/statcraft:latest
```

[Full report](results/REPORT.md) | [Dashboard preview](results/dashboard_desktop.png) | [Run manifest](results/run_manifest.json)

Implementation and experiments were AI-assisted.
