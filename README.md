# medsim <img src="man/figures/logo.png" align="right" height="139" alt="medsim website" />

<!-- badges: start -->
**Install and cite:**
[![r-universe version](https://img.shields.io/badge/dynamic/json?url=https%3A%2F%2Fdata-wise.r-universe.dev%2Fapi%2Fpackages%2Fmedsim&query=%24.Version&label=r-universe&color=0b5d5e&labelColor=49465f)](https://data-wise.r-universe.dev/medsim)
[![GitHub release](https://img.shields.io/github/v/release/Data-Wise/medsim?label=GitHub&color=0b5d5e&labelColor=49465f)](https://github.com/Data-Wise/medsim/releases/latest)
[![License](https://img.shields.io/badge/license-GPL--3-0b5d5e?labelColor=49465f)](https://github.com/Data-Wise/medsim/blob/main/DESCRIPTION)<br>
**Health:**
[![Lifecycle](https://img.shields.io/badge/lifecycle-stable-brightgreen)](https://lifecycle.r-lib.org/articles/stages.html)
[![Repo status](https://www.repostatus.org/badges/latest/active.svg)](https://www.repostatus.org/#active)
[![R-CMD-check](https://img.shields.io/github/actions/workflow/status/Data-Wise/medsim/R-CMD-check.yaml?branch=main&label=R-CMD-check)](https://github.com/Data-Wise/medsim/actions/workflows/R-CMD-check.yaml)
[![Codecov](https://codecov.io/gh/Data-Wise/medsim/branch/main/graph/badge.svg)](https://app.codecov.io/gh/Data-Wise/medsim)
[![website](https://img.shields.io/github/actions/workflow/status/Data-Wise/medsim/pkgdown.yaml?branch=main&label=website)](https://github.com/Data-Wise/medsim/actions/workflows/pkgdown.yaml)
[![Commits since release](https://img.shields.io/github/commits-since/Data-Wise/medsim/latest/dev?label=dev%20since%20release)](https://github.com/Data-Wise/medsim/compare/main...dev)
<!-- badges: end -->

**medsim** provides standardized infrastructure for conducting Monte Carlo simulation studies in mediation analysis. Eliminate the need to repeatedly implement parallel processing, progress reporting, result analysis, and visualization across different research projects.

## Features

- **Environment-Aware Execution**: Automatically detects local machine vs HPC cluster
- **Three Execution Modes**: test (~30s), local (~15min), cluster (hours)
- **Parallel Processing**: Built-in parallelization with progress bars
- **Ground Truth Caching**: Avoid expensive recomputation
- **Automated Analysis**: Summary statistics, accuracy metrics, coverage rates
- **ADEMP Reporting**: Coverage Monte Carlo SE, failed-run logging, performance
  tables (bias/empirical SE/model SE/RMSE), and a replications-sizing helper
  (`medsim_nsim_for_mcse()`) following Morris, White & Crowther (2019)
- **Publication-Ready Output**: Figures and LaTeX tables with one function call
- **Missing Data & Nonnormality**: MCAR/MAR/MNAR amputation, target skew/kurtosis
  generators, and validated D4-MBCO multiple-imputation inference (own- or
  fixed-branch ARIV, with branch-mixing diagnostics)
- **Chunked HPC Runs with Integrity Audit**: `medsim_run_chunk()` /
  `medsim_combine_chunks()` for SLURM array jobs, combined under fail-loud
  gates (rep-id contiguity, seed-collapse detection, schema vote, pilot
  positive control) so a silently broken run cannot look green

## Mediationverse Ecosystem

**medsim** is part of the **mediationverse** ecosystem for mediation analysis in R:

| Package | Purpose | Role |
|---------|---------|------|
| [medfit](https://data-wise.github.io/medfit/) | Model fitting, extraction, bootstrap | Foundation |
| [probmed](https://data-wise.github.io/probmed/) | Probabilistic effect size (P_med) | Application |
| [RMediation](https://cran.r-project.org/package=RMediation) | Confidence intervals (DOP, MBCO) | Application |
| [medrobust](https://github.com/Data-Wise/medrobust) | Sensitivity analysis | Application |
| **medsim** (this) | Simulation infrastructure | Support |

See [Ecosystem Coordination](https://github.com/data-wise/medfit/blob/main/planning/ECOSYSTEM.md) for version compatibility and development guidelines.

## Installation

```r
install.packages(
  "medsim",
  repos = c(
    "https://data-wise.r-universe.dev",
    "https://cloud.r-project.org"
  )
)
```

This installs the latest release from the [Data-Wise r-universe](https://data-wise.r-universe.dev/medsim), which has
binaries for recent R versions on many systems; elsewhere R builds the package from source.

For the `dev` branch, with changes since that release, use [pak](https://pak.r-lib.org):

```r
pak::pak("Data-Wise/medsim@dev")
```

For a fixed [release](https://github.com/Data-Wise/medsim/releases), for example for a paper, put its tag after the `@`.

## Quick Start

```r
library(medsim)

# 1. Define your estimation method
my_method <- function(data, params) {
  fit_m <- lm(M ~ X, data = data)
  fit_y <- lm(Y ~ X + M, data = data)

  a <- coef(fit_m)["X"]
  b <- coef(fit_y)["M"]

  list(indirect = a * b, a = a, b = b)
}

# 2. Configure and run simulation
config <- medsim_config("local")
scenarios <- medsim_scenarios_mediation()

results <- medsim_run(
  method = my_method,
  scenarios = scenarios,
  config = config
)

# 3. Generate analysis and output
medsim_workflow(results, output_dir = "results")
```

**Output**: Complete simulation results with figures and tables in `results/`

## Execution Modes

Three modes optimized for different use cases:

| Mode | Replications | Runtime | Use Case |
|------|--------------|---------|----------|
| `test` | 20 | ~30s | Quick validation |
| `local` | 100 | ~15m | Development |
| `cluster` | 1000+ | hours | Production runs |

```r
# Auto-detect environment
config <- medsim_config(mode = "auto")

# Or specify explicitly
config_test <- medsim_config(mode = "test")      # Quick check
config_local <- medsim_config(mode = "local")    # Development
config_cluster <- medsim_config(mode = "cluster")  # Production
```

## Standard Scenarios

Six standard mediation scenarios covering common data-generating patterns:

```r
scenarios <- medsim_scenarios_mediation()

# 1. Independent paths (ρ = 0)
# 2. Moderate correlation (ρ = 0.3)
# 3. High correlation (ρ = 0.7)
# 4. Suppression (mixed signs)
# 5. Non-zero direct effect
# 6. Unequal variances

# View scenario details
print(scenarios[[1]])

# Generate data from a scenario
data <- scenarios[[1]]$data_generator(n = 200)
```

## Custom Scenarios

Define custom data-generating processes:

```r
my_scenario <- medsim_scenario(
  name = "Large Effects",
  description = "Both paths have large effects (a = b = 0.7)",
  data_generator = function(n = 200) {
    X <- rnorm(n)
    M <- 0.7 * X + rnorm(n)
    Y <- 0.7 * M + rnorm(n)
    data.frame(X = X, M = M, Y = Y)
  },
  params = list(
    a = 0.7,
    b = 0.7,
    indirect = 0.49
  )
)

# Combine with standard scenarios
all_scenarios <- c(medsim_scenarios_mediation(), list(my_scenario))
```

## Missing-Data Mediation

Simulate mediation under missingness and nonnormality, then test the indirect
effect with validated multiple-imputation inference:

```r
# Nonnormal residuals (Fleishman power method) + MCAR/MAR/MNAR amputation
x <- medsim_rnonnormal(500, skew = 1.5, kurtosis = 4)
d <- medsim_amputate(my_data, target = "M", mechanism = "MAR", prop = 0.2)

# A missing-data scenario: X -> M -> Y (optional nonnormal residuals) -> amputation
scn <- medsim_scenario_missing(
  name = "MAR_M_skewed",
  true_params = list(a = 0.4, b = 0.4, cp = 0.2),
  mechanism = "MAR", prop = 0.2,
  nonnormal = list(skew = 1.5, kurtosis = 4)
)

# D4-stacked MBCO via multiple imputation (mice). The default uses fixed-branch
# ARIV, as in missingmed. Standard own-branch pooling with Chan–Meng df matches
# the mitml D4 calculation on shared inputs. When imputation is unavailable,
# the adapter uses a complete-case MBCO chi-square test.
results <- medsim_run(
  method = medsim_method_mbco_mi(model = NULL, m = 20),
  scenarios = list(scn),
  config = medsim_config("local")
)

medsim_summarize_branch_switch(results)  # share of replicates whose majority branch is a = 0

# ariv = "fixed" recomputes the D4 ARIV on the branch the STACKED constrained
# fit selects, so imputations that disagree on the branch cannot deflate it.
# indirect_p uses the selected ARIV mode. indirect_p_fixed always uses fixed-
# branch ARIV. Both columns are equal under the default ariv = "fixed".
# Branch diagnostics are branch_mix, p_branch_a, stacked_branch, r4, and r4_fixed.
# Changing ariv can change the pooled D4 statistic and its p-value. Changing
# df alone affects the reference distribution and p-values.
# For legacy behavior use ariv = "own" and df = "li" (Li et al. 1991).
medsim_method_mbco_mi(model = NULL, m = 20, ariv = "own", df = "li")
```

The generators (`medsim_rnonnormal()`, `medsim_amputate()`,
`medsim_scenario_missing()`) are domain-agnostic and reusable across studies;
the estimator adapters (`medsim_method_mbco_mi()`, `medsim_method_mc_ci()`,
`medsim_method_ipw()`) return the standard coverage/power contract (MBCO-MI
adds its branch diagnostics on top; other methods' rows are NA-padded).

## Estimand Kinds

Beyond the default indirect-effect (`interval`) coverage contract, `medsim_estimand()`
supports additional estimand kinds for scenarios that report a variance-decomposition
ratio rather than a point CI — e.g. Sobol-style sensitivity indices and the
gauge-residual estimand:

```r
library(probmed)  # provides ward_residual(), the default estimator

# Gauge-residual estimand: interventional proportion mediated (P_med = IIE/OE)
# plus the gauge residual W = R/OE, quantifying effect not captured by the
# standard direct+indirect decomposition. Ground truth is closed-form.
scn <- medsim_scenario_gauge("interaction", true_params = list(kappa = 0.4))

results <- medsim_run(
  method = medsim_method_gauge,
  scenarios = list(scn),
  config = medsim_config("local")
)
```

`medsim_method_gauge()` wraps an externally supplied estimator (not vendored) into
medsim's flat-field contract, with analytic and bootstrap-percentile SE arms
(`se_method = "analytic"` or `"bootstrap"`). See `medsim_scenario_sobol()` /
`medsim_method_sobol()` for the sibling variance-share estimand.

## Complete Workflow

Full pipeline from simulation to manuscript-ready output:

```r
# Run simulation
results <- medsim_run(
  method = my_method,
  scenarios = scenarios,
  config = medsim_config("local")
)

# Analyze results
analysis <- medsim_analyze(results)
coverage <- medsim_analyze_coverage(results)
power <- medsim_analyze_power(results)

# Create publication-ready figures
medsim_plot_coverage(coverage, output_file = "figures/coverage.pdf")
medsim_plot_error_boxplot(results, output_file = "figures/errors.pdf")

# Generate LaTeX tables
medsim_tables_workflow(results, output_dir = "tables")
```

**Generates**:
- Summary statistics and accuracy metrics
- Publication-ready PDF figures
- LaTeX tables ready for manuscript inclusion

## HPC Cluster Support

Automatic detection of SLURM, PBS, and LSF job schedulers:

```bash
#!/bin/bash
#SBATCH --job-name=medsim
#SBATCH --nodes=1
#SBATCH --cpus-per-task=20
#SBATCH --time=24:00:00

module load R/4.3.0
Rscript run_simulation.R
```

```r
# run_simulation.R
library(medsim)

# Auto-detects cluster and uses all allocated cores
config <- medsim_config(mode = "auto")

results <- medsim_run(
  method = my_method,
  scenarios = scenarios,
  config = config
)
```

## Integration with Mediation Ecosystem

Designed to work seamlessly with other mediationverse packages:

```r
library(medsim)
library(medfit)
library(probmed)

# Simulate P_med coverage
pmed_method <- function(data, params) {
  fit_m <- lm(M ~ X, data = data)
  fit_y <- lm(Y ~ X + M, data = data)

  med_data <- medfit::extract_mediation(
    fit_m, model_y = fit_y,
    treatment = "X", mediator = "M"
  )

  p_med <- probmed::pmed(med_data)

  # Bootstrap CI: outer nonparametric bootstrap resamples the data; the
  # statistic refits the models and returns the P_med plugin point estimate
  # (a scalar), as bootstrap_mediation() requires.
  boot <- medfit::bootstrap_mediation(
    statistic_fn = function(d) {
      md <- medfit::extract_mediation(
        lm(M ~ X, data = d), model_y = lm(Y ~ X + M, data = d),
        treatment = "X", mediator = "M"
      )
      probmed::pmed(md, method = "plugin")@estimate
    },
    method = "nonparametric",
    data = data,
    n_boot = 1000
  )

  list(
    estimate = p_med@estimate,
    ci_lower = boot@ci_lower,
    ci_upper = boot@ci_upper,
    truth = params$true_pmed
  )
}

results <- medsim_run(pmed_method, scenarios, config)
coverage <- medsim_analyze_coverage(results)
```

## Method Comparison

Compare performance across different estimation approaches:

```r
methods <- list(
  pmed = function(data, params) {
    # Compute P_med with bootstrap CI
  },

  dop = function(data, params) {
    # Distribution of Product CI
  },

  bounds = function(data, params) {
    # Sensitivity analysis bounds
  }
)

results <- medsim_compare_methods(
  methods = methods,
  scenarios = scenarios,
  config = config
)

# Generate comparison table
medsim_table_comparison(results)
#>           Accuracy  Coverage  Power  Runtime
#> P_med     0.95      0.948     0.82   3.2s
#> DOP CI    0.94      0.952     0.81   0.1s
#> Bounds    0.93      0.945     0.78   1.5s
```

## Design Philosophy

Inspired by simulation infrastructure in successful R packages and academic projects:

1. **Configuration Over Repetition**: Write simulation logic once, run in multiple modes
2. **Environment Awareness**: Seamlessly scale from laptop to HPC cluster
3. **Reproducibility by Design**: Automatic seed management, session tracking
4. **Publication Ready**: One function generates manuscript-ready output

## Testing

medsim uses a **two-tier** test model for its simulation/parallel code:

- **Tier A — CRAN-safe** (`tests/testthat/`): fast, deterministic,
  single-core correctness guards that run in `R CMD check` on every commit.
  These include statistical-correctness invariants — coverage-instrument
  discrimination, cross-chunk RNG independence, truth-attachment across the
  combine seam, and failure-rate/NA handling — so a reproducibility regression
  cannot ship silently.
- **Tier B — Hopper/cluster** (`inst/hopper-tests/`): real multi-node SLURM
  stress, edge-case, and full-scale dogfood tests that are **never run by
  `R CMD check`** and are documented in the non-evaluated `cluster-testing`
  vignette (`vignette("cluster-testing", package = "medsim")`). Every cluster
  run is pilot-gated (a small pilot is examined before scaling up).

The design guideline: any correctness invariant that can run cheaply and
deterministically is Tier A. The plan, checklist, and an autonomous-run kit live
in the source repository under `tasks/` (`plan.md`, `todo.md`, `GOALS.md`,
`TEST-INFRASTRUCTURE.md`).

## Documentation

- [Getting Started](https://data-wise.github.io/medsim/articles/getting-started.html) - The basic workflow in five steps
- [Tutorial: Your First Coverage Study](https://data-wise.github.io/medsim/articles/tutorial-first-study.html) - A complete study, from DGM to coverage and type I error with MCSEs
- [Analyzing and Reporting Results](https://data-wise.github.io/medsim/articles/analyzing-results.html) - Accuracy, coverage, power, method comparison, tables and figures
- [Cookbook](https://data-wise.github.io/medsim/articles/cookbook.html) - Short recipes: scenario grids, sample size, nonnormal and missing data, failures, clusters
- [Function Reference](https://data-wise.github.io/medsim/reference/index.html) - Complete API documentation
- [Package Website](https://data-wise.github.io/medsim/) - Comprehensive guides and examples

## Citation

If you use **medsim** in your research, please cite:

```r
citation("medsim")
```

## Getting Help

- [GitHub Issues](https://github.com/Data-Wise/medsim/issues) — Bug reports and feature requests
- [Documentation](https://data-wise.github.io/medsim/) — Comprehensive guides
- [pkgdown reference](https://data-wise.github.io/medsim/reference/index.html) — Function reference

## Code of Conduct

This project is released with a [Contributor Code of Conduct](https://contributor-covenant.org/version/2/1/CODE_OF_CONDUCT.html). By contributing, you agree to abide by its terms.

## License

GPL (>= 3)

## Contact

**Maintainer**: Davood Tofighi (dtofighi@gmail.com)
**ORCID**: [0000-0001-8523-7776](https://orcid.org/0000-0001-8523-7776)
