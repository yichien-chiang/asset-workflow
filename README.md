# assetflow: the ASSET workflow in R

[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25059845.svg)](https://doi.org/10.5281/zenodo.25059845)

**The 12-step checklist of the ASSET workflow, in code.** `assetflow` accompanies
the review *Rethinking Statistics in Sports Medicine and Exercise Science: The
ASSET Workflow and a Tutorial in R* (Chiang, Creaby, Cole, Swinton, Sainani and
Weakley; in preparation). It contains the review's simulated dataset, two
annotated scripts that run the checklist from start to finish, and helper
functions for the steps that require code.

<p align="center">
  <img src="man/figures/asset-workflow.png" alt="The ASSET workflow: Assume a scientific model, State the estimand, Specify the statistical model, Estimate the causal effect and Translate it for practice" width="720">
</p>

The ASSET workflow has five stages: *assume* a scientific model, *state* the
estimand, *specify* the statistical model, *estimate* the causal effect and
*translate* it for practice. Models are written with `brms`; `assetflow`
supports the steps around the model (reading the DAG, checking the priors and
convergence, summarising the posterior and deciding with HDI + ROPE). No prior
experience with Bayesian software is assumed.

## Installation

```r
install.packages("remotes")
remotes::install_github("yichien-chiang/asset-workflow")
```

All models in the review are shipped already fitted, so every analysis runs in
seconds without a C++ toolchain.

## Getting started

```r
library(assetflow)
asset_script("cmj")   # copies the annotated 12-step script into your folder and opens it
vignette("assetflow") # the guide: installation, the 12 steps and the demonstrations
```

| Content | Access |
|---|---|
| The 12 steps for game-day CMJ (Sections 2 to 4 of the review) | `asset_script("cmj")` |
| The 12 steps for perceived stress (Section 4.6) | `asset_script("stress")` |
| The simulated dataset | `football_load` (`?football_load`) |
| Helpers by checklist step | before Step 1 `asset_explore()`; Step 2 `asset_plot_dag()`, `asset_adjustment()`; Step 6 `asset_prior_check()`; Step 8 `asset_fit()`, `asset_check_fit()`; Step 10 `asset_summarise()`; Step 11 `asset_rope()`, `asset_plot_rope()` |
| Demonstrations of common analysis errors | `asset_demo_adjustment()` (Section 2.5), `asset_demo_collider()` (Section 2.5), `asset_demo_simpson()` (Section 3.1), `asset_demo_models()` (Table 2) |

## Fitting the models

Deleting the `file = asset_fit(...)` line in a `brm()` call fits the model
instead of loading the shipped fit. This requires Stan and a C++ toolchain
([Rtools](https://cran.r-project.org/bin/windows/Rtools/) on Windows, the Xcode
command line tools on macOS). The scripts use the `rstan` backend, which is
installed with `brms`; [`cmdstanr`](https://mc-stan.org/cmdstanr/) is a faster,
optional alternative. Where a toolchain cannot be installed, `rstanarm` fits
many common models from precompiled code, with a different prior interface.

## Versions

Changes are listed in [NEWS.md](NEWS.md) and on the releases page; each release
is archived on Zenodo ([doi:10.5281/zenodo.25059845](https://doi.org/10.5281/zenodo.25059845),
which always resolves to the latest version). Run `citation("assetflow")` to cite
the package.

## Licence

- Code: MIT (see `LICENSE.md`).
- Data: Creative Commons Attribution 4.0 International (CC BY 4.0), see
  `LICENSE-data`.

## Contact

Yi-Chien Chiang, School of Behavioural and Health Sciences, Australian Catholic
University, Brisbane, Australia. Questions and problems: please open an
[issue](https://github.com/yichien-chiang/asset-workflow/issues).
