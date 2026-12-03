# assetflow: the ASSET workflow in R

**The 12-step checklist of the ASSET workflow, in code.** `assetflow` accompanies
the review *Rethinking Statistics in Sports Medicine and Exercise Science: The
ASSET Workflow and a Tutorial in R* (Chiang, Creaby, Cole, Swinton, Sainani and
Weakley; in preparation). ASSET stands for Assume, State, Specify, Estimate and
Translate. Each helper in the package carries out one step of the review's
checklist, so the steps can be run, not only read.

`assetflow` is a learning companion for sport scientists, not a replacement for
`brms`: you write the model with `brms`, and `assetflow` helps with the steps
around it (reading the DAG, checking priors and convergence, summarising the
posterior, deciding with HDI + ROPE). No prior experience with Bayesian
software is assumed.

## Install

```r
install.packages("remotes")
remotes::install_github("andre-chiang-0305/asset-workflow")
```

The models in the review are shipped already fitted, so everything runs in
seconds without a C++ toolchain.

## Start here

```r
library(assetflow)
asset_script("cmj")   # copies the annotated 12-step script into your folder and opens it
vignette("assetflow") # the getting-started guide
```

| What | Where |
|---|---|
| The 12 steps for game-day CMJ (the outcome worked in the review) | `asset_script("cmj")` |
| The same 12 steps for perceived stress (Section 4.6) | `asset_script("stress")` |
| The simulated dataset | `football_load` (`?football_load`) |
| Helpers by checklist step | Step 2 `asset_plot_dag()`, `asset_adjustment()`; Step 6 `asset_prior_check()`; Step 8 `asset_fit()`, `asset_check_fit()`; Step 10 `asset_summarise()`; Step 11 `asset_rope()`, `asset_plot_rope()` |
| One-line demos of common errors | `asset_demo_simpson()` (Fig. 7), `asset_demo_models()` (Table 2), `asset_demo_adjustment()`, `asset_demo_collider()` (Fig. 6), `asset_demo_prior_lines()` |

## Fitting models yourself

Delete the `file = asset_fit(...)` line in a `brm()` call to fit the model
instead of loading the shipped fit. This needs Stan and a C++ toolchain
([Rtools](https://cran.r-project.org/bin/windows/Rtools/) on Windows, the Xcode
command line tools on macOS). The scripts use the `rstan` backend, which
installs with `brms`; [`cmdstanr`](https://mc-stan.org/cmdstanr/) is a faster,
optional alternative. If a toolchain is not an option, `rstanarm` fits many
common models from precompiled code, with a different prior interface.

## Versions

Changes are listed in [NEWS.md](NEWS.md) and on the releases page; each
release is archived on Zenodo. Run `citation("assetflow")` to cite the package.

## Licence

- Code: MIT (see `LICENSE.md`).
- Data: Creative Commons Attribution 4.0 International (CC BY 4.0), see
  `LICENSE-data`.

## Contact

Yi-Chien Chiang, School of Behavioural and Health Sciences, Australian Catholic
University, Brisbane, Australia. Questions and problems: please open an
[issue](https://github.com/andre-chiang-0305/asset-workflow/issues).
