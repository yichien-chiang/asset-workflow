# assetflow 0.1.0

First release, accompanying the review "Rethinking Statistics in
Sports Medicine and Exercise Science: The ASSET Workflow and a Tutorial in R".

* The simulated dataset `football_load` (364 football players in 10 teams),
  also as a CSV file.
* Two annotated scripts that run the review's 12-step checklist for game-day
  CMJ and for perceived stress (`asset_script()`).
* Helpers for checklist steps 2, 6, 8, 10 and 11: `asset_plot_dag()`,
  `asset_adjustment()`, `asset_prior_check()`, `asset_fit()`,
  `asset_check_fit()`, `asset_summarise()`, `asset_rope()` and
  `asset_plot_rope()`.
* Demonstrations of common analysis errors: `asset_demo_simpson()`,
  `asset_demo_prior_lines()`, `asset_demo_models()`,
  `asset_demo_adjustment()` and `asset_demo_collider()`.
* All models in the review, shipped already fitted.
* A getting-started vignette, `vignette("assetflow")`.
