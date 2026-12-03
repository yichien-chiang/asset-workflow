# assetflow 0.1.0

First release, accompanying the review "Rethinking Statistics in
Sports Medicine and Exercise Science: The ASSET Workflow and a Tutorial in R".

* The simulated dataset `football_load` (364 football players in 10 teams),
  also as a CSV file.
* Two annotated scripts that run the review's 12-step checklist for game-day
  CMJ and for perceived stress (`asset_script()`).
* `asset_explore()`, which summarises and plots a dataset before Step 1.
* Helpers for checklist steps 2, 6, 8, 10 and 11: `asset_plot_dag()`,
  `asset_adjustment()`, `asset_prior_check()`, `asset_fit()`,
  `asset_check_fit()`, `asset_summarise()`, `asset_rope()` and
  `asset_plot_rope()`.
* Demonstrations of the review's examples of common analysis errors:
  `asset_demo_adjustment()`, `asset_demo_collider()`, `asset_demo_simpson()`
  and `asset_demo_models()`.
* All models in the review, shipped already fitted.
* A guide to the package, `vignette("assetflow")` (Supplementary Material 3
  of the review).
