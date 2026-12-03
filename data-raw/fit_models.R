# Fits every model shipped in inst/fits by running the two workflow scripts and
# the model-comparison demo, so the shipped fits come from exactly the code
# readers see. Takes several minutes and needs a working Stan installation.
#
# Run from the package root, after installing the package without fits:
#   R CMD INSTALL .
#   Rscript data-raw/fit_models.R
#   R CMD INSTALL .        # reinstall so the fits are included
fit_dir <- normalizePath("inst/fits", mustWork = TRUE)
unlink(list.files(fit_dir, pattern = "[.]rds$", full.names = TRUE))
options(assetflow.fit_dir = fit_dir, assetflow.write_fits = TRUE)

source(system.file("scripts", "asset_cmj_workflow.R", package = "assetflow"), echo = FALSE)
source(system.file("scripts", "asset_stress_workflow.R", package = "assetflow"), echo = FALSE)
print(assetflow::asset_demo_models()) # fits the three comparison models not fitted above

print(file.info(list.files(fit_dir, full.names = TRUE))["size"])
