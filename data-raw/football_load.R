# Builds data/football_load.rda from the CSV shipped in inst/extdata.
# Run from the package root: Rscript data-raw/football_load.R
football_load <- utils::read.csv("inst/extdata/football_load.csv")
football_load <- as.data.frame(football_load)
save(football_load, file = "data/football_load.rda", compress = "xz")
