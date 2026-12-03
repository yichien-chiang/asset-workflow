test_that("the dataset has the documented shape", {
  expect_equal(dim(football_load), c(364L, 8L))
  expect_equal(length(unique(football_load$team_id)), 10L)
})

test_that("asset_adjustment reads the review's DAG correctly", {
  dag <- ggdag::dagify(
    Performance ~ Load + Strength + Metabolic + Team,
    Load ~ Strength,
    Strength ~ Team,
    Metabolic ~ Load,
    Starting ~ Load + Performance,
    exposure = "Load", outcome = "Performance"
  )
  adj <- asset_adjustment(dag)
  expect_equal(adj$sets, list(c("Strength")), ignore_attr = TRUE)
  expect_setequal(names(adj$avoid), c("Metabolic", "Starting"))
  expect_match(adj$avoid[["Metabolic"]], "mediator")
  expect_match(adj$avoid[["Starting"]], "collider")
})

test_that("asset_rope gives the three verdicts on simulated draws", {
  set.seed(1)
  b <- rnorm(4000, -1.9, 0.3)
  r <- asset_rope(b, rope = c(1, 2, 3))
  expect_equal(r$verdict, c("Reject equivalence", "Undecided", "Accept equivalence"))
})

test_that("asset_summarise reports the median and HDI", {
  set.seed(1)
  s <- asset_summarise(rnorm(4000, 2, 0.5), "x")
  expect_equal(s$median, 2, tolerance = 0.05)
  expect_lt(s$hdi_low, s$hdi_high)
})

test_that("demos that do not need fits run", {
  expect_s3_class(asset_demo_adjustment(), "data.frame")
  expect_s3_class(asset_explore(football_load, "game_day_cmj", "training_load",
                                cluster = "team_id"), "patchwork")
})

test_that("shipped fits are listed and found", {
  skip_if(length(asset_fit()) == 0, "fits not installed")
  expect_true(all(c("cmj_model", "stress_model", "cmj_prior", "stress_prior",
                    "cmj_pooled", "cmj_ri", "cmj_mundlak") %in% asset_fit()))
  expect_error(asset_fit("nope"), "No shipped fit")
})
