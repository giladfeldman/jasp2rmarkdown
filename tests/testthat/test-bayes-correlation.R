# Regression guard for the Bayesian-correlation prior + Pearson-r fix.
#
# JASP's default Bayesian Pearson correlation uses a stretched-beta prior with
# width kappa = 1 (== BayesFactor rscale "ultrawide" / 1). BayesFactor's own
# default rscale is "medium" (1/3), which produced a too-small BF (Anscombe
# x1~y1: 11.60 vs JASP's 22.90). JASP also reports the Pearson r next to the BF;
# the old codegen emitted only the BF.

test_that("Bayesian correlation codegen uses kappa=1 prior and emits Pearson r", {
  code <- map_correlation_bayesian(list(variables = list("x1", "y1")), "data")
  # JASP default prior (ultrawide / 1), NOT BayesFactor's medium default.
  expect_true(grepl("rscale = 1", code, fixed = TRUE))
  # Pearson r is computed and emitted alongside the BF.
  expect_true(grepl("stats::cor(", code, fixed = TRUE))
  expect_true(grepl("Pearson r =", code, fixed = TRUE))
  expect_true(grepl("correlationBF", code, fixed = TRUE))
})

test_that("Bayesian correlation honours an explicit JASP prior width when present", {
  code <- map_correlation_bayesian(
    list(variables = list("x1", "y1"), priorWidth = 0.5), "data")
  expect_true(grepl("rscale = 0.5", code, fixed = TRUE))
})
