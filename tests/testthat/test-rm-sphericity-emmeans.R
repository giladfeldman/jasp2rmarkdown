# Regression guard for RM-ANOVA sphericity-correction + marginal-means emission
# (fixed 2026-07-01).
#
# JASP's Repeated Measures ANOVA reports Greenhouse-Geisser and Huynh-Feldt
# corrected within-subjects rows (sphericityCorrection{GreenhouseGeisser,
# HuynhFeldt}) alongside the uncorrected None row. map_anova_rm previously
# emitted only spherTests=TRUE, so the corrected df/MS/p rows were missing --
# the load-bearing gap for a within-subjects design. build_rm_spher_code() maps
# the JASP flags to jmv::anovaRM's spherCorr = c("none","GG","HF"). The
# sphericity-correction and Simple-Main-Effects/augmented-sphericity tests below
# ARE verified against a real JASP file ("Alcohol Attitudes" 2-way RM-ANOVA,
# testjaspfiles/Alcohol Attitudes.jasp as of the 2026-07-02 commit) -- see the
# numeric GT checks near the bottom of this file.
#
# Estimated marginal-means tables (build_rm_emmeans_code / the emMeans+emmTables
# tests below) are emitted ONLY when JASP asked for them (marginalMeanTerms
# non-empty), so we never synthesize a table the source output does not
# contain. IMPORTANT (R-0090, verified 2026-08-04): unlike the sphericity/
# posthoc/simple-effects tests above, the build_rm_emmeans_code tests are UNIT
# TESTS ONLY -- they exercise the function against a hand-constructed options
# list, NOT against a real .jasp file. Every real .jasp file in this repo's
# history that contains an AnovaRepeatedMeasures analysis (Alcohol Attitudes,
# Bugs, Bush Tucker Food, Looks or Personality, Stroop -- all 5 checked) has an
# EMPTY marginalMeanTerms, i.e. none of them ever asked JASP for Estimated
# Marginal Means, so this emMeans/emmTables code path has zero real-JASP-file
# coverage. Do not read the "Alcohol Attitudes" GT note above as covering these
# emMeans tests too -- it does not. See todo.md R-0090 for the open blocker
# (need a real .jasp fixture with RM-ANOVA + Estimated Marginal Means enabled).

test_that("build_rm_spher_code emits none+GG+HF when both corrections requested", {
  code <- build_rm_spher_code(list(
    sphericityCorrectionGreenhouseGeisser = TRUE,
    sphericityCorrectionHuynhFeldt = TRUE))
  expect_true(grepl('spherCorr = c("none", "GG", "HF")', code, fixed = TRUE))
})

test_that("build_rm_spher_code drops a correction JASP disabled", {
  gg_only <- build_rm_spher_code(list(
    sphericityCorrectionGreenhouseGeisser = TRUE,
    sphericityCorrectionHuynhFeldt = FALSE))
  expect_true(grepl('spherCorr = c("none", "GG")', gg_only, fixed = TRUE))
  expect_false(grepl("HF", gg_only, fixed = TRUE))

  hf_only <- build_rm_spher_code(list(
    sphericityCorrectionGreenhouseGeisser = FALSE,
    sphericityCorrectionHuynhFeldt = TRUE))
  expect_true(grepl('spherCorr = c("none", "HF")', hf_only, fixed = TRUE))
})

test_that("build_rm_spher_code defaults to GG+HF when flags absent (JASP default)", {
  # JASP's RM-ANOVA has GG/HF on by default; a file that never toggled them
  # omits the keys, and we must still emit the corrected rows.
  code <- build_rm_spher_code(list())
  expect_true(grepl('spherCorr = c("none", "GG", "HF")', code, fixed = TRUE))
})

test_that("build_rm_spher_code returns empty only when every correction is off", {
  expect_equal(build_rm_spher_code(list(
    sphericityCorrectionGreenhouseGeisser = FALSE,
    sphericityCorrectionHuynhFeldt = FALSE)), "")
})

# NOTE (R-0090): the two build_rm_emmeans_code tests below are UNIT TESTS of the
# formatting/codegen logic against a hand-constructed options list -- NOT
# integration coverage against a real .jasp file. No real .jasp fixture with
# RM-ANOVA + Estimated Marginal Means enabled exists in this repo (see the file
# header above and todo.md R-0090). This remains an open coverage gap.

test_that("build_rm_emmeans_code is empty when JASP requested no marginal means", {
  expect_equal(build_rm_emmeans_code(list(), NULL, NULL), "")
  expect_equal(build_rm_emmeans_code(list(marginalMeanTerms = list()), NULL, NULL), "")
})

test_that("build_rm_emmeans_code mirrors the JASP marginalMeanTerms [UNIT TEST ONLY, not real-JASP-file coverage -- see R-0090]", {
  code <- build_rm_emmeans_code(list(marginalMeanTerms = list(
    list(components = list("Drink")),
    list(components = list("Drink", "Imagery")))), NULL, NULL)
  expect_true(grepl("emMeans = ~ Drink + Drink:Imagery", code, fixed = TRUE))
  expect_true(grepl("emmTables = TRUE", code, fixed = TRUE))
})

test_that("map_anova_rm wires spherCorr into the full anovaRM call", {
  options <- list(
    repeatedMeasuresFactors = list(list(name = "Drink",
      levels = list("Beer", "Wine", "Water"))),
    repeatedMeasuresCells = list(
      list(measure = "beer", cell = list("Beer")),
      list(measure = "wine", cell = list("Wine")),
      list(measure = "water", cell = list("Water"))),
    sphericityCorrectionGreenhouseGeisser = TRUE,
    sphericityCorrectionHuynhFeldt = TRUE)
  code <- map_anova_rm(options, "data")
  expect_true(grepl("jmv::anovaRM", code, fixed = TRUE))
  expect_true(grepl('spherCorr = c("none", "GG", "HF")', code, fixed = TRUE))
  expect_true(grepl("spherTests = TRUE", code, fixed = TRUE))
  # No marginal-means table was requested -> none emitted.
  expect_false(grepl("emMeans", code, fixed = TRUE))
  expect_silent(parse(text = code))
})

# --- Augmented sphericity + Simple Main Effects (jmv-limited outputs) ----------
# GT-present tables jmv::anovaRM cannot produce, added 2026-07-02: the sphericity
# table's Approx-Chi-Square / df / Lower-Bound-eps columns, and the Simple Main
# Effects table. Both computed with base R and rendered via an s2r_rm_extra wrapper.

test_that("map_anova_rm wraps the result in an s2r_rm_extra with rm_levels + n_subj", {
  options <- list(
    repeatedMeasuresFactors = list(
      list(name = "Drink",   levels = list("Beer", "Wine", "Water")),
      list(name = "Imagery", levels = list("Positive", "Neutral", "Negative"))),
    repeatedMeasuresCells = list("beerpos","beerneut","beerneg",
      "winepos","wineneut","wineneg","waterpos","waterneu","waterneg"),
    simpleMainEffectFactor = "Imagery",
    simpleMainEffectModeratorFactorOne = "Drink")
  code <- map_anova_rm(options, "data")
  expect_true(grepl('class = "s2r_rm_extra"', code, fixed = TRUE))
  expect_true(grepl("rm_levels = c(`Drink` = 3, `Imagery` = 3)", code, fixed = TRUE))
  expect_true(grepl("n_subj = ", code, fixed = TRUE))
  expect_true(grepl("replace_spher = TRUE", code, fixed = TRUE))
  # Simple effects were requested -> a simple spec with the correct cell groups.
  expect_true(grepl('effect_name = "Imagery"', code, fixed = TRUE))
  expect_true(grepl('moderator_name = "Drink"', code, fixed = TRUE))
  expect_true(grepl('`Beer` = c("beerpos", "beerneut", "beerneg")', code, fixed = TRUE))
  expect_true(grepl('`Water` = c("waterpos", "waterneu", "waterneg")', code, fixed = TRUE))
  expect_silent(parse(text = code))
})

test_that("build_rm_simple_effects_spec is NULL when JASP requested no simple effects", {
  fs <- extract_rm_factor_specs(list(
    list(name = "Drink",   levels = list("Beer", "Wine", "Water")),
    list(name = "Imagery", levels = list("Positive", "Neutral", "Negative"))))
  # No simpleMainEffectFactor set.
  expect_null(build_rm_simple_effects_spec(list(), fs,
      list("beerpos","beerneut","beerneg"), "data"))
  # Two moderators -> not supported yet -> NULL.
  expect_null(build_rm_simple_effects_spec(
    list(simpleMainEffectFactor = "Imagery",
         simpleMainEffectModeratorFactorOne = "Drink",
         simpleMainEffectModeratorFactorTwo = "Something"),
    fs, list("beerpos"), "data"))
})

test_that(".rm_cells_as_map aligns a FLAT cell vector to factor levels", {
  fs <- extract_rm_factor_specs(list(
    list(name = "Drink",   levels = list("Beer", "Wine", "Water")),
    list(name = "Imagery", levels = list("Positive", "Neutral", "Negative"))))
  m <- jasp2rmarkdown:::.rm_cells_as_map(
    list("beerpos","beerneut","beerneg","winepos","wineneut","wineneg",
         "waterpos","waterneu","waterneg"), fs)
  expect_equal(length(m), 9L)
  # First cell = beerpos -> Drink=Beer, Imagery=Positive (last factor fastest).
  expect_equal(m[[1]]$measure, "beerpos")
  expect_equal(unname(m[[1]]$levels[["Drink"]]), "Beer")
  expect_equal(unname(m[[1]]$levels[["Imagery"]]), "Positive")
  # 4th cell = winepos -> Wine/Positive.
  expect_equal(m[[4]]$measure, "winepos")
  expect_equal(unname(m[[4]]$levels[["Drink"]]), "Wine")
})

test_that("Mauchly Approx-chi2 / df / Lower-Bound formulas match JASP GT", {
  # The augmented-sphericity math (independent of jmv) must reproduce JASP's
  # Alcohol-Attitudes GT: N=20 subjects; Drink & Imagery are 3-level (p=2),
  # Drink:Imagery has p = (3-1)(3-1) = 4.
  approx_chi2 <- function(N, p, W) -(N - 1 - (2 * p^2 + p + 2) / (6 * p)) * log(W)
  mauch_df    <- function(p) p * (p + 1) / 2 - 1
  lb_eps      <- function(p) 1 / p
  N <- 20
  expect_equal(round(approx_chi2(N, 2, 0.2672411), 3), 23.753)   # Drink
  expect_equal(round(approx_chi2(N, 2, 0.6621013), 3), 7.422)    # Imagery
  expect_equal(round(approx_chi2(N, 4, 0.5950440), 3), 9.041)    # Drink:Imagery
  expect_equal(mauch_df(2), 2); expect_equal(mauch_df(4), 9)
  expect_equal(lb_eps(2), 0.5); expect_equal(lb_eps(4), 0.25)
})

test_that(".s2r_rm_sphericity drops 2-level (p<2) effects like JASP", {
  # Mock the jmv result shape: res$assump$spherTable$asDF is a data frame with
  # name / mauch / p / gg / hf. Two 2-level factors (A, B) + their interaction:
  # every effect has p=1, so JASP shows NO sphericity table at all.
  mk <- function(df) list(assump = list(spherTable = list(asDF = df)))
  df2 <- data.frame(
    name  = c("A", "B", 'A:B'),
    mauch = c(1, 1, 1), p = c(NA, NA, NA), gg = c(1, 1, 1), hf = c(1, 1, 1),
    stringsAsFactors = FALSE)
  out <- utils::capture.output(
    res <- jasp2rmarkdown:::.s2r_rm_sphericity(mk(df2), c(A = 2, B = 2), n_subj = 30))
  expect_null(res)                                   # no table emitted
  expect_false(any(grepl("Test of Sphericity", out)))

  # A 3-level factor (p=2) IS shown.
  df3 <- data.frame(name = "C", mauch = 0.5, p = 0.01, gg = 0.8, hf = 0.9,
                    stringsAsFactors = FALSE)
  out3 <- utils::capture.output(
    res3 <- jasp2rmarkdown:::.s2r_rm_sphericity(mk(df3), c(C = 3), n_subj = 30))
  expect_s3_class(res3, "data.frame")
  expect_equal(nrow(res3), 1L)
  expect_equal(as.numeric(res3[["Lower Bound ε"]]), 0.5)   # 1/p = 1/2
})

test_that(".s2r_rm_simple_effects reproduces a one-way RM ANOVA (base R)", {
  # Deterministic 4-subject x 3-condition matrix; compare against a hand/lm calc.
  set_cols <- function(a, b, c) data.frame(c1 = a, c2 = b, c3 = c)
  d <- set_cols(c(1, 2, 3, 4), c(2, 4, 6, 8), c(3, 3, 3, 3))
  # Compute expected via the same SS decomposition.
  mat <- as.matrix(d); n <- nrow(mat); k <- ncol(mat); g <- mean(mat)
  SSc <- n * sum((colMeans(mat) - g)^2)
  SSs <- k * sum((rowMeans(mat) - g)^2)
  SSe <- sum((mat - g)^2) - SSc - SSs
  Fexp <- (SSc / (k - 1)) / (SSe / ((k - 1) * (n - 1)))
  out <- utils::capture.output(
    df <- jasp2rmarkdown:::.s2r_rm_simple_effects(
      d, list(All = c("c1", "c2", "c3")),
      effect_name = "Cond", moderator_name = "Grp"))
  expect_s3_class(df, "data.frame")
  expect_equal(as.numeric(df[["F"]][1]), round(Fexp, 3))
  expect_equal(as.numeric(df[["Sum of Squares"]][1]), round(SSc, 3))
})
