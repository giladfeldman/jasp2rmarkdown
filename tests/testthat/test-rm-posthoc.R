# Regression guard for RM-ANOVA post-hoc emission.
#
# JASP's Repeated Measures ANOVA requests post-hoc tests via postHocTerms (each
# term is list(variable=list(x)) for a main effect or list(components=list(a,b))
# for an interaction) + a postHocCorrection* boolean flag. map_anova_rm previously
# emitted no postHoc args, so the "Post Hoc Tests" table JASP shows was absent.
# build_rm_posthoc_code() maps these to jmv::anovaRM's postHoc / postHocCorr.

test_that("build_rm_posthoc_code maps main-effect terms + Bonferroni", {
  code <- build_rm_posthoc_code(list(
    postHocTerms = list(list(variable = list("Imagery")), list(variable = list("Drink"))),
    postHocCorrectionBonferroni = TRUE))
  expect_true(grepl('postHoc = list("Imagery", "Drink")', code, fixed = TRUE))
  expect_true(grepl('postHocCorr = c("bonf")', code, fixed = TRUE))
})

test_that("build_rm_posthoc_code maps interaction terms (components) + Holm", {
  code <- build_rm_posthoc_code(list(
    postHocTerms = list(list(components = list("A", "B"))),
    postHocCorrectionHolm = TRUE))
  expect_true(grepl('postHoc = list(c("A", "B"))', code, fixed = TRUE))
  expect_true(grepl('postHocCorr = c("holm")', code, fixed = TRUE))
})

test_that("build_rm_posthoc_code is empty when no post-hoc requested", {
  expect_equal(build_rm_posthoc_code(list()), "")
  expect_equal(build_rm_posthoc_code(list(postHocTerms = list())), "")
})
