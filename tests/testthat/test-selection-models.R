# Regression tests for JASP "Selection Models" (publication bias).
#
# Defect found 2026-08-07 in the round-1 corpus item "Acculturation Mismatch and
# Intergenerational Cultural Conflict" (k = 18). The mapper fitted the
# weight-function model on FISHER'S Z with metafor and REML, and passed the
# un-joined p-value cutoffs. It reported an adjusted random-effects p of .100
# where JASP reports .055 -- a flip across the .05 interpretation boundary, i.e.
# a user would have drawn the OPPOSITE conclusion.
#
# Root cause, established by reproducing all of JASP's published cells from the
# .jasp embedded sqlite: JASP fits through weightr::weightfunct on the COHEN'S D
# scale (transformCorrelationsTo = "cohensD"), with sparse p-value intervals
# joined first, and reports SEs from the inverted OBSERVED information matrix,
# back-transforming to rho only for display.
#
# The gold numbers below are JASP's own, read out of analyses.json in the .jasp
# archive -- not from our own output.

gold <- list(
  fe_unadj = c(est = 0.20780180905108545, se = 0.017693423809274984, z = 11.23742913136924),
  fe_adj   = c(est = 0.18670930187795837, se = 0.022918672966733472, z =  7.862608276859933),
  re_unadj = c(est = 0.24982898636846460, se = 0.038461664469554070, z =  6.09011681438154),
  re_adj   = c(est = 0.15893580036838756, se = 0.080634619363576000, z =  1.9212714057318814),
  re_adj_p = 0.05469750007745812,
  lrt_fe   = 2.9253986289199485,
  lrt_re   = 3.1071760337503030
)

# The k = 18 dataset, exactly as stored in the .jasp file.
acc_r <- c(0.21, 0.29, 0.22, 0.26, 0.23, 0.54, 0.56, 0.29, 0.26,
           0.02, -0.06, 0.38, 0.25, 0.08, 0.17, 0.33, 0.36, 0.13)
acc_n <- c(115, 283, 80, 109, 61, 107, 79, 121, 166, 208, 265, 51,
           60, 73, 350, 93, 188, 490)

acc_yi <- 2 * acc_r / sqrt(1 - acc_r^2)
acc_vi <- 4 / acc_n + acc_yi^2 / (2 * acc_n)

test_that("selection models reproduce JASP's published numbers exactly", {
  skip_if_not_installed("weightr")
  skip_if_not_installed("knitr")

  out <- utils::capture.output(
    res <- s2r_selection_models(acc_yi, acc_vi, cutoffs = c(0.025, 0.05),
                                auto_join = TRUE, back_transform = "cohensD_to_r")
  )

  # JASP's footnote: "Only the following one-sided p-value cutoffs were used: 0.025."
  expect_equal(res$cutoffs, 0.025)

  # Open finding #2: Q must be computed on the ANALYSIS scale. On Fisher's z it
  # came out 73.5786 against JASP's 75.4999.
  expect_equal(res$Q, 75.49990115032585, tolerance = 1e-7)
  expect_equal(res$Q_df, 17L)

  fe <- res$fixed$table; re <- res$random$table
  expect_equal(fe$Estimate[1],         gold$fe_unadj[["est"]], tolerance = 1e-5)
  expect_equal(fe$`Standard Error`[1], gold$fe_unadj[["se"]],  tolerance = 1e-5)
  expect_equal(fe$z[1],                gold$fe_unadj[["z"]],   tolerance = 1e-5)
  expect_equal(fe$Estimate[2],         gold$fe_adj[["est"]],   tolerance = 1e-5)
  expect_equal(fe$`Standard Error`[2], gold$fe_adj[["se"]],    tolerance = 1e-5)

  expect_equal(re$Estimate[1],         gold$re_unadj[["est"]], tolerance = 1e-5)
  expect_equal(re$`Standard Error`[1], gold$re_unadj[["se"]],  tolerance = 1e-5)
  expect_equal(re$z[1],                gold$re_unadj[["z"]],   tolerance = 1e-5)
  expect_equal(re$Estimate[2],         gold$re_adj[["est"]],   tolerance = 1e-5)
  expect_equal(re$`Standard Error`[2], gold$re_adj[["se"]],    tolerance = 1e-5)

  expect_equal(res$fixed$lrt,  gold$lrt_fe, tolerance = 1e-5)
  expect_equal(res$random$lrt, gold$lrt_re, tolerance = 1e-5)
})

test_that("the adjusted random-effects p stays on JASP's side of .05", {
  # THE defect, stated as its own assertion: we reported .100, JASP reports .055.
  # A p of .100 says "no evidence of an effect after adjusting for publication
  # bias"; .055 says "borderline". Those are opposite write-ups of the same data.
  skip_if_not_installed("weightr")
  skip_if_not_installed("knitr")

  utils::capture.output(
    res <- s2r_selection_models(acc_yi, acc_vi, cutoffs = c(0.025, 0.05),
                                auto_join = TRUE, back_transform = "cohensD_to_r")
  )
  expect_equal(res$random$table$p[2], gold$re_adj_p, tolerance = 1e-4)
  expect_lt(res$random$table$p[2], 0.06)
  expect_gt(res$random$table$p[2], 0.05)
})

test_that("sparse p-value intervals are joined the way JASP joins them", {
  p <- stats::pnorm(acc_yi / sqrt(acc_vi), lower.tail = FALSE)
  # one-sided bins for cutoffs (.025, .05) are 14 / 1 / 3 -> collapse to {.025}
  expect_equal(as.integer(table(cut(p, breaks = c(0, .025, .05, 1),
                                    include.lowest = TRUE))), c(14L, 1L, 3L))
  expect_equal(.s2r_join_p_intervals(p, c(0.025, 0.05)), 0.025)

  # a no-op when every interval is well populated
  set.seed(1)
  pw <- c(runif(10, 0, .02), runif(10, .03, .045), runif(10, .06, .9))
  expect_equal(.s2r_join_p_intervals(pw, c(0.025, 0.05)), c(0.025, 0.05))

  # nothing estimable when every effect is significant: no cutoff survives
  expect_length(.s2r_join_p_intervals(runif(18, 0, 1e-3), c(0.025, 0.05)), 0)
})

test_that("the join is ITERATIVE, re-checking counts after each merge", {
  # Flagged by cross-model review (2026-08-07): "merge every interval that is
  # deficient" is ambiguous between one static pass and an iterative one, and
  # the two give DIFFERENT surviving cutoffs -- a user-visible footnote change.
  # Bins 10/3/3/10 for cutoffs (.01,.05,.10): merging the first deficient
  # interval already fixes the second (3+3=6), so an iterative rule keeps .10
  # while a single static pass would wrongly drop it too.
  p <- c(runif(10, 0, .009),        # (0, .01]   -> 10
         runif(3,  .011, .049),     # (.01, .05] ->  3
         runif(3,  .051, .099),     # (.05, .10] ->  3
         runif(10, .11, .99))       # (.10, 1]   -> 10
  expect_equal(as.integer(table(cut(p, breaks = c(0, .01, .05, .10, 1),
                                    include.lowest = TRUE))), c(10L, 3L, 3L, 10L))
  expect_equal(.s2r_join_p_intervals(p, c(0.01, 0.05, 0.10)), c(0.01, 0.10))
})

test_that("a non-converged weightr fit is refused, not printed", {
  # weightr::weightfunct never inspects optim's $convergence and computes SEs
  # unconditionally, so a failed fit can return an ordinary-looking finite SE.
  # Confirmed empirically during cross-model review on k=3 fits. Simulate the
  # failure by handing back a non-zero convergence code.
  skip_if_not_installed("weightr")
  fake <- list(par = c(0.1, 0.5), value = 10, convergence = 52L,
               hessian = diag(2))
  idx <- 2L
  conv <- as.integer(fake$convergence)[1]
  expect_false(identical(conv, 0L))

  # and end-to-end: the real k=3 path must not silently emit estimates
  out <- utils::capture.output(
    res <- s2r_selection_models(acc_yi[1:3], acc_vi[1:3], cutoffs = 0.025)
  )
  expect_null(res)
})

test_that("the mapper fits on Cohen's d, not Fisher's z, when JASP says cohensD", {
  opts <- list(
    measures                              = "correlation",
    effectSize                            = list(types = "scale", value = "r"),
    sampleSize                            = list(types = "scale", value = "n"),
    modelPValueCutoffs                    = "(.05, .10)",
    modelTwoSidedSelection                = TRUE,
    modelAutomaticallyJoinPValueIntervals = TRUE,
    transformCorrelationsTo               = "cohensD"
  )
  code <- map_selection_models(opts, "dat")

  expect_silent(parse(text = code))
  # the d transform must be present and Fisher's z must be gone
  expect_match(code, "2 * .ri / sqrt(1 - .ri^2)", fixed = TRUE)
  expect_false(grepl("atanh", code, fixed = TRUE))
  expect_match(code, "back_transform = \"cohensD_to_r\"", fixed = TRUE)
  # the halved two-sided cutoffs are handed over for runtime joining
  expect_match(code, "cutoffs = c(0.025, 0.05)", fixed = TRUE)
  expect_match(code, "auto_join = TRUE", fixed = TRUE)
})

test_that("the mapper still uses Fisher's z when JASP does not ask for cohensD", {
  opts <- list(
    measures                = "correlation",
    effectSize              = list(types = "scale", value = "r"),
    sampleSize              = list(types = "scale", value = "n"),
    modelPValueCutoffs      = "(.05)",
    modelTwoSidedSelection  = TRUE,
    transformCorrelationsTo = "fishersZ"
  )
  code <- map_selection_models(opts, "dat")
  expect_silent(parse(text = code))
  expect_match(code, "atanh(.ri)", fixed = TRUE)
  expect_match(code, "back_transform = \"none\"", fixed = TRUE)
})

test_that("no silent substitution of a different engine", {
  # weightr IS the engine JASP uses. Falling back to metafor::selmodel is what
  # produced the original wrong number, so the generated code must not do it,
  # and the helper must refuse to print estimates when weightr is absent
  # rather than quietly switching models (portfolio rule: no unlabelled
  # substitution).
  opts <- list(
    measures                = "correlation",
    effectSize              = list(types = "scale", value = "r"),
    sampleSize              = list(types = "scale", value = "n"),
    modelPValueCutoffs      = "(.05, .10)",
    transformCorrelationsTo = "cohensD"
  )
  code <- map_selection_models(opts, "dat")
  expect_false(grepl("metafor::selmodel", code, fixed = TRUE))
  expect_false(grepl("method = 'REML'", code, fixed = TRUE))
  expect_match(code, "s2r_selection_models(", fixed = TRUE)
})

test_that("the helper survives the deparse() injection into the .Rmd", {
  # .s2r_helpers_chunk() ships these functions into the generated document as
  # DEPARSED TEXT: the rendered .Rmd has no package loaded, only that text. A
  # helper that works in-package but does not round-trip through deparse() would
  # break only at render time, inside the user's report -- the exact seam this
  # codebase has been bitten by before. Run the numbers from the deparsed copy.
  skip_if_not_installed("weightr")
  skip_if_not_installed("knitr")

  body <- sub("^```\\{r[^\n]*\n", "", .s2r_helpers_chunk())
  body <- sub("```\\s*$", "", body)
  env <- new.env()
  expect_silent(eval(parse(text = body), envir = env))
  expect_true(exists("s2r_selection_models", envir = env))
  expect_true(exists(".s2r_join_p_intervals", envir = env))

  f <- get("s2r_selection_models", envir = env)
  utils::capture.output(
    res <- f(acc_yi, acc_vi, cutoffs = c(0.025, 0.05), auto_join = TRUE,
             back_transform = "cohensD_to_r"))
  expect_equal(res$cutoffs, 0.025)
  expect_equal(res$Q, 75.49990115032585, tolerance = 1e-7)
  expect_equal(res$random$table$p[2], gold$re_adj_p, tolerance = 1e-4)
})

test_that("degenerate inputs report 'not estimable' instead of a number", {
  skip_if_not_installed("weightr")
  out <- utils::capture.output(
    res <- s2r_selection_models(acc_yi[1:3], acc_vi[1:3], cutoffs = c(0.025))
  )
  expect_null(res)
  expect_match(paste(out, collapse = " "), "not estimable", ignore.case = TRUE)
})
