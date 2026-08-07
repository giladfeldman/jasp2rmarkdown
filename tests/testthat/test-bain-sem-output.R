# test-bain-sem-output.R — BainSemBayesian output parity with JASP.
#
# Found by the 2026-08-04 Sonnet canary audit on round-1/jasp/bainSem (the
# auditor executed the emitted models against the real sesamesim data):
#   1. JASP's bain SEM output includes a "Bayes Factor Matrix" (the pairwise
#      BF table, bain_result$BFmatrix). print.bain() never prints it, so
#      s2r_console(bain_result) alone loses that table for every analysis.
#   2. The emitted block's last expression was
#      s2r_console(summary(bain_result, ci = 0.95)), and s2r_console returns
#      invisible(x) — so the summary data.frame flowed into `.res` and
#      s2r_render_tables(.res) rendered the SAME coefficients table a second
#      time. The block must end with a NULL value.
# Both watched RED against the unfixed mapper.

make_bain_sem_code <- function() {
  map_fn <- getFromNamespace("map_bain_sem", "jasp2rmarkdown")
  options <- list(
    syntax = list(modelOriginal = "A =~ Ab + Al + Af + An + Ar + Ac"),
    model = "A=~Ab > A=~Al",
    factorStandardisation = "residualVariance"
  )
  map_fn(options, ds = "data")
}

test_that("bain SEM emits the Bayes Factor Matrix table", {
  code <- make_bain_sem_code()
  expect_match(code, "BFmatrix", fixed = TRUE)
  expect_match(code, "Bayes Factor Matrix", fixed = TRUE)
})

test_that("bain SEM block ends NULL so .res does not re-render the summary", {
  code <- make_bain_sem_code()
  # The double-render leak: s2r_console(summary(...)) as the last expression
  # returns the summary data.frame into .res. The fixed emission ends the
  # bain branch with an explicit invisible(NULL).
  expect_match(code, "invisible(NULL)", fixed = TRUE)
})

test_that("bain SEM coefficients render as a table with a derived SE column", {
  # 2026-08-04 Sonnet re-audit finding: JASP's Coefficients-for-Parameters
  # table shows N | Mean | SE | Lower | Upper, but summary.bain() has no SE
  # field and s2r_console() dumped it as plain text. bain's credible interval
  # is the normal approximation Estimate +/- z*SE, so SE recovers exactly
  # from the bounds (verified against the JASP gold: derived 0.0344 vs
  # displayed .034, 0.0247 vs .025). Watched RED against the unfixed mapper.
  code <- make_bain_sem_code()
  expect_match(code, "Coefficients for Parameters", fixed = TRUE)
  expect_match(code, "qnorm(0.975)", fixed = TRUE)
  expect_match(code, "s2r_render_tables(.bain_sum)", fixed = TRUE)
  expect_false(grepl("s2r_console(summary(bain_result", code, fixed = TRUE))
})
