# test-robma-fallback-labelling.R — a substituted engine must SAY SO in the report.
#
# Found by the 2026-08-04 Sonnet canary audit on round-1/jasp/Acculturation:
# when RoBMA is unavailable or its fit fails, the mapper falls back to
# metaBMA::meta_bma() — a plain Bayesian model average with NO publication-bias
# component — but the only disclosure was a message(), which knitr swallows
# (message = FALSE in the setup chunk). The rendered page therefore showed a
# section headed "Robust Bayesian Meta-Analysis" carrying metaBMA numbers with
# nothing telling the reader a different method produced them (audit: pooled
# mean 0.251 / BF 2742.934 vs JASP's RoBMA-PSMA 0.102 / BF10 1.32).
#
# That is the portfolio "no unlabelled fallback" rule: fallbacks are fine,
# unlabelled ones are not — the report must record which engine actually ran.
# Watched RED against the unfixed mapper.

robma_code <- function() {
  map_fn <- getFromNamespace("map_robust_bayesian_meta", "jasp2rmarkdown")
  map_fn(list(effectSize = "ES", standardError = "SE"), ds = "data")
}

test_that("the metaBMA fallback announces itself in the RENDERED output, not just message()", {
  code <- robma_code()
  # The fallback branch must cat() a visible heading/notice — message() is
  # invisible under the generated setup chunk's message = FALSE.
  fallback <- sub("(?s)^.*?!robma_ok && requireNamespace\\('metaBMA'", "", code, perl = TRUE)
  expect_true(grepl("cat\\(", fallback),
              info = "metaBMA fallback branch emits no cat() — nothing reaches the page")
  expect_match(fallback, "metaBMA", fixed = TRUE)
  # And it must not present itself under the RoBMA-PSMA name.
  visible_headings <- regmatches(code, gregexpr("cat\\('##[^']*'", code))[[1]]
  fallback_headings <- grep("Robust Bayesian Meta-Analysis \\(RoBMA-PSMA\\)", visible_headings, value = TRUE)
  expect_length(fallback_headings, 1)  # only the genuine RoBMA branch may use that title
})

test_that("the genuine RoBMA branch still labels itself RoBMA-PSMA", {
  code <- robma_code()
  expect_match(code, "RoBMA-PSMA", fixed = TRUE)
  expect_match(code, "RoBMA::RoBMA", fixed = TRUE)
})

test_that("the generated RoBMA/metaBMA code is PARSEABLE R", {
  # Regression test for a defect found 2026-08-06 in the round-1 JASP corpus
  # item "Acculturation Mismatch and Intergenerational Cultural Conflict".
  #
  # The fallback disclosure line was emitted as
  #   cat('> comparable to JASP\'s RoBMA output. ...')
  # i.e. a backslash-escaped apostrophe inside a SINGLE-quoted R string. R
  # rejects that: "unexpected symbol" at the cat() line, so knitr rendered
  # "## Error in parse(text = input)" and the WHOLE analysis was lost.
  #
  # The sibling tests above check what the label SAYS but never that the code
  # RUNS, so a syntactically broken disclosure passed every one of them. Parse
  # the generated code and let R itself be the judge.
  code <- robma_code()
  expect_silent(parse(text = code))
  # parse() above is the real gate. Also assert the specific broken form is
  # gone: a BACKSLASH immediately before the apostrophe in "JASP's". Checking
  # for "JASP's" itself would be wrong — that is the CORRECT output now that
  # the surrounding string literal is double-quoted.
  expect_false(grepl("JASP\\\\+'s", code),
               info = "backslash-escaped apostrophe inside a single-quoted R string")
})
