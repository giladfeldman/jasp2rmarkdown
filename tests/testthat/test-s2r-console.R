# Regression guard for the pandoc "error 64 / PandocParseError" crash on
# meta-analysis items (round-3: BCG, School Calendars, Recidivism, Fish).
#
# Root cause: raw model-summary console output — print(rma_model),
# print(summary(lm)), lavaan summary(fit), etc. — was written into a
# results='asis' chunk. metafor/lm summaries contain a bare "---" line (the
# "Signif. codes" separator); pandoc reads "---"…"---" as a YAML metadata block
# and fails parsing "Q(df=12) = …" / "estimate se zval …" as YAML keys -> exit 64.
#
# Fix: s2r_console() captures print() output into a fenced ``` code block, which
# neutralizes ---, #, *, < at once. These tests pin both the helper and the
# meta-analysis codegen so the raw print() pattern can't silently return.

test_that("s2r_console wraps console output in a fenced code block", {
  out <- capture.output(s2r_console(1:3))
  # At least one line is a code-fence delimiter, so nothing the object prints
  # (e.g. a bare '---') can be parsed by pandoc as a top-level YAML/HR delimiter.
  expect_true(any(grepl("^```", out)))
  # The printed values themselves survive (numbers preserved for GT matching).
  expect_true(any(grepl("1", out, fixed = TRUE)))
})

test_that(".s2r_helpers_chunk injects s2r_console into every generated Rmd", {
  helpers <- .s2r_helpers_chunk()
  expect_true(any(grepl("s2r_console <- function", helpers, fixed = TRUE)))
})

test_that("classical meta-analysis codegen fences the rma model (never raw print)", {
  opts <- list(effectSize = "computed effect size",
               effectSizeStandardError = "computed standard error",
               method = "Restricted ML")
  code <- map_meta_classical(opts, "data")
  expect_true(grepl("s2r_console(rma_model)", code, fixed = TRUE))
  expect_false(grepl("print(rma_model)", code, fixed = TRUE))
})
