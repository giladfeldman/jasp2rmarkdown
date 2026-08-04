# tests/testthat/test-knitr-error-hook.R
#
# R-0010 (cross-project capability transfer from JAMOVItoRmarkdown): the
# generated setup chunk installs a GLOBAL knitr error hook that downgrades
# KNOWN jmv/R compatibility errors (jmv attr mismatches, var() on a factor,
# missing variables, missing packages) to friendly HTML info-notes, so a single
# incompatible analysis does not make the whole knitted report look broken.
# UNKNOWN errors still surface (as a <pre><code> block).
#
# These tests pin:
#   1. the hook is present in the generated document,
#   2. the EXTRACTED setup chunk parses as valid R (escaping is correct),
#   3. the WRITTEN .Rmd lines are verbatim (catches over/under-escaping that
#      still parses but emits the wrong literal text),
#   4. the pre-existing setup-chunk lines are unchanged (no regression),
#   5. the hook is positioned inside the setup chunk, after
#      options(jmv.progress = FALSE) and before the closing fence.

# Helper: return the lines strictly BETWEEN the "```{r setup" fence and the next
# closing "```" fence (i.e. the R body of the setup chunk).
.extract_setup_chunk <- function(rmd) {
  open_idx <- grep("^```\\{r setup", rmd)
  testthat::expect_length(open_idx, 1)
  rest <- rmd[(open_idx + 1):length(rmd)]
  close_rel <- grep("^```\\s*$", rest)[1]
  testthat::expect_false(is.na(close_rel))
  rest[seq_len(close_rel - 1L)]
}

test_that("generated document installs the knitr error hook", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)

  # The hook registers a global knitr error handler.
  expect_true(any(grepl("knit_hooks$set(error", rmd, fixed = TRUE)))
  # It branches on a known-pattern vector and emits the alert-info note for
  # known errors / a <pre><code> block for unknown ones.
  expect_true(any(grepl("known_patterns", rmd, fixed = TRUE)))
  expect_true(any(grepl("alert alert-info", rmd, fixed = TRUE)))
  expect_true(any(grepl("<pre><code>", rmd, fixed = TRUE)))
  # A couple of the jmv-specific compatibility patterns must be present.
  expect_true(any(grepl("there is no package called", rmd, fixed = TRUE)))
  expect_true(any(grepl("not present in the dataset", rmd, fixed = TRUE)))
})

test_that("extracted setup chunk parses as valid R (escaping is correct)", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)
  body <- .extract_setup_chunk(rmd)

  # The setup chunk body (including the injected hook) must parse cleanly.
  expect_silent(parse(text = paste(body, collapse = "\n")))
  # And the hook is part of THIS chunk (not stray text elsewhere).
  expect_true(any(grepl("knit_hooks$set(error", body, fixed = TRUE)))
})

test_that("written .Rmd contains the hook verbatim and parses round-trip", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)

  # Round-trip through the filesystem, exactly as the converter writes output,
  # then re-read: this is the literal text a knit would see.
  tmp <- tempfile(fileext = ".Rmd")
  on.exit(unlink(tmp), add = TRUE)
  writeLines(rmd, tmp, useBytes = TRUE)
  written <- readLines(tmp, encoding = "UTF-8")

  # Verbatim escaped-pattern lines (these are the ones escaping can get wrong):
  # a regex pattern with escaped parens, and the info-note paste0 with escaped
  # double-quotes around the div class.
  expect_true(any(grepl('"attr\\\\(data, attributeName\\\\)"', written, fixed = TRUE)))
  expect_true(any(grepl('class=\\"alert alert-info\\"', written, fixed = TRUE)))

  # The written setup chunk must still parse (no escaping that survives R's
  # string literal but breaks the emitted text).
  open_idx <- grep("^```\\{r setup", written)
  rest <- written[(open_idx + 1):length(written)]
  close_rel <- grep("^```\\s*$", rest)[1]
  body <- rest[seq_len(close_rel - 1L)]
  expect_silent(parse(text = paste(body, collapse = "\n")))
})

test_that("pre-existing setup-chunk lines are preserved (no regression)", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)

  # The hook is ADDITIVE: none of the original setup lines may be lost.
  expect_true(any(grepl("knitr::opts_chunk$set(", rmd, fixed = TRUE)))
  expect_true(any(grepl("suppressWarnings(library(jmv))", rmd, fixed = TRUE)))
  expect_true(any(grepl("options(jmv.progress = FALSE)", rmd, fixed = TRUE)))
  # s2r helpers chunk and the rest of the document survive too.
  expect_true(any(grepl("```\\{r s2r-helpers", rmd)))
  expect_true(any(grepl("Data Overview", rmd)))
})

test_that("hook sits after options(jmv.progress) and before the chunk fence", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)
  body <- .extract_setup_chunk(rmd)

  opts_idx <- grep("options(jmv.progress = FALSE)", body, fixed = TRUE)[1]
  hook_idx <- grep("knit_hooks$set(error", body, fixed = TRUE)[1]
  expect_false(is.na(opts_idx))
  expect_false(is.na(hook_idx))
  # Injected AFTER the jmv.progress option, still inside the setup chunk body.
  expect_gt(hook_idx, opts_idx)
})
