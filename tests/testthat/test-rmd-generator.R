# tests/testthat/test-rmd-generator.R
# Comprehensive tests for JASP generate_rmd()
#
# DESIGN NOTE (2026-06-15): generate_rmd() was rewritten alongside the mapper
# (commit 7f07aa8) to produce a jmv-based, self-contained document. It no longer
# loads JASP-internal packages (library(jaspBase), load_if_exists(jaspTTests),
# the runWrappedAnalysis/jaspSyntax compatibility patches) nor embeds the
# original JASP index.html — that whole machinery existed to RUN JASP-internal
# analyses, which segfault outside JASP Desktop. The current document instead:
#   - loads jmv (+ conditional BayesFactor/metafor/lavaan/lme4/psych),
#   - has a "## Data Overview" section that read.csv()s data.csv,
#   - emits one results='asis' analysis chunk per analysis, each wrapped in
#     tryCatch + s2r_render_tables, with the jmv/standard-R code inside,
#   - uses theme: lumen, code_folding: hide.
# These tests assert that current contract.

test_that("generate_rmd returns character vector", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)
  expect_true(is.character(rmd))
  expect_true(length(rmd) > 10)
})

test_that("generate_rmd produces valid YAML header", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)

  # First line must be YAML delimiter
  expect_equal(rmd[1], "---")

  # Must contain title
  expect_true(any(grepl("^title:", rmd)))

  # Must contain output format
  expect_true(any(grepl("html_document", rmd)))

  # Must have closing YAML delimiter
  yaml_lines <- which(rmd == "---")
  expect_true(length(yaml_lines) >= 2)

  # Title should reference the filename
  expect_true(any(grepl("interrater_shrout_fleiss", rmd)))
})

test_that("generate_rmd includes setup chunk with knitr options", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)

  # Setup chunk
  expect_true(any(grepl("```\\{r setup", rmd)))
  expect_true(any(grepl("knitr::opts_chunk\\$set", rmd)))

  # Should load jmv (the rewrite uses jmv, not JASP-internal packages)
  expect_true(any(grepl("library\\(jmv\\)", rmd)))
})

test_that("generate_rmd includes data loading section", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)

  expect_true(any(grepl("Data Overview", rmd)))
  expect_true(any(grepl("read\\.csv", rmd)))
  expect_true(any(grepl("data\\.csv", rmd)))
})

test_that("generate_rmd creates code chunks for analyses", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)

  # Should have analysis code chunks
  analysis_chunks <- grep("```\\{r analysis-", rmd)
  expect_true(length(analysis_chunks) >= 1)

  # Each chunk should have error=TRUE

  expect_true(any(grepl("error=TRUE", rmd)))
})

test_that("generate_rmd wraps each analysis chunk in tryCatch error handling", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)

  # The rewrite guards each analysis with tryCatch + a printed "Analysis error:"
  # message (replacing the old if (!is.null(data)) / "Skipping" null-data guard),
  # so a failing analysis surfaces its error inline instead of aborting the knit.
  expect_true(any(grepl("tryCatch\\(\\{", rmd)))
  expect_true(any(grepl("\\*\\*Analysis error:\\*\\*", rmd)))
})

test_that("generate_rmd setup chunk sets error=TRUE so knitting never aborts", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)

  # The rewrite no longer injects JASP-internal compatibility patches
  # (runWrappedAnalysis / jaspSyntax) because it does not call JASP packages.
  # Resilience now comes from chunk-level error=TRUE + per-chunk tryCatch.
  expect_true(any(grepl("error = TRUE", rmd)))
  expect_false(any(grepl("runWrappedAnalysis", rmd)))
})

test_that("generate_rmd includes s2r table-rendering helpers chunk", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)

  # The rewrite embeds self-contained HTML table-rendering helpers instead of
  # the old "Original JASP Output" (index.html) benchmark section.
  expect_true(any(grepl("```\\{r s2r-helpers", rmd)))
  expect_true(any(grepl("s2r_render_tables", rmd)))
})

test_that("generate_rmd loads jmv and conditional analysis packages", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)

  # Replaces the old load_if_exists(jaspDescriptives/jaspTTests/jaspAnova) block.
  # jmv is always loaded; this fixture's Intraclass Correlation pulls in psych.
  expect_true(any(grepl("library\\(jmv\\)", rmd)))
  expect_false(any(grepl("load_if_exists", rmd)))
  expect_true(any(grepl("psych", rmd)))
})

test_that("generate_rmd includes toc and theme in YAML", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)

  expect_true(any(grepl("toc: true", rmd)))
  # The rewrite uses the lumen theme and hides folded code by default.
  expect_true(any(grepl("theme: lumen", rmd)))
  expect_true(any(grepl("code_folding: hide", rmd)))
})

test_that("generate_rmd errors on non-existent file", {
  expect_error(generate_rmd("nonexistent_file.jasp"),
               regexp = "not found|No such file|cannot open")
})

test_that("generate_rmd analysis sections have titles", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)

  # Sections should start with ## (level-2 headings)
  section_headings <- grep("^## ", rmd, value = TRUE)
  # At least Data Loading + at least one analysis
  expect_true(length(section_headings) >= 2)
})
