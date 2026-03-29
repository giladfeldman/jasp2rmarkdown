# tests/testthat/test-rmd-generator.R
# Comprehensive tests for JASP generate_rmd()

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

  # Should load jaspBase
  expect_true(any(grepl("library\\(jaspBase\\)", rmd)))
})

test_that("generate_rmd includes data loading section", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)

  expect_true(any(grepl("Data Loading", rmd)))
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

test_that("generate_rmd wraps analysis in null-data check", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)

  # Analyses should be guarded by null check
  expect_true(any(grepl("if \\(!is\\.null\\(data\\)\\)", rmd)))
  expect_true(any(grepl("Skipping analysis execution", rmd)))
})

test_that("generate_rmd includes JASP compatibility patches", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)

  # Should include runWrappedAnalysis patch
  expect_true(any(grepl("runWrappedAnalysis", rmd)))

  # Should include jaspSyntax compatibility
  expect_true(any(grepl("jaspSyntax", rmd)))
})

test_that("generate_rmd includes original JASP output section", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)

  expect_true(any(grepl("Original JASP Output", rmd)))
  expect_true(any(grepl("index\\.html", rmd)))
})

test_that("generate_rmd includes load_if_exists helpers for JASP packages", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)

  expect_true(any(grepl("load_if_exists", rmd)))
  expect_true(any(grepl("jaspDescriptives", rmd)))
  expect_true(any(grepl("jaspTTests", rmd)))
  expect_true(any(grepl("jaspAnova", rmd)))
})

test_that("generate_rmd includes toc and theme in YAML", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)

  expect_true(any(grepl("toc: true", rmd)))
  expect_true(any(grepl("theme: united", rmd)))
  expect_true(any(grepl("code_folding: show", rmd)))
  expect_true(any(grepl("code_download: true", rmd)))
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
