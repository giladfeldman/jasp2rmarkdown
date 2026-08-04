# tests/testthat/test-pipeline.R
# End-to-end pipeline tests: parse -> map -> generate -> verify

test_that("full pipeline: extract -> read_analyses -> map -> verify structure", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  # Step 1: Extract
  temp_dir <- extract_jasp(jasp_file)
  expect_true(dir.exists(temp_dir))

  # Step 2: Read analyses
  analyses <- read_analyses(temp_dir)
  expect_true(is.list(analyses))
  expect_true(length(analyses) >= 1)

  # Step 3: Map each analysis
  for (i in seq_along(analyses)) {
    if (!is.null(analyses[[i]]$name)) {
      code <- map_analysis(analyses[[i]])
      expect_true(is.character(code))
      expect_true(nchar(code) > 0)
      # Each mapped analysis should have a package:: prefix
      expect_true(grepl("::", code))
    }
  }

  # Step 4: Read data
  data <- read_jasp_data(temp_dir)
  expect_true(is.null(data) || is.data.frame(data))

  unlink(temp_dir, recursive = TRUE)
})

test_that("full pipeline: generate_rmd produces complete document", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)

  # Verify complete document structure
  # 1. YAML header
  expect_equal(rmd[1], "---")
  yaml_end_positions <- which(rmd == "---")
  expect_true(length(yaml_end_positions) >= 2)

  # 2. Setup chunk exists
  setup_start <- grep("```\\{r setup", rmd)
  expect_true(length(setup_start) >= 1)

  # 3. Data loading exists
  data_chunks <- grep("```\\{r load-data", rmd)
  expect_true(length(data_chunks) >= 1)

  # 4. Analysis chunks exist
  analysis_chunks <- grep("```\\{r analysis-", rmd)
  expect_true(length(analysis_chunks) >= 1)

  # 5. All code chunks are properly closed.
  # Count fences on the WRITTEN document (the form knitr/pandoc actually parse),
  # not on the in-memory vector: the self-contained `s2r-helpers` chunk is a
  # single multi-line vector element whose closing fence is embedded mid-string,
  # so it would not appear as a standalone "^```$" vector element. After
  # writeLines() every fence is its own line and opens must equal closes.
  rmd_file_lines <- strsplit(paste(rmd, collapse = "\n"), "\n", fixed = TRUE)[[1]]
  chunk_opens <- grep("^```\\{r", rmd_file_lines)
  chunk_closes <- grep("^```$", rmd_file_lines)
  expect_equal(length(chunk_opens), length(chunk_closes))
})

test_that("pipeline preserves analysis names from JASP file", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  temp_dir <- extract_jasp(jasp_file)
  analyses <- read_analyses(temp_dir)

  # Get all analysis names
  analysis_names <- sapply(analyses, function(a) a$name)
  expect_true(length(analysis_names) >= 1)

  # Each name should be non-null and non-empty
  for (name in analysis_names) {
    expect_true(!is.null(name))
    expect_true(nchar(name) > 0)
  }

  unlink(temp_dir, recursive = TRUE)
})

test_that("pipeline: fix_options is applied during read_analyses", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  temp_dir <- extract_jasp(jasp_file)
  analyses <- read_analyses(temp_dir)

  # Options should not contain .meta after fix_options
  for (a in analyses) {
    if (!is.null(a$options)) {
      expect_null(a$options$.meta)
    }
  }

  unlink(temp_dir, recursive = TRUE)
})

test_that("pipeline: mapped analyses are wired to the dataset", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  temp_dir <- extract_jasp(jasp_file)
  analyses <- read_analyses(temp_dir)

  for (a in analyses) {
    if (!is.null(a$name)) {
      code <- map_analysis(a)
      # Each mapped analysis yields non-empty code referencing the `data` object.
      # (Error handling is no longer per-mapper: generate_rmd wraps every analysis
      # chunk in tryCatch — see test-rmd-generator.R — so the mapper output itself
      # is just the analysis call, wired to the dataset.)
      expect_true(is.character(code))
      expect_true(nchar(code) > 0)
      expect_true(grepl("data", code))
    }
  }

  unlink(temp_dir, recursive = TRUE)
})

test_that("pipeline: data extraction yields valid data frame", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  temp_dir <- extract_jasp(jasp_file)
  data <- read_jasp_data(temp_dir)

  if (!is.null(data)) {
    expect_s3_class(data, "data.frame")
    expect_true(nrow(data) > 0)
    expect_true(ncol(data) > 0)

    # Column names should be non-empty
    col_names <- names(data)
    expect_true(all(nchar(col_names) > 0))
  }

  unlink(temp_dir, recursive = TRUE)
})

test_that("pipeline: generate_rmd output can be written to file", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)

  # Write to temp file
  tmp_rmd <- tempfile(fileext = ".Rmd")
  writeLines(rmd, tmp_rmd)

  expect_true(file.exists(tmp_rmd))
  expect_true(file.info(tmp_rmd)$size > 0)

  # Re-read and verify
  content <- readLines(tmp_rmd)
  expect_true(length(content) > 50)
  expect_equal(content[1], "---")

  unlink(tmp_rmd)
})

test_that("pipeline: read_analyses handles missing analyses.json gracefully", {
  temp_dir <- tempfile(pattern = "empty_jasp_")
  dir.create(temp_dir)

  result <- read_analyses(temp_dir)

  # Should return error info or empty list, not crash
  expect_true(is.list(result))
  if (!is.null(result$error)) {
    expect_true(grepl("not found", result$error))
  }

  unlink(temp_dir, recursive = TRUE)
})

test_that("pipeline: read_jasp_data returns NULL for empty directory", {
  temp_dir <- tempfile(pattern = "empty_jasp_data_")
  dir.create(temp_dir)

  result <- read_jasp_data(temp_dir)
  expect_null(result)

  unlink(temp_dir, recursive = TRUE)
})

test_that("pipeline: extract_jasp errors on nonexistent file", {
  expect_error(extract_jasp("definitely_not_a_real_file.jasp"),
               regexp = "not found|No such file")
})
