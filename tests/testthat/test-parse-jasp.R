# tests/testthat/test-parse-jasp.R

test_that("extract_jasp extracts a .jasp file to temp directory", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  temp_dir <- extract_jasp(jasp_file)
  expect_true(dir.exists(temp_dir))

  # JASP files must contain analyses.json
  files <- list.files(temp_dir, recursive = TRUE)
  expect_true("analyses.json" %in% files)

  # Should contain either internal.sqlite or xdata.json
  has_data <- any(c("internal.sqlite", "xdata.json") %in% files)
  expect_true(has_data)

  unlink(temp_dir, recursive = TRUE)
})

test_that("read_analyses returns a list of analyses", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  temp_dir <- extract_jasp(jasp_file)
  analyses <- read_analyses(temp_dir)

  expect_true(is.list(analyses))
  # Should have at least one analysis
  expect_true(length(analyses) >= 1 || !is.null(analyses$error))

  # Each analysis should have a name
  if (length(analyses) > 0 && is.null(analyses$error)) {
    for (a in analyses) {
      expect_true(!is.null(a$name))
    }
  }

  unlink(temp_dir, recursive = TRUE)
})

test_that("read_jasp_data returns a data.frame or NULL", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  temp_dir <- extract_jasp(jasp_file)
  data <- read_jasp_data(temp_dir)

  # Should be either a data.frame or NULL

  expect_true(is.null(data) || is.data.frame(data))

  if (is.data.frame(data)) {
    expect_true(nrow(data) > 0)
    expect_true(ncol(data) > 0)
  }

  unlink(temp_dir, recursive = TRUE)
})

test_that("fix_options removes .meta and flattens types/value wrappers", {
  opts <- list(
    .meta = list(something = "ignore"),
    var1 = "test",
    var2 = list(types = list(), value = "actual_value"),
    var3 = 42
  )

  cleaned <- jasp2rmarkdown:::fix_options(opts)
  expect_null(cleaned$.meta)
  expect_equal(cleaned$var1, "test")
  expect_equal(cleaned$var2, "actual_value")
  expect_equal(cleaned$var3, 42)
})

test_that("map_analysis produces R code string", {
  # Current design emits jmv:: code (not JASP-internal jaspDescriptives) — see
  # the design note at the top of test-mapper.R.
  analysis_obj <- list(
    name = "Descriptives",
    options = list(
      variables = list("var1", "var2"),
      splitby = ""
    )
  )

  code <- map_analysis(analysis_obj)
  expect_true(is.character(code))
  expect_true(nchar(code) > 0)
  expect_true(grepl("jmv::descriptives", code))
  expect_true(grepl('vars = c\\("var1", "var2"\\)', code))
})

test_that("generate_rmd returns character vector of Rmd lines", {
  jasp_file <- system.file("testdata", "interrater_shrout_fleiss.jasp",
                           package = "jasp2rmarkdown")
  skip_if(jasp_file == "", "Test .jasp file not found in inst/testdata")

  rmd <- generate_rmd(jasp_file)
  expect_true(is.character(rmd))
  expect_true(length(rmd) > 10)

  # Should start with YAML header

  expect_equal(rmd[1], "---")
  expect_true(any(grepl("title:", rmd)))
  expect_true(any(grepl("```\\{r", rmd)))
})

test_that("load_function_map returns data.frame with expected columns", {
  map_df <- jasp2rmarkdown:::load_function_map()
  expect_true(is.data.frame(map_df))
  if (nrow(map_df) > 0) {
    expect_true("Package" %in% names(map_df))
    expect_true("Function" %in% names(map_df))
  }
})
