# tests/testthat/test-mapper.R
# Comprehensive tests for map_analysis() and related functions

# --- map_analysis(): explicit function mappings ---

test_that("map_analysis maps Descriptives to jaspDescriptives", {
  obj <- list(name = "Descriptives", options = list(variables = list("var1")))
  code <- map_analysis(obj)
  expect_true(grepl("jaspDescriptives", code))
  expect_true(grepl("Descriptives", code))
})

test_that("map_analysis maps TTestIndependentSamples to jaspTTests", {
  obj <- list(name = "TTestIndependentSamples", options = list(variables = list("score"), groupingVariable = "group"))
  code <- map_analysis(obj)
  expect_true(grepl("jaspTTests", code))
  expect_true(grepl("TTestIndependentSamples", code))
})

test_that("map_analysis maps Anova to jaspAnova", {
  obj <- list(name = "Anova", options = list(dependent = "score", fixedFactors = list("group")))
  code <- map_analysis(obj)
  expect_true(grepl("jaspAnova", code))
})

test_that("map_analysis maps Correlation to jaspRegression", {
  obj <- list(name = "Correlation", options = list(variables = list("x", "y")))
  code <- map_analysis(obj)
  expect_true(grepl("jaspRegression", code))
})

test_that("map_analysis maps CorrelationBayesian to jaspRegression", {
  obj <- list(name = "CorrelationBayesian", options = list(variables = list("x", "y")))
  code <- map_analysis(obj)
  expect_true(grepl("jaspRegression", code))
})

test_that("map_analysis maps ClassicalMetaAnalysis to jaspMetaAnalysis", {
  obj <- list(name = "ClassicalMetaAnalysis", options = list(effectSize = "es"))
  code <- map_analysis(obj)
  expect_true(grepl("jaspMetaAnalysis", code))
})

test_that("map_analysis maps BayesianMetaAnalysis to jaspMetaAnalysis", {
  obj <- list(name = "BayesianMetaAnalysis", options = list(effectSize = "es"))
  code <- map_analysis(obj)
  expect_true(grepl("jaspMetaAnalysis", code))
})

test_that("map_analysis maps principalComponentAnalysis to jaspFactor", {
  obj <- list(name = "principalComponentAnalysis", options = list(variables = list("a", "b")))
  code <- map_analysis(obj)
  expect_true(grepl("jaspFactor", code))
})

test_that("map_analysis maps Reliability to jaspReliability", {
  obj <- list(name = "Reliability", options = list(variables = list("q1", "q2")))
  code <- map_analysis(obj)
  expect_true(grepl("jaspReliability", code))
})

test_that("map_analysis maps mlClusteringKMeans to jaspMachineLearning", {
  obj <- list(name = "mlClusteringKMeans", options = list(predictors = list("x", "y")))
  code <- map_analysis(obj)
  expect_true(grepl("jaspMachineLearning", code))
})

test_that("map_analysis maps BainAnovaBayesian to jaspBain", {
  obj <- list(name = "BainAnovaBayesian", options = list())
  code <- map_analysis(obj)
  expect_true(grepl("jaspBain", code))
})

# --- map_analysis(): heuristic fallback mappings ---

test_that("map_analysis heuristic maps TTest-containing names to jaspTTests", {
  obj <- list(name = "TTestPairedSamples", options = list())
  code <- map_analysis(obj)
  expect_true(grepl("jaspTTests", code))
})

test_that("map_analysis heuristic maps Regression-containing names to jaspRegression", {
  obj <- list(name = "LinearRegression", options = list())
  code <- map_analysis(obj)
  expect_true(grepl("jaspRegression", code))
})

test_that("map_analysis heuristic maps Frequencies-containing names to jaspFrequencies", {
  obj <- list(name = "ContingencyFrequencies", options = list())
  code <- map_analysis(obj)
  expect_true(grepl("jaspFrequencies", code))
})

test_that("map_analysis heuristic maps Binomial to jaspFrequencies", {
  obj <- list(name = "BinomialTest", options = list())
  code <- map_analysis(obj)
  expect_true(grepl("jaspFrequencies", code))
})

test_that("map_analysis heuristic maps Mixed-containing names correctly", {
  # "MixedModelAnova" matches "Anova" heuristic first (before "Mixed")
  obj <- list(name = "MixedModelAnova", options = list())
  code <- map_analysis(obj)
  expect_true(grepl("jaspAnova", code))

  # A name with "Mixed" but not "Anova" should map to jaspMixedModels
  obj2 <- list(name = "MixedModelsSomething", options = list())
  code2 <- map_analysis(obj2)
  expect_true(grepl("jaspMixedModels", code2))
})

test_that("map_analysis heuristic maps Sem-containing names to jaspSem", {
  obj <- list(name = "SemAnalysis", options = list())
  code <- map_analysis(obj)
  expect_true(grepl("jaspSem", code))
})

test_that("map_analysis heuristic maps Audit-containing names to jaspAudit", {
  obj <- list(name = "AuditSampling", options = list())
  code <- map_analysis(obj)
  expect_true(grepl("jaspAudit", code))
})

test_that("map_analysis heuristic maps Circular-containing names to jaspCircular", {
  obj <- list(name = "CircularStatistics", options = list())
  code <- map_analysis(obj)
  expect_true(grepl("jaspCircular", code))
})

# --- map_analysis(): unknown analysis falls back to jaspBase ---

test_that("map_analysis falls back to jaspBase for unknown analysis", {
  obj <- list(name = "SomeCompletelyNewAnalysis", options = list(x = 1))
  code <- map_analysis(obj)
  expect_true(grepl("jaspBase", code))
  expect_true(grepl("SomeCompletelyNewAnalysis", code))
})

# --- map_analysis(): output structure ---

test_that("map_analysis produces code with function existence check", {
  obj <- list(name = "Descriptives", options = list(variables = list("x")))
  code <- map_analysis(obj)
  expect_true(grepl("exists\\(", code))
  expect_true(grepl("asNamespace", code))
})

test_that("map_analysis produces code with tryCatch error handling", {
  obj <- list(name = "Descriptives", options = list(variables = list("x")))
  code <- map_analysis(obj)
  expect_true(grepl("tryCatch", code))
  expect_true(grepl("error = function\\(e\\)", code))
})

test_that("map_analysis includes filtered_options logic", {
  obj <- list(name = "Descriptives", options = list(variables = list("x"), splitby = "g"))
  code <- map_analysis(obj)
  expect_true(grepl("filtered_options", code))
  expect_true(grepl("valid_args", code))
})

test_that("map_analysis respects custom dataset_name", {
  obj <- list(name = "Descriptives", options = list(variables = list("x")))
  code <- map_analysis(obj, dataset_name = "my_data")
  expect_true(grepl("my_data", code))
})

# --- map_analysis(): options serialization ---

test_that("map_analysis serializes string options correctly", {
  obj <- list(name = "Descriptives", options = list(splitby = "group"))
  code <- map_analysis(obj)
  expect_true(grepl('"group"', code))
})

test_that("map_analysis serializes logical options correctly", {
  obj <- list(name = "Descriptives", options = list(meanEnabled = TRUE))
  code <- map_analysis(obj)
  expect_true(grepl("TRUE", code))
})

test_that("map_analysis serializes numeric options correctly", {
  obj <- list(name = "Descriptives", options = list(percentileValues = 95))
  code <- map_analysis(obj)
  expect_true(grepl("95", code))
})

test_that("map_analysis handles empty options", {
  obj <- list(name = "Descriptives", options = list())
  code <- map_analysis(obj)
  expect_true(grepl("list\\(\\)", code))
})

# --- list_to_r_code() ---

test_that("list_to_r_code handles empty list", {
  result <- jasp2rmarkdown:::list_to_r_code(list())
  expect_equal(result, "list()")
})

test_that("list_to_r_code handles named list", {
  result <- jasp2rmarkdown:::list_to_r_code(list(a = 1, b = "hello"))
  expect_true(grepl("a = 1", result))
  expect_true(grepl('b = "hello"', result))
})

test_that("list_to_r_code handles unnamed atomic vector", {
  result <- jasp2rmarkdown:::list_to_r_code(list("a", "b", "c"))
  expect_true(grepl("c\\(", result))
})

test_that("list_to_r_code handles nested lists", {
  result <- jasp2rmarkdown:::list_to_r_code(list(outer = list(inner = 42)))
  expect_true(grepl("inner = 42", result))
})

# --- val_to_r_code() ---

test_that("val_to_r_code handles NULL", {
  result <- jasp2rmarkdown:::val_to_r_code(NULL, 0)
  expect_equal(result, "NULL")
})

test_that("val_to_r_code handles single string", {
  result <- jasp2rmarkdown:::val_to_r_code("hello", 0)
  expect_equal(result, '"hello"')
})

test_that("val_to_r_code handles string vector", {
  result <- jasp2rmarkdown:::val_to_r_code(c("a", "b"), 0)
  expect_true(grepl('c\\("a", "b"\\)', result))
})

test_that("val_to_r_code handles single logical", {
  expect_equal(jasp2rmarkdown:::val_to_r_code(TRUE, 0), "TRUE")
  expect_equal(jasp2rmarkdown:::val_to_r_code(FALSE, 0), "FALSE")
})

test_that("val_to_r_code handles logical vector", {
  result <- jasp2rmarkdown:::val_to_r_code(c(TRUE, FALSE), 0)
  expect_true(grepl("c\\(TRUE, FALSE\\)", result))
})

test_that("val_to_r_code handles single numeric", {
  result <- jasp2rmarkdown:::val_to_r_code(42, 0)
  expect_equal(result, "42")
})

test_that("val_to_r_code handles numeric vector", {
  result <- jasp2rmarkdown:::val_to_r_code(c(1, 2, 3), 0)
  expect_true(grepl("c\\(1, 2, 3\\)", result))
})

test_that("val_to_r_code escapes quotes in strings", {
  result <- jasp2rmarkdown:::val_to_r_code('say "hello"', 0)
  expect_true(grepl('\\\\"', result))
})
