# tests/testthat/test-mapper.R
# Comprehensive tests for map_analysis() and related functions
#
# DESIGN NOTE (2026-06-15): the mapper was deliberately rewritten (commit
# 7f07aa8 "Rewrite JASP converter: jmv + BayesFactor instead of JASP packages")
# to emit jmv:: / BayesFactor:: / standard-R code instead of JASP-internal
# package calls (jaspDescriptives, jaspTTests, ...), which segfault outside JASP
# Desktop. These tests now assert the CURRENT jmv-based contract. Two structural
# changes from the old design that these tests reflect:
#   1. There is no longer a name-substring HEURISTIC engine — only an explicit
#      dispatch table (+ case-insensitive + "pkg::"-strip lookup). Analyses with
#      no jmv/standard-R equivalent fall through to fallback_comment(), which
#      names the analysis and emits an informative "not yet mapped" message
#      (never a silent drop — see project CLAUDE.md).
#   2. map_analysis() returns the mapper's code directly; it no longer wraps it
#      in exists()/asNamespace()/filtered_options scaffolding (that was for
#      calling JASP-internal functions safely; jmv code needs no such guard).

# --- map_analysis(): explicit function mappings (current jmv contract) ---

test_that("map_analysis maps Descriptives to jmv::descriptives", {
  obj <- list(name = "Descriptives", options = list(variables = list("var1")))
  code <- map_analysis(obj)
  expect_true(grepl("jmv::descriptives", code))
  expect_true(grepl('vars = c\\("var1"\\)', code))
})

test_that("map_analysis maps TTestIndependentSamples to jmv::ttestIS", {
  obj <- list(name = "TTestIndependentSamples", options = list(variables = list("score"), groupingVariable = "group"))
  code <- map_analysis(obj)
  expect_true(grepl("jmv::ttestIS", code))
  expect_true(grepl('group = "group"', code))
})

test_that("map_analysis maps Anova to jmv::ANOVA", {
  obj <- list(name = "Anova", options = list(dependent = "score", fixedFactors = list("group")))
  code <- map_analysis(obj)
  expect_true(grepl("jmv::ANOVA", code))
  expect_true(grepl('dep = "score"', code))
})

test_that("map_analysis maps Correlation to jmv::corrMatrix", {
  obj <- list(name = "Correlation", options = list(variables = list("x", "y")))
  code <- map_analysis(obj)
  expect_true(grepl("jmv::corrMatrix", code))
})

test_that("map_analysis maps CorrelationBayesian to BayesFactor::correlationBF", {
  obj <- list(name = "CorrelationBayesian", options = list(variables = list("x", "y")))
  code <- map_analysis(obj)
  expect_true(grepl("BayesFactor::correlationBF", code))
})

test_that("map_analysis maps ClassicalMetaAnalysis to metafor::rma", {
  obj <- list(name = "ClassicalMetaAnalysis", options = list(effectSize = "es"))
  code <- map_analysis(obj)
  expect_true(grepl("metafor::rma", code))
})

test_that("map_analysis maps BayesianMetaAnalysis to metaBMA::meta_bma", {
  obj <- list(name = "BayesianMetaAnalysis", options = list(effectSize = "es"))
  code <- map_analysis(obj)
  expect_true(grepl("metaBMA::meta_bma", code))
})

test_that("map_analysis maps principalComponentAnalysis to jmv::pca", {
  obj <- list(name = "principalComponentAnalysis", options = list(variables = list("a", "b")))
  code <- map_analysis(obj)
  expect_true(grepl("jmv::pca", code))
})

test_that("map_analysis maps unidimensionalReliabilityFrequentist to jmv::reliability", {
  # The canonical JASP analysis name is unidimensionalReliabilityFrequentist;
  # the bare "Reliability" name used by the old heuristic has no jmv mapping
  # and now falls through to the informative fallback (covered separately).
  obj <- list(name = "unidimensionalReliabilityFrequentist", options = list(variables = list("q1", "q2")))
  code <- map_analysis(obj)
  expect_true(grepl("jmv::reliability", code))
})

test_that("map_analysis falls back informatively for unmapped Reliability alias", {
  # "Reliability" is not a real JASP analysis name and has no dispatch entry;
  # the rewrite dropped the old substring heuristic, so it now falls back.
  obj <- list(name = "Reliability", options = list(variables = list("q1", "q2")))
  code <- map_analysis(obj)
  expect_true(grepl("not yet mapped", code))
  expect_true(grepl("Reliability", code))
})

test_that("map_analysis falls back informatively for mlClusteringKMeans", {
  # Machine-learning clustering has no jmv/standard-R one-liner equivalent and
  # is intentionally unmapped; the fallback names the analysis (never dropped).
  obj <- list(name = "mlClusteringKMeans", options = list(predictors = list("x", "y")))
  code <- map_analysis(obj)
  expect_true(grepl("not yet mapped", code))
  expect_true(grepl("mlClusteringKMeans", code))
})

test_that("map_analysis maps BainAnovaBayesian via the Bain ANOVA mapper", {
  # BainAnovaBayesian dispatches to map_bain_anova. With no dependent/factors in
  # options it emits the mapper's informative missing-variables guard message
  # (the dispatch entry IS exercised — it is not the generic fallback).
  obj <- list(name = "BainAnovaBayesian", options = list())
  code <- map_analysis(obj)
  expect_true(grepl("Bain ANOVA: missing variables", code))
})

# --- map_analysis(): dispatch for real JASP names that the old heuristic faked ---
# These names used to be matched by a substring heuristic; the rewrite dispatches
# the CANONICAL JASP names explicitly to jmv/standard-R, and lets synthetic
# substring aliases fall through to the informative fallback.

test_that("map_analysis maps TTestPairedSamples to jmv::ttestPS", {
  obj <- list(name = "TTestPairedSamples",
              options = list(pairs = list(list("pre", "post"))))
  code <- map_analysis(obj)
  expect_true(grepl("jmv::ttestPS", code))
  expect_true(grepl('i1 = "pre"', code))

  # With no pairs supplied it emits the informative guard (not a silent drop).
  empty <- map_analysis(list(name = "TTestPairedSamples", options = list()))
  expect_true(grepl("no pairs specified", empty))
})

test_that("map_analysis maps RegressionLinear to jmv::linReg", {
  # The old substring heuristic is gone. The canonical JASP name RegressionLinear
  # IS dispatched (-> jmv::linReg); the synthetic "LinearRegression" alias the
  # old heuristic relied on now correctly falls through to the fallback.
  obj <- list(name = "RegressionLinear",
              options = list(dependent = "y", covariates = list("x1", "x2")))
  code <- map_analysis(obj)
  expect_true(grepl("jmv::linReg", code))
  # modelTest = TRUE is REQUIRED so jmv emits JASP's omnibus Model Fit F-test
  # (Regression-vs-Residual), not just the per-predictor `anova` decomposition.
  # Regression guard for Album Sales (omnibus F=129.50 was missing without it).
  expect_true(grepl("modelTest = TRUE", code, fixed = TRUE))

  alias <- list(name = "LinearRegression", options = list())
  alias_code <- map_analysis(alias)
  expect_true(grepl("not yet mapped", alias_code))
})

test_that("map_analysis maps ContingencyTables to jmv::contTables", {
  # Canonical JASP name is ContingencyTables (-> jmv::contTables). The synthetic
  # "ContingencyFrequencies" alias the old heuristic matched now falls back.
  obj <- list(name = "ContingencyTables",
              options = list(rows = list("r"), columns = list("c")))
  code <- map_analysis(obj)
  expect_true(grepl("jmv::contTables", code))

  alias <- list(name = "ContingencyFrequencies", options = list())
  expect_true(grepl("not yet mapped", map_analysis(alias)))
})

test_that("map_analysis maps BinomialTest to jmv::propTest2", {
  obj <- list(name = "BinomialTest", options = list(variables = list("v")))
  code <- map_analysis(obj)
  expect_true(grepl("jmv::propTest2", code))
})

test_that("map_analysis maps MixedModelsLMM to an lme4-guarded chunk", {
  # The old design used substring heuristics ("Anova" before "Mixed", a generic
  # "Mixed" -> jaspMixedModels). The rewrite maps the canonical mixed-model names
  # (MixedModelsLMM/GLMM) to an lme4 code skeleton; synthetic substring aliases
  # like "MixedModelAnova"/"MixedModelsSomething" now fall back informatively.
  obj <- list(name = "MixedModelsLMM", options = list(dependent = "y"))
  code <- map_analysis(obj)
  expect_true(grepl("lme4", code))

  expect_true(grepl("not yet mapped", map_analysis(list(name = "MixedModelAnova", options = list()))))
  expect_true(grepl("not yet mapped", map_analysis(list(name = "MixedModelsSomething", options = list()))))
})

test_that("map_analysis maps SEM to a lavaan-guarded chunk", {
  # Canonical JASP name is SEM (-> lavaan skeleton); the "SemAnalysis" alias the
  # old substring heuristic matched now falls back informatively.
  obj <- list(name = "SEM", options = list())
  code <- map_analysis(obj)
  expect_true(grepl("lavaan", code))

  expect_true(grepl("not yet mapped", map_analysis(list(name = "SemAnalysis", options = list()))))
})

test_that("map_analysis falls back informatively for Audit-named analyses", {
  # The rewrite has no jmv/standard-R equivalent for the old "Audit" heuristic
  # target; auditBayesian* names map to a message stub, and other Audit-named
  # analyses fall back. Either way the analysis name is preserved (never dropped).
  obj <- list(name = "AuditSampling", options = list())
  code <- map_analysis(obj)
  expect_true(grepl("not yet mapped", code))
  expect_true(grepl("AuditSampling", code))
})

test_that("map_analysis falls back informatively for Circular-named analyses", {
  # Circular statistics has no jmv/standard-R one-liner; the synthetic
  # "CircularStatistics" name (real JASP names are CircularStatistics*Tests)
  # falls through to the informative fallback rather than the old jaspCircular.
  obj <- list(name = "CircularStatistics", options = list())
  code <- map_analysis(obj)
  expect_true(grepl("not yet mapped", code))
  expect_true(grepl("CircularStatistics", code))
})

# --- map_analysis(): unknown analysis falls back to an informative comment ---

test_that("map_analysis falls back informatively for unknown analysis", {
  # The old design fell back to a jaspBase generic call; the rewrite emits an
  # informative fallback_comment() naming the analysis + a data str() preview,
  # so the unsupported analysis is never silently dropped (project CLAUDE.md).
  obj <- list(name = "SomeCompletelyNewAnalysis", options = list(x = 1))
  code <- map_analysis(obj)
  expect_true(grepl("not yet mapped", code))
  expect_true(grepl("SomeCompletelyNewAnalysis", code))
  expect_true(grepl("str\\(data\\)", code))
})

# --- map_analysis(): output structure (current jmv contract) ---

test_that("map_analysis emits a direct jmv:: call (no JASP-internal scaffolding)", {
  # The rewrite emits jmv code directly. It no longer wraps output in the old
  # exists()/asNamespace() guard that protected calls into JASP-internal
  # packages — jmv is a normal CRAN package and needs no such guard.
  obj <- list(name = "Descriptives", options = list(variables = list("x")))
  code <- map_analysis(obj)
  expect_true(grepl("jmv::descriptives", code))
  expect_false(grepl("asNamespace", code))
})

test_that("map_analysis Bayesian output includes tryCatch error handling", {
  # The Bayesian-correlation mapper guards each pair with tryCatch so one failed
  # pair doesn't abort the chunk. (Plain frequentist jmv calls need no wrapper —
  # the generator wraps every analysis chunk in its own tryCatch.)
  obj <- list(name = "CorrelationBayesian", options = list(variables = list("x", "y")))
  code <- map_analysis(obj)
  expect_true(grepl("tryCatch", code))
  expect_true(grepl("error = function\\(e\\)", code))
})

test_that("map_analysis maps known jmv options into the generated call", {
  # Replaces the old filtered_options/valid_args generic-serialization path
  # (removed in the rewrite). jmv mappers translate recognised JASP options into
  # the corresponding jmv argument — here frequencyTables -> freq = TRUE.
  obj <- list(name = "Descriptives",
              options = list(variables = list("x"), frequencyTables = TRUE))
  code <- map_analysis(obj)
  expect_true(grepl("freq = TRUE", code))
})

test_that("map_analysis respects custom dataset_name", {
  obj <- list(name = "Descriptives", options = list(variables = list("x")))
  code <- map_analysis(obj, dataset_name = "my_data")
  expect_true(grepl("my_data", code))
})

# --- map_analysis(): option-value serialization into generated jmv code ---

test_that("map_analysis serializes string options correctly", {
  # A string option flows into the jmv call as a quoted R string literal.
  obj <- list(name = "TTestIndependentSamples",
              options = list(variables = list("score"), groupingVariable = "group"))
  code <- map_analysis(obj)
  expect_true(grepl('group = "group"', code))
})

test_that("map_analysis serializes logical options correctly", {
  # A logical option maps to a bare TRUE/FALSE literal (not "TRUE").
  obj <- list(name = "Descriptives",
              options = list(variables = list("x"), skewness = TRUE))
  code <- map_analysis(obj)
  expect_true(grepl("skew = TRUE", code))
})

test_that("map_analysis serializes numeric options correctly", {
  # A numeric option flows in as an unquoted numeric literal.
  obj <- list(name = "TTestOneSample",
              options = list(variables = list("x"), testValue = 95))
  code <- map_analysis(obj)
  expect_true(grepl("testValue = 95", code))
})

test_that("map_analysis emits an informative guard for empty options", {
  # With no variables, a var-requiring analysis emits an informative guard
  # comment rather than the old empty list() serialization.
  obj <- list(name = "Descriptives", options = list())
  code <- map_analysis(obj)
  expect_true(grepl("no variables specified", code))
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

test_that("map_anova_bayesian coerces fixed factors to factor before anovaBF", {
  # Regression: anovaBF() aborts with "cannot be used with nonfactor independent
  # variables" when fixedFactors are stored numeric/character. The emitted code
  # must coerce each factor (indexed as a STRING, not a bare identifier) on a
  # plain data.frame copy, and must parse.
  out <- map_anova_bayesian(list(dependent = "postnumb",
                                 fixedFactors = list("site")), "data")
  expect_match(out, 'bf_data[["site"]] <- as.factor(bf_data[["site"]])', fixed = TRUE)
  expect_false(grepl("bf_data[[site]]", out, fixed = TRUE))  # not a bare ident
  expect_match(out, "anovaBF(postnumb ~ site", fixed = TRUE)
  expect_match(out, "data = bf_data", fixed = TRUE)
  expect_silent(parse(text = out))
  # multi-factor
  out2 <- map_anova_bayesian(list(dependent = "y",
                                  fixedFactors = list("a", "b")), "data")
  expect_match(out2, 'bf_data[["a"]] <- as.factor(bf_data[["a"]])', fixed = TRUE)
  expect_match(out2, 'bf_data[["b"]] <- as.factor(bf_data[["b"]])', fixed = TRUE)
  expect_silent(parse(text = out2))
})
