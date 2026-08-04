# R-0009 (cross-project, ported from STATA2Rmarkdown's is_valid_r_ident):
# every variable name emitted as a BARE R identifier (formula term, data$var)
# must be a valid R identifier or be backtick-quoted. JASP already backtick-
# quotes names with special characters via q(), but its old test
# `grepl("[^A-Za-z0-9_.]", name)` missed names that are invalid for OTHER
# reasons — numeric-leading ("1abc") or dot-digit (".5") — which then slipped
# through UNQUOTED and produced an unparseable formula like `1abc ~ x`.
# q() now backtick-quotes whenever !is_valid_r_ident(name).

# --- is_valid_r_ident() unit behaviour -------------------------------------

test_that("is_valid_r_ident accepts ordinary R identifiers", {
  expect_true(is_valid_r_ident("Age"))
  expect_true(is_valid_r_ident("a.b"))
  expect_true(is_valid_r_ident("x_1"))
})

test_that("is_valid_r_ident rejects empty, NULL, multi-element, and bad-start names", {
  expect_false(is_valid_r_ident(""))
  expect_false(is_valid_r_ident(NULL))
  expect_false(is_valid_r_ident(c("a", "b")))
  expect_false(is_valid_r_ident("1abc"))
  expect_false(is_valid_r_ident(".5"))
})

# --- q() backtick-quoting --------------------------------------------------

test_that("q() leaves a valid identifier unquoted", {
  expect_equal(q("Age"), "Age")
  expect_equal(q("a.b"), "a.b")
})

test_that("q() backtick-quotes a name containing special characters (baseline preserved)", {
  expect_equal(q("my var"), "`my var`")
})

test_that("q() backtick-quotes a numeric-leading name (R-0009 gap)", {
  expect_equal(q("1abc"), "`1abc`")
})

test_that("q() backtick-quotes a dot-digit name (R-0009 gap)", {
  expect_equal(q(".5"), "`.5`")
})

# --- end-to-end: generated formula terms are safe --------------------------

test_that("build_formula_str with q()-wrapped numeric-leading names is backtick-safe", {
  f <- build_formula_str(q("1dep"), vapply(c("2pred"), q, character(1)))
  expect_equal(f, "`1dep` ~ `2pred`")
})
