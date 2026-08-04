# Regression guard for the missing-value reader fix.
#
# JASP encodes a MISSING numeric cell as the text string "nan" in the SQLite
# Column_*_DBL field. DBI::dbReadTable() coerced such mixed real/text columns
# lossily (text "nan" -> 0), silently turning missing into real zeros (wrong N,
# min, mean; flipped significance). read_sqlite_data() now reads each field
# through a typeof() guard so any non-numeric storage class -> SQL NULL -> R NA.

test_that("read_sqlite_data maps JASP 'nan' missing markers to NA, not 0", {
  skip_if_not_installed("DBI")
  skip_if_not_installed("RSQLite")

  tmp <- tempfile(fileext = ".sqlite")
  on.exit(unlink(tmp), add = TRUE)
  con <- DBI::dbConnect(RSQLite::SQLite(), tmp)
  DBI::dbExecute(con, "CREATE TABLE Columns (id INTEGER, name TEXT, columnType TEXT, colIdx INTEGER, dataSet INTEGER)")
  DBI::dbExecute(con, "INSERT INTO Columns VALUES (1,'Age','scale',0,1)")
  DBI::dbExecute(con, "CREATE TABLE Labels (columnId INTEGER, value INTEGER, label TEXT)")
  # NONE-affinity column so each cell keeps its own storage class (real / text),
  # exactly as JASP writes them.
  DBI::dbExecute(con, "CREATE TABLE DataSet_1 (Column_1_DBL)")
  DBI::dbExecute(con, "INSERT INTO DataSet_1 (Column_1_DBL) VALUES (18.0),(35.0),('nan'),(40.0)")
  DBI::dbDisconnect(con)

  df <- read_sqlite_data(tmp)
  expect_equal(nrow(df), 4L)
  expect_true("Age" %in% names(df))
  expect_true(is.na(df$Age[3]))                       # the 'nan' cell -> NA
  expect_equal(df$Age[c(1, 2, 4)], c(18, 35, 40))     # real values preserved
  expect_equal(min(df$Age, na.rm = TRUE), 18)         # NOT 0
  expect_equal(sum(is.na(df$Age)), 1L)
})
