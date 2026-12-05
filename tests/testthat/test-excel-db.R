source(testthat::test_path("..", "..", "R", "excel.R"))
source(testthat::test_path("..", "..", "R", "db.R"))

test_that("Excel dates are accepted as serial numbers, ISO text and UK text", {
  expect_equal(xl_date(c("46266", "2026-09-01", "01/09/2026", "nonsense")),
               as.Date(c("2026-09-01", "2026-09-01", "2026-09-01", NA)))
})

test_that("SQL is translated for Postgres only", {
  Sys.unsetenv("DB_HOST")
  expect_equal(db_sql("SELECT 1 WHERE a = ? AND b = ?"), "SELECT 1 WHERE a = ? AND b = ?")
  Sys.setenv(DB_HOST = "example")
  on.exit(Sys.unsetenv("DB_HOST"))
  expect_equal(db_sql("SELECT 1 WHERE a = ? AND b = ?"), "SELECT 1 WHERE a = $1 AND b = $2")
  expect_equal(db_sql("INSERT OR IGNORE INTO t (a) VALUES (?)"), "INSERT INTO t (a) VALUES ($1) ON CONFLICT DO NOTHING")
})

test_that("default holidays cover 2026-2028, once per date, on weekdays", {
  h <- default_holidays()
  expect_false(anyDuplicated(h$date) > 0)
  expect_true(all(as.integer(format(as.Date(h$date), "%u")) <= 5))   # substitute days keep them off weekends
  expect_equal(sum(substr(h$date, 1, 4) == "2028"), 8)
})
test_that("the Excel template has headers only, no sample rows", {
  f <- tempfile(fileext = ".xlsx")
  build_template(f)
  sheets <- setdiff(readxl::excel_sheets(f), "READ ME")
  expect_equal(length(sheets), 7)
  for (sh in sheets) expect_equal(nrow(readxl::read_excel(f, sheet = sh)), 0, info = sh)
  expect_equal(names(readxl::read_excel(f, sheet = "Projects")),
               c("ID", "Project title", "Project type", "Status", "PM", "PD", "Start date", "End date"))
})