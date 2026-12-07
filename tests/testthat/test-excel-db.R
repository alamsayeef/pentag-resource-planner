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
test_that("start-up checks the schema version: new and v2 databases pass, v1 and newer ones are refused", {
  skip_if_not_installed("RSQLite")
  old_wd <- setwd(normalizePath(testthat::test_path("..", "..")))
  old_db <- Sys.getenv("PENTAG_DB", unset = NA)
  on.exit({ db_close(); setwd(old_wd); if (is.na(old_db)) Sys.unsetenv("PENTAG_DB") else Sys.setenv(PENTAG_DB = old_db) })
  Sys.setenv(PENTAG_DB = tempfile(fileext = ".sqlite"))
  version <- function() db_read("SELECT value FROM app_config WHERE key = 'schema_version'")$value
  restart <- function() { db_close(); db_init() }

  db_init()
  expect_equal(version(), as.character(SCHEMA_VERSION))   # a new database is stamped
  expect_silent(restart())                                  # and starts again

  db_write("DELETE FROM app_config WHERE key = 'schema_version'")   # a v2 database from before the stamp existed
  restart()
  expect_equal(version(), as.character(SCHEMA_VERSION))

  db_write("DELETE FROM app_config WHERE key = 'schema_version'")   # a v1 database: no employee_fte table
  db_write("DROP TABLE employee_fte")
  expect_error(restart(), "older version")

  db_write("INSERT OR REPLACE INTO app_config (key, value) VALUES ('schema_version', '99')")
  expect_error(restart(), "newer version")
})