suppressMessages(library(shiny))
for (f in c("planning.R", "utils.R", "db.R", "repo.R", "excel.R")) source(testthat::test_path("..", "..", "R", f))

import_data <- function(second_title) {
  proj <- function(code, title) data.frame(code = code, title = title, type = "New type", status = "Ongoing",
                                           start = as.Date("2027-03-01"), end = as.Date("2027-04-01"), pm = "New Person", pd = NA_character_, stringsAsFactors = FALSE)
  list(roles = "New role", types = "New type",
       employees = data.frame(name = "New Person", primary_role = "New role", is_active = 1L, fte = 1, stringsAsFactors = FALSE),
       hours = data.frame(type = character(), role = character(), hours = numeric(), stringsAsFactors = FALSE),
       projects = rbind(proj("X-1", "First"), proj("X-2", second_title)),
       assignments = data.frame(project = character(), employee = character(), role = character(), stringsAsFactors = FALSE),
       leave = data.frame(employee = character(), start = as.Date(character()), end = as.Date(character()), stringsAsFactors = FALSE))
}

test_that("an import that fails on its last row changes nothing, and the same data without the bad row is applied", {
  skip_if_not_installed("RSQLite")
  old_wd <- setwd(normalizePath(testthat::test_path("..", "..")))
  old_db <- Sys.getenv("PENTAG_DB", unset = NA)
  on.exit({ db_close(); setwd(old_wd); if (is.na(old_db)) Sys.unsetenv("PENTAG_DB") else Sys.setenv(PENTAG_DB = old_db) })
  Sys.setenv(PENTAG_DB = tempfile(fileext = ".sqlite"))
  db_init()
  count <- function() vapply(c("roles", "employees", "project_types", "projects", "employee_fte", "role_hours"),
                             function(t) db_read(paste("SELECT COUNT(*) AS n FROM", t))$n, numeric(1))
  before <- count()

  # two NEW projects with the same title: the database refuses the second one after roles, a person, a type and project 1 were written
  expect_error(repo_import_apply(import_data("first")))
  expect_equal(count(), before)

  res <- repo_import_apply(import_data("Second"))
  after <- count()
  expect_equal(res$projects, 2)
  expect_equal(unname(after[c("roles", "employees", "project_types", "projects")] - before[c("roles", "employees", "project_types", "projects")]), c(1, 1, 1, 2))
})
test_that("renaming a role to the name of a removed role gives a clear message", {
  skip_if_not_installed("RSQLite")
  old_wd <- setwd(normalizePath(testthat::test_path("..", "..")))
  old_db <- Sys.getenv("PENTAG_DB", unset = NA)
  on.exit({ db_close(); setwd(old_wd); if (is.na(old_db)) Sys.unsetenv("PENTAG_DB") else Sys.setenv(PENTAG_DB = old_db) })
  Sys.setenv(PENTAG_DB = tempfile(fileext = ".sqlite"))
  db_init()
  ids <- db_read("SELECT id, name FROM roles WHERE system_key IS NULL ORDER BY id")$id
  repo_role_remove(ids[2])
  gone <- db_read("SELECT name FROM roles WHERE id = ?", list(ids[2]))$name
  expect_error(repo_role_rename(ids[1], tolower(gone)), "removed role is already called that")
  expect_silent(repo_role_rename(ids[1], "Brand new name"))
})

# ---- date limits (B14/P4) ----------------------------------------------------
write_import <- function(leave = NULL, projects = NULL) {
  f <- tempfile(fileext = ".xlsx"); wb <- openxlsx::createWorkbook()
  add <- function(n, d) { openxlsx::addWorksheet(wb, n); openxlsx::writeData(wb, n, d) }
  add("Roles", data.frame(Role = "PM"))
  add("Employees", data.frame(Employee = "Ann", `Primary role` = "PM", `Employment status` = "Active", FTE = 1, check.names = FALSE))
  if (!is.null(leave)) add("Personal holidays", setNames(data.frame("Ann", leave[[1]], leave[[2]]), c("Employee", "Start date", "End date")))
  if (!is.null(projects)) add("Projects", setNames(data.frame(NA_character_, "Proj", projects[[1]], projects[[2]]), c("ID", "Project title", "Start date", "End date")))
  openxlsx::saveWorkbook(wb, f); f
}

test_that("old leave is skipped quietly, typos and out-of-range dates are errors", {
  skip_if_not_installed("openxlsx"); skip_if_not_installed("RSQLite")
  old_wd <- setwd(normalizePath(testthat::test_path("..", "..")))
  old_db <- Sys.getenv("PENTAG_DB", unset = NA)
  on.exit({ db_close(); setwd(old_wd); if (is.na(old_db)) Sys.unsetenv("PENTAG_DB") else Sys.setenv(PENTAG_DB = old_db) })
  Sys.setenv(PENTAG_DB = tempfile(fileext = ".sqlite")); db_init()
  old <- parse_import(write_import(leave = list(c("2023-05-01", "2024-12-20"), c("2023-05-05", "2024-12-31"))))
  expect_true(old$ok); expect_equal(nrow(old$data$leave), 0); expect_length(old$errors, 0)

  mixed <- parse_import(write_import(leave = list(c("2024-12-30", "2026-03-02"), c("2025-01-03", "2026-03-04"))))   # 1st ends in 2025: kept
  expect_true(mixed$ok); expect_equal(nrow(mixed$data$leave), 2)

  typo <- parse_import(write_import(leave = list("01/09/26", "05/09/26")))      # year 0026
  expect_false(typo$ok); expect_match(typo$errors, "dates must be between 01/01/2025 and 31/12/2032")
  far <- parse_import(write_import(leave = list("2033-01-02", "2033-01-05")))
  expect_false(far$ok)

  p <- parse_import(write_import(projects = list("2024-06-01", "2026-06-01")))   # projects are never skipped
  expect_false(p$ok); expect_match(p$errors, "Projects row 2: dates must be between")
  expect_true(parse_import(write_import(projects = list("2025-01-01", "2032-12-31")))$ok)
})

test_that("check_dates is the backstop for manual writes", {
  expect_silent(check_dates("2026-01-01", as.Date("2032-12-31")))
  expect_error(check_dates("0026-09-01"), "between 01/01/2025 and 31/12/2032")
  expect_error(check_dates("2033-01-01"), "between")
  expect_error(check_dates(NA), "between")
})
