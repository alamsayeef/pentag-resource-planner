suppressMessages(library(shiny))
for (f in c("planning.R", "utils.R", "db.R", "repo.R")) source(testthat::test_path("..", "..", "R", f))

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
