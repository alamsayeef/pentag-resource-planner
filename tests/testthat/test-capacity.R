suppressMessages(library(shiny))
for (f in c("planning.R", "utils.R", "service.R")) source(testthat::test_path("..", "..", "R", f))

# One person (id 1) who is PM of one March 2027 project (100 h), on leave 8-12 March.
cap_data <- function(leave = TRUE) {
  list(
    projects = data.frame(id = 1L, code = "P1", name = "Proj", type_name = "T", status = "Ongoing", project_type_id = 1L,
                          pm_id = 1L, pd_id = NA_integer_, pm_name = "A", pd_name = NA_character_,
                          start_date = "2027-03-01", end_date = "2027-03-31", stringsAsFactors = FALSE),
    roles = data.frame(id = 1L, name = "PM", system_key = "PM", stringsAsFactors = FALSE),
    role_hours = data.frame(project_type_id = 1L, role_id = 1L, hours = 100),
    asg = data.frame(project_id = integer(), employee_id = integer(), role_id = integer()),
    hol = as.Date(character()),
    fte = data.frame(employee_id = 1L, effective_from = "2026-01-01", fte = 1, stringsAsFactors = FALSE),
    leave = if (leave) data.frame(id = 1L, employee_id = 1L, start_date = "2027-03-08", end_date = "2027-03-12", stringsAsFactors = FALSE)
            else data.frame(id = integer(), employee_id = integer(), start_date = character(), end_date = character()),
    cfg = list(standard_hours_per_day = 7.3, rag_green_max = 80, rag_amber_max = 100)
  )
}

test_that("compute_capacity reports leave per month and keeps all the hours", {
  m <- compute_capacity(1L, "Ongoing", as.Date("2027-02-01"), cap_data(), detail = FALSE)[[1]]$monthly
  expect_equal(m$leave_days[m$key == "2027-03"], 5)
  expect_match(m$leave_text[m$key == "2027-03"], "08 Mar 2027")
  expect_true(all(m$leave_days[m$key != "2027-03"] == 0))
  expect_equal(sum(m$load), 100)
  m0 <- compute_capacity(1L, "Ongoing", as.Date("2027-02-01"), cap_data(FALSE), detail = FALSE)[[1]]$monthly
  expect_true(all(m0$leave_days == 0) && all(m0$leave_text == ""))
})

test_that("skipping the per-project rows (Team tab) gives the same monthly table", {
  full <- compute_capacity(1L, "Ongoing", as.Date("2027-02-01"), cap_data())[[1]]
  lean <- compute_capacity(1L, "Ongoing", as.Date("2027-02-01"), cap_data(), detail = FALSE)[[1]]
  expect_identical(full$monthly, lean$monthly)
  expect_equal(nrow(full$projects), 1)
  expect_null(lean$projects)
})
test_that("spare hours text never shows -0", {
  m <- function(spare) data.frame(available = 50, load = 50 - spare, util = 100, spare = spare, rag = "AMBER")
  expect_equal(cell_text(m(-0.4), "spare"), "0")
  expect_equal(cell_text(m(-0.6), "spare"), "-1")
  expect_equal(cell_text(m(12.4), "spare"), "12")
})
test_that("the heatmap legend shows the configured limits", {
  txt <- function(cfg) paste(vapply(heatmap_legend(cfg)$children, function(x) paste(as.character(x$children[[1]]), collapse = ""), ""), collapse = " | ")
  expect_match(txt(list(rag_green_max = 70, rag_amber_max = 90)), "70%.*70% to 90%.*> 90%")
  expect_match(txt(list(rag_green_max = 80, rag_amber_max = 100)), "80%.*80% to 100%.*> 100%")
})

test_that("safe_run hides raw database errors but keeps plain messages", {
  shown <- NULL
  notify <- function(msg, ...) shown <<- msg
  testthat::with_mocked_bindings(
    {
      expect_false(safe_run(stop("Failed to fetch row: UNIQUE constraint failed: roles.name")));  expect_match(shown, "already in use")
      expect_false(safe_run(stop("Failed to prepare query: no such table: roles")));              expect_match(shown, "Nothing was changed"); expect_false(grepl("no such table", shown))
      expect_false(safe_run(stop("The PM and PD roles can't be removed.")));                       expect_equal(shown, "The PM and PD roles can't be removed.")
    },
    showNotification = notify, .package = "shiny"
  )
})
