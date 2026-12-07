# Database connection and one-off set-up. Supports SQLite (local) and PostgreSQL/Supabase.
#   Postgres is used when DB_HOST is set (also DB_NAME, DB_USER, DB_PASSWORD, DB_PORT, optional DB_SSLMODE).
# All other code writes SQL once, with "?" placeholders; db_sql() translates it for Postgres.
# Postgres connections come from a pool, so each query reuses an open connection
# instead of paying for a new network + TLS + login handshake every time.

.db_env <- new.env(parent = emptyenv())

db_path <- function() Sys.getenv("PENTAG_DB", unset = file.path("data", "pentag.sqlite"))

is_postgres <- function() nzchar(Sys.getenv("DB_HOST", ""))

db_pool <- function() {
  if (is.null(.db_env$pool)) {
    port <- Sys.getenv("DB_PORT", "5432")
    if (!nzchar(port)) port <- "5432"
    .db_env$pool <- pool::dbPool(
      RPostgres::Postgres(),
      host = Sys.getenv("DB_HOST"),
      dbname = Sys.getenv("DB_NAME"),
      user = Sys.getenv("DB_USER"),
      password = Sys.getenv("DB_PASSWORD"),
      port = as.integer(port),
      sslmode = Sys.getenv("DB_SSLMODE", "require"),
      minSize = 1, maxSize = 5
    )
  }
  .db_env$pool
}

db_acquire <- function() {
  if (is_postgres()) {
    pool::poolCheckout(db_pool())
  } else {
    con <- DBI::dbConnect(RSQLite::SQLite(), db_path())
    DBI::dbExecute(con, "PRAGMA foreign_keys = ON")
    DBI::dbExecute(con, "PRAGMA busy_timeout = 5000")
    con
  }
}

db_release <- function(con) {
  if (is_postgres()) pool::poolReturn(con) else DBI::dbDisconnect(con)
}

db_close <- function() {
  if (!is.null(.db_env$pool)) {
    pool::poolClose(.db_env$pool)
    .db_env$pool <- NULL
  }
}

# SQLite-style SQL -> PostgreSQL when needed:
#   ?                      -> $1, $2, ...
#   INSERT OR IGNORE INTO  -> INSERT INTO ... ON CONFLICT DO NOTHING
db_sql <- function(sql) {
  if (!is_postgres()) return(sql)
  if (grepl("^\\s*INSERT OR IGNORE INTO", sql)) {
    sql <- paste(sub("INSERT OR IGNORE INTO", "INSERT INTO", sql, fixed = TRUE), "ON CONFLICT DO NOTHING")
  }
  n <- 0
  while (grepl("?", sql, fixed = TRUE)) {
    n <- n + 1
    sql <- sub("?", paste0("$", n), sql, fixed = TRUE)
  }
  sql
}

# ---- statement wrappers on an open connection (used inside transactions) ----
con_query <- function(con, sql, params = NULL) DBI::dbGetQuery(con, db_sql(sql), params = params)
con_exec <- function(con, sql, params = NULL) DBI::dbExecute(con, db_sql(sql), params = params)
# Insert one row and return its new id
con_insert <- function(con, sql, params = NULL) {
  if (is_postgres()) {
    DBI::dbGetQuery(con, paste(db_sql(sql), "RETURNING id"), params = params)$id
  } else {
    DBI::dbExecute(con, sql, params = params)
    DBI::dbGetQuery(con, "SELECT last_insert_rowid() AS id")$id
  }
}

# ---- one-shot helpers (acquire, run, release) ----
db_read <- function(sql, params = NULL) {
  if (!is.null(.db_env$held)) return(con_query(.db_env$held, sql, params))   # inside db_hold(): reuse its connection
  con <- db_acquire()
  on.exit(db_release(con))
  con_query(con, sql, params)
}

# Run fn() with ONE connection for all its db_read() calls (a reload reads 9 tables: one checkout instead of nine).
# The R process handles one request at a time and fn() never waits, so no other session can see the held connection.
db_hold <- function(fn) {
  if (!is.null(.db_env$held)) return(fn())
  con <- db_acquire()
  .db_env$held <- con
  on.exit({ .db_env$held <- NULL; db_release(con) })
  fn()
}

db_write <- function(sql, params = NULL) {
  con <- db_acquire()
  on.exit(db_release(con))
  con_exec(con, sql, params)
}

db_insert <- function(sql, params = NULL) {
  con <- db_acquire()
  on.exit(db_release(con))
  con_insert(con, sql, params)
}

# Run several statements atomically: db_tx(function(con) { ... })
db_tx <- function(fn) {
  con <- db_acquire()
  on.exit(db_release(con))
  DBI::dbWithTransaction(con, fn(con))
}

# Create tables and defaults on first run. On an already-set-up database this is ONE quick query.
# Bump this when the tables change in a way an older database cannot cope with, and add a migration in sql/migrations/.
SCHEMA_VERSION <- 2L

# An existing database must match this app's tables, otherwise stop at start-up with a clear message instead of failing later.
# Databases made before schema_version existed: v2 ones (they have employee_fte) are stamped, v1 ones are refused.
check_schema_version <- function(con) {
  v <- con_query(con, "SELECT value FROM app_config WHERE key = 'schema_version'")$value
  v <- if (length(v)) suppressWarnings(as.integer(v[1])) else NA_integer_
  if (is.na(v)) {
    has_fte <- tryCatch({ con_query(con, "SELECT 1 FROM employee_fte WHERE 1 = 0"); TRUE }, error = function(e) FALSE)
    if (has_fte) {
      try(con_exec(con, "INSERT OR IGNORE INTO app_config (key, value) VALUES (?, ?)", list("schema_version", as.character(SCHEMA_VERSION))),
          silent = TRUE)   # stamping is a convenience: a read-only database must still start
      return(invisible(TRUE))
    }
    v <- 1L
  }
  if (v < SCHEMA_VERSION) {
    stop("This database was created by an older version of the app (schema ", v, ", this app needs ", SCHEMA_VERSION, "). ",
         "Postgres/Supabase: run sql/migrations/001_v1_existing_supabase.sql once. ",
         "Local SQLite: there is no automatic upgrade; export a backup, move data/pentag.sqlite aside and import the backup into the new file.",
         call. = FALSE)
  }
  if (v > SCHEMA_VERSION) {
    stop("This database was created by a newer version of the app (schema ", v, ", this app understands ", SCHEMA_VERSION, "). Update the app.", call. = FALSE)
  }
  invisible(TRUE)
}

db_init <- function() {
  if (!is_postgres()) dir.create(dirname(db_path()), showWarnings = FALSE, recursive = TRUE)
  con <- db_acquire()
  on.exit(db_release(con))
  
  # Only "the table is not there yet" means a new database. Any other error (connection, permission) must stop here
  # with its own message, not fall through to seeding an existing database.
  ready <- tryCatch(
    as.numeric(con_query(con, "SELECT CAST(COUNT(*) AS INTEGER) AS n FROM roles")$n) > 0,
    error = function(e) if (grepl("does not exist|no such table", conditionMessage(e), ignore.case = TRUE)) FALSE else stop(e)
  )
  if (ready) return(check_schema_version(con))
  
  schema_file <- if (is_postgres()) "postgres_schema.sql" else "schema.sql"
  lines <- readLines(file.path("sql", schema_file), warn = FALSE)
  lines <- grep("^\\s*--", lines, invert = TRUE, value = TRUE)
  stmts <- trimws(strsplit(paste(lines, collapse = "\n"), ";", fixed = TRUE)[[1]])
  for (s in stmts[nzchar(stmts)]) DBI::dbExecute(con, s) # real errors stop start-up with a clear message
  
  for (kv in list(c("standard_hours_per_day", "7.3"), c("rag_green_max", "80"), c("rag_amber_max", "100"),
                  c("schema_version", as.character(SCHEMA_VERSION)))) {
    con_exec(con, "INSERT OR IGNORE INTO app_config (key, value) VALUES (?, ?)", list(kv[1], kv[2]))
  }
  
  roles <- list(c("PM", "PM"), c("PD", "PD"), c("Role 1", NA), c("Role 2", NA), c("Role 3", NA), c("Role 4", NA))
  for (r in roles) con_exec(con, "INSERT INTO roles (name, system_key) VALUES (?, ?)", list(r[1], r[2]))
  
  hol <- default_holidays()
  placeholders <- paste(rep("(?, ?, ?)", nrow(hol)), collapse = ", ")
  params <- as.list(as.vector(t(as.matrix(hol[, c("name", "date", "type")]))))
  con_exec(con, paste("INSERT OR IGNORE INTO org_holidays (name, date, holiday_type) VALUES", placeholders), params)
  invisible(TRUE)
}

# England and Wales bank holidays and UoE closure days (edit/extend as needed)
default_holidays <- function() {
  d <- function(name, date, type = "Bank Holiday") data.frame(name = name, date = date, type = type, stringsAsFactors = FALSE)
  rbind(
    d("New Year's Day", "2026-01-01"), d("Good Friday", "2026-04-03"), d("Easter Monday", "2026-04-06"),
    d("Early May Bank Holiday", "2026-05-04"), d("Spring Bank Holiday", "2026-05-25"),
    d("Summer Bank Holiday", "2026-08-31"), d("Christmas Day", "2026-12-25"),
    d("Boxing Day (substitute)", "2026-12-28"),
    d("UoE Closure 1", "2026-12-29", "UoE Closure"), d("UoE Closure 2", "2026-12-30", "UoE Closure"),
    d("UoE Closure 3", "2026-12-31", "UoE Closure"),
    d("New Year's Day", "2027-01-01"), d("Good Friday", "2027-03-26"), d("Easter Monday", "2027-03-29"),
    d("Early May Bank Holiday", "2027-05-03"), d("Spring Bank Holiday", "2027-05-31"),
    d("Summer Bank Holiday", "2027-08-30"), d("Christmas Day (substitute)", "2027-12-27"),
    d("Boxing Day (substitute)", "2027-12-28"),
    d("New Year's Day (substitute)", "2028-01-03"), d("Good Friday", "2028-04-14"), d("Easter Monday", "2028-04-17"),
    d("Early May Bank Holiday", "2028-05-01"), d("Spring Bank Holiday", "2028-05-29"),
    d("Summer Bank Holiday", "2028-08-28"), d("Christmas Day", "2028-12-25"), d("Boxing Day", "2028-12-26")
  )
}