# lifecycle state: runtime mode, DHS login, DTA files, built files, connection

# nfhs.non_interactive, NFHS_NON_INTERACTIVE or CI force headless, so agents never block on stdin
.nfhs1_runtime_mode <- function() {
  opt_ni <- isTRUE(getOption("nfhs.non_interactive", FALSE)) ||
    isTRUE(getOption("nfhs1.non_interactive", FALSE))
  env_ni <- tolower(Sys.getenv("NFHS_NON_INTERACTIVE", "")) %in% c("1", "true", "yes")
  env_ci <- tolower(Sys.getenv("CI", "")) %in% c("1", "true", "yes")
  if (opt_ni || env_ni || env_ci) {
    return("headless")
  }
  if (interactive()) {
    return("interactive")
  }
  if (isatty(stdin())) {
    return("tty")
  }
  "headless"
}

.nfhs1_can_prompt <- function(interactive_only = FALSE) {
  mode <- .nfhs1_runtime_mode()
  if (interactive_only) identical(mode, "interactive") else mode %in% c("interactive", "tty")
}


# Stops unless con is an open DuckDB connection.
.nfhs1_check_con <- function(con, require_labels = FALSE, call = rlang::caller_env()) {
  if (!inherits(con, "DBIConnection")) {
    cli::cli_abort(c(
      "x" = "{.arg con} is not a valid {.pkg nfhs1} DuckDB connection.",
      "i" = "Open a connection with {.code con <- nfhs1_connect(data_dir)} first."
    ), class = "nfhs1_con_invalid", call = call)
  }
  if (!.nfhs1_con_valid(con)) {
    ddir <- attr(con, "nfhs_data_dir")
    hint <- if (!is.null(ddir) && nzchar(ddir)) {
      sprintf('con <- nfhs1_connect("%s")', ddir)
    } else {
      "con <- nfhs1_connect(data_dir)"
    }
    cli::cli_abort(c(
      "x" = "This {.pkg nfhs1} connection is closed (state: {.val disconnected}).",
      "i" = "Open a new connection with {.code {hint}}."
    ), class = "nfhs1_con_closed", call = call)
  }
  if (isTRUE(require_labels) && !.labels_available(con)) {
    cli::cli_abort(.LABELS_MISSING, class = "nfhs1_labels_missing", call = call)
  }
  invisible(con)
}


.nfhs1_auth_state <- function() {
  rc <- .nfhs1_read_dhsrc()
  has <- function(key) !is.null(.nfhs1_login_value(key, rc))
  env <- nzchar(Sys.getenv(c("DHS_EMAIL", "DHS_PASSWORD")))
  ready <- has("DHS_EMAIL") && has("DHS_PASSWORD")
  list(
    state = if (ready) "ready" else "missing",
    source = if (!ready) "none" else if (all(env)) "env" else if (!any(env)) "dhsrc" else "env+dhsrc",
    has_email = has("DHS_EMAIL"),
    has_password = has("DHS_PASSWORD"),
    has_project = has("DHS_PROJECT"),
    rdhs_installed = requireNamespace("rdhs", quietly = TRUE),
    dhsrc_path = attr(rc, "path") %||% .nfhs1_dhsrc_path()
  )
}


.nfhs1_raw_state <- function(dta_dir) {
  expected <- names(.NFHS1_DTA_RELPATHS)
  none <- function(dir, state) list(dir = dir, state = state, found_tables = character(), missing_tables = expected)
  if (!.is_scalar_string(dta_dir)) {
    return(none(NULL, "unchecked"))
  }
  dta_exp <- path.expand(dta_dir)
  if (!dir.exists(dta_exp)) {
    return(none(dta_exp, "missing"))
  }
  dta_norm <- normalizePath(dta_exp, mustWork = TRUE)
  found_paths <- .nfhs1_find_dta(dta_norm)
  exists_vec <- file.exists(found_paths)
  found <- expected[exists_vec]
  missing <- expected[!exists_vec]
  st <- if (!length(found)) {
    "missing"
  } else if (length(missing)) {
    "partial"
  } else {
    "complete"
  }
  list(
    dir = dta_norm,
    state = st,
    found_tables = found,
    missing_tables = missing
  )
}


.nfhs1_built_state <- function(data_dir) {
  expected <- names(.NFHS1_DTA_RELPATHS)
  none <- function(dir) list(
    dir = dir, state = "missing", tables = character(), missing_tables = expected,
    labels_ok = FALSE, tagged_na_tables = character(), uncommitted_tables = character()
  )
  if (!.is_scalar_string(data_dir)) {
    return(none(NULL))
  }
  dir_exp <- path.expand(data_dir)
  if (!dir.exists(dir_exp)) {
    return(none(dir_exp))
  }
  dir_norm <- normalizePath(dir_exp, mustWork = TRUE)
  pq_files <- list.files(dir_norm, pattern = "\\.parquet$", full.names = TRUE)
  tables <- sort(tools::file_path_sans_ext(basename(pq_files)))
  missing <- setdiff(expected, tables)

  if (!length(tables)) {
    return(none(dir_norm))
  }

  labels_db <- file.path(dir_norm, "labels.duckdb")
  labels_ok <- FALSE
  label_tables <- character()
  tagged_tables <- character()
  uncommitted <- character()

  if (file.exists(labels_db)) {
    probe <- tryCatch({
      c0 <- DBI::dbConnect(duckdb::duckdb(), dbdir = labels_db, read_only = TRUE)
      on.exit(DBI::dbDisconnect(c0, shutdown = TRUE), add = TRUE)
      lt <- if (DBI::dbExistsTable(c0, "meta_variable_labels")) {
        DBI::dbGetQuery(c0, "SELECT DISTINCT table_name FROM meta_variable_labels")$table_name
      } else {
        character()
      }
      tk <- if (DBI::dbExistsTable(c0, "meta_build")) {
        DBI::dbGetQuery(c0, "SELECT DISTINCT table_name FROM meta_build WHERE tagged_na = 'keep'")$table_name
      } else {
        character()
      }
      list(ok = TRUE, lt = lt, tk = tk)
    }, error = function(e) list(ok = FALSE, lt = character(), tk = character()))
    labels_ok <- isTRUE(probe$ok)
    label_tables <- probe$lt
    tagged_tables <- probe$tk
    uncommitted <- setdiff(tables, label_tables)
  }

  st <- if (!labels_ok || length(uncommitted) > 0L) {
    "degraded"
  } else if (length(missing) > 0L) {
    "partial"
  } else {
    "complete"
  }

  list(
    dir = dir_norm,
    state = st,
    tables = tables,
    missing_tables = missing,
    labels_ok = labels_ok,
    tagged_na_tables = sort(tagged_tables),
    uncommitted_tables = sort(uncommitted)
  )
}


.nfhs1_con_valid <- function(con) {
  inherits(con, "DBIConnection") && isTRUE(tryCatch(DBI::dbIsValid(con), error = function(e) FALSE))
}


.nfhs1_con_state <- function(con) {
  none <- function(state) list(
    state = state, valid = FALSE, labels_ok = FALSE,
    tables = character(), views = character(), memory_limit = NA_character_
  )
  if (is.null(con)) {
    return(none("none"))
  }
  if (!.nfhs1_con_valid(con)) {
    return(none("closed"))
  }
  part <- .nfhs1_partition_tbls(con)
  lab_ok <- .labels_available(con)
  mem <- tryCatch(
    DBI::dbGetQuery(con, "SELECT value FROM duckdb_settings() WHERE name = 'memory_limit'")$value[[1L]],
    error = function(e) NA_character_
  )
  list(
    state = if (lab_ok) "open" else "open_degraded",
    valid = TRUE,
    labels_ok = lab_ok,
    tables = sort(part$raw),
    views = sort(part$views),
    memory_limit = as.character(mem)
  )
}


#' Inspect the lifecycle state of an NFHS-1 workspace or connection
#'
#' Non-throwing state inspector for the NFHS-1 data lifecycle:
#' `uninitialized -> auth_ready -> raw_partial -> raw_ready -> built_partial /
#' built_degraded -> ready -> connected / connected_degraded / disconnected`.
#'
#' The result has the same structure in `nfhs1` through `nfhs5`. It never
#' prompts on stdin and never contains the DHS password.
#'
#' @param data_dir Optional built Parquet directory. Defaults to
#'   `getOption("nfhs1.data_dir")` (or `attr(con, "nfhs_data_dir")` if `con` is
#'   supplied).
#' @param dta_dir Optional directory containing raw DHS `.DTA` files.
#' @param con Optional connection returned by [nfhs1_connect()].
#' @return An S3 list of class `c("nfhs1_state", "nfhs_state")` with elements
#'   `package`, `round`, `state`, `ready`, `runtime`, `auth`, `raw`, `built`,
#'   `connection`, `allowed_transitions`, and `next_action`.
#' @seealso [nfhs1_setup()], [nfhs1_status()], [nfhs1_connect()]
#' @examples
#' nfhs1_state()
#' @export
nfhs1_state <- function(data_dir = getOption("nfhs1.data_dir"),
                        dta_dir = NULL,
                        con = NULL) {
  if (is.null(data_dir) && !is.null(con)) {
    data_dir <- attr(con, "nfhs_data_dir")
  }
  rt_mode <- .nfhs1_runtime_mode()
  runtime <- list(mode = rt_mode, can_prompt = .nfhs1_can_prompt())
  auth <- .nfhs1_auth_state()
  raw <- .nfhs1_raw_state(dta_dir)
  built <- .nfhs1_built_state(data_dir)
  conn <- .nfhs1_con_state(con)

  state <- if (identical(conn$state, "open")) {
    "connected"
  } else if (identical(conn$state, "open_degraded")) {
    "connected_degraded"
  } else if (identical(conn$state, "closed")) {
    "disconnected"
  } else if (identical(built$state, "complete")) {
    "ready"
  } else if (identical(built$state, "degraded")) {
    "built_degraded"
  } else if (identical(built$state, "partial")) {
    "built_partial"
  } else if (identical(raw$state, "complete")) {
    "raw_ready"
  } else if (identical(raw$state, "partial")) {
    "raw_partial"
  } else if (identical(auth$state, "ready")) {
    "auth_ready"
  } else {
    "uninitialized"
  }

  offline_fns <- c(
    "nfhs1_factsheet_indicators", "nfhs1_domain_info", "nfhs1_questions",
    "nfhs1_download_factsheet", "nfhs1_download_questionnaires"
  )
  dd_arg <- if (!is.null(built$dir)) sprintf('"%s"', built$dir) else '"~/data/nfhs1"'
  raw_arg <- if (!is.null(raw$dir)) sprintf('"%s"', raw$dir) else '"~/data/nfhs1_dta"'

  plan <- switch(state,
    connected = list(
      transitions = c("nfhs1_table", "nfhs1_domain", "nfhs1_find", "nfhs1_factsheet", "nfhs1_fertility", "nfhs1_child_mortality", "nfhs1_harmonize", "nfhs1_disconnect", offline_fns),
      next_action = "Connection is ready. Query data with nfhs1_domain(con, 'education') or nfhs1_factsheet(con)."
    ),
    connected_degraded = list(
      transitions = c("nfhs1_table", "nfhs1_factsheet", "nfhs1_build", "nfhs1_disconnect", offline_fns),
      next_action = sprintf("labels.duckdb is unavailable; rebuild with nfhs1_build(%s, %s) to restore variable search and decoding.", raw_arg, dd_arg)
    ),
    disconnected = list(
      transitions = c("nfhs1_connect", "nfhs1_status", offline_fns),
      next_action = sprintf("Connection is closed. Reconnect with con <- nfhs1_connect(%s).", dd_arg)
    ),
    ready = list(
      transitions = c("nfhs1_connect", "nfhs1_status", offline_fns),
      next_action = sprintf("Built Parquet files are ready. Connect with con <- nfhs1_connect(%s).", dd_arg)
    ),
    built_partial = list(
      transitions = c("nfhs1_connect", "nfhs1_status", "nfhs1_build", "nfhs1_download", offline_fns),
      next_action = sprintf("Built %d table(s); missing %s. Connect now with nfhs1_connect(%s) or run nfhs1_setup(%s, %s) for all tables.",
                            length(built$tables), paste(built$missing_tables, collapse = ", "), dd_arg, raw_arg, dd_arg)
    ),
    built_degraded = list(
      transitions = c("nfhs1_build", "nfhs1_connect", offline_fns),
      next_action = sprintf("Parquet and labels.duckdb are out of sync (%s). Rebuild with nfhs1_build(%s, %s).",
                            if (!built$labels_ok) "labels.duckdb missing/unreadable" else paste("uncommitted:", paste(built$uncommitted_tables, collapse = ", ")),
                            raw_arg, dd_arg)
    ),
    raw_ready = list(
      transitions = c("nfhs1_build", offline_fns),
      next_action = sprintf("All %d raw DTA files are ready. Build Parquet + labels.duckdb with nfhs1_build(%s, %s).",
                            length(raw$found_tables), raw_arg, dd_arg)
    ),
    raw_partial = list(
      transitions = c("nfhs1_build", "nfhs1_download", "nfhs1_setup", offline_fns),
      next_action = sprintf("Found %d raw DTA file(s); missing %s. Build available tables with nfhs1_build(%s, %s) or finish downloading with nfhs1_download(%s).",
                            length(raw$found_tables), paste(raw$missing_tables, collapse = ", "), raw_arg, dd_arg, raw_arg)
    ),
    auth_ready = list(
      transitions = c("nfhs1_setup", "nfhs1_download", offline_fns),
      next_action = sprintf("DHS credentials detected (%s). Download and build in one step with nfhs1_setup(%s, %s).",
                            auth$source, raw_arg, dd_arg)
    ),
    list(
      transitions = c("setup_dhsrc", "nfhs1_setup", "nfhs1_download", "nfhs1_build", offline_fns),
      next_action = sprintf("No built data or DHS credentials found. Run setup_dhsrc() once inside R, then nfhs1_setup(%s, %s).",
                            raw_arg, dd_arg)
    )
  )

  structure(
    list(
      package = "nfhs1",
      round = "NFHS-1",
      state = state,
      ready = state %in% c("ready", "connected"),
      runtime = runtime,
      auth = auth,
      raw = raw,
      built = built,
      connection = conn,
      allowed_transitions = unique(plan$transitions),
      next_action = plan$next_action
    ),
    class = c("nfhs1_state", "nfhs_state", "list")
  )
}


#' @export
print.nfhs1_state <- function(x, ...) {
  cli::cat_line(sprintf("<%s_state: %s> (ready = %s, runtime = %s)",
                        x$package, x$state, x$ready, x$runtime$mode))
  cli::cat_line(sprintf("  auth:       %s (source: %s, rdhs: %s)",
                        x$auth$state, x$auth$source, if (x$auth$rdhs_installed) "installed" else "missing"))
  if (!identical(x$raw$state, "unchecked")) {
    cli::cat_line(sprintf("  raw DTA:    %s (%d found, %d missing)",
                          x$raw$state, length(x$raw$found_tables), length(x$raw$missing_tables)))
  }
  cli::cat_line(sprintf("  built data: %s (%d table(s), labels: %s)",
                        x$built$state, length(x$built$tables), if (x$built$labels_ok) "ok" else "missing"))
  if (!identical(x$connection$state, "none")) {
    cli::cat_line(sprintf("  connection: %s (%d table(s), %d view(s), memory_limit: %s)",
                          x$connection$state, length(x$connection$tables), length(x$connection$views),
                          x$connection$memory_limit %||% "unknown"))
  }
  cli::cat_line(sprintf("  next:       %s", x$next_action))
  invisible(x)
}
