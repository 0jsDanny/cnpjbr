#' Load Pipeline Configuration Profile
#'
#' Reads `config.yml` and merges the selected profile on top of `default`. A
#' git-ignored `config.local.yml`, when present, is applied last to every profile
#' except `fixtures`, so machine-specific paths and limits stay out of the
#' repository. `duckdb$temp_directory` defaults to `<warehouse_dir>/tmp`.
#'
#' @param profile Character scalar naming the profile (`pilot`, `fixtures`, `full`).
#'   Defaults to the `RFB_PROFILE` environment variable or `"pilot"`.
#' @param path Path to the YAML configuration file.
#' @param local_path Optional machine-local override file; `NULL` disables it.
#'
#' @return A named list with validated configuration fields.
#' @export
rfb_load_config <- function(profile = Sys.getenv("RFB_PROFILE", "pilot"),
                            path = "config.yml",
                            local_path = file.path(dirname(path), "config.local.yml")) {
  if (!nzchar(profile)) {
    profile <- "pilot"
  }
  if (!file.exists(path)) {
    cli::cli_abort("Configuration file not found: {.path {path}}")
  }

  raw_cfg <- yaml::read_yaml(path)
  if (!is.list(raw_cfg) || is.null(raw_cfg$default)) {
    cli::cli_abort("Configuration file {.path {path}} must define a {.field default} profile.")
  }
  if (!profile %in% names(raw_cfg)) {
    cli::cli_abort(
      "Unknown profile {.val {profile}}. Available: {.val {names(raw_cfg)}}."
    )
  }

  merge_lists <- function(base, override) {
    if (is.null(override)) return(base)
    out <- base
    for (nm in names(override)) {
      val <- override[[nm]]
      if (is.list(val) && is.list(out[[nm]])) {
        out[[nm]] <- merge_lists(out[[nm]], val)
      } else {
        out[[nm]] <- val
      }
    }
    out
  }

  cfg <- merge_lists(raw_cfg$default, raw_cfg[[profile]])
  if (profile != "fixtures" && !is.null(local_path) && file.exists(local_path)) {
    cfg <- merge_lists(cfg, yaml::read_yaml(local_path))
  }
  cfg$profile <- profile

  if (!is.character(cfg$warehouse_dir) || length(cfg$warehouse_dir) != 1L || !nzchar(cfg$warehouse_dir)) {
    cli::cli_abort("Field {.field warehouse_dir} must be a non-empty character scalar.")
  }
  if (!is.list(cfg$duckdb) || is.null(cfg$duckdb$memory_limit) || is.null(cfg$duckdb$threads)) {
    cli::cli_abort("Field {.field duckdb} must define {.field memory_limit} and {.field threads}.")
  }

  if (is.null(cfg$dns_min_estab)) {
    cfg$dns_min_estab <- 1L
  }
  dns_min <- suppressWarnings(as.integer(cfg$dns_min_estab))
  if (length(dns_min) != 1L || is.na(dns_min) || dns_min < 1L) {
    cli::cli_abort("Field {.field dns_min_estab} must be a positive integer.")
  }
  cfg$dns_min_estab <- dns_min

  cfg$duckdb$threads <- as.integer(cfg$duckdb$threads)
  if (is.null(cfg$duckdb$temp_directory)) {
    cfg$duckdb$temp_directory <- file.path(cfg$warehouse_dir, "tmp")
  }
  cfg
}

#' Open a Configured DuckDB Connection
#'
#' Creates a DuckDB connection tuned for out-of-core processing on Windows with
#' explicit memory, thread, and spill-to-disk directory limits.
#'
#' @param dbdir Path to a DuckDB file or `":memory:"`.
#' @param memory_limit DuckDB memory limit string (e.g., `"28GB"`).
#' @param threads Integer number of worker threads.
#' @param temp_directory Optional directory for DuckDB temporary spill files.
#'
#' @return A `duckdb_connection` object.
#' @export
rfb_duckdb_connect <- function(dbdir = ":memory:",
                               memory_limit = "8GB",
                               threads = 4L,
                               temp_directory = NULL) {
  threads <- as.integer(threads)
  if (is.na(threads) || threads < 1L) {
    cli::cli_abort("{.arg threads} must be a positive integer.")
  }
  if (!is.character(memory_limit) || length(memory_limit) != 1L || !nzchar(memory_limit)) {
    cli::cli_abort("{.arg memory_limit} must be a non-empty string (e.g. {.val 28GB}).")
  }

  if (!identical(dbdir, ":memory:")) {
    fs::dir_create(dirname(dbdir), recurse = TRUE)
  }

  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = dbdir)
  mem_sql <- gsub("'", "''", memory_limit, fixed = TRUE)
  DBI::dbExecute(con, sprintf("PRAGMA memory_limit='%s';", mem_sql))
  DBI::dbExecute(con, sprintf("PRAGMA threads=%d;", threads))

  if (!is.null(temp_directory) && nzchar(temp_directory)) {
    fs::dir_create(temp_directory, recurse = TRUE)
    tmp_norm <- normalizePath(temp_directory, winslash = "/", mustWork = FALSE)
    tmp_sql <- gsub("'", "''", tmp_norm, fixed = TRUE)
    DBI::dbExecute(con, sprintf("PRAGMA temp_directory='%s';", tmp_sql))
  }

  con
}

#' Safely Disconnect a DuckDB Connection
#'
#' @param con A `duckdb_connection` object.
#'
#' @return Invisibly returns `TRUE` when disconnected.
#' @export
rfb_duckdb_disconnect <- function(con) {
  if (!is.null(con) && DBI::dbIsValid(con)) {
    DBI::dbDisconnect(con, shutdown = TRUE)
  }
  invisible(TRUE)
}
