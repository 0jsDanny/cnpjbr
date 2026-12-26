#' Resolve Parquet Glob SQL Source for a Hive-Partitioned Table
#'
#' @param root_dir Root layer directory (e.g., Bronze or Silver dir).
#' @param ufs Optional character vector of UFs, or `"ALL"` / `NULL`.
#' @param subdir Subdirectory name (default `"estabelecimentos"`).
#'
#' @return Character scalar DuckDB SQL `read_parquet(...)` expression.
#' @keywords internal
rfb_estab_parquet_sql <- function(root_dir, ufs = NULL, subdir = "estabelecimentos") {
  estab_root <- file.path(root_dir, subdir)
  if (!dir.exists(estab_root)) {
    cli::cli_abort("Parquet directory not found: {.path {estab_root}}")
  }

  if (is.null(ufs) || identical(toupper(ufs), "ALL")) {
    glob <- normalizePath(file.path(estab_root, "**", "*.parquet"), winslash = "/", mustWork = FALSE)
    return(sprintf("read_parquet('%s', hive_partitioning=true)", gsub("'", "''", glob, fixed = TRUE)))
  }

  ufs_clean <- unique(toupper(trimws(as.character(ufs))))
  paths <- unlist(lapply(ufs_clean, function(u) {
    part_dir <- file.path(estab_root, paste0("uf=", u))
    if (!dir.exists(part_dir)) character() else list.files(part_dir, pattern = "\\.parquet$", full.names = TRUE)
  }), use.names = FALSE)

  if (length(paths) == 0L) {
    cli::cli_abort("No Bronze Parquet files found for requested UFs: {.val {ufs_clean}}.")
  }

  paths_norm <- normalizePath(paths, winslash = "/", mustWork = TRUE)
  paths_sql <- paste(sprintf("'%s'", gsub("'", "''", paths_norm, fixed = TRUE)), collapse = ", ")
  sprintf("read_parquet([%s], hive_partitioning=true)", paths_sql)
}

#' Validate Bronze Data Contracts Lazily on DuckDB via `{pointblank}`
#'
#' Executes structural hard checks lazily over DuckDB (zero full-table loads
#' into R RAM) and collects quarantine counts for known RFB semantic anomalies
#' without aborting the pipeline.
#'
#' @param bronze_dir Root Bronze directory containing `estabelecimentos/`.
#' @param con Active DuckDB connection from [rfb_duckdb_connect()].
#' @param ufs Optional character vector of UFs, or `"ALL"` / `NULL`.
#' @param report_dir Optional directory to save `contracts_summary.json` and
#'   (best-effort) `contracts_report.html`.
#'
#' @return Named list with `passed_hard`, `checks_df`, `quarantine_df`, and
#'   `summary_path`.
#' @export
rfb_validate_bronze_contracts <- function(bronze_dir,
                                          con,
                                          ufs = NULL,
                                          report_dir = NULL) {
  src_sql <- rfb_estab_parquet_sql(bronze_dir, ufs = ufs)
  DBI::dbExecute(con, sprintf("CREATE OR REPLACE TEMP VIEW v_bronze_estab AS SELECT * FROM %s", src_sql))
  on.exit(try(DBI::dbExecute(con, "DROP VIEW IF EXISTS v_bronze_estab"), silent = TRUE), add = TRUE)

  tbl_estab <- dplyr::tbl(con, "v_bronze_estab")
  al <- pointblank::action_levels(warn_at = 1L)

  agent <- pointblank::create_agent(
    tbl = tbl_estab,
    tbl_name = "bronze_estabelecimentos",
    label = "RFB Bronze Estabelecimentos Data Contracts",
    actions = al
  ) |>
    pointblank::col_vals_not_null(
      columns = c("cnpj", "cnpj_basico", "cnpj_ordem", "cnpj_dv", "uf", "situacao_cadastral")
    ) |>
    pointblank::col_vals_regex(
      columns = "cnpj",
      regex = "^[A-Z0-9]{12}[0-9]{2}$"
    ) |>
    pointblank::col_vals_in_set(
      columns = "situacao_cadastral",
      set = c("01", "02", "03", "04", "08")
    ) |>
    pointblank::col_vals_in_set(
      columns = "identificador_matriz_filial",
      set = c("1", "2")
    ) |>
    pointblank::rows_distinct(columns = "cnpj") |>
    pointblank::interrogate()

  rep_raw <- pointblank::get_agent_report(agent, display_table = FALSE)
  keep_cols <- intersect(
    c("i", "type", "columns", "values", "eval", "units", "n_pass", "f_pass", "W", "S", "N"),
    names(rep_raw)
  )
  checks_df <- as.data.frame(rep_raw[, keep_cols, drop = FALSE], stringsAsFactors = FALSE)
  if ("columns" %in% names(checks_df)) {
    checks_df$columns <- vapply(checks_df$columns, function(x) {
      if (is.null(x) || length(x) == 0L) NA_character_ else paste(as.character(x), collapse = ", ")
    }, character(1))
  }
  if (all(c("units", "n_pass") %in% names(checks_df))) {
    checks_df$n_fail <- as.numeric(checks_df$units) - as.numeric(checks_df$n_pass)
    checks_df$f_fail <- ifelse(as.numeric(checks_df$units) > 0, checks_df$n_fail / as.numeric(checks_df$units), 0)
    passed_hard <- nrow(checks_df) > 0L &&
      isTRUE(all(checks_df$eval == "OK", na.rm = TRUE)) &&
      isTRUE(all(checks_df$n_fail == 0, na.rm = TRUE))
  } else {
    passed_hard <- isTRUE(pointblank::all_passed(agent))
  }

  quarantine_sql <- "
    SELECT
      COUNT(*)::DOUBLE AS n_rows,
      COUNT(*) FILTER (WHERE cnae_fiscal_principal = '8888888')::DOUBLE AS n_cnae_8888888,
      COUNT(*) FILTER (WHERE motivo_situacao_cadastral = '32')::DOUBLE AS n_motivo_32,
      COUNT(*) FILTER (WHERE data_inicio_atividade < DATE '1900-01-01' OR data_inicio_atividade > CURRENT_DATE)::DOUBLE AS n_bad_dates,
      COUNT(*) FILTER (WHERE cep IS NOT NULL AND TRIM(cep) <> '' AND NOT regexp_matches(TRIM(cep), '^[0-9]{1,8}$'))::DOUBLE AS n_cep_malformed,
      COUNT(*) FILTER (WHERE regexp_matches(cnpj, '[A-Z]'))::DOUBLE AS n_cnpj_alphanumeric
    FROM v_bronze_estab
  "
  quarantine_df <- DBI::dbGetQuery(con, quarantine_sql)

  summary_path <- NA_character_
  if (!is.null(report_dir) && nzchar(report_dir)) {
    fs::dir_create(report_dir, recurse = TRUE)
    summary_path <- file.path(report_dir, "contracts_summary.json")
    summary_obj <- list(
      checked_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      ufs = if (is.null(ufs)) "ALL" else as.character(ufs),
      passed_hard = passed_hard,
      checks = checks_df,
      quarantine = quarantine_df
    )
    jsonlite::write_json(summary_obj, summary_path, auto_unbox = TRUE, pretty = TRUE, na = "null")
    summary_path <- normalizePath(summary_path, winslash = "/", mustWork = FALSE)

    html_path <- file.path(report_dir, "contracts_report.html")
    tryCatch(
      pointblank::export_report(agent, filename = html_path),
      error = function(e) {
        cli::cli_warn("Skipping HTML contract report export: {conditionMessage(e)}")
      }
    )
  }

  list(
    passed_hard = passed_hard,
    checks_df = checks_df,
    quarantine_df = quarantine_df,
    summary_path = summary_path
  )
}
