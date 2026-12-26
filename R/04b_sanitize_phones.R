#' Valid Brazilian ANATEL 2-digit area codes (DDD)
RFB_VALID_DDDS <- c(
  "11", "12", "13", "14", "15", "16", "17", "18", "19",
  "21", "22", "24", "27", "28",
  "31", "32", "33", "34", "35", "37", "38",
  "41", "42", "43", "44", "45", "46", "47", "48", "49",
  "51", "53", "54", "55",
  "61", "62", "63", "64", "65", "66", "67", "68", "69",
  "71", "73", "74", "75", "77", "79",
  "81", "82", "83", "84", "85", "86", "87", "88", "89",
  "91", "92", "93", "94", "95", "96", "97", "98", "99"
)

#' Build DuckDB SQL Expressions for Brazilian Phone Sanitization
#'
#' Normalizes DDD + phone number digits, rejects invalid ANATEL DDDs, wrong
#' lengths, numbers starting with 0 or 1, 9-digit numbers not starting with 9,
#' repeated single-digit fillers (e.g., `99999999`, `33333333`), and trivial
#' sequential fillers (e.g., `12345678`). The RFB stores at most 8 digits, so
#' mobile numbers (first digit 6 to 9) get the ninth digit back in
#' `telefone_norm`; the 77 and 78 ranges, reserved for trunked radio (SME),
#' are left as they are. Uses RE2-safe SQL (no regex backreferences).
#'
#' @param ddd_col SQL column/expression for raw DDD.
#' @param tel_col SQL column/expression for raw phone number.
#'
#' @return Named list with SQL expressions `ddd_norm`, `tel_digits`,
#'   `is_placeholder`, `telefone_norm`, and `telefone_valido`.
#' @export
rfb_clean_phone_sql <- function(ddd_col = "ddd_1", tel_col = "telefone_1") {
  ddd_list <- paste(sprintf("'%s'", RFB_VALID_DDDS), collapse = ", ")
  ddd_raw <- sprintf("regexp_replace(COALESCE(%s, ''), '[^0-9]', '', 'g')", ddd_col)
  ddd_2 <- sprintf(
    "CASE WHEN length(%s) = 3 AND starts_with(%s, '0') THEN substr(%s, 2, 2) ELSE %s END",
    ddd_raw, ddd_raw, ddd_raw, ddd_raw
  )
  ddd_norm <- sprintf("CASE WHEN (%s) IN (%s) THEN (%s) ELSE NULL END", ddd_2, ddd_list, ddd_2)

  tel_raw <- sprintf("regexp_replace(COALESCE(%s, ''), '[^0-9]', '', 'g')", tel_col)
  tel_digits <- sprintf(
    "CASE WHEN length(%s) IN (8, 9) THEN %s ELSE NULL END",
    tel_raw, tel_raw
  )

  # Repeated single digit check without RE2 backreferences: remove all copies of first char
  is_repeat <- sprintf(
    "(%s IS NOT NULL AND length(replace(%s, substr(%s, 1, 1), '')) = 0)",
    tel_digits, tel_digits, tel_digits
  )
  is_seq <- sprintf(
    "(%s IN ('12345678','123456789','87654321','987654321','01234567','012345678'))",
    tel_digits
  )
  is_impossible <- sprintf(
    "(%1$s IS NOT NULL AND (regexp_matches(%1$s, '^[01]') OR (length(%1$s) = 9 AND NOT starts_with(%1$s, '9'))))",
    tel_digits
  )
  dialable <- sprintf(
    "CASE WHEN length(%1$s) = 8 AND regexp_matches(%1$s, '^[6-9]') AND substr(%1$s, 1, 2) NOT IN ('77', '78') THEN '9' || %1$s ELSE %1$s END",
    tel_digits
  )
  has_raw <- sprintf("(TRIM(COALESCE(%s, '')) <> '')", tel_col)

  is_placeholder <- sprintf(
    "(%s AND (%s IS NULL OR %s IS NULL OR %s OR %s OR %s))",
    has_raw, tel_digits, ddd_norm, is_repeat, is_seq, is_impossible
  )
  telefone_norm <- sprintf(
    "CASE WHEN (%s IS NOT NULL AND %s IS NOT NULL AND NOT (%s OR %s OR %s)) THEN (%s || %s) ELSE NULL END",
    ddd_norm, tel_digits, is_repeat, is_seq, is_impossible, ddd_norm, dialable
  )
  telefone_valido <- sprintf("((%s) IS NOT NULL)", telefone_norm)

  list(
    ddd_norm = ddd_norm,
    tel_digits = tel_digits,
    is_placeholder = is_placeholder,
    telefone_norm = telefone_norm,
    telefone_valido = telefone_valido
  )
}

#' Build Silver Phone Table with Normalization, Placeholder Flags, and Sharing Counts
#'
#' Sharing is counted over both phone fields. The `is_*_tel` flags refer to the
#' primary number (`telefone_norm`).
#'
#' @param bronze_dir Root Bronze directory.
#' @param silver_dir Root Silver output directory.
#' @param con Active DuckDB connection from [rfb_duckdb_connect()].
#' @param ufs Optional character vector of UFs, or `"ALL"` / `NULL`.
#' @param accountant_threshold Minimum distinct CNPJ roots sharing a phone to
#'   flag `is_provavel_contador_tel` (default `10L`, calibrated on `n = 260` sample).
#'
#' @return Named list of phone summary metrics, carrying `attr(., "metrics_path")`.
#' @export
rfb_silver_phones <- function(bronze_dir,
                              silver_dir,
                              con,
                              ufs = NULL,
                              accountant_threshold = 10L) {
  t0 <- proc.time()[["elapsed"]]
  accountant_threshold <- as.integer(accountant_threshold)
  src_sql <- rfb_estab_parquet_sql(bronze_dir, ufs = ufs)
  p1 <- rfb_clean_phone_sql("ddd_1", "telefone_1")
  p2 <- rfb_clean_phone_sql("ddd_2", "telefone_2")

  DBI::dbExecute(con, sprintf(
    "CREATE OR REPLACE TEMP TABLE tmp_phone_norm AS
     SELECT
       cnpj,
       cnpj_basico,
       uf,
       situacao_cadastral,
       NULLIF(TRIM(COALESCE(ddd_1, '')), '') AS ddd_1_raw,
       NULLIF(TRIM(COALESCE(telefone_1, '')), '') AS telefone_1_raw,
       %s AS ddd_norm,
       %s AS telefone_norm,
       %s AS is_placeholder,
       %s AS telefone_valido,
       %s AS telefone_2_norm
     FROM %s",
    p1$ddd_norm, p1$telefone_norm, p1$is_placeholder, p1$telefone_valido,
    p2$telefone_norm, src_sql
  ))
  on.exit({
    try(DBI::dbExecute(con, "DROP TABLE IF EXISTS tmp_phone_norm"), silent = TRUE)
    try(DBI::dbExecute(con, "DROP TABLE IF EXISTS tmp_phone_counts"), silent = TRUE)
  }, add = TRUE)

  DBI::dbExecute(con, "
    CREATE OR REPLACE TEMP TABLE tmp_phone_counts AS
    SELECT telefone_norm, COUNT(DISTINCT cnpj_basico)::INTEGER AS n_raizes_por_telefone
    FROM (
      SELECT telefone_norm, cnpj_basico FROM tmp_phone_norm WHERE telefone_norm IS NOT NULL
      UNION ALL
      SELECT telefone_2_norm, cnpj_basico FROM tmp_phone_norm WHERE telefone_2_norm IS NOT NULL
    )
    GROUP BY telefone_norm
  ")

  out_dir <- file.path(silver_dir, "phones")
  fs::dir_create(out_dir, recurse = TRUE)
  if (!is.null(ufs) && !identical(toupper(ufs), "ALL")) {
    for (u in unique(toupper(trimws(as.character(ufs))))) {
      pdir <- file.path(out_dir, paste0("uf=", u))
      if (dir.exists(pdir)) unlink(pdir, recursive = TRUE)
    }
  } else {
    existing_parts <- list.dirs(out_dir, recursive = FALSE, full.names = TRUE)
    if (length(existing_parts) > 0L) unlink(existing_parts, recursive = TRUE)
  }

  out_norm <- normalizePath(out_dir, winslash = "/", mustWork = TRUE)
  out_sql <- gsub("'", "''", out_norm, fixed = TRUE)

  copy_sql <- sprintf(
    "COPY (
       SELECT
         n.cnpj,
         n.cnpj_basico,
         n.uf,
         n.situacao_cadastral,
         n.ddd_1_raw,
         n.telefone_1_raw,
         n.ddd_norm,
         n.telefone_norm,
         n.is_placeholder,
         n.telefone_valido,
         n.telefone_2_norm,
         COALESCE(c.n_raizes_por_telefone, 0) AS n_raizes_por_telefone,
         COALESCE(c2.n_raizes_por_telefone, 0) AS n_raizes_por_telefone_2,
         (COALESCE(c.n_raizes_por_telefone, 0) >= %d) AS is_provavel_contador_tel,
         (COALESCE(c.n_raizes_por_telefone, 0) >= 2 AND COALESCE(c.n_raizes_por_telefone, 0) < %d) AS is_zona_cinzenta_tel
       FROM tmp_phone_norm n
       LEFT JOIN tmp_phone_counts c ON n.telefone_norm = c.telefone_norm
       LEFT JOIN tmp_phone_counts c2 ON n.telefone_2_norm = c2.telefone_norm
     ) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD, PARTITION_BY (uf), OVERWRITE_OR_IGNORE true)",
    accountant_threshold, accountant_threshold, out_sql
  )
  DBI::dbExecute(con, copy_sql)

  out_glob <- rfb_estab_parquet_sql(silver_dir, ufs = ufs, subdir = "phones")
  m_row <- DBI::dbGetQuery(con, sprintf("
    SELECT
      COUNT(*)::DOUBLE AS n_rows,
      COUNT(*) FILTER (WHERE telefone_1_raw IS NOT NULL)::DOUBLE AS n_with_phone_raw,
      COUNT(*) FILTER (WHERE telefone_valido)::DOUBLE AS n_telefone_valido,
      COUNT(*) FILTER (WHERE is_placeholder)::DOUBLE AS n_placeholder,
      COUNT(DISTINCT telefone_norm)::DOUBLE AS n_unique_phones,
      COUNT(*) FILTER (WHERE n_raizes_por_telefone >= 2)::DOUBLE AS n_shared_ge2,
      COUNT(*) FILTER (WHERE is_provavel_contador_tel)::DOUBLE AS n_provavel_contador_tel,
      COUNT(*) FILTER (WHERE is_zona_cinzenta_tel)::DOUBLE AS n_zona_cinzenta_tel
    FROM %s
  ", out_glob))

  elapsed <- round(proc.time()[["elapsed"]] - t0, 2)
  metrics <- list(
    generated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    ufs = if (is.null(ufs)) "ALL" else as.character(ufs),
    accountant_threshold = accountant_threshold,
    elapsed_sec = elapsed,
    n_rows = m_row$n_rows[[1L]],
    n_with_phone_raw = m_row$n_with_phone_raw[[1L]],
    n_telefone_valido = m_row$n_telefone_valido[[1L]],
    n_placeholder = m_row$n_placeholder[[1L]],
    n_unique_phones = m_row$n_unique_phones[[1L]],
    n_shared_ge2 = m_row$n_shared_ge2[[1L]],
    n_provavel_contador_tel = m_row$n_provavel_contador_tel[[1L]],
    n_zona_cinzenta_tel = m_row$n_zona_cinzenta_tel[[1L]],
    pct_provavel_contador_tel = if (m_row$n_telefone_valido[[1L]] > 0) {
      round(100 * m_row$n_provavel_contador_tel[[1L]] / m_row$n_telefone_valido[[1L]], 2)
    } else {
      0
    },
    output_dir = out_norm
  )

  metrics_path <- file.path(silver_dir, "phones_metrics.json")
  jsonlite::write_json(metrics, metrics_path, auto_unbox = TRUE, pretty = TRUE)
  attr(metrics, "metrics_path") <- normalizePath(metrics_path, winslash = "/", mustWork = FALSE)
  metrics
}
