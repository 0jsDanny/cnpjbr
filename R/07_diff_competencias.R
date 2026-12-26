# Phase 7: Deterministic Diff Between Two RFB Competências

.rfb_normalize_watchlist <- function(cnpjs, con) {
  if (is.null(cnpjs)) {
    return(list(cnpjs = character(0), basicos = character(0), active = FALSE))
  }

  is_file_like <- is.character(cnpjs) &&
    length(cnpjs) == 1L &&
    !is.na(cnpjs) &&
    !grepl("^[A-Z0-9]{8}$|^[A-Z0-9]{14}$", gsub("[./[:space:]-]", "", toupper(cnpjs))) &&
    (grepl("\\.(csv|parquet|txt)$", cnpjs, ignore.case = TRUE) || grepl("[/\\\\]", cnpjs))

  vals <- if (is.data.frame(cnpjs)) {
    if ("cnpj" %in% names(cnpjs)) {
      cnpjs$cnpj
    } else if ("cnpj_basico" %in% names(cnpjs)) {
      cnpjs$cnpj_basico
    } else {
      cli::cli_abort("{.arg cnpjs} data.frame must contain a {.field cnpj} or {.field cnpj_basico} column.")
    }
  } else if (is_file_like) {
    if (!file.exists(cnpjs)) {
      cli::cli_abort("Watchlist file not found: {.path {cnpjs}}")
    }
    ext <- tolower(tools::file_ext(cnpjs))
    reader <- if (ext == "parquet") {
      sprintf("read_parquet(%s)", .rfb_path_sql(cnpjs))
    } else {
      sprintf("read_csv_auto(%s, all_varchar=true)", .rfb_path_sql(cnpjs))
    }
    cols <- DBI::dbGetQuery(con, sprintf("DESCRIBE SELECT * FROM %s", reader))$column_name
    col <- if ("cnpj" %in% cols) "cnpj" else if ("cnpj_basico" %in% cols) "cnpj_basico" else NULL
    if (is.null(col)) {
      cli::cli_abort("{.arg cnpjs} file {.path {cnpjs}} must contain a {.field cnpj} or {.field cnpj_basico} column.")
    }
    DBI::dbGetQuery(con, sprintf("SELECT %s AS val FROM %s", col, reader))$val
  } else if (is.character(cnpjs)) {
    cnpjs
  } else {
    cli::cli_abort("{.arg cnpjs} must be NULL, a character vector, a data.frame, or a CSV/Parquet path.")
  }

  cleaned <- gsub("[./[:space:]-]", "", toupper(as.character(vals)))
  cleaned <- unique(cleaned[!is.na(cleaned) & nzchar(cleaned)])
  bad <- cleaned[!grepl("^[A-Z0-9]{8}$|^[A-Z0-9]{14}$", cleaned)]
  if (length(bad) > 0L) {
    cli::cli_abort(
      "Invalid {.arg cnpjs} entries: expected 8- or 14-char alphanumeric tokens (got {length(bad)} invalid)."
    )
  }
  list(
    cnpjs = cleaned[nchar(cleaned) == 14L],
    basicos = cleaned[nchar(cleaned) == 8L],
    active = TRUE
  )
}

#' Compare Two Bronze Competências (Establishments and Sócios)
#'
#' Computes openings, reactivations, closures (`baixa`), other inactivations,
#' removals, UF/address/CNAE/contact changes, and partner (`socios`) entries,
#' exits, and qualification changes between two Bronze directories. Checks
#' schema compatibility up front, shards out-of-core via `hash(cnpj) % n_chunks`,
#' verifies exact active-stock reconciliation
#' (`ativos_ant + entradas - saidas == ativos_atu`), and promotes staged
#' ZSTD Parquet outputs atomically only if reconciliation succeeds.
#'
#' @param bronze_dir_ant Path to the earlier Bronze directory.
#' @param bronze_dir_atu Path to the later Bronze directory.
#' @param out_dir Destination directory for `estabelecimentos_diff/`,
#'   `socios_diff/`, and `diff_summary.json`.
#' @param con Active DuckDB connection.
#' @param ufs Character vector of UF codes, or `"ALL"` (default). With a filter,
#'   the join is still national: rows in the filtered UFs in either month are
#'   kept, moves across the boundary count as `n_transferencias_entrada` or
#'   `n_transferencias_saida`, and the stock counts (`n_baixas` and the like)
#'   refer to establishments that were in those UFs.
#' @param cnpjs Optional watchlist filter: `NULL`, character vector of 8- or
#'   14-char CNPJs, `data.frame`, or `.csv`/`.parquet` path.
#' @param include_socios Logical; when `TRUE` (default), also diffs `socios`.
#' @param chunk_rows Target maximum rows per hash shard (default `4000000L`).
#'
#' @return Summary list with stock reconciliation and event counts, plus
#'   `attr(res, "summary_path")`.
#' @export
rfb_diff_competencias <- function(bronze_dir_ant,
                                  bronze_dir_atu,
                                  out_dir,
                                  con,
                                  ufs = "ALL",
                                  cnpjs = NULL,
                                  include_socios = TRUE,
                                  chunk_rows = 4000000L) {
  t0 <- proc.time()[["elapsed"]]
  chunk_rows <- suppressWarnings(as.integer(chunk_rows))
  if (length(chunk_rows) != 1L || is.na(chunk_rows) || chunk_rows < 1L) {
    cli::cli_abort("{.arg chunk_rows} must be a positive integer.")
  }

  estab_ant_root <- file.path(bronze_dir_ant, "estabelecimentos")
  estab_atu_root <- file.path(bronze_dir_atu, "estabelecimentos")
  if (!dir.exists(estab_ant_root) || !dir.exists(estab_atu_root)) {
    cli::cli_abort("Both Bronze directories must contain an {.file estabelecimentos/} folder.")
  }

  estab_ant_glob <- .rfb_path_sql(file.path(estab_ant_root, "**", "*.parquet"))
  estab_atu_glob <- .rfb_path_sql(file.path(estab_atu_root, "**", "*.parquet"))

  # Schema compatibility check
  req_estab_cols <- c(
    "cnpj", "cnpj_basico", "situacao_cadastral", "motivo_situacao_cadastral",
    "data_situacao_cadastral", "data_inicio_atividade", "cnae_fiscal_principal",
    "tipo_logradouro", "logradouro", "numero", "complemento", "bairro", "cep",
    "municipio_tom", "ddd_1", "telefone_1", "correio_eletronico", "uf"
  )
  cols_ant <- DBI::dbGetQuery(con, sprintf(
    "DESCRIBE SELECT * FROM read_parquet(%s, hive_partitioning=true)", estab_ant_glob
  ))$column_name
  cols_atu <- DBI::dbGetQuery(con, sprintf(
    "DESCRIBE SELECT * FROM read_parquet(%s, hive_partitioning=true)", estab_atu_glob
  ))$column_name
  miss_ant <- setdiff(req_estab_cols, cols_ant)
  miss_atu <- setdiff(req_estab_cols, cols_atu)
  if (length(miss_ant) > 0L || length(miss_atu) > 0L) {
    cli::cli_abort(c(
      "Incompatible Bronze {.code estabelecimentos} schema.",
      if (length(miss_ant) > 0L) c("x" = "Missing in anterior: {.val {miss_ant}}"),
      if (length(miss_atu) > 0L) c("x" = "Missing in atual: {.val {miss_atu}}")
    ))
  }

  soc_ant_dir <- file.path(bronze_dir_ant, "socios")
  soc_atu_dir <- file.path(bronze_dir_atu, "socios")
  if (isTRUE(include_socios)) {
    if (!.rfb_has_parquet(soc_ant_dir) || !.rfb_has_parquet(soc_atu_dir)) {
      cli::cli_abort("Both Bronze directories must contain {.file socios/*.parquet} when {.arg include_socios = TRUE}.")
    }
    req_soc_cols <- c(
      "cnpj_basico", "identificador_socio", "nome_socio",
      "cnpj_cpf_socio", "qualificacao_socio", "data_entrada_sociedade"
    )
    sc_ant <- DBI::dbGetQuery(con, sprintf(
      "DESCRIBE SELECT * FROM read_parquet(%s)", .rfb_parquet_glob_sql(soc_ant_dir)
    ))$column_name
    sc_atu <- DBI::dbGetQuery(con, sprintf(
      "DESCRIBE SELECT * FROM read_parquet(%s)", .rfb_parquet_glob_sql(soc_atu_dir)
    ))$column_name
    if (length(setdiff(req_soc_cols, sc_ant)) > 0L || length(setdiff(req_soc_cols, sc_atu)) > 0L) {
      cli::cli_abort("Incompatible Bronze {.code socios} schema between competências.")
    }
  }

  # Optional watchlist setup
  wl <- .rfb_normalize_watchlist(cnpjs, con)
  DBI::dbExecute(con, "DROP TABLE IF EXISTS _rfb_diff_cnpjs;")
  DBI::dbExecute(con, "DROP TABLE IF EXISTS _rfb_diff_basicos;")
  DBI::dbExecute(con, "CREATE TEMP TABLE _rfb_diff_cnpjs (cnpj VARCHAR);")
  DBI::dbExecute(con, "CREATE TEMP TABLE _rfb_diff_basicos (cnpj_basico VARCHAR);")
  on.exit({
    try(DBI::dbExecute(con, "DROP TABLE IF EXISTS _rfb_diff_cnpjs;"), silent = TRUE)
    try(DBI::dbExecute(con, "DROP TABLE IF EXISTS _rfb_diff_basicos;"), silent = TRUE)
    try(DBI::dbExecute(con, "DROP TABLE IF EXISTS _rfb_diff_uf_basicos;"), silent = TRUE)
  }, add = TRUE)

  if (length(wl$cnpjs) > 0L) {
    DBI::dbWriteTable(con, "_rfb_diff_cnpjs", data.frame(cnpj = wl$cnpjs, stringsAsFactors = FALSE), append = TRUE)
  }
  if (length(wl$basicos) > 0L) {
    DBI::dbWriteTable(con, "_rfb_diff_basicos", data.frame(cnpj_basico = wl$basicos, stringsAsFactors = FALSE), append = TRUE)
  }

  # The UF filter is applied after the national join, so a move into or out of the
  # filtered UFs is a transfer and not an opening or a removal.
  uf_filter_active <- !is.null(ufs) && !identical(toupper(ufs), "ALL")
  uf_sql_cond <- ""
  in_a_sql <- "a.cnpj IS NOT NULL"
  in_b_sql <- "b.cnpj IS NOT NULL"
  if (uf_filter_active) {
    req_ufs <- unique(toupper(trimws(as.character(ufs))))
    uf_list <- paste(vapply(req_ufs, .rfb_sql_quote, character(1)), collapse = ", ")
    uf_sql_cond <- sprintf("uf IN (%s)", uf_list)
    in_a_sql <- sprintf("(a.cnpj IS NOT NULL AND COALESCE(a.uf, '') IN (%s))", uf_list)
    in_b_sql <- sprintf("(b.cnpj IS NOT NULL AND COALESCE(b.uf, '') IN (%s))", uf_list)
  }
  wl_estab_cond <- if (wl$active) {
    "(cnpj IN (SELECT cnpj FROM _rfb_diff_cnpjs) OR cnpj_basico IN (SELECT cnpj_basico FROM _rfb_diff_basicos))"
  } else {
    ""
  }

  build_where <- function(parts) {
    parts <- parts[nzchar(parts)]
    if (length(parts) > 0L) paste("WHERE", paste(parts, collapse = " AND ")) else ""
  }

  # Atomic staging directory
  stage_dir <- file.path(out_dir, sprintf(".staging_diff_%d", Sys.getpid()))
  if (dir.exists(stage_dir)) unlink(stage_dir, recursive = TRUE)
  stage_estab <- file.path(stage_dir, "estabelecimentos_diff")
  fs::dir_create(stage_estab, recurse = TRUE)
  on.exit(if (dir.exists(stage_dir)) unlink(stage_dir, recursive = TRUE), add = TRUE)

  # Determine shard count
  if (wl$active) {
    n_chunks <- 1L
  } else {
    n_ant <- as.numeric(DBI::dbGetQuery(con, sprintf(
      "SELECT COUNT(*) AS n FROM read_parquet(%s, hive_partitioning=true)", estab_ant_glob
    ))$n)
    n_atu <- as.numeric(DBI::dbGetQuery(con, sprintf(
      "SELECT COUNT(*) AS n FROM read_parquet(%s, hive_partitioning=true)", estab_atu_glob
    ))$n)
    n_chunks <- max(1L, as.integer(ceiling(max(n_ant, n_atu) / chunk_rows)))
  }

  proj_estab <- paste(
    "cnpj", "cnpj_basico", "uf", "situacao_cadastral",
    "motivo_situacao_cadastral", "data_situacao_cadastral",
    "cnae_fiscal_principal",
    "UPPER(TRIM(COALESCE(tipo_logradouro, ''))) AS tipo_logradouro_n",
    "UPPER(TRIM(COALESCE(logradouro, ''))) AS logradouro_n",
    "UPPER(TRIM(COALESCE(numero, ''))) AS numero_n",
    "UPPER(TRIM(COALESCE(complemento, ''))) AS complemento_n",
    "UPPER(TRIM(COALESCE(bairro, ''))) AS bairro_n",
    "TRIM(COALESCE(cep, '')) AS cep_n",
    "TRIM(COALESCE(municipio_tom, '')) AS municipio_tom_n",
    "TRIM(COALESCE(ddd_1, '')) AS ddd_1_n",
    "TRIM(COALESCE(telefone_1, '')) AS telefone_1_n",
    "UPPER(TRIM(COALESCE(correio_eletronico, ''))) AS email_n",
    sep = ", "
  )

  totals <- c(
    ativos_ant = 0, ativos_atu = 0,
    n_aberturas = 0, n_reativacoes = 0,
    n_baixas = 0, n_inativacoes_outras = 0, n_removidos_ativos = 0,
    n_novos_inativos = 0, n_removidos_inativos = 0,
    n_transferencias_entrada = 0, n_transferencias_saida = 0,
    n_mudou_situacao = 0, n_mudou_uf = 0,
    n_mudou_endereco = 0, n_mudou_cnae = 0, n_mudou_contato = 0,
    n_estab_eventos = 0
  )

  for (chunk_idx in seq.int(0L, n_chunks - 1L)) {
    bucket_cond <- if (n_chunks > 1L) {
      sprintf("hash(COALESCE(cnpj, '')) %% %d = %d", n_chunks, chunk_idx)
    } else {
      ""
    }
    w_sql <- build_where(c(wl_estab_cond, bucket_cond))

    joined_cte <- sprintf(
      paste0(
        "WITH a AS (SELECT %s FROM read_parquet(%s, hive_partitioning=true) %s), ",
        "b AS (SELECT %s FROM read_parquet(%s, hive_partitioning=true) %s), ",
        "j AS (",
        "  SELECT ",
        "    COALESCE(b.cnpj, a.cnpj) AS cnpj, ",
        "    COALESCE(b.cnpj_basico, a.cnpj_basico) AS cnpj_basico, ",
        "    a.cnpj IS NOT NULL AS has_a, ",
        "    b.cnpj IS NOT NULL AS has_b, ",
        "    %s AS in_a, ",
        "    %s AS in_b, ",
        "    a.uf AS uf_ant, b.uf AS uf_atu, ",
        "    a.situacao_cadastral AS situacao_ant, b.situacao_cadastral AS situacao_atu, ",
        "    b.motivo_situacao_cadastral AS motivo_situacao_atu, ",
        "    b.data_situacao_cadastral AS data_situacao_atu, ",
        "    a.cnae_fiscal_principal AS cnae_ant, b.cnae_fiscal_principal AS cnae_atu, ",
        "    a.municipio_tom_n AS municipio_tom_ant, b.municipio_tom_n AS municipio_tom_atu, ",
        "    a.cep_n AS cep_ant, b.cep_n AS cep_atu, ",
        "    (a.cnpj IS NOT NULL AND b.cnpj IS NOT NULL AND COALESCE(a.situacao_cadastral, '') <> COALESCE(b.situacao_cadastral, '')) AS mudou_situacao, ",
        "    (a.cnpj IS NOT NULL AND b.cnpj IS NOT NULL AND COALESCE(a.uf, '') <> COALESCE(b.uf, '')) AS mudou_uf, ",
        "    (a.cnpj IS NOT NULL AND b.cnpj IS NOT NULL AND (",
        "       a.tipo_logradouro_n <> b.tipo_logradouro_n OR a.logradouro_n <> b.logradouro_n OR ",
        "       a.numero_n <> b.numero_n OR a.complemento_n <> b.complemento_n OR ",
        "       a.bairro_n <> b.bairro_n OR a.cep_n <> b.cep_n OR a.municipio_tom_n <> b.municipio_tom_n",
        "    )) AS mudou_endereco, ",
        "    (a.cnpj IS NOT NULL AND b.cnpj IS NOT NULL AND COALESCE(a.cnae_fiscal_principal, '') <> COALESCE(b.cnae_fiscal_principal, '')) AS mudou_cnae, ",
        "    (a.cnpj IS NOT NULL AND b.cnpj IS NOT NULL AND (",
        "       a.ddd_1_n <> b.ddd_1_n OR a.telefone_1_n <> b.telefone_1_n OR a.email_n <> b.email_n",
        "    )) AS mudou_contato ",
        "  FROM a FULL OUTER JOIN b ON a.cnpj = b.cnpj ",
        "  WHERE %s OR %s",
        ") "
      ),
      proj_estab, estab_ant_glob, w_sql,
      proj_estab, estab_atu_glob, w_sql,
      in_a_sql, in_b_sql,
      in_a_sql, in_b_sql
    )

    out_file <- file.path(stage_estab, sprintf("part-%d.parquet", chunk_idx))
    copy_sql <- sprintf(
      paste0(
        "COPY (%s",
        "SELECT ",
        "  cnpj, cnpj_basico, ",
        "  CASE ",
        "    WHEN NOT has_a AND situacao_atu = '02' THEN 'abertura' ",
        "    WHEN NOT has_a THEN 'novo_inativo' ",
        "    WHEN NOT has_b THEN 'removido_base' ",
        "    WHEN COALESCE(situacao_ant, '') <> '02' AND situacao_atu = '02' THEN 'reativacao' ",
        "    WHEN situacao_ant = '02' AND situacao_atu = '08' THEN 'baixa' ",
        "    WHEN situacao_ant = '02' AND COALESCE(situacao_atu, '') <> '02' THEN 'inativacao_outra' ",
        "    ELSE 'alteracao' ",
        "  END AS evento, ",
        "  uf_ant, uf_atu, situacao_ant, situacao_atu, motivo_situacao_atu, data_situacao_atu, ",
        "  cnae_ant, cnae_atu, municipio_tom_ant, municipio_tom_atu, cep_ant, cep_atu, ",
        "  mudou_situacao, mudou_uf, mudou_endereco, mudou_cnae, mudou_contato ",
        "FROM j ",
        "WHERE NOT has_a OR NOT has_b OR mudou_situacao OR mudou_uf OR mudou_endereco OR mudou_cnae OR mudou_contato",
        ") TO %s (FORMAT PARQUET, COMPRESSION ZSTD)"
      ),
      joined_cte,
      .rfb_path_sql(out_file)
    )
    # Materialize stats in a second fast pass reusing exact join condition
    # Wait: use one temp table per shard? No — stats query is pure aggregation without writing,
    # keeping COPY streaming straight to Parquet!
    DBI::dbExecute(con, copy_sql)

    stats_sql <- paste0(
      joined_cte,
      "SELECT ",
      "  COALESCE(SUM(CASE WHEN in_a AND situacao_ant = '02' THEN 1 ELSE 0 END), 0) AS ativos_ant, ",
      "  COALESCE(SUM(CASE WHEN in_b AND situacao_atu = '02' THEN 1 ELSE 0 END), 0) AS ativos_atu, ",
      "  COALESCE(SUM(CASE WHEN NOT has_a AND situacao_atu = '02' THEN 1 ELSE 0 END), 0) AS n_aberturas, ",
      "  COALESCE(SUM(CASE WHEN has_a AND in_b AND COALESCE(situacao_ant, '') <> '02' AND situacao_atu = '02' THEN 1 ELSE 0 END), 0) AS n_reativacoes, ",
      "  COALESCE(SUM(CASE WHEN in_a AND situacao_ant = '02' AND has_b AND situacao_atu = '08' THEN 1 ELSE 0 END), 0) AS n_baixas, ",
      "  COALESCE(SUM(CASE WHEN in_a AND situacao_ant = '02' AND has_b AND COALESCE(situacao_atu, '') NOT IN ('02', '08') THEN 1 ELSE 0 END), 0) AS n_inativacoes_outras, ",
      "  COALESCE(SUM(CASE WHEN in_a AND situacao_ant = '02' AND NOT has_b THEN 1 ELSE 0 END), 0) AS n_removidos_ativos, ",
      "  COALESCE(SUM(CASE WHEN NOT has_a AND COALESCE(situacao_atu, '') <> '02' THEN 1 ELSE 0 END), 0) AS n_novos_inativos, ",
      "  COALESCE(SUM(CASE WHEN in_a AND COALESCE(situacao_ant, '') <> '02' AND NOT has_b THEN 1 ELSE 0 END), 0) AS n_removidos_inativos, ",
      "  COALESCE(SUM(CASE WHEN has_a AND NOT in_a AND situacao_ant = '02' AND in_b AND situacao_atu = '02' THEN 1 ELSE 0 END), 0) AS n_transferencias_entrada, ",
      "  COALESCE(SUM(CASE WHEN in_a AND situacao_ant = '02' AND has_b AND NOT in_b AND situacao_atu = '02' THEN 1 ELSE 0 END), 0) AS n_transferencias_saida, ",
      "  COALESCE(SUM(CASE WHEN mudou_situacao THEN 1 ELSE 0 END), 0) AS n_mudou_situacao, ",
      "  COALESCE(SUM(CASE WHEN mudou_uf THEN 1 ELSE 0 END), 0) AS n_mudou_uf, ",
      "  COALESCE(SUM(CASE WHEN mudou_endereco THEN 1 ELSE 0 END), 0) AS n_mudou_endereco, ",
      "  COALESCE(SUM(CASE WHEN mudou_cnae THEN 1 ELSE 0 END), 0) AS n_mudou_cnae, ",
      "  COALESCE(SUM(CASE WHEN mudou_contato THEN 1 ELSE 0 END), 0) AS n_mudou_contato, ",
      "  COALESCE(SUM(CASE WHEN NOT has_a OR NOT has_b OR mudou_situacao OR mudou_uf OR mudou_endereco OR mudou_cnae OR mudou_contato THEN 1 ELSE 0 END), 0) AS n_estab_eventos ",
      "FROM j"
    )
    st <- DBI::dbGetQuery(con, stats_sql)
    for (nm in names(totals)) {
      totals[[nm]] <- totals[[nm]] + as.numeric(st[[nm]])
    }
    cli::cli_alert_info(
      "Estab diff shard {chunk_idx + 1L}/{n_chunks}: {format(as.numeric(st$n_estab_eventos), big.mark = ',')} event rows"
    )
  }

  entradas_ativos <- totals[["n_aberturas"]] + totals[["n_reativacoes"]] +
    totals[["n_transferencias_entrada"]]
  saidas_ativos <- totals[["n_baixas"]] + totals[["n_inativacoes_outras"]] +
    totals[["n_removidos_ativos"]] + totals[["n_transferencias_saida"]]
  reconciliacao_ok <- (totals[["ativos_ant"]] + entradas_ativos - saidas_ativos == totals[["ativos_atu"]])
  if (!isTRUE(reconciliacao_ok)) {
    cli::cli_abort(
      "Stock reconciliation failed (staged output discarded): {totals[['ativos_ant']]} + {entradas_ativos} - {saidas_ativos} != {totals[['ativos_atu']]}."
    )
  }

  # Optional socios diff
  socios_totals <- list(
    included = isTRUE(include_socios),
    n_entrada = 0,
    n_saida = 0,
    n_mudou_qualificacao = 0,
    n_chunks = 0L
  )

  if (isTRUE(include_socios)) {
    stage_soc <- file.path(stage_dir, "socios_diff")
    fs::dir_create(stage_soc, recurse = TRUE)
    soc_ant_glob <- .rfb_parquet_glob_sql(soc_ant_dir)
    soc_atu_glob <- .rfb_parquet_glob_sql(soc_atu_dir)

    soc_filter <- if (wl$active) {
      "cnpj_basico IN (SELECT substr(cnpj, 1, 8) FROM _rfb_diff_cnpjs UNION SELECT cnpj_basico FROM _rfb_diff_basicos)"
    } else if (uf_filter_active) {
      DBI::dbExecute(con, "DROP TABLE IF EXISTS _rfb_diff_uf_basicos;")
      DBI::dbExecute(con, sprintf(
        "CREATE TEMP TABLE _rfb_diff_uf_basicos AS SELECT DISTINCT cnpj_basico FROM read_parquet(%s, hive_partitioning=true) WHERE %s UNION SELECT DISTINCT cnpj_basico FROM read_parquet(%s, hive_partitioning=true) WHERE %s",
        estab_ant_glob, uf_sql_cond, estab_atu_glob, uf_sql_cond
      ))
      "cnpj_basico IN (SELECT cnpj_basico FROM _rfb_diff_uf_basicos)"
    } else {
      ""
    }

    n_chunks_soc <- if (wl$active) {
      1L
    } else {
      ws <- build_where(c(soc_filter))
      ns_ant <- as.numeric(DBI::dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM read_parquet(%s) %s", soc_ant_glob, ws))$n)
      ns_atu <- as.numeric(DBI::dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM read_parquet(%s) %s", soc_atu_glob, ws))$n)
      max(1L, as.integer(ceiling(max(ns_ant, ns_atu) / chunk_rows)))
    }
    socios_totals$n_chunks <- n_chunks_soc

    for (chunk_idx in seq.int(0L, n_chunks_soc - 1L)) {
      bucket_cond <- if (n_chunks_soc > 1L) {
        sprintf("hash(COALESCE(cnpj_basico, '')) %% %d = %d", n_chunks_soc, chunk_idx)
      } else {
        ""
      }
      ws <- build_where(c(soc_filter, bucket_cond))
      soc_cte <- sprintf(
        paste0(
          "WITH sa AS (",
          "  SELECT cnpj_basico, UPPER(TRIM(COALESCE(nome_socio, ''))) AS nome_norm, ",
          "         COALESCE(cnpj_cpf_socio, '') AS cpf_norm, ",
          "         MAX(qualificacao_socio) AS qualificacao_socio, ",
          "         MAX(identificador_socio) AS identificador_socio, ",
          "         MAX(data_entrada_sociedade) AS data_entrada_sociedade ",
          "  FROM read_parquet(%s) %s ",
          "  GROUP BY 1, 2, 3",
          "), sb AS (",
          "  SELECT cnpj_basico, UPPER(TRIM(COALESCE(nome_socio, ''))) AS nome_norm, ",
          "         COALESCE(cnpj_cpf_socio, '') AS cpf_norm, ",
          "         MAX(qualificacao_socio) AS qualificacao_socio, ",
          "         MAX(identificador_socio) AS identificador_socio, ",
          "         MAX(data_entrada_sociedade) AS data_entrada_sociedade ",
          "  FROM read_parquet(%s) %s ",
          "  GROUP BY 1, 2, 3",
          "), sj AS (",
          "  SELECT ",
          "    COALESCE(sb.cnpj_basico, sa.cnpj_basico) AS cnpj_basico, ",
          "    COALESCE(sb.nome_norm, sa.nome_norm) AS nome_socio_norm, ",
          "    COALESCE(sb.cpf_norm, sa.cpf_norm) AS cnpj_cpf_socio, ",
          "    CASE ",
          "      WHEN sa.cnpj_basico IS NULL THEN 'entrada' ",
          "      WHEN sb.cnpj_basico IS NULL THEN 'saida' ",
          "      ELSE 'mudou_qualificacao' ",
          "    END AS evento, ",
          "    sa.qualificacao_socio AS qualificacao_ant, ",
          "    sb.qualificacao_socio AS qualificacao_atu, ",
          "    COALESCE(sb.identificador_socio, sa.identificador_socio) AS identificador_socio, ",
          "    COALESCE(sb.data_entrada_sociedade, sa.data_entrada_sociedade) AS data_entrada_sociedade ",
          "  FROM sa FULL OUTER JOIN sb ",
          "    ON sa.cnpj_basico = sb.cnpj_basico AND sa.nome_norm = sb.nome_norm AND sa.cpf_norm = sb.cpf_norm ",
          "  WHERE sa.cnpj_basico IS NULL OR sb.cnpj_basico IS NULL ",
          "     OR COALESCE(sa.qualificacao_socio, '') <> COALESCE(sb.qualificacao_socio, '')",
          ") "
        ),
        soc_ant_glob, ws,
        soc_atu_glob, ws
      )
      out_soc <- file.path(stage_soc, sprintf("part-%d.parquet", chunk_idx))
      DBI::dbExecute(con, sprintf(
        "COPY (%sSELECT * FROM sj) TO %s (FORMAT PARQUET, COMPRESSION ZSTD)",
        soc_cte, .rfb_path_sql(out_soc)
      ))
      sc_st <- DBI::dbGetQuery(con, sprintf(
        "SELECT evento, COUNT(*) AS n FROM read_parquet(%s) GROUP BY evento",
        .rfb_path_sql(out_soc)
      ))
      if (nrow(sc_st) > 0L) {
        for (i in seq_len(nrow(sc_st))) {
          ev <- sc_st$evento[[i]]
          if (ev == "entrada") socios_totals$n_entrada <- socios_totals$n_entrada + as.numeric(sc_st$n[[i]])
          if (ev == "saida") socios_totals$n_saida <- socios_totals$n_saida + as.numeric(sc_st$n[[i]])
          if (ev == "mudou_qualificacao") socios_totals$n_mudou_qualificacao <- socios_totals$n_mudou_qualificacao + as.numeric(sc_st$n[[i]])
        }
      }
      cli::cli_alert_info("Socios diff shard {chunk_idx + 1L}/{n_chunks_soc} complete")
    }
  }

  # Promote staged outputs atomically
  fs::dir_create(out_dir, recurse = TRUE)
  dst_estab <- file.path(out_dir, "estabelecimentos_diff")
  if (dir.exists(dst_estab)) unlink(dst_estab, recursive = TRUE)
  if (!file.rename(stage_estab, dst_estab)) {
    cli::cli_abort("Failed to promote staged {.file estabelecimentos_diff} directory.")
  }
  if (isTRUE(include_socios)) {
    dst_soc <- file.path(out_dir, "socios_diff")
    if (dir.exists(dst_soc)) unlink(dst_soc, recursive = TRUE)
    if (!file.rename(file.path(stage_dir, "socios_diff"), dst_soc)) {
      cli::cli_abort("Failed to promote staged {.file socios_diff} directory.")
    }
  }
  unlink(stage_dir, recursive = TRUE)

  elapsed <- round(proc.time()[["elapsed"]] - t0, 2)
  summary <- list(
    competencia_ant = basename(normalizePath(bronze_dir_ant, winslash = "/", mustWork = FALSE)),
    competencia_atu = basename(normalizePath(bronze_dir_atu, winslash = "/", mustWork = FALSE)),
    ufs = if (uf_filter_active) toupper(ufs) else "ALL",
    watchlist_active = wl$active,
    n_chunks_estab = n_chunks,
    ativos_ant = totals[["ativos_ant"]],
    ativos_atu = totals[["ativos_atu"]],
    entradas_ativos = entradas_ativos,
    saidas_ativos = saidas_ativos,
    reconciliacao_ok = reconciliacao_ok,
    n_aberturas = totals[["n_aberturas"]],
    n_reativacoes = totals[["n_reativacoes"]],
    n_baixas = totals[["n_baixas"]],
    n_inativacoes_outras = totals[["n_inativacoes_outras"]],
    n_removidos_ativos = totals[["n_removidos_ativos"]],
    n_novos_inativos = totals[["n_novos_inativos"]],
    n_removidos_inativos = totals[["n_removidos_inativos"]],
    n_transferencias_entrada = totals[["n_transferencias_entrada"]],
    n_transferencias_saida = totals[["n_transferencias_saida"]],
    n_mudou_situacao = totals[["n_mudou_situacao"]],
    n_mudou_uf = totals[["n_mudou_uf"]],
    n_mudou_endereco = totals[["n_mudou_endereco"]],
    n_mudou_cnae = totals[["n_mudou_cnae"]],
    n_mudou_contato = totals[["n_mudou_contato"]],
    n_estab_eventos = totals[["n_estab_eventos"]],
    socios = socios_totals,
    elapsed_sec = elapsed
  )

  summary_path <- file.path(out_dir, "diff_summary.json")
  jsonlite::write_json(summary, summary_path, auto_unbox = TRUE, pretty = TRUE)
  attr(summary, "summary_path") <- summary_path
  summary
}
