# Phase 6: Queryable, LGPD-safe Gold Layer and Out-of-Core Search

.rfb_sql_quote <- function(x) {
  sprintf("'%s'", gsub("'", "''", as.character(x), fixed = TRUE))
}

.rfb_path_sql <- function(path) {
  .rfb_sql_quote(normalizePath(path, winslash = "/", mustWork = FALSE))
}

.rfb_has_parquet <- function(dir_path) {
  dir.exists(dir_path) &&
    length(list.files(dir_path, pattern = "\\.parquet$", full.names = FALSE)) > 0L
}

.rfb_parquet_glob_sql <- function(dir_path) {
  .rfb_path_sql(file.path(dir_path, "*.parquet"))
}

.rfb_normalize_opt_out <- function(opt_out, con) {
  if (is.null(opt_out)) {
    return(character(0))
  }
  is_formatted_cnpj <- is.character(opt_out) &&
    length(opt_out) == 1L &&
    !is.na(opt_out) &&
    grepl("^[A-Z0-9]{14}$", gsub("[./[:space:]-]", "", toupper(opt_out)))
  is_file_like <- is.character(opt_out) &&
    length(opt_out) == 1L &&
    !is.na(opt_out) &&
    !is_formatted_cnpj &&
    (grepl("\\.(csv|parquet|txt)$", opt_out, ignore.case = TRUE) || grepl("[/\\\\]", opt_out))

  vals <- if (is.data.frame(opt_out)) {
    if (!"cnpj" %in% names(opt_out)) {
      cli::cli_abort("{.arg opt_out} data.frame must contain a {.field cnpj} column.")
    }
    opt_out$cnpj
  } else if (is_file_like) {
    if (!file.exists(opt_out)) {
      cli::cli_abort("Opt-out file not found: {.path {opt_out}}")
    }
    ext <- tolower(tools::file_ext(opt_out))
    reader <- if (ext == "parquet") {
      sprintf("read_parquet(%s)", .rfb_path_sql(opt_out))
    } else {
      sprintf("read_csv_auto(%s, all_varchar=true)", .rfb_path_sql(opt_out))
    }
    cols <- DBI::dbGetQuery(con, sprintf("DESCRIBE SELECT * FROM %s", reader))$column_name
    if (!"cnpj" %in% cols) {
      cli::cli_abort("{.arg opt_out} file {.path {opt_out}} must contain a {.field cnpj} column.")
    }
    DBI::dbGetQuery(con, sprintf("SELECT cnpj FROM %s", reader))$cnpj
  } else if (is.character(opt_out)) {
    opt_out
  } else {
    cli::cli_abort("{.arg opt_out} must be NULL, a character vector, a data.frame, or a CSV/Parquet path.")
  }

  cleaned <- gsub("[./[:space:]-]", "", toupper(as.character(vals)))
  cleaned <- unique(cleaned[!is.na(cleaned) & nzchar(cleaned)])
  bad <- cleaned[!grepl("^[A-Z0-9]{14}$", cleaned)]
  if (length(bad) > 0L) {
    cli::cli_abort(
      "Invalid {.arg opt_out} CNPJ(s): expected 14 alphanumeric characters after stripping punctuation (got {length(bad)} invalid entr{?y/ies})."
    )
  }
  cleaned
}

.rfb_register_cpf_macros <- function(con) {
  DBI::dbExecute(con, paste0(
    "CREATE OR REPLACE TEMP MACRO _rfb_is_valid_cpf(d) AS ",
    "d IS NOT NULL AND LENGTH(d) = 11 AND d <> repeat(substr(d, 1, 1), 11) ",
    "AND (((CAST(substr(d,1,1) AS INT)*10 + CAST(substr(d,2,1) AS INT)*9 + CAST(substr(d,3,1) AS INT)*8 + ",
    "      CAST(substr(d,4,1) AS INT)*7  + CAST(substr(d,5,1) AS INT)*6 + CAST(substr(d,6,1) AS INT)*5 + ",
    "      CAST(substr(d,7,1) AS INT)*4  + CAST(substr(d,8,1) AS INT)*3 + CAST(substr(d,9,1) AS INT)*2) * 10 % 11) % 10 = CAST(substr(d,10,1) AS INT)) ",
    "AND (((CAST(substr(d,1,1) AS INT)*11 + CAST(substr(d,2,1) AS INT)*10 + CAST(substr(d,3,1) AS INT)*9 + ",
    "      CAST(substr(d,4,1) AS INT)*8  + CAST(substr(d,5,1) AS INT)*7  + CAST(substr(d,6,1) AS INT)*6 + ",
    "      CAST(substr(d,7,1) AS INT)*5  + CAST(substr(d,8,1) AS INT)*4  + CAST(substr(d,9,1) AS INT)*3 + ",
    "      CAST(substr(d,10,1) AS INT)*2) * 10 % 11) % 10 = CAST(substr(d,11,1) AS INT));"
  ))
  # Candidates are (a) 3-3-3-2 groups, even when glued to other digits, and
  # (b) any run of exactly 11 digits, whatever the grouping. Only candidates with
  # valid check digits count, so phones and lot numbers are rarely touched.
  run <- paste0("[0-9](?:", .rfb_cpf_sep, "[0-9])*")
  # Cheap gate: with fewer than 11 digits there is nothing to mask or redact.
  # Very few rows pass it, so the costly expressions only run on those.
  DBI::dbExecute(con, paste0(
    "CREATE OR REPLACE TEMP MACRO _rfb_has_11_digits(s) AS ",
    "COALESCE(regexp_matches(s, '(?:[0-9][^0-9]*){11}'), FALSE);"
  ))
  DBI::dbExecute(con, paste0(
    "CREATE OR REPLACE TEMP MACRO _rfb_cpf_hits(s) AS list_filter(list_concat(",
    "  regexp_extract_all(regexp_replace(s, '[0-9]{12,}', ' ', 'g'), '", .rfb_cpf_grouped, "'), ",
    "  list_filter(regexp_extract_all(s, '", run, "'), ",
    "    lambda r: length(regexp_replace(r, '[^0-9]', '', 'g')) = 11)), ",
    "  lambda x: _rfb_is_valid_cpf(regexp_replace(x, '[^0-9]', '', 'g')));"
  ))
  DBI::dbExecute(con, paste0(
    "CREATE OR REPLACE TEMP MACRO _rfb_has_valid_cpf(s) AS ",
    "CASE WHEN _rfb_has_11_digits(s) THEN COALESCE(len(_rfb_cpf_hits(s)) > 0, FALSE) ",
    "ELSE FALSE END;"
  ))
  DBI::dbExecute(con, paste0(
    "CREATE OR REPLACE TEMP MACRO _rfb_redact_valid_cpf(s) AS ",
    "CASE WHEN _rfb_has_valid_cpf(s) THEN list_reduce(list_prepend(s, _rfb_cpf_hits(s)), ",
    "  lambda acc, hit: replace(acc, hit, '[CPF_REDACTED]')) ELSE s END;"
  ))
  invisible(TRUE)
}

.rfb_precisao_tiers <- c(
  "numero",
  "numero_aproximado",
  "logradouro",
  "cep",
  "localidade",
  "municipio"
)

#' Build the Queryable, LGPD-Safe Gold Layer
#'
#' Joins Bronze (`estabelecimentos`, `empresas`, `simples`, and auxiliary
#' tables) with Silver (`emails`, `phones`, `shared_contacts`, `geocoded`) one
#' UF partition at a time, masks exposed CPFs in `razao_social`, `nome_fantasia`
#' and the address fields (`logradouro`, `numero`, `complemento`, `bairro`),
#' nulls `email_norm` when the address contains a valid CPF (modulo 11), applies
#' an optional strict CNPJ `opt_out` list, stages output atomically, verifies
#' zero remaining valid CPFs in those columns, and promotes ZSTD Parquet
#' partitions to
#' `<gold_dir>/estabelecimentos/uf=XX/part-*.parquet`.
#'
#' @param bronze_dir Path to the Bronze directory for one competência.
#' @param silver_dir Path to the Silver directory for one competência.
#' @param gold_dir Destination path for the Gold directory.
#' @param con Active DuckDB connection.
#' @param ufs Character vector of UF codes, or `"ALL"`.
#' @param tom_ibge_path Path to the `tom_ibge.csv` lookup table.
#' @param opt_out Optional CNPJ opt-out specification: `NULL`, character vector,
#'   `data.frame` with a `cnpj` column, or path to a `.csv`/`.parquet` file with
#'   a `cnpj` column.
#' @param competencia Optional competência label; defaults to `basename(bronze_dir)`.
#' @param chunk_rows Target maximum rows per Parquet shard within each UF
#'   (default `4000000L`). Larger UFs are deterministically sharded by
#'   `hash(cnpj_basico) % n_chunks` to bound DuckDB join memory.
#'
#' @return A list of summary metrics with `attr(res, "metrics_path")` pointing
#'   to `<gold_dir>/gold_metrics.json`.
#' @export
rfb_gold_build <- function(bronze_dir,
                           silver_dir,
                           gold_dir,
                           con,
                           ufs = "ALL",
                           tom_ibge_path = "data/reference/tom_ibge.csv",
                           opt_out = NULL,
                           competencia = NULL,
                           chunk_rows = 4000000L) {
  t0 <- proc.time()[["elapsed"]]
  chunk_rows <- suppressWarnings(as.integer(chunk_rows))
  if (length(chunk_rows) != 1L || is.na(chunk_rows) || chunk_rows < 1L) {
    cli::cli_abort("{.arg chunk_rows} must be a positive integer.")
  }
  estab_root <- file.path(bronze_dir, "estabelecimentos")
  if (!dir.exists(estab_root)) {
    cli::cli_abort("Bronze estabelecimentos directory not found: {.path {estab_root}}")
  }

  avail_dirs <- list.dirs(estab_root, recursive = FALSE, full.names = FALSE)
  avail_ufs <- sort(toupper(sub("^uf=", "", avail_dirs[grepl("^uf=", avail_dirs)])))
  if (length(avail_ufs) == 0L) {
    cli::cli_abort("No {.code uf=*} partitions found in {.path {estab_root}}.")
  }

  if (!is.null(ufs) && !identical(toupper(ufs), "ALL")) {
    req_ufs <- unique(toupper(trimws(as.character(ufs))))
    target_ufs <- intersect(avail_ufs, req_ufs)
    missing_ufs <- setdiff(req_ufs, avail_ufs)
    if (length(missing_ufs) > 0L) {
      cli::cli_warn("Skipping missing Bronze UF partitions: {.val {missing_ufs}}")
    }
  } else {
    target_ufs <- avail_ufs
  }
  if (length(target_ufs) == 0L) {
    cli::cli_abort("No matching UF partitions to build in {.path {estab_root}}.")
  }

  comp_val <- if (!is.null(competencia) && nzchar(competencia)) {
    as.character(competencia)
  } else {
    basename(normalizePath(bronze_dir, winslash = "/", mustWork = FALSE))
  }
  ingested_at <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

  # Prepare opt-out temporary table
  opt_out_cnpjs <- .rfb_normalize_opt_out(opt_out, con)
  DBI::dbExecute(con, "DROP TABLE IF EXISTS _rfb_opt_out;")
  DBI::dbExecute(con, "CREATE TEMP TABLE _rfb_opt_out (cnpj VARCHAR);")
  on.exit(try(DBI::dbExecute(con, "DROP TABLE IF EXISTS _rfb_opt_out;"), silent = TRUE), add = TRUE)
  if (length(opt_out_cnpjs) > 0L) {
    DBI::dbWriteTable(
      con,
      "_rfb_opt_out",
      data.frame(cnpj = opt_out_cnpjs, stringsAsFactors = FALSE),
      append = TRUE
    )
  }

  # Register independent CPF modulo-11 check macros
  .rfb_register_cpf_macros(con)

  # Optional cross-UF tables
  empresas_dir <- file.path(bronze_dir, "empresas")
  simples_dir <- file.path(bronze_dir, "simples")
  cnaes_file <- file.path(bronze_dir, "auxiliares", "cnaes.parquet")
  naturezas_file <- file.path(bronze_dir, "auxiliares", "naturezas.parquet")
  municipios_file <- file.path(bronze_dir, "auxiliares", "municipios.parquet")
  shared_dir <- file.path(silver_dir, "shared_contacts")

  has_empresas <- .rfb_has_parquet(empresas_dir)
  has_simples <- .rfb_has_parquet(simples_dir)
  has_cnaes <- file.exists(cnaes_file)
  has_naturezas <- file.exists(naturezas_file)
  has_municipios <- file.exists(municipios_file)
  has_tom_ibge <- !is.null(tom_ibge_path) && nzchar(tom_ibge_path) && file.exists(tom_ibge_path)
  has_shared <- .rfb_has_parquet(shared_dir)

  final_estab <- file.path(gold_dir, "estabelecimentos")
  stage_estab <- file.path(gold_dir, sprintf(".staging_estabelecimentos_%d", Sys.getpid()))
  if (dir.exists(stage_estab)) {
    unlink(stage_estab, recursive = TRUE)
  }
  fs::dir_create(stage_estab, recurse = TRUE)
  on.exit(
    if (dir.exists(stage_estab)) unlink(stage_estab, recursive = TRUE),
    add = TRUE
  )

  n_bronze_total <- 0
  n_gold_total <- 0
  written_files <- character(0)
  per_uf <- list()

  for (uf_val in target_ufs) {
    t_uf <- proc.time()[["elapsed"]]
    uf_estab_dir <- file.path(estab_root, paste0("uf=", uf_val))
    if (!.rfb_has_parquet(uf_estab_dir)) {
      cli::cli_warn("Skipping empty UF partition: {.val {uf_val}}")
      next
    }

    uf_emails_dir <- file.path(silver_dir, "emails", paste0("uf=", uf_val))
    uf_phones_dir <- file.path(silver_dir, "phones", paste0("uf=", uf_val))
    uf_geo_dir <- file.path(silver_dir, "geocoded", paste0("uf=", uf_val))

    has_emails <- .rfb_has_parquet(uf_emails_dir)
    has_phones <- .rfb_has_parquet(uf_phones_dir)
    has_geo <- .rfb_has_parquet(uf_geo_dir)

    estab_sql <- .rfb_parquet_glob_sql(uf_estab_dir)
    n_bronze <- as.numeric(DBI::dbGetQuery(
      con,
      sprintf("SELECT COUNT(*) AS n FROM read_parquet(%s)", estab_sql)
    )$n)

    out_dir <- file.path(stage_estab, paste0("uf=", uf_val))
    fs::dir_create(out_dir, recurse = TRUE)
    n_chunks <- max(1L, as.integer(ceiling(n_bronze / chunk_rows)))

    # Expressions with graceful typed NULL fallbacks. Names get the layout mask
    # first and then the check-digit pass; address fields only the latter. The
    # gate stays outside so the mask is not evaluated for the other rows.
    redact <- function(col, expr = col) {
      sprintf(
        "CASE WHEN _rfb_has_11_digits(%s) THEN _rfb_redact_valid_cpf(%s) ELSE %s END",
        col, expr, col
      )
    }
    razao_expr <- if (has_empresas) {
      redact("emp.razao_social", rfb_mask_mei_cpf_sql("emp.razao_social"))
    } else {
      "CAST(NULL AS VARCHAR)"
    }
    fantasia_expr <- redact("e.nome_fantasia", rfb_mask_mei_cpf_sql("e.nome_fantasia"))
    cnae_desc_expr <- if (has_cnaes) "cn.descricao" else "CAST(NULL AS VARCHAR)"
    porte_expr <- if (has_empresas) "emp.porte_empresa" else "CAST(NULL AS VARCHAR)"
    nat_expr <- if (has_empresas) "emp.natureza_juridica" else "CAST(NULL AS VARCHAR)"
    nat_desc_expr <- if (has_empresas && has_naturezas) "nat.descricao" else "CAST(NULL AS VARCHAR)"
    cap_expr <- if (has_empresas) "emp.capital_social" else "CAST(NULL AS DOUBLE)"

    simp_opt_expr <- if (has_simples) "s.opcao_simples" else "CAST(NULL AS VARCHAR)"
    simp_dt_expr <- if (has_simples) "s.data_opcao_simples" else "CAST(NULL AS DATE)"
    mei_opt_expr <- if (has_simples) "s.opcao_mei" else "CAST(NULL AS VARCHAR)"
    mei_dt_expr <- if (has_simples) "s.data_opcao_mei" else "CAST(NULL AS DATE)"

    cep_clean_fallback <- rfb_clean_cep_sql("e.cep")
    cep_clean_expr <- if (has_geo) sprintf("COALESCE(g.cep_clean, %s)", cep_clean_fallback) else cep_clean_fallback

    mun_ibge_expr <- if (has_geo && has_tom_ibge) {
      "COALESCE(g.municipio_ibge, tom.municipio_ibge)"
    } else if (has_geo) {
      "g.municipio_ibge"
    } else if (has_tom_ibge) {
      "tom.municipio_ibge"
    } else {
      "CAST(NULL AS VARCHAR)"
    }

    mun_nome_expr <- if (has_tom_ibge && has_municipios) {
      "COALESCE(tom.nome_ibge, mun.descricao)"
    } else if (has_tom_ibge) {
      "tom.nome_ibge"
    } else if (has_municipios) {
      "mun.descricao"
    } else {
      "CAST(NULL AS VARCHAR)"
    }

    lat_expr <- if (has_geo) "g.lat" else "CAST(NULL AS DOUBLE)"
    lon_expr <- if (has_geo) "g.lon" else "CAST(NULL AS DOUBLE)"
    prec_expr <- if (has_geo) "g.precisao" else "CAST(NULL AS VARCHAR)"
    desvio_expr <- if (has_geo) "g.desvio_metros" else "CAST(NULL AS INTEGER)"
    setor_expr <- if (has_geo) "g.cod_setor" else "CAST(NULL AS VARCHAR)"

    email_cols <- if (has_emails) {
      c(
        "CASE WHEN _rfb_has_valid_cpf(em.email_norm) THEN NULL ELSE em.email_norm END AS email_norm",
        "CASE WHEN _rfb_has_valid_cpf(em.email_norm) THEN NULL ELSE em.email_domain END AS email_domain",
        "CASE WHEN _rfb_has_valid_cpf(em.email_norm) THEN FALSE ELSE em.email_sintaxe_ok END AS email_sintaxe_ok",
        "CASE WHEN _rfb_has_valid_cpf(em.email_norm) THEN FALSE ELSE em.email_dominio_valido END AS email_dominio_valido",
        "em.is_disposable AS is_disposable",
        "em.is_role_based AS is_role_based",
        "em.n_raizes_por_email AS n_raizes_por_email",
        "em.is_provavel_contador AS is_provavel_contador",
        "em.is_zona_cinzenta AS is_zona_cinzenta"
      )
    } else {
      c(
        "CAST(NULL AS VARCHAR) AS email_norm",
        "CAST(NULL AS VARCHAR) AS email_domain",
        "CAST(NULL AS BOOLEAN) AS email_sintaxe_ok",
        "CAST(NULL AS BOOLEAN) AS email_dominio_valido",
        "CAST(NULL AS BOOLEAN) AS is_disposable",
        "CAST(NULL AS BOOLEAN) AS is_role_based",
        "CAST(NULL AS INTEGER) AS n_raizes_por_email",
        "CAST(NULL AS BOOLEAN) AS is_provavel_contador",
        "CAST(NULL AS BOOLEAN) AS is_zona_cinzenta"
      )
    }

    email_shared_cols <- if (has_emails && has_shared) {
      c(
        "sce.tipo_compartilhamento AS email_tipo_compartilhamento",
        "sce.origem_socio AS email_origem_socio"
      )
    } else {
      c(
        "CAST(NULL AS VARCHAR) AS email_tipo_compartilhamento",
        "CAST(NULL AS VARCHAR) AS email_origem_socio"
      )
    }

    phone_cols <- if (has_phones) {
      c(
        "ph.ddd_norm AS ddd_norm",
        "ph.telefone_norm AS telefone_norm",
        "ph.telefone_valido AS telefone_valido",
        "ph.is_placeholder AS is_placeholder",
        "ph.telefone_2_norm AS telefone_2_norm",
        "ph.n_raizes_por_telefone AS n_raizes_por_telefone",
        "ph.is_provavel_contador_tel AS is_provavel_contador_tel",
        "ph.is_zona_cinzenta_tel AS is_zona_cinzenta_tel"
      )
    } else {
      c(
        "CAST(NULL AS VARCHAR) AS ddd_norm",
        "CAST(NULL AS VARCHAR) AS telefone_norm",
        "CAST(NULL AS BOOLEAN) AS telefone_valido",
        "CAST(NULL AS BOOLEAN) AS is_placeholder",
        "CAST(NULL AS VARCHAR) AS telefone_2_norm",
        "CAST(NULL AS INTEGER) AS n_raizes_por_telefone",
        "CAST(NULL AS BOOLEAN) AS is_provavel_contador_tel",
        "CAST(NULL AS BOOLEAN) AS is_zona_cinzenta_tel"
      )
    }

    phone_shared_cols <- if (has_phones && has_shared) {
      c(
        "scp.tipo_compartilhamento AS telefone_tipo_compartilhamento",
        "scp.origem_socio AS telefone_origem_socio"
      )
    } else {
      c(
        "CAST(NULL AS VARCHAR) AS telefone_tipo_compartilhamento",
        "CAST(NULL AS VARCHAR) AS telefone_origem_socio"
      )
    }

    select_cols <- c(
      "e.cnpj AS cnpj",
      "e.cnpj_basico AS cnpj_basico",
      "e.identificador_matriz_filial AS identificador_matriz_filial",
      sprintf("%s AS razao_social", razao_expr),
      sprintf("%s AS nome_fantasia", fantasia_expr),
      "e.situacao_cadastral AS situacao_cadastral",
      "e.data_situacao_cadastral AS data_situacao_cadastral",
      "e.motivo_situacao_cadastral AS motivo_situacao_cadastral",
      "e.data_inicio_atividade AS data_inicio_atividade",
      "e.cnae_fiscal_principal AS cnae_fiscal_principal",
      sprintf("%s AS cnae_principal_descricao", cnae_desc_expr),
      "e.cnae_fiscal_secundaria AS cnae_fiscal_secundaria",
      sprintf("%s AS porte_empresa", porte_expr),
      sprintf("%s AS natureza_juridica", nat_expr),
      sprintf("%s AS natureza_juridica_descricao", nat_desc_expr),
      sprintf("%s AS capital_social", cap_expr),
      sprintf("%s AS opcao_simples", simp_opt_expr),
      sprintf("%s AS data_opcao_simples", simp_dt_expr),
      sprintf("%s AS opcao_mei", mei_opt_expr),
      sprintf("%s AS data_opcao_mei", mei_dt_expr),
      "e.tipo_logradouro AS tipo_logradouro",
      sprintf("%s AS logradouro", redact("e.logradouro")),
      sprintf("%s AS numero", redact("e.numero")),
      sprintf("%s AS complemento", redact("e.complemento")),
      sprintf("%s AS bairro", redact("e.bairro")),
      "e.cep AS cep",
      sprintf("%s AS cep_clean", cep_clean_expr),
      "e.municipio_tom AS municipio_tom",
      sprintf("%s AS municipio_ibge", mun_ibge_expr),
      sprintf("%s AS municipio_nome", mun_nome_expr),
      sprintf("%s AS lat", lat_expr),
      sprintf("%s AS lon", lon_expr),
      sprintf("%s AS precisao", prec_expr),
      sprintf("%s AS desvio_metros", desvio_expr),
      sprintf("%s AS cod_setor", setor_expr),
      email_cols,
      email_shared_cols,
      phone_cols,
      phone_shared_cols,
      sprintf("%s AS competencia_rfb", .rfb_sql_quote(comp_val)),
      sprintf("%s AS ingested_at", .rfb_sql_quote(ingested_at))
    )

    n_gold <- 0
    for (chunk_idx in seq.int(0L, n_chunks - 1L)) {
      out_file <- file.path(out_dir, sprintf("part-%d.parquet", chunk_idx))
      bucket_where <- if (n_chunks > 1L) {
        sprintf("WHERE hash(COALESCE(cnpj_basico, '')) %% %d = %d", n_chunks, chunk_idx)
      } else {
        ""
      }

      estab_src <- if (n_chunks > 1L) {
        sprintf("(SELECT * FROM read_parquet(%s) %s) e", estab_sql, bucket_where)
      } else {
        sprintf("read_parquet(%s) e", estab_sql)
      }

      joins <- character(0)
      if (has_empresas) {
        joins <- c(joins, sprintf(
          paste0(
            "LEFT JOIN (",
            "SELECT cnpj_basico, razao_social, natureza_juridica, porte_empresa, capital_social ",
            "FROM read_parquet(%s) %s ",
            "QUALIFY ROW_NUMBER() OVER (",
            "PARTITION BY cnpj_basico ",
            "ORDER BY ",
            "(razao_social IS NOT NULL AND TRIM(razao_social) <> '') DESC, ",
            "(COALESCE(natureza_juridica, '0000') <> '0000') DESC, ",
            "(porte_empresa IS NOT NULL) DESC",
            ") = 1",
            ") emp ON emp.cnpj_basico = e.cnpj_basico"
          ),
          .rfb_parquet_glob_sql(empresas_dir),
          bucket_where
        ))
      }
      if (has_simples) {
        joins <- c(joins, sprintf(
          "LEFT JOIN (SELECT * FROM read_parquet(%s) %s) s ON s.cnpj_basico = e.cnpj_basico",
          .rfb_parquet_glob_sql(simples_dir),
          bucket_where
        ))
      }
      if (has_cnaes) {
        joins <- c(joins, sprintf(
          "LEFT JOIN read_parquet(%s) cn ON cn.codigo = e.cnae_fiscal_principal",
          .rfb_path_sql(cnaes_file)
        ))
      }
      if (has_empresas && has_naturezas) {
        joins <- c(joins, sprintf(
          "LEFT JOIN read_parquet(%s) nat ON nat.codigo = emp.natureza_juridica",
          .rfb_path_sql(naturezas_file)
        ))
      }
      if (has_municipios) {
        joins <- c(joins, sprintf(
          "LEFT JOIN read_parquet(%s) mun ON mun.codigo = e.municipio_tom",
          .rfb_path_sql(municipios_file)
        ))
      }
      if (has_tom_ibge) {
        joins <- c(joins, sprintf(
          "LEFT JOIN read_csv(%s, header=true, all_varchar=true) tom ON tom.municipio_tom = e.municipio_tom",
          .rfb_path_sql(tom_ibge_path)
        ))
      }
      if (has_emails) {
        joins <- c(joins, sprintf(
          "LEFT JOIN (SELECT * FROM read_parquet(%s) %s) em ON em.cnpj = e.cnpj",
          .rfb_parquet_glob_sql(uf_emails_dir),
          bucket_where
        ))
      }
      if (has_phones) {
        joins <- c(joins, sprintf(
          "LEFT JOIN (SELECT * FROM read_parquet(%s) %s) ph ON ph.cnpj = e.cnpj",
          .rfb_parquet_glob_sql(uf_phones_dir),
          bucket_where
        ))
      }
      if (has_geo) {
        joins <- c(joins, sprintf(
          "LEFT JOIN (SELECT * FROM read_parquet(%s) %s) g ON g.cnpj = e.cnpj",
          .rfb_parquet_glob_sql(uf_geo_dir),
          bucket_where
        ))
      }
      if (has_emails && has_shared) {
        joins <- c(joins, sprintf(
          "LEFT JOIN (SELECT contato_norm, tipo_compartilhamento, origem_socio FROM read_parquet(%s) WHERE tipo_contato = 'email') sce ON sce.contato_norm = em.email_norm",
          .rfb_parquet_glob_sql(shared_dir)
        ))
      }
      if (has_phones && has_shared) {
        joins <- c(joins, sprintf(
          "LEFT JOIN (SELECT contato_norm, tipo_compartilhamento, origem_socio FROM read_parquet(%s) WHERE tipo_contato = 'telefone') scp ON scp.contato_norm = ph.telefone_norm",
          .rfb_parquet_glob_sql(shared_dir)
        ))
      }
      joins <- c(joins, "LEFT JOIN _rfb_opt_out oo ON oo.cnpj = e.cnpj")

      query_sql <- sprintf(
        "SELECT %s FROM %s %s WHERE oo.cnpj IS NULL",
        paste(select_cols, collapse = ",\n       "),
        estab_src,
        paste(joins, collapse = "\n  ")
      )
      copy_sql <- sprintf(
        "COPY (%s) TO %s (FORMAT PARQUET, COMPRESSION ZSTD)",
        query_sql,
        .rfb_path_sql(out_file)
      )
      DBI::dbExecute(con, copy_sql)

      n_part <- as.numeric(DBI::dbGetQuery(
        con,
        sprintf("SELECT COUNT(*) AS n FROM read_parquet(%s)", .rfb_path_sql(out_file))
      )$n)
      n_gold <- n_gold + n_part
      written_files <- c(written_files, out_file)
    }
    if (n_gold > n_bronze) {
      cli::cli_abort(
        "Join fan-out detected in UF {.val {uf_val}}: Gold rows ({n_gold}) > Bronze rows ({n_bronze})."
      )
    }

    n_bronze_total <- n_bronze_total + n_bronze
    n_gold_total <- n_gold_total + n_gold
    per_uf[[uf_val]] <- list(
      n_bronze = n_bronze,
      n_gold = n_gold,
      n_opt_out_removed = n_bronze - n_gold,
      n_chunks = n_chunks,
      has_emails = has_emails,
      has_phones = has_phones,
      has_geocoded = has_geo,
      elapsed_sec = round(proc.time()[["elapsed"]] - t_uf, 2)
    )
    cli::cli_alert_success(
      "Gold {uf_val}: {format(n_gold, big.mark = ',')} rows ({n_chunks} shard(s), {round(proc.time()[['elapsed']] - t_uf, 1)}s)"
    )
  }

  # Independent LGPD verification (modulo-11 CPF check) inside staging
  file_list_sql <- paste(vapply(written_files, .rfb_path_sql, character(1)), collapse = ", ")
  cpf_check_sql <- sprintf(
    paste0(
      "SELECT ",
      "  SUM(CASE WHEN _rfb_has_valid_cpf(razao_social) THEN 1 ELSE 0 END) AS n_razao, ",
      "  SUM(CASE WHEN _rfb_has_valid_cpf(nome_fantasia) THEN 1 ELSE 0 END) AS n_fantasia, ",
      "  SUM(CASE WHEN _rfb_has_valid_cpf(email_norm) THEN 1 ELSE 0 END) AS n_email, ",
      "  SUM(CASE WHEN _rfb_has_valid_cpf(logradouro) OR _rfb_has_valid_cpf(numero) ",
      "    OR _rfb_has_valid_cpf(complemento) OR _rfb_has_valid_cpf(bairro) THEN 1 ELSE 0 END) AS n_endereco ",
      "FROM read_parquet([%s])"
    ),
    file_list_sql
  )
  cpf_res <- DBI::dbGetQuery(con, cpf_check_sql)
  n_cpf_razao <- as.numeric(cpf_res$n_razao)
  n_cpf_fantasia <- as.numeric(cpf_res$n_fantasia)
  n_cpf_email <- as.numeric(cpf_res$n_email)
  n_cpf_endereco <- as.numeric(cpf_res$n_endereco)
  n_cpf_exposed <- n_cpf_razao + n_cpf_fantasia + n_cpf_email + n_cpf_endereco
  if (n_cpf_exposed > 0) {
    cli::cli_abort(
      "LGPD check failed (staged output discarded): valid CPF detected in razao_social={n_cpf_razao}, nome_fantasia={n_cpf_fantasia}, email_norm={n_cpf_email}, address={n_cpf_endereco}."
    )
  }

  # Promote staged partitions only after all checks pass
  fs::dir_create(final_estab, recurse = TRUE)
  for (uf_val in names(per_uf)) {
    src_dir <- file.path(stage_estab, paste0("uf=", uf_val))
    dst_dir <- file.path(final_estab, paste0("uf=", uf_val))
    fs::dir_create(dst_dir, recurse = TRUE)
    old_parts <- list.files(dst_dir, pattern = "^part-[0-9]+\\.parquet$", full.names = TRUE)
    if (length(old_parts) > 0L) {
      unlink(old_parts)
    }
    new_parts <- list.files(src_dir, pattern = "^part-[0-9]+\\.parquet$", full.names = TRUE)
    ok <- file.rename(new_parts, file.path(dst_dir, basename(new_parts)))
    if (!all(ok)) {
      cli::cli_abort("Failed to promote staged Gold shards for UF {.val {uf_val}}.")
    }
  }
  unlink(stage_estab, recursive = TRUE)

  elapsed <- round(proc.time()[["elapsed"]] - t0, 2)
  metrics <- list(
    competencia = comp_val,
    ingested_at = ingested_at,
    ufs = names(per_uf),
    n_rows_bronze = n_bronze_total,
    n_rows_gold = n_gold_total,
    n_opt_out_removed = n_bronze_total - n_gold_total,
    n_cpf_exposed_razao = n_cpf_razao,
    n_cpf_exposed_fantasia = n_cpf_fantasia,
    n_cpf_exposed_email = n_cpf_email,
    n_cpf_exposed_endereco = n_cpf_endereco,
    n_cpf_exposed = n_cpf_exposed,
    elapsed_sec = elapsed,
    per_uf = per_uf
  )

  metrics_path <- file.path(gold_dir, "gold_metrics.json")
  jsonlite::write_json(metrics, metrics_path, auto_unbox = TRUE, pretty = TRUE)
  attr(metrics, "metrics_path") <- metrics_path
  metrics
}

#' Search the Gold Layer Out-of-Core via DuckDB
#'
#' Queries `<gold_dir>/estabelecimentos` with partition pruning by `uf` and
#' safe RAM handling: when `output_path` is provided, DuckDB writes directly via
#' `COPY ... TO` (`.parquet` or `.csv`) without collecting rows into R; when
#' `output_path` is `NULL`, counts matching rows first and warns if `limit`
#' truncates the returned `data.frame`.
#'
#' @param gold_dir Path to the Gold directory for one competência. When `NULL`,
#'   resolved from `rfb_load_config()` and `competencia` (picking the latest
#'   available directory when `competencia` is `NULL` or `"latest"`).
#' @param uf Optional character vector of UF codes for partition pruning.
#' @param municipio Optional character vector of municipality names (matched
#'   case- and accent-insensitively on `municipio_nome`).
#' @param municipio_ibge Optional character vector of 7-digit IBGE codes.
#' @param cnae Optional character vector of CNAE codes or prefixes (e.g.
#'   `"56112"` matches all subclasses starting with `56112`; 7 digits match
#'   exact `cnae_fiscal_principal`).
#' @param situacao Optional character vector of `situacao_cadastral` codes
#'   (default `"02"` for active; `NULL` disables the filter).
#' @param data_inicio_min,data_inicio_max Optional minimum/maximum
#'   `data_inicio_atividade` (`Date` or `"YYYY-MM-DD"`).
#' @param precisao_min Optional minimum geocoding precision tier, ordered from
#'   best to worst: `"numero"`, `"numero_aproximado"`, `"logradouro"`, `"cep"`,
#'   `"localidade"`, `"municipio"`.
#' @param excluir_contadores Logical; when `TRUE`, drops entire establishment
#'   rows flagged with `is_provavel_contador` or `is_provavel_contador_tel`.
#' @param mascarar_contadores Logical; when `TRUE`, keeps the establishment row
#'   and replaces `email_norm`/`email_domain` with `NULL` when
#'   `is_provavel_contador` is `TRUE`, and `ddd_norm`/`telefone_norm` with `NULL`
#'   when `is_provavel_contador_tel` is `TRUE`.
#' @param only_valid_email Logical; when `TRUE`, keeps rows with
#'   `email_sintaxe_ok` and `email_dominio_valido`.
#' @param only_valid_phone Logical; when `TRUE`, keeps rows with
#'   `telefone_valido`.
#' @param limit Maximum number of rows collected into R when `output_path` is
#'   `NULL` (default `10000L`).
#' @param output_path Optional destination `.parquet` or `.csv` file path.
#' @param con Optional active DuckDB connection.
#' @param competencia Optional competência subdirectory name when `gold_dir` is
#'   `NULL`.
#'
#' @return A `data.frame` (with `n_total` and `truncated` attributes) when
#'   `output_path` is `NULL`; otherwise invisibly returns a list with
#'   `output_path`, `n_rows`, and `truncated = FALSE`.
#' @export
rfb_buscar <- function(gold_dir = NULL,
                       uf = NULL,
                       municipio = NULL,
                       municipio_ibge = NULL,
                       cnae = NULL,
                       situacao = "02",
                       data_inicio_min = NULL,
                       data_inicio_max = NULL,
                       precisao_min = NULL,
                       excluir_contadores = FALSE,
                       mascarar_contadores = FALSE,
                       only_valid_email = FALSE,
                       only_valid_phone = FALSE,
                       limit = 10000L,
                       output_path = NULL,
                       con = NULL,
                       competencia = NULL) {
  if (is.null(gold_dir)) {
    cfg <- rfb_load_config()
    gold_root <- file.path(cfg$warehouse_dir, "gold")
    if (is.null(competencia) || identical(competencia, "latest")) {
      cand <- list.dirs(gold_root, recursive = FALSE, full.names = TRUE)
      cand <- cand[dir.exists(file.path(cand, "estabelecimentos"))]
      if (length(cand) == 0L) {
        cli::cli_abort("No Gold datasets found under {.path {gold_root}}.")
      }
      gold_dir <- sort(cand, decreasing = TRUE)[[1L]]
    } else {
      gold_dir <- file.path(gold_root, competencia)
    }
  }

  estab_root <- file.path(gold_dir, "estabelecimentos")
  if (!dir.exists(estab_root)) {
    cli::cli_abort("Gold estabelecimentos directory not found: {.path {estab_root}}")
  }

  own_con <- is.null(con)
  if (own_con) {
    con <- rfb_duckdb_connect(memory_limit = "4GB", threads = 4L)
    on.exit(rfb_duckdb_disconnect(con), add = TRUE)
  }

  # Partition pruning by UF
  if (!is.null(uf)) {
    req_ufs <- unique(toupper(trimws(as.character(uf))))
    req_ufs <- req_ufs[!is.na(req_ufs) & nzchar(req_ufs)]
    part_files <- unlist(lapply(req_ufs, function(u) {
      p <- file.path(estab_root, paste0("uf=", u))
      if (dir.exists(p)) list.files(p, pattern = "\\.parquet$", full.names = TRUE) else character(0)
    }), use.names = FALSE)
    if (length(part_files) == 0L) {
      if (!is.null(output_path)) {
        cli::cli_warn("No Gold partitions found for UF(s) {.val {req_ufs}}; nothing written.")
        return(invisible(list(output_path = output_path, n_rows = 0, truncated = FALSE)))
      }
      empty <- data.frame()
      attr(empty, "n_total") <- 0
      attr(empty, "truncated") <- FALSE
      return(empty)
    }
    from_sql <- sprintf(
      "read_parquet([%s], hive_partitioning=true)",
      paste(vapply(part_files, .rfb_path_sql, character(1)), collapse = ", ")
    )
  } else {
    from_sql <- sprintf(
      "read_parquet(%s, hive_partitioning=true)",
      .rfb_path_sql(file.path(estab_root, "**", "*.parquet"))
    )
  }

  clauses <- character(0)

  if (!is.null(uf)) {
    req_ufs <- unique(toupper(trimws(as.character(uf))))
    req_ufs <- req_ufs[!is.na(req_ufs) & nzchar(req_ufs)]
    clauses <- c(clauses, sprintf(
      "uf IN (%s)",
      paste(vapply(req_ufs, .rfb_sql_quote, character(1)), collapse = ", ")
    ))
  }
  if (!is.null(municipio)) {
    muns <- unique(toupper(trimws(as.character(municipio))))
    muns <- muns[!is.na(muns) & nzchar(muns)]
    if (length(muns) > 0L) {
      mun_vals <- sprintf("strip_accents(UPPER(%s))", vapply(muns, .rfb_sql_quote, character(1)))
      clauses <- c(clauses, sprintf(
        "strip_accents(UPPER(municipio_nome)) IN (%s)",
        paste(mun_vals, collapse = ", ")
      ))
    }
  }
  if (!is.null(municipio_ibge)) {
    ibges <- unique(trimws(as.character(municipio_ibge)))
    ibges <- ibges[!is.na(ibges) & nzchar(ibges)]
    if (length(ibges) > 0L) {
      clauses <- c(clauses, sprintf(
        "municipio_ibge IN (%s)",
        paste(vapply(ibges, .rfb_sql_quote, character(1)), collapse = ", ")
      ))
    }
  }
  if (!is.null(cnae)) {
    codes <- unique(gsub("[^0-9]", "", as.character(cnae)))
    codes <- codes[!is.na(codes) & nzchar(codes)]
    if (length(codes) == 0L) {
      cli::cli_abort("{.arg cnae} must contain at least one numeric code or prefix.")
    }
    cnae_parts <- ifelse(
      nchar(codes) >= 7L,
      sprintf("cnae_fiscal_principal = %s", vapply(codes, .rfb_sql_quote, character(1))),
      sprintf("cnae_fiscal_principal LIKE %s", vapply(paste0(codes, "%"), .rfb_sql_quote, character(1)))
    )
    clauses <- c(clauses, sprintf("(%s)", paste(cnae_parts, collapse = " OR ")))
  }
  if (!is.null(situacao)) {
    sits <- unique(trimws(as.character(situacao)))
    sits <- sits[!is.na(sits) & nzchar(sits)]
    if (length(sits) > 0L) {
      clauses <- c(clauses, sprintf(
        "situacao_cadastral IN (%s)",
        paste(vapply(sits, .rfb_sql_quote, character(1)), collapse = ", ")
      ))
    }
  }
  if (!is.null(data_inicio_min)) {
    dmin <- format(as.Date(data_inicio_min), "%Y-%m-%d")
    if (is.na(dmin)) cli::cli_abort("Invalid {.arg data_inicio_min}.")
    clauses <- c(clauses, sprintf("data_inicio_atividade >= DATE %s", .rfb_sql_quote(dmin)))
  }
  if (!is.null(data_inicio_max)) {
    dmax <- format(as.Date(data_inicio_max), "%Y-%m-%d")
    if (is.na(dmax)) cli::cli_abort("Invalid {.arg data_inicio_max}.")
    clauses <- c(clauses, sprintf("data_inicio_atividade <= DATE %s", .rfb_sql_quote(dmax)))
  }
  if (!is.null(precisao_min)) {
    if (!is.character(precisao_min) || length(precisao_min) != 1L || !precisao_min %in% .rfb_precisao_tiers) {
      cli::cli_abort(
        "{.arg precisao_min} must be one of: {.val {.rfb_precisao_tiers}}."
      )
    }
    allowed <- .rfb_precisao_tiers[seq_len(match(precisao_min, .rfb_precisao_tiers))]
    clauses <- c(clauses, sprintf(
      "precisao IN (%s)",
      paste(vapply(allowed, .rfb_sql_quote, character(1)), collapse = ", ")
    ))
  }
  if (isTRUE(excluir_contadores)) {
    clauses <- c(clauses, "NOT COALESCE(is_provavel_contador, FALSE) AND NOT COALESCE(is_provavel_contador_tel, FALSE)")
  }
  if (isTRUE(only_valid_email)) {
    clauses <- c(clauses, "COALESCE(email_sintaxe_ok, FALSE) AND COALESCE(email_dominio_valido, FALSE)")
  }
  if (isTRUE(only_valid_phone)) {
    clauses <- c(clauses, "COALESCE(telefone_valido, FALSE)")
  }

  where_sql <- if (length(clauses) > 0L) paste("WHERE", paste(clauses, collapse = " AND ")) else ""
  select_sql <- if (isTRUE(mascarar_contadores)) {
    paste0(
      "SELECT * REPLACE (",
      "CASE WHEN COALESCE(is_provavel_contador, FALSE) THEN NULL ELSE email_norm END AS email_norm, ",
      "CASE WHEN COALESCE(is_provavel_contador, FALSE) THEN NULL ELSE email_domain END AS email_domain, ",
      "CASE WHEN COALESCE(is_provavel_contador_tel, FALSE) THEN NULL ELSE ddd_norm END AS ddd_norm, ",
      "CASE WHEN COALESCE(is_provavel_contador_tel, FALSE) THEN NULL ELSE telefone_norm END AS telefone_norm",
      ")"
    )
  } else {
    "SELECT *"
  }
  base_sql <- sprintf("%s FROM %s %s", select_sql, from_sql, where_sql)

  if (!is.null(output_path)) {
    ext <- tolower(tools::file_ext(output_path))
    fmt_sql <- if (ext == "parquet") {
      "FORMAT PARQUET, COMPRESSION ZSTD"
    } else if (ext == "csv") {
      "FORMAT CSV, HEADER"
    } else {
      cli::cli_abort("{.arg output_path} must end with {.val .parquet} or {.val .csv}.")
    }
    fs::dir_create(dirname(output_path), recurse = TRUE)
    DBI::dbExecute(con, sprintf("COPY (%s) TO %s (%s)", base_sql, .rfb_path_sql(output_path), fmt_sql))
    n_rows <- if (ext == "parquet") {
      as.numeric(DBI::dbGetQuery(
        con,
        sprintf("SELECT COUNT(*) AS n FROM read_parquet(%s)", .rfb_path_sql(output_path))
      )$n)
    } else {
      as.numeric(DBI::dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM %s %s", from_sql, where_sql))$n)
    }
    return(invisible(list(output_path = output_path, n_rows = n_rows, truncated = FALSE)))
  }

  n_total <- as.numeric(DBI::dbGetQuery(
    con,
    sprintf("SELECT COUNT(*) AS n FROM %s %s", from_sql, where_sql)
  )$n)

  if (!is.null(limit) && is.finite(limit)) {
    lim <- as.integer(limit)
    if (is.na(lim) || lim < 0L) {
      cli::cli_abort("{.arg limit} must be a non-negative integer.")
    }
    query_sql <- sprintf("%s LIMIT %d", base_sql, lim)
  } else {
    query_sql <- base_sql
  }

  df <- DBI::dbGetQuery(con, query_sql)
  truncated <- n_total > nrow(df)
  if (truncated) {
    cli::cli_warn(c(
      "Result truncated to {format(nrow(df), big.mark = ',')} of {format(n_total, big.mark = ',')} matching rows.",
      "i" = "Pass {.arg output_path} (`.parquet` or `.csv`) to export all rows without exhausting RAM."
    ))
  }
  attr(df, "n_total") <- n_total
  attr(df, "truncated") <- truncated
  df
}
