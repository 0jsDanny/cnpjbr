#' Return Explicit Schema Metadata for an RFB CNPJ Table
#'
#' All identifier and code columns remain `VARCHAR` to preserve leading zeros
#' and support IN RFB 2.229/2024 alphanumeric CNPJs.
#'
#' @param table Character scalar table name (e.g. `"estabelecimentos"`,
#'   `"empresas"`, `"socios"`, `"simples"`, `"municipios"`, `"cnaes"`,
#'   `"motivos"`, `"naturezas"`, `"paises"`, `"qualificacoes"`).
#'
#' @return Named list with `table`, `group`, `cols`, `date_cols`, and
#'   `numeric_cols`.
#' @export
rfb_bronze_schema <- function(table) {
  tbl <- tolower(trimws(as.character(table)))

  schemas <- list(
    estabelecimentos = list(
      table = "estabelecimentos",
      group = "estabelecimentos",
      cols = c(
        "cnpj_basico", "cnpj_ordem", "cnpj_dv",
        "identificador_matriz_filial", "nome_fantasia",
        "situacao_cadastral", "data_situacao_cadastral",
        "motivo_situacao_cadastral", "nome_cidade_exterior", "pais",
        "data_inicio_atividade", "cnae_fiscal_principal",
        "cnae_fiscal_secundaria", "tipo_logradouro", "logradouro",
        "numero", "complemento", "bairro", "cep", "uf", "municipio_tom",
        "ddd_1", "telefone_1", "ddd_2", "telefone_2", "ddd_fax", "fax",
        "correio_eletronico", "situacao_especial", "data_situacao_especial"
      ),
      date_cols = c(
        "data_situacao_cadastral",
        "data_inicio_atividade",
        "data_situacao_especial"
      ),
      numeric_cols = character()
    ),
    empresas = list(
      table = "empresas",
      group = "empresas",
      cols = c(
        "cnpj_basico", "razao_social", "natureza_juridica",
        "qualificacao_responsavel", "capital_social",
        "porte_empresa", "ente_federativo_responsavel"
      ),
      date_cols = character(),
      numeric_cols = "capital_social"
    ),
    socios = list(
      table = "socios",
      group = "socios",
      cols = c(
        "cnpj_basico", "identificador_socio", "nome_socio",
        "cnpj_cpf_socio", "qualificacao_socio", "data_entrada_sociedade",
        "pais", "representante_legal", "nome_representante",
        "qualificacao_representante_legal", "faixa_etaria"
      ),
      date_cols = "data_entrada_sociedade",
      numeric_cols = character()
    ),
    simples = list(
      table = "simples",
      group = "simples",
      cols = c(
        "cnpj_basico", "opcao_simples", "data_opcao_simples",
        "data_exclusao_simples", "opcao_mei", "data_opcao_mei",
        "data_exclusao_mei"
      ),
      date_cols = c(
        "data_opcao_simples", "data_exclusao_simples",
        "data_opcao_mei", "data_exclusao_mei"
      ),
      numeric_cols = character()
    ),
    cnaes = list(
      table = "cnaes", group = "auxiliares",
      cols = c("codigo", "descricao"), date_cols = character(), numeric_cols = character()
    ),
    motivos = list(
      table = "motivos", group = "auxiliares",
      cols = c("codigo", "descricao"), date_cols = character(), numeric_cols = character()
    ),
    municipios = list(
      table = "municipios", group = "auxiliares",
      cols = c("codigo", "descricao"), date_cols = character(), numeric_cols = character()
    ),
    naturezas = list(
      table = "naturezas", group = "auxiliares",
      cols = c("codigo", "descricao"), date_cols = character(), numeric_cols = character()
    ),
    paises = list(
      table = "paises", group = "auxiliares",
      cols = c("codigo", "descricao"), date_cols = character(), numeric_cols = character()
    ),
    qualificacoes = list(
      table = "qualificacoes", group = "auxiliares",
      cols = c("codigo", "descricao"), date_cols = character(), numeric_cols = character()
    )
  )

  if (!tbl %in% names(schemas)) {
    cli::cli_abort("Unknown RFB table {.val {table}}. Valid: {.val {names(schemas)}}.")
  }
  schemas[[tbl]]
}

#' Detect Logical RFB Table Name from a ZIP or CSV Filename
#'
#' @param filename Character scalar filename or path.
#'
#' @return Lowercase table name matching [rfb_bronze_schema()].
#' @keywords internal
rfb_detect_table_name <- function(filename) {
  base <- basename(as.character(filename))
  stem <- tolower(sub("\\.(zip|csv)$", "", base, ignore.case = TRUE))
  stem <- sub("[0-9]+$", "", stem)

  known <- c(
    "estabelecimentos", "empresas", "socios", "simples",
    "cnaes", "motivos", "municipios", "naturezas", "paises", "qualificacoes"
  )
  if (!stem %in% known) {
    cli::cli_abort("Cannot detect RFB table name from {.file {base}}.")
  }
  stem
}

#' Extract Part Identifier from an RFB Filename
#'
#' @param filename Character scalar filename or path.
#'
#' @return Character scalar (e.g. `"0"`..`"9"` or `"full"`).
#' @keywords internal
rfb_detect_part_id <- function(filename) {
  base <- basename(as.character(filename))
  stem <- sub("\\.(zip|csv)$", "", base, ignore.case = TRUE)
  m <- regmatches(stem, regexpr("[0-9]+$", stem))
  if (length(m) == 1L && nzchar(m)) m else "full"
}

#' DuckDB SQL Expression Converting RFB `AAAAMMDD` Date Strings to `DATE`
#'
#' Maps `""`, `"0"`, `"00000000"`, and malformed dates to `NULL`.
#'
#' @param col Raw SQL column name.
#'
#' @return Character scalar SQL expression.
#' @keywords internal
rfb_parse_date_sql <- function(col) {
  sprintf(
    "CASE WHEN regexp_matches(TRIM(COALESCE(%s, '')), '^[0-9]{8}$') AND TRIM(%s) <> '00000000' THEN TRY_STRPTIME(TRIM(%s), '%%Y%%m%%d')::DATE ELSE NULL END",
    col, col, col
  )
}

#' Stream-Sanitize Non-Latin1 C1 and NUL Bytes to ASCII Space
#'
#' @details
#' Verified on `2026-12-25` against `2026-12`: real RFB `Estabelecimentos` CSVs
#' contain a few stray `0x8F` (undefined in ISO-8859-1 and CP1252) and `0x00`
#' (NUL) bytes that cause DuckDB 2.0.1's strict `encoding='latin-1'` reader to
#' abort even with `ignore_errors=true`. Streaming in 32 MB raw chunks avoids
#' 32-bit `seek()` limits on >4 GB files on Windows while leaving valid
#' ISO-8859-1 bytes (`0xA0..0xFF`, e.g., `Á`, `É`, `Ç`, `Ã`) intact.
#'
#' @param src_path Source CSV path.
#' @param dst_path Destination sanitized CSV path.
#' @param chunk_bytes Integer chunk size in bytes (default 32 MB).
#'
#' @return Numeric scalar count of replaced bytes.
#' @keywords internal
rfb_sanitize_latin1_file <- function(src_path, dst_path, chunk_bytes = 33554432L) {
  con_in <- file(src_path, open = "rb")
  on.exit(close(con_in), add = TRUE)
  con_out <- file(dst_path, open = "wb")
  on.exit(close(con_out), add = TRUE)

  n_replaced <- 0
  repeat {
    buf <- readBin(con_in, what = "raw", n = chunk_bytes)
    if (length(buf) == 0L) break
    bad <- (buf == as.raw(0x00L)) | (buf >= as.raw(0x80L) & buf <= as.raw(0x9FL))
    if (any(bad)) {
      n_replaced <- n_replaced + sum(bad)
      buf[bad] <- as.raw(0x20L)
    }
    writeBin(buf, con_out)
  }

  n_replaced
}

#' Extract a ZIP Archive with Zip64 Support (`tar.exe` / bsdtar Preferred)
#'
#' @details
#' Verified on `2026-12-25` against `2026-12`: large archives such as
#' `Estabelecimentos0.zip` exceed 4 GB uncompressed (Zip64), where Windows
#' `tar.exe` (bsdtar) is required over R's built-in `utils::unzip()`. Packaging,
#' compression format, and semicolon-delimited `latin-1` layout remain subject
#' to upstream changes by Receita Federal.
#'
#' @param zip_path Path to `.zip` archive.
#' @param exdir Extraction directory.
#'
#' @return Character vector of extracted file paths.
#' @keywords internal
rfb_extract_zip <- function(zip_path, exdir) {
  fs::dir_create(exdir, recurse = TRUE)
  tar_bin <- Sys.which("tar.exe")
  if (!nzchar(tar_bin)) tar_bin <- Sys.which("tar")

  if (nzchar(tar_bin)) {
    q <- function(p) if (.Platform$OS.type == "windows") shQuote(p, type = "cmd") else shQuote(p)
    status <- system2(tar_bin, args = c("-xf", q(zip_path), "-C", q(exdir)))
    if (status != 0L) {
      cli::cli_abort("Extraction failed for {.path {zip_path}} (tar exit status {status}).")
    }
  } else {
    utils::unzip(zip_path, exdir = exdir)
  }

  files <- list.files(exdir, full.names = TRUE, recursive = TRUE)
  files <- files[!dir.exists(files)]
  if (length(files) == 0L) {
    cli::cli_abort("Archive {.path {zip_path}} extracted no files.")
  }
  files
}

#' Build DuckDB SELECT Projection SQL for a Raw RFB CSV
#'
#' @param csv_path Path to raw `latin-1` semicolon-delimited CSV.
#' @param schema Schema list returned by [rfb_bronze_schema()].
#' @param competencia Optional competencia literal (`YYYY-MM`).
#' @param parallel Logical; allow DuckDB parallel CSV scanning? Set `FALSE`
#'   when quoted newlines co-occur with `null_padding=true`.
#'
#' @return Character scalar SQL query.
#' @keywords internal
rfb_bronze_select_sql <- function(csv_path,
                                  schema,
                                  competencia = NA_character_,
                                  parallel = TRUE) {
  csv_norm <- normalizePath(csv_path, winslash = "/", mustWork = TRUE)
  csv_sql <- gsub("'", "''", csv_norm, fixed = TRUE)

  n_cols <- length(schema$cols)
  raw_names <- sprintf("column%02d", seq_len(n_cols) - 1L)
  # DuckDB auto-names unheaded CSV columns column0..column6 when <10 cols, column00..column29 when >=10
  if (n_cols < 10L) {
    raw_names <- sprintf("column%d", seq_len(n_cols) - 1L)
  }

  exprs <- character(n_cols)
  for (i in seq_len(n_cols)) {
    col_name <- schema$cols[i]
    raw_col <- raw_names[i]
    if (col_name %in% schema$date_cols) {
      exprs[i] <- sprintf("%s AS %s", rfb_parse_date_sql(raw_col), col_name)
    } else if (col_name %in% schema$numeric_cols) {
      exprs[i] <- sprintf("TRY_CAST(REPLACE(TRIM(%s), ',', '.') AS DOUBLE) AS %s", raw_col, col_name)
    } else if (schema$table == "estabelecimentos" && col_name == "uf") {
      exprs[i] <- sprintf(
        "CASE WHEN TRIM(COALESCE(%s, '')) = '' THEN 'SEM_UF' ELSE UPPER(TRIM(%s)) END AS uf",
        raw_col, raw_col
      )
    } else if (
      (schema$table == "estabelecimentos" && col_name == "municipio_tom") ||
      (schema$table == "municipios" && col_name == "codigo")
    ) {
      exprs[i] <- sprintf(
        "CASE WHEN regexp_matches(TRIM(COALESCE(%s, '')), '^[0-9]{1,4}$') THEN LPAD(TRIM(%s), 4, '0') ELSE NULLIF(TRIM(%s), '') END AS %s",
        raw_col, raw_col, raw_col, col_name
      )
    } else {
      exprs[i] <- sprintf("%s AS %s", raw_col, col_name)
    }
  }

  if (schema$table == "estabelecimentos") {
    exprs <- c(
      "COALESCE(column00, '') || COALESCE(column01, '') || COALESCE(column02, '') AS cnpj",
      exprs
    )
  }

  if (!is.na(competencia) && nzchar(competencia)) {
    comp_sql <- gsub("'", "''", competencia, fixed = TRUE)
    exprs <- c(exprs, sprintf("'%s' AS competencia", comp_sql))
  }

  par_opt <- if (isFALSE(parallel)) ", parallel=false" else ""
  sprintf(
    paste0(
      "SELECT %s FROM read_csv('%s', ",
      "delim=';', quote='\"', escape='\"', header=false, ",
      "all_varchar=true, encoding='latin-1', ",
      "null_padding=true, strict_mode=false%s)"
    ),
    paste(exprs, collapse = ", "),
    csv_sql,
    par_opt
  )
}

#' Convert a Single RFB ZIP or CSV File into Bronze Parquet (ZSTD)
#'
#' Extracts `.zip` archives one-by-one into a temporary directory and deletes
#' the uncompressed CSV immediately after DuckDB finishes writing Parquet.
#' `estabelecimentos` is written Hive-partitioned by `uf`.
#'
#' @param input_path Path to an RFB `.zip` or raw `.csv` file.
#' @param bronze_dir Root output directory for the Bronze layer.
#' @param con Active DuckDB connection from [rfb_duckdb_connect()].
#' @param table Optional explicit table name; inferred from filename when `NULL`.
#' @param competencia Optional competencia label (`YYYY-MM`).
#' @param part_id Optional part identifier; inferred from filename when `NULL`.
#' @param tmp_dir Temporary extraction directory for `.zip` inputs.
#' @param overwrite Logical; overwrite existing non-partitioned output?
#'
#' @return A 1-row `data.frame` summarizing the conversion.
#' @export
rfb_bronze_convert_file <- function(input_path,
                                    bronze_dir,
                                    con,
                                    table = NULL,
                                    competencia = NA_character_,
                                    part_id = NULL,
                                    tmp_dir = tempdir(),
                                    overwrite = FALSE) {
  if (!file.exists(input_path)) {
    cli::cli_abort("Input file not found: {.path {input_path}}")
  }
  if (is.null(table)) {
    table <- rfb_detect_table_name(input_path)
  }
  if (is.null(part_id)) {
    part_id <- rfb_detect_part_id(input_path)
  }
  schema <- rfb_bronze_schema(table)

  t0 <- proc.time()[["elapsed"]]
  is_zip <- grepl("\\.zip$", input_path, ignore.case = TRUE)

  if (is_zip) {
    exdir <- tempfile(pattern = paste0("rfb_", table, "_", part_id, "_"), tmpdir = tmp_dir)
    on.exit(unlink(exdir, recursive = TRUE), add = TRUE)
    extracted <- rfb_extract_zip(input_path, exdir)
    csv_path <- extracted[[1L]]
  } else {
    csv_path <- input_path
  }

  san_path <- NULL
  on.exit(if (!is.null(san_path)) unlink(san_path), add = TRUE)

  exec_copy_with_fallbacks <- function(build_copy_sql, cleanup_partial = NULL) {
    cur_csv <- csv_path
    sanitized <- FALSE
    use_parallel <- TRUE

    repeat {
      outcome <- tryCatch(
        {
          DBI::dbExecute(con, build_copy_sql(cur_csv, use_parallel))
          list(ok = TRUE)
        },
        error = function(e) list(ok = FALSE, err = e)
      )
      if (isTRUE(outcome$ok)) break

      msg <- conditionMessage(outcome$err)
      if (!sanitized && grepl("not latin-1 encoded", msg, ignore.case = TRUE)) {
        if (is.function(cleanup_partial)) cleanup_partial()
        san_path <<- tempfile(
          pattern = paste0("rfb_san_", schema$table, "_", part_id, "_"),
          tmpdir = tmp_dir,
          fileext = ".csv"
        )
        n_bad <- rfb_sanitize_latin1_file(csv_path, san_path)
        cli::cli_warn(
          "Sanitized {n_bad} non-latin1/NUL byte(s) in {.file {basename(input_path)}}; retrying DuckDB conversion."
        )
        cur_csv <- san_path
        sanitized <- TRUE
      } else if (use_parallel && grepl("parallel=false|parallel scanner", msg, ignore.case = TRUE)) {
        if (is.function(cleanup_partial)) cleanup_partial()
        cli::cli_warn(
          "Retrying {.file {basename(input_path)}} with parallel=false (quoted newline + null_padding)."
        )
        use_parallel <- FALSE
      } else {
        stop(outcome$err)
      }
    }
  }

  if (schema$table == "estabelecimentos") {
    out_dir <- file.path(bronze_dir, "estabelecimentos")
    fs::dir_create(out_dir, recurse = TRUE)
    out_norm <- normalizePath(out_dir, winslash = "/", mustWork = TRUE)
    out_sql <- gsub("'", "''", out_norm, fixed = TRUE)
    pattern <- sprintf("estab_%s_{i}", part_id)

    cleanup_estab <- function() {
      partial <- Sys.glob(file.path(out_norm, "*", sprintf("estab_%s_*.parquet", part_id)))
      if (length(partial) > 0L) unlink(partial)
    }
    cleanup_estab()

    build_estab_copy <- function(src_csv, par_flag) {
      sel <- rfb_bronze_select_sql(src_csv, schema = schema, competencia = competencia, parallel = par_flag)
      sprintf(
        "COPY (%s) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD, PARTITION_BY (uf), FILENAME_PATTERN '%s', OVERWRITE_OR_IGNORE true)",
        sel, out_sql, pattern
      )
    }
    exec_copy_with_fallbacks(build_estab_copy, cleanup_partial = cleanup_estab)

    part_glob <- gsub("'", "''", file.path(out_norm, "*", sprintf("estab_%s_*.parquet", part_id)), fixed = TRUE)
    part_files <- Sys.glob(file.path(out_norm, "*", sprintf("estab_%s_*.parquet", part_id)))
    rows_written <- if (length(part_files) > 0L) {
      as.numeric(DBI::dbGetQuery(
        con,
        sprintf("SELECT COUNT(*) AS n FROM read_parquet('%s')", part_glob)
      )$n[[1L]])
    } else {
      0
    }
    output_path <- out_norm
  } else {
    if (schema$group == "auxiliares") {
      out_dir <- file.path(bronze_dir, "auxiliares")
      out_file <- file.path(out_dir, paste0(schema$table, ".parquet"))
    } else if (schema$table == "simples") {
      out_dir <- file.path(bronze_dir, "simples")
      out_file <- file.path(out_dir, "simples.parquet")
    } else {
      out_dir <- file.path(bronze_dir, schema$table)
      out_file <- file.path(out_dir, sprintf("%s_%s.parquet", schema$table, part_id))
    }

    fs::dir_create(out_dir, recurse = TRUE)
    if (file.exists(out_file) && !overwrite) {
      n_existing <- DBI::dbGetQuery(
        con,
        sprintf(
          "SELECT COUNT(*) AS n FROM read_parquet('%s')",
          gsub("'", "''", normalizePath(out_file, winslash = "/"), fixed = TRUE)
        )
      )$n[[1L]]
      return(data.frame(
        table = schema$table,
        source_file = basename(input_path),
        part_id = part_id,
        rows_written = as.numeric(n_existing),
        elapsed_sec = round(proc.time()[["elapsed"]] - t0, 2),
        output_path = normalizePath(out_file, winslash = "/", mustWork = FALSE),
        stringsAsFactors = FALSE
      ))
    }

    out_norm <- normalizePath(out_file, winslash = "/", mustWork = FALSE)
    out_sql <- gsub("'", "''", out_norm, fixed = TRUE)
    build_tbl_copy <- function(src_csv, par_flag) {
      sel <- rfb_bronze_select_sql(src_csv, schema = schema, competencia = competencia, parallel = par_flag)
      sprintf(
        "COPY (%s) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)",
        sel, out_sql
      )
    }
    exec_copy_with_fallbacks(
      build_tbl_copy,
      cleanup_partial = function() {
        if (file.exists(out_norm)) unlink(out_norm)
      }
    )
    rows_written <- as.numeric(DBI::dbGetQuery(
      con, sprintf("SELECT COUNT(*) AS n FROM read_parquet('%s')", out_sql)
    )$n[[1L]])
    output_path <- out_norm
  }

  elapsed <- round(proc.time()[["elapsed"]] - t0, 2)
  cli::cli_inform(
    "Converted {.file {basename(input_path)}} -> {.val {schema$table}} ({format(rows_written, big.mark = ',')} rows in {elapsed}s)"
  )

  data.frame(
    table = schema$table,
    source_file = basename(input_path),
    part_id = part_id,
    rows_written = rows_written,
    elapsed_sec = elapsed,
    output_path = output_path,
    stringsAsFactors = FALSE
  )
}

#' Build the Full Bronze Parquet Layer from Raw RFB ZIPs (or Fixture CSVs)
#'
#' Iterates through files in `raw_dir`, converts each into ZSTD-compressed
#' Parquet (`estabelecimentos` Hive-partitioned by `uf`), skips already
#' recorded conversions when `overwrite = FALSE`, and writes
#' `<bronze_dir>/bronze_manifest.json`.
#'
#' @param raw_dir Directory containing `.zip` archives (or `.csv` fixtures).
#' @param bronze_dir Output directory for Bronze Parquet tables.
#' @param con Active DuckDB connection from [rfb_duckdb_connect()].
#' @param competencia Optional competencia label (`YYYY-MM`).
#' @param tables Optional character vector of table names to convert.
#' @param tmp_dir Temporary extraction directory (defaults to `tempdir()`).
#' @param overwrite Logical; force reconversion of existing parts?
#'
#' @return A `data.frame` summarizing every processed file.
#' @export
rfb_bronze_build <- function(raw_dir,
                             bronze_dir,
                             con,
                             competencia = NA_character_,
                             tables = NULL,
                             tmp_dir = NULL,
                             overwrite = FALSE) {
  if (!dir.exists(raw_dir)) {
    cli::cli_abort("Raw directory not found: {.path {raw_dir}}")
  }
  if (is.null(tmp_dir)) {
    tmp_dir <- tempdir()
  }
  fs::dir_create(bronze_dir, recurse = TRUE)
  fs::dir_create(tmp_dir, recurse = TRUE)

  zips <- sort(list.files(raw_dir, pattern = "\\.zip$", full.names = TRUE, ignore.case = TRUE))
  files <- if (length(zips) > 0L) {
    zips
  } else {
    sort(list.files(raw_dir, pattern = "\\.csv$", full.names = TRUE, ignore.case = TRUE))
  }
  if (length(files) == 0L) {
    cli::cli_abort("No .zip or .csv files found in {.path {raw_dir}}.")
  }

  tbls <- vapply(files, rfb_detect_table_name, character(1))
  if (!is.null(tables)) {
    keep <- tbls %in% tolower(tables)
    files <- files[keep]
    tbls <- tbls[keep]
  }
  if (length(files) == 0L) {
    cli::cli_abort("No files matched requested {.arg tables}.")
  }

  manifest_path <- file.path(bronze_dir, "bronze_manifest.json")
  prev_df <- NULL
  if (file.exists(manifest_path) && !overwrite) {
    prev <- tryCatch(jsonlite::read_json(manifest_path, simplifyVector = TRUE), error = function(e) NULL)
    if (is.list(prev) && is.data.frame(prev$files) && nrow(prev$files) > 0L) {
      prev_df <- prev$files
    }
  }

  write_manifest <- function(rows_df) {
    manifest_cols <- c("table", "source_file", "part_id", "rows_written", "elapsed_sec", "output_path")
    cur_df <- rows_df[, manifest_cols, drop = FALSE]
    merged_df <- if (!is.null(prev_df)) {
      other <- prev_df[!(prev_df$source_file %in% cur_df$source_file), manifest_cols, drop = FALSE]
      if (nrow(other) > 0L) rbind(other, cur_df) else cur_df
    } else {
      cur_df
    }
    merged_df <- merged_df[order(merged_df$table, merged_df$source_file), , drop = FALSE]
    rownames(merged_df) <- NULL
    manifest <- list(
      competencia = competencia,
      updated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      n_files = nrow(merged_df),
      files = merged_df
    )
    jsonlite::write_json(manifest, manifest_path, auto_unbox = TRUE, pretty = TRUE)
    merged_df
  }

  results <- vector("list", length(files))
  for (i in seq_along(files)) {
    f <- files[i]
    tname <- tbls[i]
    pid <- rfb_detect_part_id(f)
    src_base <- basename(f)

    # Check manifest for idempotent skip on partitioned estabelecimentos as well
    skip_row <- NULL
    if (!overwrite && !is.null(prev_df)) {
      hit <- prev_df$source_file == src_base & prev_df$table == tname & prev_df$part_id == pid
      if (any(hit)) {
        cand <- prev_df[which(hit)[[1L]], , drop = FALSE]
        if (dir.exists(cand$output_path[[1L]]) || file.exists(cand$output_path[[1L]])) {
          skip_row <- cand
        }
      }
    }

    if (!is.null(skip_row)) {
      cli::cli_inform("Skipping {.file {src_base}} (already in bronze manifest)")
      results[[i]] <- skip_row[, c("table", "source_file", "part_id", "rows_written", "elapsed_sec", "output_path"), drop = FALSE]
    } else {
      results[[i]] <- rfb_bronze_convert_file(
        input_path = f,
        bronze_dir = bronze_dir,
        con = con,
        table = tname,
        competencia = competencia,
        part_id = pid,
        tmp_dir = tmp_dir,
        overwrite = overwrite
      )
      prev_df <- write_manifest(do.call(rbind, results[seq_len(i)]))
    }
  }

  res_df <- do.call(rbind, results)
  rownames(res_df) <- NULL
  write_manifest(res_df)

  attr(res_df, "manifest_path") <- normalizePath(manifest_path, winslash = "/", mustWork = FALSE)
  res_df
}

#' Load the Versioned TOM/SIAFI-to-IBGE Reference Table
#'
#' @param path Path to `tom_ibge.csv`. If `NULL`, resolves
#'   `data/reference/tom_ibge.csv` relative to the working directory or package.
#'
#' @return A `data.frame` with character columns `municipio_tom`,
#'   `municipio_ibge`, `nome_ibge`, `uf`, and `codigo_uf`.
#' @export
rfb_load_tom_ibge <- function(path = NULL) {
  if (is.null(path)) {
    cand <- file.path("data", "reference", "tom_ibge.csv")
    if (file.exists(cand)) {
      path <- cand
    } else {
      pkg_cand <- system.file("reference", "tom_ibge.csv", package = "cnpjbr")
      if (nzchar(pkg_cand) && file.exists(pkg_cand)) {
        path <- pkg_cand
      } else {
        cli::cli_abort("Could not locate {.file data/reference/tom_ibge.csv}.")
      }
    }
  }
  if (!file.exists(path)) {
    cli::cli_abort("TOM-IBGE reference file not found: {.path {path}}")
  }

  df <- utils::read.csv(
    path,
    colClasses = "character",
    na.strings = c("", "NA"),
    encoding = "UTF-8",
    stringsAsFactors = FALSE
  )
  req_cols <- c("municipio_tom", "municipio_ibge", "nome_ibge", "uf", "codigo_uf")
  missing <- setdiff(req_cols, names(df))
  if (length(missing) > 0L) {
    cli::cli_abort("TOM-IBGE table missing required columns: {.val {missing}}.")
  }

  # Enforce 4-digit TOM and 7-digit IBGE (leaving NA for 9707 EXTERIOR)
  num_tom <- grepl("^[0-9]{1,4}$", df$municipio_tom)
  df$municipio_tom[num_tom] <- sprintf("%04d", as.integer(df$municipio_tom[num_tom]))
  num_ibge <- !is.na(df$municipio_ibge) & grepl("^[0-9]{1,7}$", df$municipio_ibge)
  df$municipio_ibge[num_ibge] <- sprintf("%07d", as.integer(df$municipio_ibge[num_ibge]))

  df[, req_cols, drop = FALSE]
}

#' Check Coverage of TOM-to-IBGE Mapping Against an RFB Municipios Table
#'
#' @param municipios_df Data frame with columns `codigo` (and optionally
#'   `descricao`).
#' @param tom_ibge_df Reference table returned by [rfb_load_tom_ibge()].
#'
#' @return A list with `n_rfb`, `n_matched`, `coverage_pct`, and `unmatched`.
#' @export
rfb_check_tom_coverage <- function(municipios_df, tom_ibge_df) {
  codes <- trimws(as.character(municipios_df$codigo))
  is_num <- !is.na(codes) & grepl("^[0-9]{1,4}$", codes)
  codes[is_num] <- sprintf("%04d", as.integer(codes[is_num]))

  matched <- codes %in% tom_ibge_df$municipio_tom
  unmatched_idx <- which(!matched)
  unmatched_df <- municipios_df[unmatched_idx, , drop = FALSE]
  rownames(unmatched_df) <- NULL

  n_rfb <- length(codes)
  n_matched <- sum(matched, na.rm = TRUE)
  pct <- if (n_rfb > 0L) round(100 * n_matched / n_rfb, 4) else NA_real_

  list(
    n_rfb = n_rfb,
    n_matched = n_matched,
    coverage_pct = pct,
    unmatched = unmatched_df
  )
}
