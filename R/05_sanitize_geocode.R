#' Configure Local CNEFE Cache Directory for `{geocodebr}`
#'
#' Ensures `{geocodebr}` stores its ~1.2 GB CNEFE cache under `cache_dir`
#' (keeping the OS drive clean) and downloads the CNEFE tables if absent.
#'
#' @param cache_dir Target cache directory path.
#'
#' @return Normalized path to the CNEFE cache directory.
#' @export
rfb_ensure_cnefe_cache <- function(cache_dir = "data/warehouse/cache/geocodebr") {
  fs::dir_create(cache_dir, recurse = TRUE)
  cache_norm <- normalizePath(cache_dir, winslash = "/", mustWork = TRUE)
  geocodebr::definir_pasta_cache(cache_norm)

  cached <- tryCatch(geocodebr::listar_dados_cache(), error = function(e) character())
  has_data <- is.character(cached) && length(cached) > 0L
  if (is.data.frame(cached)) {
    has_data <- nrow(cached) > 0L
  }
  if (!has_data) {
    cli::cli_inform("Downloading CNEFE dataset to {.path {cache_norm}}...")
    geocodebr::download_cnefe(tabela = "todas")
  }
  cache_norm
}

#' Deduplicate and Geocode Establishments for One UF via `{geocodebr}`
#'
#' Performs defensive CEP cleaning and `TOM -> IBGE` municipality name joining
#' in DuckDB, deduplicates unique addresses in the UF, calls `{geocodebr}` once
#' per unique address, joins results back to every establishment, and writes
#' ZSTD Parquet + JSON benchmark metrics.
#'
#' @param uf 2-letter Brazilian UF code (e.g. `"DF"`). `"EX"` and `"SEM_UF"`
#'   are skipped with a message.
#' @param bronze_dir Root Bronze directory.
#' @param silver_dir Root Silver output directory.
#' @param con Active DuckDB connection from [rfb_duckdb_connect()].
#' @param tom_ibge_path Optional path to `data/reference/tom_ibge.csv`.
#' @param cnefe_cache_dir Optional directory for `{geocodebr}` CNEFE cache.
#' @param n_cores Integer number of CPU cores passed to `geocodebr::geocode()`.
#' @param only_active Logical; geocode only active establishments (`situacao_cadastral == '02'`)?
#' @param overwrite Logical; recompute even if output Parquet and metrics exist?
#' @param geocoder_fn Optional custom geocoding function accepting the unique
#'   address `data.frame` (used in offline unit tests).
#' @param offline Logical; skip `{geocodebr}` (no CNEFE download, no change to
#'   the user's cache preference) and write empty coordinates. Used by the
#'   `fixtures` profile.
#'
#' @return Named list of UF geocoding metrics, carrying
#'   `attr(., "parquet_path")` and `attr(., "metrics_path")`.
#' @export
rfb_geocode_uf <- function(uf,
                           bronze_dir,
                           silver_dir,
                           con,
                           tom_ibge_path = NULL,
                           cnefe_cache_dir = NULL,
                           n_cores = 8L,
                           only_active = FALSE,
                           overwrite = FALSE,
                           geocoder_fn = NULL,
                           offline = FALSE) {
  uf_clean <- toupper(trimws(as.character(uf)))
  if (length(uf_clean) != 1L || !grepl("^[A-Z]{2}$", uf_clean)) {
    cli::cli_abort("Invalid UF code: {.val {uf}}.")
  }
  if (uf_clean %in% c("EX", "SEM_UF")) {
    cli::cli_inform("Skipping non-domestic partition {.val {uf_clean}}.")
    return(list(uf = uf_clean, skipped = TRUE))
  }

  out_dir <- file.path(silver_dir, "geocoded", paste0("uf=", uf_clean))
  out_file <- file.path(out_dir, sprintf("geocoded_%s.parquet", uf_clean))
  metrics_file <- file.path(silver_dir, sprintf("geocode_metrics_%s.json", uf_clean))

  if (!overwrite && file.exists(out_file) && file.exists(metrics_file)) {
    cli::cli_inform("Skipping geocoding for {.val {uf_clean}} (already exists).")
    m <- jsonlite::read_json(metrics_file, simplifyVector = TRUE)
    attr(m, "parquet_path") <- normalizePath(out_file, winslash = "/", mustWork = FALSE)
    attr(m, "metrics_path") <- normalizePath(metrics_file, winslash = "/", mustWork = FALSE)
    return(m)
  }

  t0 <- proc.time()[["elapsed"]]
  src_sql <- rfb_estab_parquet_sql(bronze_dir, ufs = uf_clean)
  cep_sql <- rfb_clean_cep_sql("e.cep")
  tom_df <- rfb_load_tom_ibge(tom_ibge_path)

  DBI::dbWriteTable(con, "tmp_tom_ibge", tom_df, temporary = TRUE, overwrite = TRUE)
  on.exit({
    try(DBI::dbExecute(con, "DROP TABLE IF EXISTS tmp_tom_ibge"), silent = TRUE)
    try(DBI::dbExecute(con, "DROP TABLE IF EXISTS tmp_uf_addr"), silent = TRUE)
    try(DBI::dbExecute(con, "DROP TABLE IF EXISTS tmp_geo_uniq"), silent = TRUE)
  }, add = TRUE)

  active_where <- if (isTRUE(only_active)) "WHERE e.situacao_cadastral = '02'" else ""
  DBI::dbExecute(con, sprintf(
    "CREATE OR REPLACE TEMP TABLE tmp_uf_addr AS
     SELECT
       e.cnpj,
       e.cnpj_basico,
       e.uf,
       e.situacao_cadastral,
       e.municipio_tom,
       t.municipio_ibge,
       t.nome_ibge,
       NULLIF(TRIM(CONCAT_WS(' ', NULLIF(TRIM(e.tipo_logradouro), ''), NULLIF(TRIM(e.logradouro), ''))), '') AS logradouro_full,
       NULLIF(TRIM(e.numero), '') AS numero_clean,
       NULLIF(TRIM(e.bairro), '') AS bairro_clean,
       %s AS cep_clean,
       md5(CONCAT_WS('|',
         e.uf,
         COALESCE(t.nome_ibge, ''),
         COALESCE(UPPER(NULLIF(TRIM(CONCAT_WS(' ', NULLIF(TRIM(e.tipo_logradouro), ''), NULLIF(TRIM(e.logradouro), ''))), '')), ''),
         COALESCE(UPPER(NULLIF(TRIM(e.numero), '')), ''),
         COALESCE(UPPER(NULLIF(TRIM(e.bairro), '')), ''),
         COALESCE(%s, '')
       )) AS addr_key
     FROM %s e
     LEFT JOIN tmp_tom_ibge t ON e.municipio_tom = t.municipio_tom
     %s",
    cep_sql, cep_sql, src_sql, active_where
  ))

  uniq_addr <- DBI::dbGetQuery(con, "
    SELECT
      addr_key,
      ANY_VALUE(uf) AS estado,
      ANY_VALUE(nome_ibge) AS municipio,
      ANY_VALUE(UPPER(logradouro_full)) AS logradouro,
      ANY_VALUE(UPPER(numero_clean)) AS numero,
      ANY_VALUE(UPPER(bairro_clean)) AS localidade,
      ANY_VALUE(cep_clean) AS cep
    FROM tmp_uf_addr
    GROUP BY addr_key
  ")
  n_estab <- as.numeric(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM tmp_uf_addr")$n[[1L]])
  n_uniq <- as.numeric(nrow(uniq_addr))
  dedup_pct <- if (n_estab > 0) round(100 * (1 - n_uniq / n_estab), 2) else 0

  cli::cli_inform(
    "Geocoding {.val {uf_clean}}: {format(n_uniq, big.mark = ',')} unique addresses from {format(n_estab, big.mark = ',')} rows ({dedup_pct}% dedup)..."
  )

  if (isTRUE(offline) && is.null(geocoder_fn)) {
    geo_res <- data.frame(addr_key = uniq_addr$addr_key, stringsAsFactors = FALSE)
  } else if (is.null(geocoder_fn)) {
    if (!is.null(cnefe_cache_dir) && nzchar(cnefe_cache_dir)) {
      rfb_ensure_cnefe_cache(cnefe_cache_dir)
    }
    campos <- geocodebr::definir_campos(
      estado = "estado",
      municipio = "municipio",
      logradouro = "logradouro",
      numero = "numero",
      cep = "cep",
      localidade = "localidade"
    )
    geo_res <- as.data.frame(
      geocodebr::geocode(
        enderecos = uniq_addr,
        campos_endereco = campos,
        resultado_completo = TRUE,
        resolver_empates = TRUE,
        padronizar_enderecos = TRUE,
        verboso = TRUE,
        cache = TRUE,
        n_cores = as.integer(n_cores)
      ),
      stringsAsFactors = FALSE
    )
  } else {
    geo_res <- as.data.frame(geocoder_fn(uniq_addr), stringsAsFactors = FALSE)
  }

  # Preserve addr_key if custom/geocodebr output drops or retains it
  if (!"addr_key" %in% names(geo_res)) {
    if (nrow(geo_res) != nrow(uniq_addr)) {
      cli::cli_abort("Geocoder returned {nrow(geo_res)} rows for {nrow(uniq_addr)} input addresses without {.field addr_key}.")
    }
    geo_res$addr_key <- uniq_addr$addr_key
  }

  geo_cols <- c(
    "addr_key", "lat", "lon", "precisao", "tipo_resultado",
    "desvio_metros", "endereco_encontrado", "empate", "cod_setor"
  )
  for (cc in setdiff(geo_cols, names(geo_res))) {
    geo_res[[cc]] <- if (cc %in% c("lat", "lon", "desvio_metros")) NA_real_ else if (cc == "empate") NA else NA_character_
  }
  geo_slim <- geo_res[, geo_cols, drop = FALSE]
  geo_slim$cod_setor <- as.character(geo_slim$cod_setor)

  DBI::dbWriteTable(con, "tmp_geo_uniq", geo_slim, temporary = TRUE, overwrite = TRUE)

  fs::dir_create(out_dir, recurse = TRUE)
  out_norm <- normalizePath(out_file, winslash = "/", mustWork = FALSE)
  out_sql <- gsub("'", "''", out_norm, fixed = TRUE)

  DBI::dbExecute(con, sprintf(
    "COPY (
       SELECT
         a.cnpj,
         a.cnpj_basico,
         a.situacao_cadastral,
         a.municipio_tom,
         a.municipio_ibge,
         a.cep_clean,
         a.addr_key,
         g.lat,
         g.lon,
         g.precisao,
         g.tipo_resultado,
         g.desvio_metros,
         g.endereco_encontrado,
         g.empate,
         g.cod_setor
       FROM tmp_uf_addr a
       LEFT JOIN (
         SELECT * FROM tmp_geo_uniq
         QUALIFY ROW_NUMBER() OVER (PARTITION BY addr_key ORDER BY desvio_metros ASC NULLS LAST) = 1
       ) g ON a.addr_key = g.addr_key
     ) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)",
    out_sql
  ))

  prec_df <- DBI::dbGetQuery(con, sprintf(
    "SELECT
       COALESCE(precisao, 'nao_encontrado') AS precisao,
       COUNT(*)::DOUBLE AS n,
       ROUND(100.0 * COUNT(*) / %f, 2) AS pct,
       MEDIAN(desvio_metros) AS median_desvio_m,
       QUANTILE_CONT(desvio_metros, 0.9) AS p90_desvio_m
     FROM read_parquet('%s')
     GROUP BY COALESCE(precisao, 'nao_encontrado')
     ORDER BY n DESC",
    max(n_estab, 1), out_sql
  ))

  n_cod_setor <- as.numeric(DBI::dbGetQuery(con, sprintf(
    "SELECT COUNT(*) FILTER (WHERE cod_setor IS NOT NULL AND cod_setor <> '')::DOUBLE AS n FROM read_parquet('%s')",
    out_sql
  ))$n[[1L]])

  elapsed <- round(proc.time()[["elapsed"]] - t0, 2)
  metrics <- list(
    generated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    uf = uf_clean,
    only_active = isTRUE(only_active),
    n_estab = n_estab,
    n_unique_addr = n_uniq,
    dedup_reduction_pct = dedup_pct,
    elapsed_sec = elapsed,
    cod_setor_pct = if (n_estab > 0) round(100 * n_cod_setor / n_estab, 2) else 0,
    precisao_dist = prec_df,
    parquet_path = out_norm
  )

  fs::dir_create(dirname(metrics_file), recurse = TRUE)
  jsonlite::write_json(metrics, metrics_file, auto_unbox = TRUE, pretty = TRUE, na = "null")
  attr(metrics, "parquet_path") <- out_norm
  attr(metrics, "metrics_path") <- normalizePath(metrics_file, winslash = "/", mustWork = FALSE)
  metrics
}

#' Geocode One UF in a Fresh R Process
#'
#' `geocodebr::geocode()` starts a child R process from its caller. Running many
#' UFs from the same long-lived caller has been observed to crash that child, so
#' each UF gets its own process (and its own DuckDB connection). The child skips
#' the user profile (`--no-init-file`) so `{renv}` is not activated again, and
#' inherits the caller's library paths.
#'
#' @inheritParams rfb_geocode_uf
#' @param duckdb List with `memory_limit`, `threads`, and `temp_directory`, as in
#'   the `duckdb` block of [rfb_load_config()].
#' @param ... Further arguments passed to [rfb_geocode_uf()].
#'
#' @return The value of [rfb_geocode_uf()].
#' @export
rfb_geocode_uf_isolated <- function(uf, bronze_dir, silver_dir, duckdb, ...) {
  # Source checkouts loaded with pkgload::load_all() must be loaded the same way
  pkg_dir <- if (requireNamespace("pkgload", quietly = TRUE) && pkgload::is_dev_package("cnpjbr")) {
    getNamespaceInfo("cnpjbr", "path")
  }
  callr::r(
    func = function(pkg_dir, duckdb, geocode_args) {
      if (is.null(pkg_dir)) loadNamespace("cnpjbr") else pkgload::load_all(pkg_dir, quiet = TRUE)
      ns <- asNamespace("cnpjbr")
      con <- ns$rfb_duckdb_connect(
        memory_limit = duckdb$memory_limit,
        threads = duckdb$threads,
        temp_directory = duckdb$temp_directory
      )
      on.exit(ns$rfb_duckdb_disconnect(con), add = TRUE)
      do.call(ns$rfb_geocode_uf, c(geocode_args, list(con = con)))
    },
    args = list(
      pkg_dir = pkg_dir,
      duckdb = duckdb,
      geocode_args = list(uf = uf, bronze_dir = bronze_dir, silver_dir = silver_dir, ...)
    ),
    libpath = .libPaths(),
    cmdargs = c("--slave", "--no-save", "--no-restore", "--no-init-file"),
    show = TRUE
  )
}
