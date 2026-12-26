#!/usr/bin/env Rscript
# Reproducible builder for data/reference/tom_ibge.csv
# Maps RFB TOM/SIAFI 4-digit municipality codes -> IBGE 7-digit codes + UF.
# Checks 100% coverage against the live RFB 2026-12 Municipios.zip.

pkgload::load_all(quiet = TRUE)

mun_url <- "https://raw.githubusercontent.com/kelvins/municipios-brasileiros/main/csv/municipios.csv"
est_url <- "https://raw.githubusercontent.com/kelvins/municipios-brasileiros/main/csv/estados.csv"

tmp_dir <- tempfile("tom_ibge_build_")
dir.create(tmp_dir, recursive = TRUE)
on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

mun_csv <- file.path(tmp_dir, "municipios.csv")
est_csv <- file.path(tmp_dir, "estados.csv")

cli::cli_inform("Downloading kelvins/municipios-brasileiros CSVs...")
httr2::request(mun_url) |> httr2::req_retry(max_tries = 3L) |> httr2::req_perform(path = mun_csv)
httr2::request(est_url) |> httr2::req_retry(max_tries = 3L) |> httr2::req_perform(path = est_csv)

# estados.csv has a UTF-8 BOM
estados <- utils::read.csv(
  est_csv,
  colClasses = "character",
  fileEncoding = "UTF-8-BOM",
  stringsAsFactors = FALSE
)
municipios <- utils::read.csv(
  mun_csv,
  colClasses = "character",
  encoding = "UTF-8",
  stringsAsFactors = FALSE
)

estados$codigo_uf <- sprintf("%02d", as.integer(estados$codigo_uf))
municipios$codigo_uf <- sprintf("%02d", as.integer(municipios$codigo_uf))

merged <- merge(
  municipios[, c("codigo_ibge", "nome", "codigo_uf", "siafi_id")],
  estados[, c("codigo_uf", "uf")],
  by = "codigo_uf",
  all.x = TRUE
)

tom_ibge <- data.frame(
  municipio_tom = sprintf("%04d", as.integer(merged$siafi_id)),
  municipio_ibge = sprintf("%07d", as.integer(merged$codigo_ibge)),
  nome_ibge = merged$nome,
  uf = merged$uf,
  codigo_uf = merged$codigo_uf,
  stringsAsFactors = FALSE
)

# Check for duplicate TOM codes in upstream
dup_tom <- duplicated(tom_ibge$municipio_tom)
if (any(dup_tom)) {
  cli::cli_abort("Duplicate TOM codes found in upstream source: {.val {unique(tom_ibge$municipio_tom[dup_tom])}}")
}

# Add RFB special code 9707 (EXTERIOR)
exterior_row <- data.frame(
  municipio_tom = "9707",
  municipio_ibge = NA_character_,
  nome_ibge = "EXTERIOR",
  uf = "EX",
  codigo_uf = NA_character_,
  stringsAsFactors = FALSE
)
if (!"9707" %in% tom_ibge$municipio_tom) {
  tom_ibge <- rbind(tom_ibge, exterior_row)
}

# Validate against live RFB 2026-12 Municipios.zip
competencia <- Sys.getenv("RFB_COMPETENCIA", "2026-12")
warehouse_dir <- Sys.getenv("RFB_WAREHOUSE_DIR", "data/warehouse")
raw_dir <- file.path(warehouse_dir, "raw", competencia)

mun_zip <- file.path(raw_dir, "Municipios.zip")
if (!file.exists(mun_zip)) {
  cli::cli_inform("Downloading Municipios.zip from RFB {competencia}...")
  files_df <- rfb_webdav_list_files(competencia = competencia)
  rfb_webdav_download(files_df, dest_dir = raw_dir, filenames = "Municipios.zip")
}

con <- rfb_duckdb_connect(dbdir = ":memory:", memory_limit = "1GB", threads = 2L)
on.exit(rfb_duckdb_disconnect(con), add = TRUE)

ex_dir <- file.path(tmp_dir, "rfb_mun")
rfb_mun_files <- rfb_extract_zip(mun_zip, ex_dir)
rfb_mun <- DBI::dbGetQuery(
  con,
  rfb_bronze_select_sql(rfb_mun_files[[1L]], schema = rfb_bronze_schema("municipios"))
)

cov <- rfb_check_tom_coverage(rfb_mun, tom_ibge)
cli::cli_inform(
  "Initial coverage against RFB {competencia} Municipios.zip: {cov$n_matched}/{cov$n_rfb} ({cov$coverage_pct}%)"
)

if (nrow(cov$unmatched) > 0L) {
  cli::cli_warn("Unmatched RFB TOM codes ({nrow(cov$unmatched)}):")
  print(cov$unmatched)
}

# Sort and save UTF-8 LF CSV
tom_ibge <- tom_ibge[order(tom_ibge$municipio_tom), , drop = FALSE]
rownames(tom_ibge) <- NULL

out_path <- file.path("data", "reference", "tom_ibge.csv")
fs::dir_create(dirname(out_path), recurse = TRUE)
con_out <- file(out_path, open = "wb")
on.exit(close(con_out), add = TRUE)
csv_lines <- utils::capture.output(
  utils::write.csv(tom_ibge, row.names = FALSE, na = "", quote = TRUE)
)
writeLines(csv_lines, con = con_out, sep = "\n", useBytes = FALSE)

cli::cli_inform("Wrote {nrow(tom_ibge)} rows to {.path {out_path}}.")
