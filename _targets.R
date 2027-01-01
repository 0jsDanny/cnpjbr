# Declarative Medallion Pipeline for cnpjbr ({targets})
# Run with:
#   Sys.setenv(RFB_PROFILE = "pilot") # or "fixtures" / "full"
# Non-fixtures profiles download ~7.4 GB of RFB archives (national files).
#   targets::tar_make()
# All heavy artifacts (Parquets, JSON manifests/metrics) use format = "file".

library(targets)

tar_option_set(
  packages = c("DBI", "arrow", "callr", "cli", "curl", "dbplyr", "dplyr", "duckdb",
               "fs", "geocodebr", "httr2", "igraph", "jsonlite", "pointblank",
               "punycoder", "yaml")
)

if (file.exists("DESCRIPTION")) {
  pkgload::load_all(quiet = TRUE)
}

RFB_ALL_UFS <- c(
  "AC", "AL", "AP", "AM", "BA", "CE", "DF", "ES", "GO", "MA", "MT", "MS",
  "MG", "PA", "PB", "PR", "PE", "PI", "RJ", "RN", "RS", "RO", "RR", "SC",
  "SP", "SE", "TO"
)

list(
  # Always re-read config.yml / RFB_PROFILE; downstream reruns only on changes
  tar_target(
    cfg,
    rfb_load_config(),
    cue = tar_cue(mode = "always")
  ),
  tar_target(
    competencia,
    if (identical(cfg$profile, "fixtures") || grepl("^[0-9]{4}-[0-9]{2}$", cfg$competencia)) {
      cfg$competencia
    } else {
      rfb_webdav_resolve_competencia(cfg$competencia)
    },
    cue = tar_cue(mode = "always")
  ),
  tar_target(
    raw_files,
    if (identical(cfg$profile, "fixtures")) {
      list.files("tests/fixtures/raw", pattern = "[.]csv$", full.names = TRUE)
    } else {
      rfb_webdav_download(
        rfb_webdav_list_files(competencia),
        dest_dir = file.path(cfg$warehouse_dir, "raw", competencia)
      )$local_path
    },
    format = "file"
  ),
  tar_target(
    tom_ibge_file,
    "data/reference/tom_ibge.csv",
    format = "file"
  ),
  tar_target(
    target_ufs,
    {
      u <- cfg$ufs
      if (is.null(u) || identical(toupper(u), "ALL")) RFB_ALL_UFS else as.character(u)
    }
  ),
  tar_target(
    bronze_manifest,
    {
      raw_dir <- unique(dirname(raw_files))
      bronze_dir <- file.path(cfg$warehouse_dir, "bronze", competencia)
      con <- rfb_duckdb_connect(
        dbdir = ":memory:",
        memory_limit = cfg$duckdb$memory_limit,
        threads = cfg$duckdb$threads,
        temp_directory = cfg$duckdb$temp_directory
      )
      on.exit(rfb_duckdb_disconnect(con), add = TRUE)
      res <- rfb_bronze_build(
        raw_dir = raw_dir,
        bronze_dir = bronze_dir,
        con = con,
        competencia = competencia,
        tmp_dir = file.path(cfg$duckdb$temp_directory, "extract")
      )
      attr(res, "manifest_path")
    },
    format = "file"
  ),
  tar_target(
    contracts_summary,
    {
      bronze_dir <- dirname(bronze_manifest)
      silver_dir <- file.path(cfg$warehouse_dir, "silver", competencia)
      all_ufs_arg <- if (is.null(cfg$ufs) || identical(toupper(cfg$ufs), "ALL")) "ALL" else target_ufs
      con <- rfb_duckdb_connect(
        dbdir = ":memory:",
        memory_limit = cfg$duckdb$memory_limit,
        threads = cfg$duckdb$threads,
        temp_directory = cfg$duckdb$temp_directory
      )
      on.exit(rfb_duckdb_disconnect(con), add = TRUE)
      res <- rfb_validate_bronze_contracts(
        bronze_dir = bronze_dir,
        con = con,
        ufs = all_ufs_arg,
        report_dir = file.path(silver_dir, "contracts")
      )
      res$summary_path
    },
    format = "file"
  ),
  tar_target(
    silver_emails_metrics,
    {
      force(contracts_summary)
      bronze_dir <- dirname(bronze_manifest)
      silver_dir <- file.path(cfg$warehouse_dir, "silver", competencia)
      all_ufs_arg <- if (is.null(cfg$ufs) || identical(toupper(cfg$ufs), "ALL")) "ALL" else target_ufs
      is_fix <- identical(cfg$profile, "fixtures")
      con <- rfb_duckdb_connect(
        dbdir = ":memory:",
        memory_limit = cfg$duckdb$memory_limit,
        threads = cfg$duckdb$threads,
        temp_directory = cfg$duckdb$temp_directory
      )
      on.exit(rfb_duckdb_disconnect(con), add = TRUE)
      res <- rfb_silver_emails(
        bronze_dir = bronze_dir,
        silver_dir = silver_dir,
        con = con,
        ufs = all_ufs_arg,
        cache_dir = file.path(cfg$warehouse_dir, "cache"),
        dns_check = !is_fix,
        dns_min_estab = cfg$dns_min_estab,
        offline = is_fix
      )
      attr(res, "metrics_path")
    },
    format = "file"
  ),
  tar_target(
    silver_phones_metrics,
    {
      force(contracts_summary)
      bronze_dir <- dirname(bronze_manifest)
      silver_dir <- file.path(cfg$warehouse_dir, "silver", competencia)
      all_ufs_arg <- if (is.null(cfg$ufs) || identical(toupper(cfg$ufs), "ALL")) "ALL" else target_ufs
      con <- rfb_duckdb_connect(
        dbdir = ":memory:",
        memory_limit = cfg$duckdb$memory_limit,
        threads = cfg$duckdb$threads,
        temp_directory = cfg$duckdb$temp_directory
      )
      on.exit(rfb_duckdb_disconnect(con), add = TRUE)
      res <- rfb_silver_phones(
        bronze_dir = bronze_dir,
        silver_dir = silver_dir,
        con = con,
        ufs = all_ufs_arg
      )
      attr(res, "metrics_path")
    },
    format = "file"
  ),
  tar_target(
    silver_shared_contacts_metrics,
    {
      force(silver_emails_metrics)
      force(silver_phones_metrics)
      bronze_dir <- dirname(bronze_manifest)
      silver_dir <- file.path(cfg$warehouse_dir, "silver", competencia)
      all_ufs_arg <- if (is.null(cfg$ufs) || identical(toupper(cfg$ufs), "ALL")) "ALL" else target_ufs
      con <- rfb_duckdb_connect(
        dbdir = ":memory:",
        memory_limit = cfg$duckdb$memory_limit,
        threads = cfg$duckdb$threads,
        temp_directory = cfg$duckdb$temp_directory
      )
      on.exit(rfb_duckdb_disconnect(con), add = TRUE)
      res <- rfb_silver_shared_contacts(
        bronze_dir = bronze_dir,
        silver_dir = silver_dir,
        con = con,
        ufs = all_ufs_arg
      )
      attr(res, "metrics_path")
    },
    format = "file"
  ),
  tar_target(
    grafo_metrics,
    {
      force(silver_emails_metrics)
      force(silver_phones_metrics)
      con <- rfb_duckdb_connect(
        dbdir = ":memory:",
        memory_limit = cfg$duckdb$memory_limit,
        threads = cfg$duckdb$threads,
        temp_directory = cfg$duckdb$temp_directory
      )
      on.exit(rfb_duckdb_disconnect(con), add = TRUE)
      vapply(as.character(unlist(cfg$grafo_ufs)), function(uf) {
        res <- rfb_grafo_build(
          bronze_dir = dirname(bronze_manifest),
          silver_dir = file.path(cfg$warehouse_dir, "silver", competencia),
          grafo_dir = file.path(cfg$warehouse_dir, "grafo", competencia),
          con = con,
          uf = uf,
          salt = rfb_grafo_salt(file.path(cfg$warehouse_dir, "cache"))
        )
        attr(res, "metrics_path")
      }, character(1), USE.NAMES = FALSE)
    },
    format = "file"
  ),
  tar_target(
    silver_geocode_parquet,
    {
      force(contracts_summary)
      bronze_dir <- dirname(bronze_manifest)
      silver_dir <- file.path(cfg$warehouse_dir, "silver", competencia)
      # One fresh R process per UF (see rfb_geocode_uf_isolated)
      res <- rfb_geocode_uf_isolated(
        uf = target_ufs,
        bronze_dir = bronze_dir,
        silver_dir = silver_dir,
        duckdb = cfg$duckdb,
        tom_ibge_path = tom_ibge_file,
        cnefe_cache_dir = file.path(cfg$warehouse_dir, "cache", "geocodebr"),
        n_cores = cfg$duckdb$threads,
        offline = identical(cfg$profile, "fixtures")
      )
      attr(res, "parquet_path")
    },
    pattern = map(target_ufs),
    format = "file"
  ),
  # Tracked by content: editing the opt-out list rebuilds Gold
  tar_target(
    opt_out_file,
    as.character(unlist(cfg$opt_out_path)),
    format = "file"
  ),
  tar_target(
    gold_metrics,
    {
      force(silver_emails_metrics)
      force(silver_phones_metrics)
      force(silver_shared_contacts_metrics)
      force(silver_geocode_parquet)
      bronze_dir <- dirname(bronze_manifest)
      silver_dir <- file.path(cfg$warehouse_dir, "silver", competencia)
      gold_dir <- file.path(cfg$warehouse_dir, "gold", competencia)
      all_ufs_arg <- if (is.null(cfg$ufs) || identical(toupper(cfg$ufs), "ALL")) "ALL" else target_ufs
      con <- rfb_duckdb_connect(
        dbdir = ":memory:",
        memory_limit = cfg$duckdb$memory_limit,
        threads = cfg$duckdb$threads,
        temp_directory = cfg$duckdb$temp_directory
      )
      on.exit(rfb_duckdb_disconnect(con), add = TRUE)
      res <- rfb_gold_build(
        bronze_dir = bronze_dir,
        silver_dir = silver_dir,
        gold_dir = gold_dir,
        con = con,
        ufs = all_ufs_arg,
        tom_ibge_path = tom_ibge_file,
        opt_out = if (length(opt_out_file) > 0L) opt_out_file else NULL,
        competencia = competencia
      )
      attr(res, "metrics_path")
    },
    format = "file"
  )
)
