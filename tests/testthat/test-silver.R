build_fixture_bronze <- function(bronze_dir, tmp_dir) {
  fix_dir <- testthat::test_path("..", "fixtures", "raw")
  con <- rfb_duckdb_connect(dbdir = ":memory:", memory_limit = "1GB", threads = 2L, temp_directory = tmp_dir)
  on.exit(rfb_duckdb_disconnect(con), add = TRUE)
  rfb_bronze_build(
    raw_dir = fix_dir,
    bronze_dir = bronze_dir,
    con = con,
    competencia = "fixtures",
    tmp_dir = tmp_dir
  )
  invisible(bronze_dir)
}

test_that("rfb_validate_bronze_contracts validates lazily and counts RFB anomalies", {
  bronze_dir <- tempfile("silver_c_bronze_")
  rep_dir <- tempfile("silver_c_rep_")
  tmp_dir <- tempfile("silver_c_tmp_")
  on.exit({
    unlink(bronze_dir, recursive = TRUE)
    unlink(rep_dir, recursive = TRUE)
    unlink(tmp_dir, recursive = TRUE)
  }, add = TRUE)

  build_fixture_bronze(bronze_dir, tmp_dir)

  con <- rfb_duckdb_connect(dbdir = ":memory:", memory_limit = "1GB", threads = 2L, temp_directory = tmp_dir)
  on.exit(rfb_duckdb_disconnect(con), add = TRUE)

  res <- rfb_validate_bronze_contracts(bronze_dir = bronze_dir, con = con, report_dir = rep_dir)
  expect_true(isTRUE(res$passed_hard))
  expect_equal(nrow(res$checks_df), 10L)
  expect_true(all(c("type", "columns", "eval", "units", "n_pass", "n_fail") %in% names(res$checks_df)))
  expect_true(all(res$checks_df$n_fail == 0))
  expect_equal(res$quarantine_df$n_rows, 6)
  expect_equal(res$quarantine_df$n_cnae_8888888, 2)
  expect_equal(res$quarantine_df$n_cep_malformed, 2)
  expect_equal(res$quarantine_df$n_cnpj_alphanumeric, 1)
  expect_true(file.exists(file.path(rep_dir, "contracts_summary.json")))
})

test_that("rfb_silver_emails flags accountant, role-based, syntax, and disposable domains offline", {
  # Hierarchical disposable check with allowlist
  disp <- c("mailinator.com")
  expect_equal(
    cnpjbr:::rfb_is_disposable_domain(
      c("mailinator.com", "sub.mailinator.com", "gmail.com", "empresa.com.br"),
      disposable_domains = disp
    ),
    c(TRUE, TRUE, FALSE, FALSE)
  )

  bronze_dir <- tempfile("silver_e_bronze_")
  silver_dir <- tempfile("silver_e_out_")
  tmp_dir <- tempfile("silver_e_tmp_")
  on.exit({
    unlink(bronze_dir, recursive = TRUE)
    unlink(silver_dir, recursive = TRUE)
    unlink(tmp_dir, recursive = TRUE)
  }, add = TRUE)

  build_fixture_bronze(bronze_dir, tmp_dir)

  con <- rfb_duckdb_connect(dbdir = ":memory:", memory_limit = "1GB", threads = 2L, temp_directory = tmp_dir)
  on.exit(rfb_duckdb_disconnect(con), add = TRUE)

  m <- rfb_silver_emails(
    bronze_dir = bronze_dir,
    silver_dir = silver_dir,
    con = con,
    accountant_threshold = 3L,
    dns_check = FALSE,
    offline = TRUE
  )
  expect_true(file.exists(attr(m, "metrics_path")))
  expect_true(dir.exists(file.path(silver_dir, "emails", "uf=DF")))
  expect_true(dir.exists(file.path(silver_dir, "emails", "uf=SP")))

  glob <- gsub("'", "''", normalizePath(file.path(silver_dir, "emails", "**", "*.parquet"), winslash = "/", mustWork = FALSE), fixed = TRUE)
  em <- DBI::dbGetQuery(con, sprintf("SELECT * FROM read_parquet('%s', hive_partitioning=true)", glob))
  expect_equal(nrow(em), 6L)

  esc <- em[em$email_norm == "fiscal@escritorio-exemplo.com.br" & !is.na(em$email_norm), , drop = FALSE]
  expect_equal(nrow(esc), 3L)
  expect_true(all(esc$n_raizes_por_email == 3L))
  expect_true(all(esc$is_provavel_contador))
  expect_true(all(esc$is_role_based))

  gam <- em[em$email_norm == "contato@gmail.com" & !is.na(em$email_norm), , drop = FALSE]
  expect_equal(nrow(gam), 1L)
  expect_true(gam$email_sintaxe_ok)
  expect_true(gam$is_role_based)

  bad <- em[em$cnpj == "99888777000199", , drop = FALSE]
  expect_false(bad$email_sintaxe_ok)
})

test_that("rfb_geocode_uf cleans CEPs, deduplicates, and joins mock geocoder results", {
  bronze_dir <- tempfile("silver_g_bronze_")
  silver_dir <- tempfile("silver_g_out_")
  tmp_dir <- tempfile("silver_g_tmp_")
  on.exit({
    unlink(bronze_dir, recursive = TRUE)
    unlink(silver_dir, recursive = TRUE)
    unlink(tmp_dir, recursive = TRUE)
  }, add = TRUE)

  build_fixture_bronze(bronze_dir, tmp_dir)

  seen_input <- NULL
  mock_geocoder <- function(df) {
    seen_input <<- df
    data.frame(
      addr_key = df$addr_key,
      lat = -15.793889,
      lon = -47.882778,
      precisao = "numero",
      tipo_resultado = "dn01",
      desvio_metros = 12.5,
      endereco_encontrado = "RUA DAS FLORES, 100",
      empate = FALSE,
      cod_setor = "530010805060001",
      stringsAsFactors = FALSE
    )
  }

  con <- rfb_duckdb_connect(dbdir = ":memory:", memory_limit = "1GB", threads = 2L, temp_directory = tmp_dir)
  on.exit(rfb_duckdb_disconnect(con), add = TRUE)

  tom_path <- testthat::test_path("..", "..", "data", "reference", "tom_ibge.csv")
  m <- rfb_geocode_uf(
    uf = "DF",
    bronze_dir = bronze_dir,
    silver_dir = silver_dir,
    con = con,
    tom_ibge_path = tom_path,
    geocoder_fn = mock_geocoder
  )

  # Malformed CEP "70000ABC" must be cleaned to NA before hitting geocoder
  expect_true(any(is.na(seen_input$cep)))
  expect_false(any(grepl("ABC", seen_input$cep, fixed = TRUE), na.rm = TRUE))
  expect_lt(m$n_unique_addr, m$n_estab)
  expect_equal(m$n_estab, 4)
  expect_equal(m$cod_setor_pct, 100)
  expect_true(file.exists(attr(m, "parquet_path")))
  expect_true(file.exists(attr(m, "metrics_path")))

  pq_sql <- gsub("'", "''", attr(m, "parquet_path"), fixed = TRUE)
  out_df <- DBI::dbGetQuery(con, sprintf("SELECT * FROM read_parquet('%s')", pq_sql))
  expect_equal(nrow(out_df), 4L)
  expect_true(all(out_df$precisao == "numero"))
  expect_true(all(out_df$cod_setor == "530010805060001"))
})

test_that("_targets.R declares the expected pipeline targets with file formats", {
  script_path <- testthat::test_path("..", "..", "_targets.R")
  expect_true(file.exists(script_path))
  mf <- targets::tar_manifest(script = script_path)
  expect_setequal(
    mf$name,
    c("cfg", "competencia", "raw_files", "tom_ibge_file", "target_ufs", "bronze_manifest",
      "contracts_summary", "silver_emails_metrics", "silver_phones_metrics",
      "silver_shared_contacts_metrics", "silver_geocode_parquet", "opt_out_file",
      "grafo_metrics", "gold_metrics")
  )
})

test_that("rfb_geocode_uf_isolated runs each UF in a fresh process without renv", {
  bronze_dir <- tempfile("iso_bronze_")
  silver_dir <- tempfile("iso_silver_")
  tmp_dir <- tempfile("iso_tmp_")
  on.exit(unlink(c(bronze_dir, silver_dir, tmp_dir), recursive = TRUE), add = TRUE)
  build_fixture_bronze(bronze_dir, tmp_dir)

  # Reports the child's PID and renv state through the output columns
  probe_geocoder <- function(df) {
    data.frame(
      addr_key = df$addr_key, lat = -15.8, lon = -47.9, precisao = "numero",
      endereco_encontrado = as.character(Sys.getpid()),
      tipo_resultado = as.character("renv" %in% loadedNamespaces()),
      stringsAsFactors = FALSE
    )
  }
  m <- rfb_geocode_uf_isolated(
    "DF", bronze_dir, silver_dir,
    duckdb = list(memory_limit = "1GB", threads = 2L, temp_directory = tmp_dir),
    tom_ibge_path = normalizePath(testthat::test_path("..", "..", "data", "reference", "tom_ibge.csv")),
    geocoder_fn = probe_geocoder
  )

  con <- rfb_duckdb_connect(memory_limit = "1GB", threads = 2L, temp_directory = tmp_dir)
  on.exit(rfb_duckdb_disconnect(con), add = TRUE)
  out <- DBI::dbGetQuery(con, sprintf(
    "SELECT DISTINCT endereco_encontrado AS pid, tipo_resultado AS renv FROM read_parquet('%s')",
    gsub("'", "''", attr(m, "parquet_path"), fixed = TRUE)
  ))
  expect_equal(nrow(out), 1L)
  expect_false(out$pid == as.character(Sys.getpid()))
  expect_equal(out$renv, "FALSE")
})

test_that("rfb_geocode_uf never duplicates rows on mixed-case identical addresses", {
  raw_dir <- tempfile("geo_case_in_")
  bronze_dir <- tempfile("geo_case_bronze_")
  silver_dir <- tempfile("geo_case_silver_")
  tmp_dir <- tempfile("geo_case_tmp_")
  dir.create(raw_dir, recursive = TRUE)
  on.exit({
    unlink(raw_dir, recursive = TRUE)
    unlink(bronze_dir, recursive = TRUE)
    unlink(silver_dir, recursive = TRUE)
    unlink(tmp_dir, recursive = TRUE)
  }, add = TRUE)

  # Two establishments with mixed-case identical address (same uppercase addr_key)
  lines <- c(
    '"11222333";"0001";"81";"1";"A";"02";"20200101";"00";"";"";"20150510";"4711302";"";"RUA";"DAS FLORES";"100";"";"CENTRO";"70040010";"DF";"9701";"";"";"";"";"";"";"a@x.com";"";""',
    '"22333444";"0001";"00";"1";"B";"02";"20200101";"00";"";"";"20160510";"4711302";"";"Rua";"das Flores";"100";"";"Centro";"70040010";"DF";"9701";"";"";"";"";"";"";"b@x.com";"";""'
  )
  writeLines(lines, file.path(raw_dir, "Estabelecimentos0.csv"))

  con <- rfb_duckdb_connect(dbdir = ":memory:", memory_limit = "1GB", threads = 2L, temp_directory = tmp_dir)
  on.exit(rfb_duckdb_disconnect(con), add = TRUE)
  rfb_bronze_build(raw_dir = raw_dir, bronze_dir = bronze_dir, con = con, competencia = "fixtures", tmp_dir = tmp_dir)

  mock_geocoder <- function(df) {
    data.frame(
      addr_key = df$addr_key, lat = -15.8, lon = -47.9,
      precisao = "numero", tipo_resultado = "dn01", desvio_metros = 5,
      endereco_encontrado = "RUA DAS FLORES, 100", empate = FALSE,
      cod_setor = "530010805060001", stringsAsFactors = FALSE
    )
  }
  tom_path <- testthat::test_path("..", "..", "data", "reference", "tom_ibge.csv")
  m <- rfb_geocode_uf("DF", bronze_dir, silver_dir, con = con, tom_ibge_path = tom_path, geocoder_fn = mock_geocoder)
  expect_equal(m$n_estab, 2)
  expect_equal(m$n_unique_addr, 1)
  out <- DBI::dbGetQuery(con, sprintf("SELECT cnpj FROM read_parquet('%s')", gsub("'", "''", attr(m, "parquet_path"), fixed = TRUE)))
  expect_equal(nrow(out), 2L)
  expect_equal(length(unique(out$cnpj)), 2L)
})

test_that("rfb_geocode_uf offline writes empty coordinates without geocodebr", {
  bronze_dir <- tempfile("off_bronze_")
  silver_dir <- tempfile("off_silver_")
  tmp_dir <- tempfile("off_tmp_")
  on.exit(unlink(c(bronze_dir, silver_dir, tmp_dir), recursive = TRUE), add = TRUE)
  build_fixture_bronze(bronze_dir, tmp_dir)

  con <- rfb_duckdb_connect(memory_limit = "1GB", threads = 2L, temp_directory = tmp_dir)
  on.exit(rfb_duckdb_disconnect(con), add = TRUE)
  cnefe <- file.path(tmp_dir, "cnefe_must_not_exist")
  m <- rfb_geocode_uf(
    "DF", bronze_dir, silver_dir, con = con,
    tom_ibge_path = testthat::test_path("..", "..", "data", "reference", "tom_ibge.csv"),
    cnefe_cache_dir = cnefe, offline = TRUE
  )
  expect_false(dir.exists(cnefe))
  expect_equal(m$n_estab, 4)
  expect_equal(m$cod_setor_pct, 0)
})
