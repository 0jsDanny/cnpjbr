test_that("rfb_gold_build joins Bronze/Silver, masks CPFs, applies opt_out, and handles missing geo", {
  raw_dir <- tempfile("gold_raw_")
  bronze_dir <- tempfile("gold_bronze_")
  silver_dir <- tempfile("gold_silver_")
  gold_dir <- tempfile("gold_out_")
  tmp_dir <- tempfile("gold_tmp_")
  dir.create(raw_dir, recursive = TRUE)
  on.exit(unlink(c(raw_dir, bronze_dir, silver_dir, gold_dir, tmp_dir), recursive = TRUE), add = TRUE)

  # Copy fixtures and add a synthetic EX establishment (no geocoded partition)
  fix_files <- list.files(testthat::test_path("..", "fixtures", "raw"), full.names = TRUE)
  file.copy(fix_files, raw_dir)

  estab_path <- file.path(raw_dir, "Estabelecimentos0.csv")
  emp_path <- file.path(raw_dir, "Empresas0.csv")

  estab_ex <- '"99999999";"0001";"00";"1";"LOJA 529.982.247.25";"02";"20260110";"00";"MIAMI";"249";"20260110";"5611201";"";"RUA";"OCEAN";"10";"AP 52,998,224,725";"CENTRO";"";"EX";"9701";"";"";"";"";"";"";"52998224725@gmail.com";"";""'
  estab_lines <- c(readLines(estab_path), estab_ex)
  writeLines(estab_lines, estab_path)

  emp_ex <- '"99999999";"MARIA SILVA 529.982.247-250";"2135";"50";"5000,00";"01";""'
  emp_ex_ghost <- '"99999999";"";"0000";"00";"0,00";"";""'
  emp_lines <- c(readLines(emp_path), emp_ex_ghost, emp_ex)
  writeLines(emp_lines, emp_path)

  con <- rfb_duckdb_connect(dbdir = ":memory:", memory_limit = "1GB", threads = 2L, temp_directory = tmp_dir)
  on.exit(rfb_duckdb_disconnect(con), add = TRUE)

  rfb_bronze_build(raw_dir, bronze_dir, con = con, competencia = "fixtures", tmp_dir = tmp_dir)
  rfb_silver_emails(bronze_dir, silver_dir, con = con, ufs = "ALL", dns_check = FALSE, offline = TRUE, accountant_threshold = 2L)
  rfb_silver_phones(bronze_dir, silver_dir, con = con, ufs = "ALL", accountant_threshold = 2L)
  rfb_silver_shared_contacts(bronze_dir, silver_dir, con = con, ufs = "ALL")

  tom_csv <- file.path(testthat::test_path("..", "..", "data", "reference", "tom_ibge.csv"))
  # Geocode DF and SP offline only, leaving EX without geocoded Parquet
  rfb_geocode_uf("DF", bronze_dir, silver_dir, con = con, tom_ibge_path = tom_csv, offline = TRUE)
  rfb_geocode_uf("SP", bronze_dir, silver_dir, con = con, tom_ibge_path = tom_csv, offline = TRUE)

  # Grab one existing CNPJ to test opt_out (formatted)
  one_cnpj <- DBI::dbGetQuery(con, sprintf(
    "SELECT cnpj FROM read_parquet('%s/estabelecimentos/uf=DF/*.parquet') LIMIT 1",
    normalizePath(bronze_dir, winslash = "/")
  ))$cnpj
  one_cnpj_fmt <- paste0(
    substr(one_cnpj, 1, 2), ".", substr(one_cnpj, 3, 5), ".", substr(one_cnpj, 6, 8),
    "/", substr(one_cnpj, 9, 12), "-", substr(one_cnpj, 13, 14)
  )

  m <- rfb_gold_build(
    bronze_dir = bronze_dir,
    silver_dir = silver_dir,
    gold_dir = gold_dir,
    con = con,
    ufs = "ALL",
    tom_ibge_path = tom_csv,
    opt_out = one_cnpj_fmt,
    competencia = "fixtures"
  )

  expect_true(file.exists(attr(m, "metrics_path")))
  expect_equal(m$n_rows_bronze, 7)
  expect_equal(m$n_opt_out_removed, 1)
  expect_equal(m$n_rows_gold, 6)
  expect_equal(m$n_cpf_exposed_razao, 0)
  expect_equal(m$n_cpf_exposed_fantasia, 0)
  expect_equal(m$n_cpf_exposed_email, 0)
  expect_equal(m$n_cpf_exposed_endereco, 0)
  expect_equal(m$n_cpf_exposed, 0)
  expect_true("EX" %in% m$ufs)

  gold <- DBI::dbGetQuery(con, sprintf(
    "SELECT * FROM read_parquet('%s/estabelecimentos/**/*.parquet', hive_partitioning=true)",
    normalizePath(gold_dir, winslash = "/")
  ))
  expect_equal(nrow(gold), 6L)
  expect_false(one_cnpj %in% gold$cnpj)
  expect_true(all(gold$competencia_rfb == "fixtures"))
  expect_true(all(!is.na(gold$ingested_at) & nzchar(gold$ingested_at)))

  # EX row present with NULL geo columns, masked CPFs in razao/fantasia, and nulled CPF email
  ex_row <- gold[gold$cnpj_basico == "99999999", ]
  expect_equal(nrow(ex_row), 1L)
  expect_equal(ex_row$uf, "EX")
  expect_true(is.na(ex_row$lat) && is.na(ex_row$precisao) && is.na(ex_row$cod_setor))
  expect_match(ex_row$razao_social, "\\[CPF_REDACTED\\]")
  expect_match(ex_row$nome_fantasia, "\\[CPF_REDACTED\\]")
  expect_equal(ex_row$complemento, "AP [CPF_REDACTED]")
  expect_true(is.na(ex_row$email_norm))
  expect_true(is.na(ex_row$email_domain))
  expect_false(ex_row$email_sintaxe_ok)
  expect_false(ex_row$email_dominio_valido)

  # Opt-out via CSV file also works
  opt_csv <- file.path(tmp_dir, "opt_out.csv")
  writeLines(c("cnpj", one_cnpj), opt_csv)
  m2 <- rfb_gold_build(
    bronze_dir = bronze_dir,
    silver_dir = silver_dir,
    gold_dir = file.path(gold_dir, "v2"),
    con = con,
    ufs = "DF",
    tom_ibge_path = tom_csv,
    opt_out = opt_csv,
    competencia = "fixtures"
  )
  expect_equal(m2$n_opt_out_removed, 1)

  # Sharded build (chunk_rows = 2L) writes multiple part-*.parquet files cleanly
  m3 <- rfb_gold_build(
    bronze_dir = bronze_dir,
    silver_dir = silver_dir,
    gold_dir = file.path(gold_dir, "sharded"),
    con = con,
    ufs = "ALL",
    tom_ibge_path = tom_csv,
    opt_out = one_cnpj_fmt,
    competencia = "fixtures",
    chunk_rows = 2L
  )
  expect_equal(m3$n_rows_bronze, 7)
  expect_equal(m3$n_opt_out_removed, 1)
  expect_equal(m3$n_rows_gold, 6)
  expect_equal(m3$n_cpf_exposed, 0)
  df_shards <- list.files(file.path(gold_dir, "sharded", "estabelecimentos", "uf=DF"), pattern = "^part-[0-9]+\\.parquet$")
  expect_gt(length(df_shards), 1L)
  sharded_res <- rfb_buscar(gold_dir = file.path(gold_dir, "sharded"), situacao = NULL, con = con)
  expect_equal(nrow(sharded_res), 6L)

  # Strict opt_out validation aborts on missing file path and 8-digit CNPJ
  expect_error(
    rfb_gold_build(bronze_dir, silver_dir, file.path(gold_dir, "bad_opt1"), con = con, ufs = "DF",
                   tom_ibge_path = tom_csv, opt_out = file.path(tmp_dir, "missing_opt_out.csv")),
    "Opt-out file not found"
  )
  expect_false(dir.exists(file.path(gold_dir, "bad_opt1", "estabelecimentos")))
  expect_error(
    rfb_gold_build(bronze_dir, silver_dir, file.path(gold_dir, "bad_opt2"), con = con, ufs = "DF",
                   tom_ibge_path = tom_csv, opt_out = "12345678"),
    "14 alphanumeric"
  )
  expect_false(dir.exists(file.path(gold_dir, "bad_opt2", "estabelecimentos")))

  # Atomic rollback leaves no partial Gold output when build aborts on fan-out/failure
  rollback_dir <- file.path(gold_dir, "rollback")
  expect_error(
    rfb_gold_build(bronze_dir, silver_dir, rollback_dir, con = con, ufs = "DF",
                   tom_ibge_path = tom_csv, opt_out = "BAD"),
    "14 alphanumeric"
  )
  expect_false(dir.exists(file.path(rollback_dir, "estabelecimentos")))
})

test_that("rfb_buscar filters out-of-core, warns on truncation, and exports Parquet/CSV", {
  gold_dir <- tempfile("buscar_gold_")
  out_dir <- tempfile("buscar_out_")
  df_dir <- file.path(gold_dir, "estabelecimentos", "uf=DF")
  sp_dir <- file.path(gold_dir, "estabelecimentos", "uf=SP")
  dir.create(df_dir, recursive = TRUE)
  dir.create(sp_dir, recursive = TRUE)
  dir.create(out_dir, recursive = TRUE)
  on.exit(unlink(c(gold_dir, out_dir), recursive = TRUE), add = TRUE)

  con <- rfb_duckdb_connect(dbdir = ":memory:", memory_limit = "1GB", threads = 2L)
  on.exit(rfb_duckdb_disconnect(con), add = TRUE)

  mk <- function(cnpj, mun, ibge, cnae, sit, dt, prec, cont_e, cont_t, em_ok, ph_ok) {
    data.frame(
      cnpj = cnpj,
      municipio_nome = mun,
      municipio_ibge = ibge,
      cnae_fiscal_principal = cnae,
      situacao_cadastral = sit,
      data_inicio_atividade = as.Date(dt),
      precisao = prec,
      is_provavel_contador = cont_e,
      is_provavel_contador_tel = cont_t,
      email_norm = if (em_ok) "contato@exemplo.com.br" else NA_character_,
      email_domain = if (em_ok) "exemplo.com.br" else NA_character_,
      email_sintaxe_ok = em_ok,
      email_dominio_valido = em_ok,
      ddd_norm = if (ph_ok) "61" else NA_character_,
      telefone_norm = if (ph_ok) "6133210999" else NA_character_,
      telefone_valido = ph_ok,
      stringsAsFactors = FALSE
    )
  }

  df_data <- rbind(
    mk("00000000000101", "Brasília", "5300108", "5611201", "02", "2026-06-01", "numero", FALSE, FALSE, TRUE, TRUE),
    mk("00000000000202", "Brasília", "5300108", "5611203", "02", "2026-07-01", "logradouro", TRUE, FALSE, TRUE, FALSE),
    mk("00000000000303", "Brasília", "5300108", "5611201", "08", "2026-08-01", "numero", FALSE, FALSE, TRUE, TRUE),
    mk("00000000000404", "Brasília", "5300108", "4711302", "02", "2020-01-01", "municipio", FALSE, FALSE, FALSE, TRUE)
  )
  sp_data <- mk("11111111000111", "São Paulo", "3550308", "5611201", "02", "2026-09-01", "numero_aproximado", FALSE, FALSE, TRUE, TRUE)

  arrow::write_parquet(df_data, file.path(df_dir, "part-0.parquet"))
  arrow::write_parquet(sp_data, file.path(sp_dir, "part-0.parquet"))

  # CNAE prefix + active + precisao_min + excluir_contadores
  res <- rfb_buscar(
    gold_dir = gold_dir,
    uf = "DF",
    cnae = "56112",
    situacao = "02",
    data_inicio_min = "2026-01-01",
    precisao_min = "logradouro",
    excluir_contadores = TRUE,
    con = con
  )
  expect_equal(res$cnpj, "00000000000101")
  expect_equal(attr(res, "n_total"), 1)
  expect_false(attr(res, "truncated"))

  # Truncation warning
  expect_warning(
    trunc_res <- rfb_buscar(gold_dir = gold_dir, situacao = NULL, limit = 2L, con = con),
    "truncated"
  )
  expect_equal(nrow(trunc_res), 2L)
  expect_equal(attr(trunc_res, "n_total"), 5)
  expect_true(attr(trunc_res, "truncated"))

  # Exact CNAE + email/phone filters across UFs
  exact_res <- rfb_buscar(
    gold_dir = gold_dir,
    cnae = "5611201",
    only_valid_email = TRUE,
    only_valid_phone = TRUE,
    con = con
  )
  expect_setequal(exact_res$cnpj, c("00000000000101", "11111111000111"))

  # Direct Parquet and CSV exports without truncation
  pq_out <- file.path(out_dir, "out.parquet")
  ex_pq <- rfb_buscar(gold_dir = gold_dir, situacao = NULL, limit = 1L, output_path = pq_out, con = con)
  expect_true(file.exists(pq_out))
  expect_equal(ex_pq$n_rows, 5)
  expect_false(ex_pq$truncated)

  csv_out <- file.path(out_dir, "out.csv")
  ex_csv <- rfb_buscar(gold_dir = gold_dir, uf = "SP", situacao = NULL, output_path = csv_out, con = con)
  expect_true(file.exists(csv_out))
  expect_equal(ex_csv$n_rows, 1)
  expect_false(ex_csv$truncated)

  # Accent-insensitive municipio match ("BRASILIA" matches "Brasília")
  br_res <- rfb_buscar(
    gold_dir = gold_dir,
    uf = "DF",
    municipio = "BRASILIA",
    situacao = "02",
    con = con
  )
  expect_equal(nrow(br_res), 3L)

  # mascarar_contadores keeps the establishment row and nulls only accountant contact fields
  masked_res <- rfb_buscar(
    gold_dir = gold_dir,
    uf = "DF",
    cnae = "56112",
    situacao = "02",
    mascarar_contadores = TRUE,
    con = con
  )
  expect_equal(nrow(masked_res), 2L)
  r1 <- masked_res[masked_res$cnpj == "00000000000101", ]
  r2 <- masked_res[masked_res$cnpj == "00000000000202", ]
  expect_equal(r1$email_norm, "contato@exemplo.com.br")
  expect_true(is.na(r2$email_norm))
  expect_true(is.na(r2$email_domain))

  # Non-existent UF returns empty result
  empty_res <- rfb_buscar(gold_dir = gold_dir, uf = "AC", con = con)
  expect_equal(nrow(empty_res), 0L)
  expect_equal(attr(empty_res, "n_total"), 0)
})

test_that("the check-digit pass redacts any grouping and leaves other numbers alone", {
  con <- rfb_duckdb_connect(dbdir = ":memory:", memory_limit = "1GB", threads = 1L)
  on.exit(rfb_duckdb_disconnect(con), add = TRUE)
  .rfb_register_cpf_macros(con)

  # 529.982.247-25 is a made-up CPF with valid check digits
  input <- c(
    "LOTE 52,998,224,725", "SALA 529.982.247 -25", "QD 5 529.982.247-250",
    "TEL 61 99999-9999", "CNPJ 11.222.333/0001-81", "BLOCO 123.456.789-00", NA
  )
  expected <- c(
    "LOTE [CPF_REDACTED]", "SALA [CPF_REDACTED]", "QD 5 [CPF_REDACTED]0",
    "TEL 61 99999-9999", "CNPJ 11.222.333/0001-81", "BLOCO 123.456.789-00", NA
  )
  DBI::dbWriteTable(con, "t_addr", data.frame(v = input, stringsAsFactors = FALSE))
  got <- DBI::dbGetQuery(con, "SELECT _rfb_redact_valid_cpf(v) AS v FROM t_addr")$v
  expect_equal(got, expected)
})
