test_that("rfb_cnpj_check_digits matches official numeric and alphanumeric rules", {
  # Numeric classic example
  expect_equal(rfb_cnpj_check_digits("112223330001"), "81")
  # Official IN RFB 2.229/2024 alphanumeric example: 12.ABC.345/01DE-35
  expect_equal(rfb_cnpj_check_digits("12ABC34501DE"), "35")
  # Lowercase handled
  expect_equal(rfb_cnpj_check_digits("12abc34501de"), "35")
  # Invalid shapes -> NA
  expect_equal(
    rfb_cnpj_check_digits(c("SHORT", "12-ABC34501D", NA_character_, "")),
    rep(NA_character_, 4L)
  )
})

test_that("rfb_validate_cnpj validates formatted, alphanumeric, and rejects invalid CNPJs", {
  inputs <- c(
    "11.222.333/0001-81",
    "11222333000181",
    "12.ABC.345/01DE-35",
    "12ABC34501DE35",
    "12.ABC.345/01DE-36",
    "00.000.000/0000-00",
    "11111111111111",
    "12ABC34501DEAA",
    NA_character_,
    ""
  )
  expect_equal(
    rfb_validate_cnpj(inputs),
    c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE)
  )
})

test_that("rfb_mask_mei_cpf redacts formatted, dash-only, space/dot/slash, adjacent, and raw 11-digit CPFs only", {
  names_in <- c(
    "JOAO DA SILVA 12345678901",
    "MARIA SOUZA 123.456.789-01 ME",
    "CARLOS LIMA CPF 123456789-01",
    "PEDRO ALVES 123456789 09",
    "LUCIA 123.456.789.09",
    "JOSE 123 456 789 09",
    "PAULO 123456789/09",
    "RITA 123.456/789-09",
    "ANA123.456.789-09",
    "ACME COMERCIO LTDA",
    "LOJA CEP 70040010 CNPJ 11222333000181 FMT 11.222.333/0001-81",
    "DUAL 11122233344 E 555.666.777-88",
    "BIA 123.456.789 -09",
    "CAIO 123,456,789-09",
    "DORA 123.456..789-09",
    "ENZO 123. 456.789--09",
    "F\u00c1BIO JOS\u00c9123.456.789.-09",
    NA_character_
  )
  expected <- c(
    "JOAO DA SILVA [CPF_REDACTED]",
    "MARIA SOUZA [CPF_REDACTED] ME",
    "CARLOS LIMA CPF [CPF_REDACTED]",
    "PEDRO ALVES [CPF_REDACTED]",
    "LUCIA [CPF_REDACTED]",
    "JOSE [CPF_REDACTED]",
    "PAULO [CPF_REDACTED]",
    "RITA [CPF_REDACTED]",
    "ANA[CPF_REDACTED]",
    "ACME COMERCIO LTDA",
    "LOJA CEP 70040010 CNPJ 11222333000181 FMT 11.222.333/0001-81",
    "DUAL [CPF_REDACTED] E [CPF_REDACTED]",
    "BIA [CPF_REDACTED]",
    "CAIO [CPF_REDACTED]",
    "DORA [CPF_REDACTED]",
    "ENZO [CPF_REDACTED]",
    "F\u00c1BIO JOS\u00c9[CPF_REDACTED]",
    NA_character_
  )
  expect_equal(rfb_mask_mei_cpf(names_in), expected)

  con <- rfb_duckdb_connect(dbdir = ":memory:", memory_limit = "1GB", threads = 1L)
  on.exit(rfb_duckdb_disconnect(con), add = TRUE)
  DBI::dbWriteTable(con, "t_names", data.frame(razao_social = names_in, stringsAsFactors = FALSE))
  got_sql <- DBI::dbGetQuery(con, sprintf("SELECT %s AS masked FROM t_names", rfb_mask_mei_cpf_sql("razao_social")))$masked
  expect_equal(got_sql, expected)
})

test_that("rfb_load_config merges profiles and validates fields", {
  cfg_path <- testthat::test_path("..", "..", "config.yml")
  cfg_fix <- rfb_load_config(profile = "fixtures", path = cfg_path, local_path = NULL)
  expect_equal(cfg_fix$profile, "fixtures")
  expect_equal(cfg_fix$competencia, "fixtures")
  expect_equal(cfg_fix$duckdb$memory_limit, "2GB")
  expect_identical(cfg_fix$duckdb$threads, 2L)

  cfg_full <- rfb_load_config(profile = "full", path = cfg_path, local_path = NULL)
  expect_equal(cfg_full$ufs, "ALL")
  # Portable defaults: relative warehouse, temp dir derived from it
  expect_equal(cfg_full$warehouse_dir, "data/warehouse")
  expect_equal(cfg_full$duckdb$temp_directory, "data/warehouse/tmp")
  expect_identical(cfg_full$dns_min_estab, 5L)

  cfg_pilot <- rfb_load_config(profile = "pilot", path = cfg_path, local_path = NULL)
  expect_identical(cfg_pilot$dns_min_estab, 1L)

  bad <- tempfile(fileext = ".yml")
  on.exit(unlink(bad), add = TRUE)
  writeLines("dns_min_estab: 0", bad)
  expect_error(
    rfb_load_config(profile = "pilot", path = cfg_path, local_path = bad),
    "dns_min_estab"
  )

  expect_error(rfb_load_config(profile = "nonexistent", path = cfg_path))
})

test_that("config.local.yml overrides machine settings except for fixtures", {
  cfg_path <- testthat::test_path("..", "..", "config.yml")
  local <- tempfile(fileext = ".yml")
  on.exit(unlink(local), add = TRUE)
  writeLines(c('warehouse_dir: "X:/wh"', "duckdb:", "  threads: 7"), local)

  cfg <- rfb_load_config(profile = "pilot", path = cfg_path, local_path = local)
  expect_equal(cfg$warehouse_dir, "X:/wh")
  expect_identical(cfg$duckdb$threads, 7L)
  expect_equal(cfg$duckdb$memory_limit, "8GB")
  expect_equal(cfg$duckdb$temp_directory, "X:/wh/tmp")

  fix <- rfb_load_config(profile = "fixtures", path = cfg_path, local_path = local)
  expect_equal(fix$warehouse_dir, "tests/fixtures/warehouse")
})

test_that("DuckDB reads latin1 fixtures with embedded semicolons and runs SQL sanitizers", {
  fix_dir <- testthat::test_path("..", "fixtures", "raw")
  estab_csv <- normalizePath(file.path(fix_dir, "Estabelecimentos0.csv"), winslash = "/")
  emp_csv <- normalizePath(file.path(fix_dir, "Empresas0.csv"), winslash = "/")
  soc_csv <- normalizePath(file.path(fix_dir, "Socios0.csv"), winslash = "/")
  sim_csv <- normalizePath(file.path(fix_dir, "Simples.csv"), winslash = "/")
  mun_csv <- normalizePath(file.path(fix_dir, "Municipios.csv"), winslash = "/")
  cnae_csv <- normalizePath(file.path(fix_dir, "Cnaes.csv"), winslash = "/")

  tmp_spill <- tempfile("duckdb_tmp_")
  con <- rfb_duckdb_connect(
    dbdir = ":memory:",
    memory_limit = "1GB",
    threads = 2L,
    temp_directory = tmp_spill
  )
  on.exit({
    rfb_duckdb_disconnect(con)
    unlink(tmp_spill, recursive = TRUE)
  }, add = TRUE)

  email_sql <- rfb_clean_email_sql("correio_eletronico")
  cep_sql <- rfb_clean_cep_sql("cep")

  estab_q <- sprintf(
    paste0(
      "SELECT ",
      "column00 AS cnpj_basico, ",
      "column01 AS cnpj_ordem, ",
      "column02 AS cnpj_dv, ",
      "column05 AS situacao_cadastral, ",
      "column10 AS data_inicio, ",
      "column11 AS cnae_principal, ",
      "column16 AS complemento, ",
      "column18 AS cep, ",
      "column19 AS uf, ",
      "column20 AS municipio_tom, ",
      "column27 AS correio_eletronico ",
      "FROM read_csv('%s', delim=';', quote='\"', header=false, ",
      "all_varchar=true, encoding='latin-1')"
    ),
    estab_csv
  )
  estab <- DBI::dbGetQuery(con, estab_q)
  expect_equal(nrow(estab), 6L)
  expect_true(any(estab$complemento == "SALA 10; BLOCO B"))
  expect_true(any(estab$cnpj_ordem == "0001"))
  expect_true(any(estab$situacao_cadastral == "02"))
  expect_true(any(estab$cnae_principal == "8888888"))
  expect_true(any(estab$data_inicio == "00000000"))

  san_q <- sprintf(
    paste0(
      "WITH raw_estab AS (%s) ",
      "SELECT cnpj_basico || cnpj_ordem || cnpj_dv AS cnpj, ",
      "%s AS cep_clean, ",
      "%s AS email_norm, ",
      "%s AS email_domain, ",
      "%s AS email_sintaxe_ok ",
      "FROM raw_estab"
    ),
    estab_q,
    cep_sql,
    email_sql$email_norm,
    email_sql$email_domain,
    email_sql$email_sintaxe_ok
  )
  san <- DBI::dbGetQuery(con, san_q)

  # CEP sanitizer maps malformed CEPs to NA and pads valid ones
  expect_equal(sum(is.na(san$cep_clean)), 2L)
  expect_true("70040010" %in% san$cep_clean)
  expect_true("01001000" %in% san$cep_clean)

  # Email sanitizer fixes gamil.com typo and checks syntax
  expect_true("contato@gmail.com" %in% san$email_norm)
  expect_true("gmail.com" %in% san$email_domain)
  expect_false(san$email_sintaxe_ok[san$cnpj == "99888777000199"])

  # Alphanumeric CNPJ present and validated
  expect_true("12ABC34501DE35" %in% san$cnpj)
  expect_true(rfb_validate_cnpj("12ABC34501DE35"))
  expect_false(rfb_validate_cnpj("99888777000199"))

  # Verify accountant email repetition across multiple roots
  cnt_q <- sprintf(
    "WITH raw_estab AS (%s), norm AS (SELECT cnpj_basico, %s AS email_norm FROM raw_estab)
     SELECT email_norm, COUNT(DISTINCT cnpj_basico) AS n_raizes
     FROM norm WHERE email_norm = 'fiscal@escritorio-exemplo.com.br'
     GROUP BY email_norm",
    estab_q, email_sql$email_norm
  )
  cnt <- DBI::dbGetQuery(con, cnt_q)
  expect_equal(as.integer(cnt$n_raizes), 3L)

  # Verify Empresas latin1 accents, comma decimals, and MEI CPF masking
  emp <- DBI::dbGetQuery(
    con,
    sprintf(
      "SELECT column0 AS cnpj_basico, column1 AS razao_social, column4 AS capital_social
       FROM read_csv('%s', delim=';', quote='\"', header=false, all_varchar=true, encoding='latin-1')",
      emp_csv
    )
  )
  expect_true(any(grepl("COMÉRCIO", emp$razao_social, fixed = TRUE)))
  expect_true(any(emp$capital_social == "10000,50"))
  expect_false(any(grepl("\\d{11}|\\d{3}\\.\\d{3}\\.\\d{3}-\\d{2}", rfb_mask_mei_cpf(emp$razao_social), perl = TRUE)))

  # Verify auxiliary and Simples/Socios latin1 fixtures parse cleanly
  mun <- DBI::dbGetQuery(
    con,
    sprintf(
      "SELECT column0 AS tom, column1 AS nome FROM read_csv('%s', delim=';', quote='\"', header=false, all_varchar=true, encoding='latin-1')",
      mun_csv
    )
  )
  expect_true("BRASÍLIA" %in% mun$nome)
  expect_true("SÃO PAULO" %in% mun$nome)

  cnae <- DBI::dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM read_csv('%s', delim=';', quote='\"', header=false, all_varchar=true, encoding='latin-1')", cnae_csv))
  soc <- DBI::dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM read_csv('%s', delim=';', quote='\"', header=false, all_varchar=true, encoding='latin-1')", soc_csv))
  sim <- DBI::dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM read_csv('%s', delim=';', quote='\"', header=false, all_varchar=true, encoding='latin-1')", sim_csv))
  expect_gt(cnae$n, 0)
  expect_gt(soc$n, 0)
  expect_gt(sim$n, 0)
})
