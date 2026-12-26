test_that("rfb_silver_phones normalizes DDDs, flags placeholders, and counts shared roots", {
  raw_dir <- tempfile("ph_raw_")
  bronze_dir <- tempfile("ph_bronze_")
  silver_dir <- tempfile("ph_silver_")
  tmp_dir <- tempfile("ph_tmp_")
  dir.create(raw_dir, recursive = TRUE)
  on.exit(unlink(c(raw_dir, bronze_dir, silver_dir, tmp_dir), recursive = TRUE), add = TRUE)

  lines <- c(
    '"11111111";"0001";"00";"1";"A";"02";"20200101";"00";"";"";"20200101";"4711302";"";"RUA";"A";"1";"";"B";"70040010";"DF";"9701";"061";"33210999";"61";"988887777";"";"";"";"";""',
    '"22222222";"0001";"00";"1";"B";"02";"20200101";"00";"";"";"20200101";"4711302";"";"RUA";"A";"2";"";"B";"70040010";"DF";"9701";"61";"33210999";"";"";"";"";"";"";""',
    '"33333333";"0001";"00";"1";"C";"02";"20200101";"00";"";"";"20200101";"4711302";"";"RUA";"A";"3";"";"B";"70040010";"DF";"9701";"61";"99999999";"";"";"";"";"";"";""',
    '"44444444";"0001";"00";"1";"D";"02";"20200101";"00";"";"";"20200101";"4711302";"";"RUA";"A";"4";"";"B";"70040010";"DF";"9701";"00";"33210999";"";"";"";"";"";"";""',
    '"55555555";"0001";"00";"1";"E";"02";"20200101";"00";"";"";"20200101";"4711302";"";"RUA";"A";"5";"";"B";"70040010";"DF";"9701";"61";"12345678";"";"";"";"";"";"";""',
    '"66666666";"0001";"00";"1";"F";"02";"20200101";"00";"";"";"20200101";"4711302";"";"RUA";"A";"6";"";"B";"70040010";"DF";"9701";"";"";"";"";"";"";"";"";""'
  )
  writeLines(lines, file.path(raw_dir, "Estabelecimentos0.csv"))

  con <- rfb_duckdb_connect(memory_limit = "1GB", threads = 2L, temp_directory = tmp_dir)
  on.exit(rfb_duckdb_disconnect(con), add = TRUE)
  rfb_bronze_build(raw_dir, bronze_dir, con = con, competencia = "fixtures", tmp_dir = tmp_dir)

  m <- rfb_silver_phones(bronze_dir, silver_dir, con = con, ufs = "DF", accountant_threshold = 2L)
  expect_true(file.exists(attr(m, "metrics_path")))
  expect_equal(m$n_rows, 6)
  expect_equal(m$n_telefone_valido, 2)
  expect_equal(m$n_placeholder, 3)

  ph <- DBI::dbGetQuery(con, sprintf(
    "SELECT * FROM read_parquet('%s/phones/**/*.parquet', hive_partitioning=true) ORDER BY cnpj_basico",
    gsub("'", "''", normalizePath(silver_dir, winslash = "/"), fixed = TRUE)
  ))
  expect_equal(ph$telefone_norm[1:2], c("6133210999", "6133210999"))
  expect_equal(ph$telefone_2_norm[1], "61988887777")
  expect_equal(ph$n_raizes_por_telefone[1:2], c(2L, 2L))
  expect_true(all(ph$is_provavel_contador_tel[1:2]))
  expect_true(all(ph$is_placeholder[3:5]))
  expect_false(ph$is_placeholder[6])
  expect_true(all(is.na(ph$telefone_norm[3:6])))
})

test_that("rfb_silver_phones restores the ninth digit, rejects impossible numbers, counts both fields", {
  raw_dir <- tempfile("ph9_raw_")
  bronze_dir <- tempfile("ph9_bronze_")
  silver_dir <- tempfile("ph9_silver_")
  tmp_dir <- tempfile("ph9_tmp_")
  dir.create(raw_dir, recursive = TRUE)
  on.exit(unlink(c(raw_dir, bronze_dir, silver_dir, tmp_dir), recursive = TRUE), add = TRUE)

  row <- function(basico, tel1, tel2 = "") {
    paste0('"', c(basico, "0001", "00", "1", "X", "02", "20200101", "00", "", "", "20200101",
                  "4711302", "", "RUA", "A", "1", "", "B", "70040010", "DF", "9701",
                  "61", tel1, if (nzchar(tel2)) "61" else "", tel2, "", "", "", "", ""),
           '"', collapse = ";")
  }
  writeLines(c(
    row("11111111", "81234567"),             # mobile without the ninth digit
    row("22222222", "77123456"),             # radio range, kept with 8 digits
    row("33333333", "12223333"),             # starts with 1
    row("44444444", "02223333"),             # starts with 0
    row("55555555", "40041234", "81234567")  # shares the mobile through telefone_2
  ), file.path(raw_dir, "Estabelecimentos0.csv"))

  con <- rfb_duckdb_connect(memory_limit = "1GB", threads = 2L, temp_directory = tmp_dir)
  on.exit(rfb_duckdb_disconnect(con), add = TRUE)
  rfb_bronze_build(raw_dir, bronze_dir, con = con, competencia = "fixtures", tmp_dir = tmp_dir)
  m <- rfb_silver_phones(bronze_dir, silver_dir, con = con, ufs = "DF")
  expect_equal(m$n_telefone_valido, 3)
  expect_equal(m$n_placeholder, 2)

  ph <- DBI::dbGetQuery(con, sprintf(
    "SELECT * FROM read_parquet('%s/phones/**/*.parquet', hive_partitioning=true) ORDER BY cnpj_basico",
    gsub("'", "''", normalizePath(silver_dir, winslash = "/"), fixed = TRUE)
  ))
  expect_equal(ph$telefone_norm, c("61981234567", "6177123456", NA, NA, "6140041234"))
  expect_equal(ph$telefone_2_norm[5], "61981234567")
  expect_equal(ph$n_raizes_por_telefone[1], 2L)
  expect_equal(ph$n_raizes_por_telefone_2[5], 2L)
  expect_equal(ph$n_raizes_por_telefone[5], 1L)

  # A number shared only through telefone_2 still reaches shared_contacts
  writeLines('"11111111";"EMP LTDA";"2062";"49";"1000,00";"01";""', file.path(raw_dir, "Empresas0.csv"))
  writeLines('"11111111";"2";"ANA SILVA";"***123456**";"49";"20200101";"";"";"";"";"5"',
             file.path(raw_dir, "Socios0.csv"))
  rfb_bronze_build(raw_dir, bronze_dir, con = con, competencia = "fixtures", tmp_dir = tmp_dir)
  s <- rfb_silver_shared_contacts(bronze_dir, silver_dir, con = con)
  sc <- as.data.frame(arrow::read_parquet(attr(s, "parquet_path")))
  expect_equal(sc$contato_norm, "61981234567")
  expect_equal(sc$n_raizes_total, 2L)
})

test_that("rfb_eval_contact_labels weights strata and reads an Excel-saved CSV", {
  dir <- tempfile("lbl_")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  labeled <- file.path(dir, "amostra.csv")
  # Two strata: 900 contacts predicted third-party, 100 predicted group
  writeLines(c(
    '"id";"tipo_contato";"contato_norm";"n_raizes_total";"origem_socio";"tipo_compartilhamento";"faixa";"pop_estrato"',
    '1;"email";"a@x.com";2;"qsa";"terceiro_provavel";"2-4";900',
    '2;"email";"b@x.com";2;"qsa";"terceiro_provavel";"2-4";900',
    '3;"email";"c@x.com";20;"qsa";"grupo";"15+";100',
    '4;"email";"d@x.com";20;"qsa";"grupo";"15+";100'
  ), file.path(dir, "amostra_chave.csv"))
  # Latin-1 with ';', as pt-BR Excel saves it
  writeLines(iconv(c(
    "id;contato;amostra_razoes;rotulo_manual",
    "1;a@x.com;JOS\u00c9;contador_terceiro",
    "2;b@x.com;MARIA;grupo",
    "3;c@x.com;A;contador_terceiro",
    "4;d@x.com;B;grupo"
  ), "UTF-8", "latin1"), labeled, useBytes = TRUE)

  ev <- rfb_eval_contact_labels(labeled, thresholds = 15L)
  all_rows <- ev$by_origin[ev$by_origin$origem_socio == "ALL", ]
  # tp = 450, fp = 450, fn = 50 (unweighted would give recall 0.5)
  expect_equal(all_rows$precision, 0.5)
  expect_equal(all_rows$recall, 0.9)
  expect_equal(ev$by_threshold$recall, 0.1)
  expect_equal(ev$cobertura, 1)
})

test_that("rfb_silver_shared_contacts covers 4 classes, 2135 owner fallback, homonyms, and drops CPFs", {
  raw_dir <- tempfile("sc_raw_")
  bronze_dir <- tempfile("sc_bronze_")
  silver_dir <- tempfile("sc_silver_")
  tmp_dir <- tempfile("sc_tmp_")
  dir.create(raw_dir, recursive = TRUE)
  on.exit(unlink(c(raw_dir, bronze_dir, silver_dir, tmp_dir), recursive = TRUE), add = TRUE)

  estab <- c(
    # grupo (qsa): 11111111 & 22222222 share ANA SILVA ***123456**
    '"11111111";"0001";"00";"1";"E1";"02";"20200101";"00";"";"";"20200101";"4711302";"";"R";"A";"1";"";"B";"70040010";"DF";"9701";"61";"30001111";"";"";"";"";"grupo@x.com";"";""',
    '"22222222";"0001";"00";"1";"E2";"02";"20200101";"00";"";"";"20200101";"4711302";"";"R";"A";"2";"";"B";"70040010";"DF";"9701";"61";"30001111";"";"";"";"";"grupo@x.com";"";""',
    # parcial (qsa): 33333333 & 44444444 share CARLOS, 55555555 does not
    '"33333333";"0001";"00";"1";"E3";"02";"20200101";"00";"";"";"20200101";"4711302";"";"R";"A";"3";"";"B";"70040010";"DF";"9701";"";"";"";"";"";"";"parcial@x.com";"";""',
    '"44444444";"0001";"00";"1";"E4";"02";"20200101";"00";"";"";"20200101";"4711302";"";"R";"A";"4";"";"B";"70040010";"DF";"9701";"";"";"";"";"";"";"parcial@x.com";"";""',
    '"55555555";"0001";"00";"1";"E5";"02";"20200101";"00";"";"";"20200101";"4711302";"";"R";"A";"5";"";"B";"70040010";"DF";"9701";"";"";"";"";"";"";"parcial@x.com";"";""',
    # accountant-like: CARLOS is in only 2 of 5 roots (< 50%) -> terceiro_provavel
    '"33333333";"0003";"00";"2";"C3";"02";"20200101";"00";"";"";"20200101";"4711302";"";"R";"A";"3";"";"B";"70040010";"DF";"9701";"";"";"";"";"";"";"contab@x.com";"";""',
    '"44444444";"0003";"00";"2";"C4";"02";"20200101";"00";"";"";"20200101";"4711302";"";"R";"A";"4";"";"B";"70040010";"DF";"9701";"";"";"";"";"";"";"contab@x.com";"";""',
    '"55555555";"0003";"00";"2";"C5";"02";"20200101";"00";"";"";"20200101";"4711302";"";"R";"A";"5";"";"B";"70040010";"DF";"9701";"";"";"";"";"";"";"contab@x.com";"";""',
    '"66666666";"0003";"00";"2";"C6";"02";"20200101";"00";"";"";"20200101";"4711302";"";"R";"A";"6";"";"B";"70040010";"DF";"9701";"";"";"";"";"";"";"contab@x.com";"";""',
    '"77777777";"0003";"00";"2";"C7";"02";"20200101";"00";"";"";"20200101";"4711302";"";"R";"A";"7";"";"B";"70040010";"DF";"9701";"";"";"";"";"";"";"contab@x.com";"";""',
    # homonym (qsa): JOAO SILVA with DIFFERENT CPF middle digits -> terceiro_provavel!
    '"66666666";"0001";"00";"1";"E6";"02";"20200101";"00";"";"";"20200101";"4711302";"";"R";"A";"6";"";"B";"70040010";"DF";"9701";"";"";"";"";"";"";"hom@x.com";"";""',
    '"77777777";"0001";"00";"1";"E7";"02";"20200101";"00";"";"";"20200101";"4711302";"";"R";"A";"7";"";"B";"70040010";"DF";"9701";"";"";"";"";"";"";"hom@x.com";"";""',
    # titular (2135): pre-2022 CPF + post-2022 CNPJ prefix, same owner MARIA SOUZA -> grupo (misto or titular)
    '"88888888";"0001";"00";"1";"E8";"02";"20200101";"00";"";"";"20200101";"4711302";"";"R";"A";"8";"";"B";"70040010";"DF";"9701";"";"";"";"";"";"";"mei@x.com";"";""',
    '"99999999";"0001";"00";"1";"E9";"02";"20200101";"00";"";"";"20200101";"4711302";"";"R";"A";"9";"";"B";"70040010";"DF";"9701";"";"";"";"";"";"";"mei@x.com";"";""',
    # misto: qsa (11111111, ANA SILVA ***123456**) + 2135 titular (10101010, ANA SILVA 00012345699) -> grupo, misto
    '"10101010";"0001";"00";"1";"E10";"02";"20200101";"00";"";"";"20200101";"4711302";"";"R";"A";"10";"";"B";"70040010";"DF";"9701";"";"";"";"";"";"";"misto@x.com";"";""',
    '"11111111";"0002";"00";"2";"E1B";"02";"20200101";"00";"";"";"20200101";"4711302";"";"R";"A";"11";"";"B";"70040010";"DF";"9701";"";"";"";"";"";"";"misto@x.com";"";""',
    # indeterminado: 20202020 & 30303030 have NO socios and are NOT 2135
    '"20202020";"0001";"00";"1";"E11";"02";"20200101";"00";"";"";"20200101";"4711302";"";"R";"A";"12";"";"B";"70040010";"DF";"9701";"";"";"";"";"";"";"ind@x.com";"";""',
    '"30303030";"0001";"00";"1";"E12";"02";"20200101";"00";"";"";"20200101";"4711302";"";"R";"A";"13";"";"B";"70040010";"DF";"9701";"";"";"";"";"";"";"ind@x.com";"";""'
  )
  emp <- c(
    '"11111111";"EMP 1 LTDA";"2062";"49";"1000,00";"01";""',
    '"22222222";"EMP 2 LTDA";"2062";"49";"1000,00";"01";""',
    '"33333333";"EMP 3 LTDA";"2062";"49";"1000,00";"01";""',
    '"44444444";"EMP 4 LTDA";"2062";"49";"1000,00";"01";""',
    '"55555555";"EMP 5 LTDA";"2062";"49";"1000,00";"01";""',
    '"66666666";"EMP 6 LTDA";"2062";"49";"1000,00";"01";""',
    '"77777777";"EMP 7 LTDA";"2062";"49";"1000,00";"01";""',
    '"88888888";"MARIA SOUZA 11122233344";"2135";"50";"1000,00";"01";""',
    '"99999999";"99.999.999 MARIA SOUZA";"2135";"50";"1000,00";"01";""',
    '"10101010";"ANA SILVA 00012345699";"2135";"50";"1000,00";"01";""',
    '"20202020";"EMP 11 LTDA";"2062";"49";"1000,00";"01";""',
    '"30303030";"EMP 12 LTDA";"2062";"49";"1000,00";"01";""'
  )
  soc <- c(
    '"11111111";"2";"ANA SILVA";"***123456**";"49";"20200101";"";"";"";"";"5"',
    '"22222222";"2";"ANA SILVA";"***123456**";"49";"20200101";"";"";"";"";"5"',
    '"33333333";"2";"CARLOS LIMA";"***111111**";"49";"20200101";"";"";"";"";"5"',
    '"44444444";"2";"CARLOS LIMA";"***111111**";"49";"20200101";"";"";"";"";"5"',
    '"55555555";"2";"PEDRO ROCHA";"***222222**";"49";"20200101";"";"";"";"";"5"',
    '"66666666";"2";"JOAO SILVA";"***111111**";"49";"20200101";"";"";"";"";"5"',
    '"77777777";"2";"JOAO SILVA";"***999999**";"49";"20200101";"";"";"";"";"5"'
  )
  writeLines(estab, file.path(raw_dir, "Estabelecimentos0.csv"))
  writeLines(emp, file.path(raw_dir, "Empresas0.csv"))
  writeLines(soc, file.path(raw_dir, "Socios0.csv"))

  con <- rfb_duckdb_connect(memory_limit = "1GB", threads = 2L, temp_directory = tmp_dir)
  on.exit(rfb_duckdb_disconnect(con), add = TRUE)
  rfb_bronze_build(raw_dir, bronze_dir, con = con, competencia = "fixtures", tmp_dir = tmp_dir)
  rfb_silver_emails(bronze_dir, silver_dir, con = con, dns_check = FALSE, offline = TRUE)
  rfb_silver_phones(bronze_dir, silver_dir, con = con)
  m <- rfb_silver_shared_contacts(bronze_dir, silver_dir, con = con)

  sc <- as.data.frame(arrow::read_parquet(attr(m, "parquet_path")), stringsAsFactors = FALSE)
  expect_false(any(grepl("cpf", names(sc), ignore.case = TRUE)))
  expect_equal(sc$tipo_compartilhamento[sc$tipo_contato == "email" & sc$contato_norm == "grupo@x.com"], "grupo")
  expect_equal(sc$origem_socio[sc$tipo_contato == "email" & sc$contato_norm == "grupo@x.com"], "qsa")
  expect_equal(sc$tipo_compartilhamento[sc$tipo_contato == "email" & sc$contato_norm == "parcial@x.com"], "parcial")
  expect_equal(sc$tipo_compartilhamento[sc$tipo_contato == "email" & sc$contato_norm == "hom@x.com"], "terceiro_provavel")
  expect_equal(sc$tipo_compartilhamento[sc$tipo_contato == "email" & sc$contato_norm == "contab@x.com"], "terceiro_provavel")
  expect_equal(sc$fracao_mesma_pessoa[sc$tipo_contato == "email" & sc$contato_norm == "contab@x.com"], 0.4)
  expect_equal(sc$tipo_compartilhamento[sc$tipo_contato == "email" & sc$contato_norm == "mei@x.com"], "grupo")
  expect_equal(sc$origem_socio[sc$tipo_contato == "email" & sc$contato_norm == "mei@x.com"], "titular")
  expect_equal(sc$tipo_compartilhamento[sc$tipo_contato == "email" & sc$contato_norm == "misto@x.com"], "grupo")
  expect_equal(sc$origem_socio[sc$tipo_contato == "email" & sc$contato_norm == "misto@x.com"], "misto")
  expect_equal(sc$tipo_compartilhamento[sc$tipo_contato == "email" & sc$contato_norm == "ind@x.com"], "indeterminado")
  expect_equal(sc$tipo_compartilhamento[sc$tipo_contato == "telefone" & sc$contato_norm == "6130001111"], "grupo")

  # Sample + label evaluation round-trip (CPFs must be redacted in amostra_razoes)
  samp_csv <- file.path(tmp_dir, "sample.csv")
  samp <- rfb_sample_shared_contacts(bronze_dir, silver_dir, con = con, out_csv = samp_csv, n_total = 10L)
  expect_true(file.exists(samp_csv))
  expect_false(any(grepl("\\d{11}", samp$amostra_razoes, perl = TRUE)))

  # The labeling file must not reveal the algorithm's answer
  blind <- rfb_read_csv_any(samp_csv)
  expect_named(blind, c("id", "tipo_contato", "contato", "amostra_razoes", "amostra_cnaes", "rotulo_manual"))
  expect_true(file.exists(file.path(tmp_dir, "sample_chave.csv")))

  truth <- samp$tipo_compartilhamento[match(blind$id, samp$id)]
  blind$rotulo_manual <- ifelse(truth == "terceiro_provavel", "contador_terceiro", "grupo")
  utils::write.csv(blind, samp_csv, row.names = FALSE)
  ev <- suppressWarnings(rfb_eval_contact_labels(samp_csv, thresholds = c(2L, 3L)))
  expect_equal(ev$n_labeled, nrow(samp))
  expect_equal(ev$by_origin$precision[ev$by_origin$origem_socio == "ALL"], 1)
})

test_that("rfb_validate_email_domains passively reuses cache when write_cache = FALSE", {
  cpath <- tempfile(fileext = ".parquet")
  on.exit(unlink(cpath), add = TRUE)
  now_utc <- as.POSIXct(Sys.time(), tz = "UTC")
  arrow::write_parquet(data.frame(
    email_domain = "cached.com.br",
    punycode_ok = TRUE,
    dns_ok = FALSE,
    is_disposable = FALSE,
    email_dominio_valido = FALSE,
    checked_at = now_utc,
    stringsAsFactors = FALSE
  ), cpath)
  orig_n <- nrow(arrow::read_parquet(cpath))

  out <- rfb_validate_email_domains(
    domains = c("cached.com.br", "uncached-tail.com.br"),
    cache_path = cpath,
    dns_check = FALSE,
    write_cache = FALSE
  )
  expect_false(out$dns_ok[out$email_domain == "cached.com.br"])
  expect_true(is.na(out$dns_ok[out$email_domain == "uncached-tail.com.br"]))
  expect_equal(nrow(arrow::read_parquet(cpath)), orig_n)
})
