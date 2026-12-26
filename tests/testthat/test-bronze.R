test_that("rfb_parse_webdav_competencias extracts YYYY-MM folders only", {
  xml_root <- paste0(
    '<?xml version="1.0"?>',
    '<d:multistatus xmlns:d="DAV:">',
    '  <d:response><d:href>/public.php/webdav/</d:href><d:propstat><d:prop><d:resourcetype><d:collection/></d:resourcetype></d:prop></d:propstat></d:response>',
    '  <d:response><d:href>/public.php/webdav/2026-12/</d:href><d:propstat><d:prop><d:resourcetype><d:collection/></d:resourcetype></d:prop></d:propstat></d:response>',
    '  <d:response><d:href>/public.php/webdav/2026-10/</d:href><d:propstat><d:prop><d:resourcetype><d:collection/></d:resourcetype></d:prop></d:propstat></d:response>',
    '  <d:response><d:href>/public.php/webdav/cnpj.tar.gz</d:href><d:propstat><d:prop><d:resourcetype/></d:prop></d:propstat></d:response>',
    '</d:multistatus>'
  )
  comps <- cnpjbr:::rfb_parse_webdav_competencias(xml_root)
  expect_equal(comps, c("2026-10", "2026-12"))
})

test_that("rfb_parse_webdav_files parses ZIP metadata and classifies groups", {
  xml_dir <- paste0(
    '<?xml version="1.0"?>',
    '<d:multistatus xmlns:d="DAV:">',
    '  <d:response><d:href>/public.php/webdav/2026-12/</d:href><d:propstat><d:prop><d:resourcetype><d:collection/></d:resourcetype></d:prop></d:propstat></d:response>',
    '  <d:response><d:href>/public.php/webdav/2026-12/Estabelecimentos0.zip</d:href><d:propstat><d:prop><d:getlastmodified>Sun, 13 Dec 2026 18:24:26 GMT</d:getlastmodified><d:getcontentlength>2354053120</d:getcontentlength><d:resourcetype/><d:getetag>"abc123"</d:getetag></d:prop></d:propstat></d:response>',
    '  <d:response><d:href>/public.php/webdav/2026-12/Municipios.zip</d:href><d:propstat><d:prop><d:getlastmodified>Sun, 13 Dec 2026 18:24:26 GMT</d:getlastmodified><d:getcontentlength>43210</d:getcontentlength><d:resourcetype/><d:getetag>"def456"</d:getetag></d:prop></d:propstat></d:response>',
    '  <d:response><d:href>/public.php/webdav/2026-12/Simples.zip</d:href><d:propstat><d:prop><d:getlastmodified>Sun, 13 Dec 2026 18:24:26 GMT</d:getlastmodified><d:getcontentlength>316000000</d:getcontentlength><d:resourcetype/><d:getetag>"ghi789"</d:getetag></d:prop></d:propstat></d:response>',
    '  <d:response><d:href>/public.php/webdav/2026-12/README.txt</d:href><d:propstat><d:prop><d:getcontentlength>100</d:getcontentlength><d:resourcetype/></d:prop></d:propstat></d:response>',
    '</d:multistatus>'
  )

  files_df <- cnpjbr:::rfb_parse_webdav_files(xml_dir, competencia = "2026-12")
  expect_equal(nrow(files_df), 3L)
  expect_equal(files_df$filename, c("Estabelecimentos0.zip", "Municipios.zip", "Simples.zip"))
  expect_equal(files_df$group, c("estabelecimentos", "auxiliares", "simples"))
  expect_equal(files_df$etag, c("abc123", "def456", "ghi789"))
  expect_equal(files_df$size_bytes[[1L]], 2354053120)
  expect_match(files_df$url[[1L]], "^https://arquivos\\.receitafederal\\.gov\\.br/public\\.php/webdav/2026-12/Estabelecimentos0\\.zip$")
})

test_that("rfb_bronze_build converts fixtures to Hive-partitioned ZSTD Parquet", {
  fix_dir <- testthat::test_path("..", "fixtures", "raw")
  out_dir <- tempfile("bronze_test_")
  tmp_spill <- tempfile("duckdb_tmp_")
  on.exit({
    unlink(out_dir, recursive = TRUE)
    unlink(tmp_spill, recursive = TRUE)
  }, add = TRUE)

  con <- rfb_duckdb_connect(
    dbdir = ":memory:",
    memory_limit = "1GB",
    threads = 2L,
    temp_directory = tmp_spill
  )
  on.exit(rfb_duckdb_disconnect(con), add = TRUE)

  summary_df <- rfb_bronze_build(
    raw_dir = fix_dir,
    bronze_dir = out_dir,
    con = con,
    competencia = "fixtures",
    tmp_dir = tmp_spill
  )

  expect_true(file.exists(file.path(out_dir, "bronze_manifest.json")))
  expect_true(dir.exists(file.path(out_dir, "estabelecimentos", "uf=DF")))
  expect_true(dir.exists(file.path(out_dir, "estabelecimentos", "uf=SP")))
  expect_true(file.exists(file.path(out_dir, "empresas", "empresas_0.parquet")))
  expect_true(file.exists(file.path(out_dir, "socios", "socios_0.parquet")))
  expect_true(file.exists(file.path(out_dir, "simples", "simples.parquet")))
  expect_true(file.exists(file.path(out_dir, "auxiliares", "municipios.parquet")))
  expect_true(file.exists(file.path(out_dir, "auxiliares", "cnaes.parquet")))

  estab_glob <- gsub("'", "''", normalizePath(file.path(out_dir, "estabelecimentos", "**", "*.parquet"), winslash = "/", mustWork = FALSE), fixed = TRUE)
  estab <- DBI::dbGetQuery(
    con,
    sprintf("SELECT * FROM read_parquet('%s', hive_partitioning=true)", estab_glob)
  )
  expect_equal(nrow(estab), 6L)
  expect_setequal(unique(estab$uf), c("DF", "SP"))
  expect_true(any(estab$complemento == "SALA 10; BLOCO B"))
  expect_true(any(estab$cnpj_ordem == "0001"))
  expect_true(any(estab$situacao_cadastral == "02"))
  expect_true("12ABC34501DE35" %in% estab$cnpj)
  expect_true(inherits(estab$data_inicio_atividade, "Date"))
  expect_true(as.Date("2015-05-10") %in% estab$data_inicio_atividade)
  expect_equal(sum(is.na(estab$data_inicio_atividade)), 3L)

  emp_path <- gsub("'", "''", normalizePath(file.path(out_dir, "empresas", "empresas_0.parquet"), winslash = "/"), fixed = TRUE)
  emp <- DBI::dbGetQuery(con, sprintf("SELECT * FROM read_parquet('%s')", emp_path))
  expect_equal(nrow(emp), 5L)
  expect_true(any(grepl("COMÉRCIO", emp$razao_social, fixed = TRUE)))
  expect_true(is.numeric(emp$capital_social))
  expect_true(10000.5 %in% emp$capital_social)

  mun_path <- gsub("'", "''", normalizePath(file.path(out_dir, "auxiliares", "municipios.parquet"), winslash = "/"), fixed = TRUE)
  mun <- DBI::dbGetQuery(con, sprintf("SELECT * FROM read_parquet('%s')", mun_path))
  expect_equal(nrow(mun), 2L)
  expect_true("BRASÍLIA" %in% mun$descricao)
  expect_true("SÃO PAULO" %in% mun$descricao)

  soc_path <- gsub("'", "''", normalizePath(file.path(out_dir, "socios", "socios_0.parquet"), winslash = "/"), fixed = TRUE)
  soc <- DBI::dbGetQuery(con, sprintf("SELECT * FROM read_parquet('%s')", soc_path))
  expect_equal(nrow(soc), 2L)
  expect_true(inherits(soc$data_entrada_sociedade, "Date"))

  sim_path <- gsub("'", "''", normalizePath(file.path(out_dir, "simples", "simples.parquet"), winslash = "/"), fixed = TRUE)
  sim <- DBI::dbGetQuery(con, sprintf("SELECT * FROM read_parquet('%s')", sim_path))
  expect_equal(nrow(sim), 2L)
  expect_true(all(is.na(sim$data_exclusao_simples)))

  # Idempotent rerun skips already recorded conversions
  summary_rerun <- rfb_bronze_build(
    raw_dir = fix_dir,
    bronze_dir = out_dir,
    con = con,
    competencia = "fixtures",
    tmp_dir = tmp_spill
  )
  expect_equal(nrow(summary_rerun), nrow(summary_df))
})

test_that("tom_ibge.csv reference table is valid and covers fixture municipalities", {
  ref_path <- testthat::test_path("..", "..", "data", "reference", "tom_ibge.csv")
  expect_true(file.exists(ref_path))

  tom <- rfb_load_tom_ibge(ref_path)
  expect_gt(nrow(tom), 5500L)
  expect_equal(sum(duplicated(tom$municipio_tom)), 0L)
  expect_true(all(grepl("^[0-9]{4}$", tom$municipio_tom)))

  non_ex <- tom[tom$municipio_tom != "9707", , drop = FALSE]
  expect_true(all(grepl("^[0-9]{7}$", non_ex$municipio_ibge)))
  expect_true(any(tom$municipio_tom == "9707" & tom$uf == "EX"))

  expect_equal(tom$municipio_ibge[tom$municipio_tom == "9701"], "5300108")
  expect_equal(tom$uf[tom$municipio_tom == "9701"], "DF")
  expect_equal(tom$municipio_ibge[tom$municipio_tom == "7107"], "3550308")
  expect_equal(tom$uf[tom$municipio_tom == "7107"], "SP")

  fix_mun <- data.frame(
    codigo = c("9701", "7107"),
    descricao = c("BRASÍLIA", "SÃO PAULO"),
    stringsAsFactors = FALSE
  )
  cov <- rfb_check_tom_coverage(fix_mun, tom)
  expect_equal(cov$coverage_pct, 100)
  expect_equal(nrow(cov$unmatched), 0L)
})

test_that("rfb_bronze_convert_file sanitizes stray 0x8F and 0x00 bytes while preserving latin-1 accents", {
  raw_dir <- tempfile("bad_latin1_in_")
  out_dir <- tempfile("bad_latin1_out_")
  tmp_dir <- tempfile("bad_latin1_tmp_")
  dir.create(raw_dir, recursive = TRUE)
  on.exit({
    unlink(raw_dir, recursive = TRUE)
    unlink(out_dir, recursive = TRUE)
    unlink(tmp_dir, recursive = TRUE)
  }, add = TRUE)

  csv_path <- file.path(raw_dir, "Estabelecimentos0.csv")
  # Line 1: valid latin-1 accents ("COMÉRCIO", "SÃO PAULO") + stray 0x8F in email
  # Line 2: valid latin-1 accents + stray 0x00 NUL byte in complemento
  line1_pre <- iconv(
    '"11222333";"0001";"81";"1";"COMÉRCIO";"02";"20200101";"00";"";"";"20150510";"4711302";"";"RUA";"SÃO PAULO";"100";"SALA 1";"CENTRO";"01001000";"SP";"7107";"";"";"";"";"";"";"a',
    from = "UTF-8", to = "latin1", toRaw = TRUE
  )[[1L]]
  line1_post <- charToRaw('@x.com";"";""\n')
  line2_pre <- iconv(
    '"22333444";"0001";"00";"1";"LOJA BRASÍLIA";"02";"20200101";"00";"";"";"20190101";"4711302";"";"RUA";"A";"10";"A',
    from = "UTF-8", to = "latin1", toRaw = TRUE
  )[[1L]]
  line2_post <- charToRaw('B";"CENTRO";"70040010";"DF";"9701";"";"";"";"";"";"";"b@y.com";"";""\n')

  con_raw <- file(csv_path, open = "wb")
  writeBin(c(line1_pre, as.raw(0x8FL), line1_post, line2_pre, as.raw(0x00L), line2_post), con_raw)
  close(con_raw)

  con <- rfb_duckdb_connect(dbdir = ":memory:", memory_limit = "1GB", threads = 2L, temp_directory = tmp_dir)
  on.exit(rfb_duckdb_disconnect(con), add = TRUE)

  expect_warning(
    res <- rfb_bronze_convert_file(
      input_path = csv_path,
      bronze_dir = out_dir,
      con = con,
      competencia = "fixtures",
      tmp_dir = tmp_dir
    ),
    "Sanitized 2 non-latin1/NUL byte"
  )
  expect_equal(res$rows_written, 2)

  estab_glob <- gsub("'", "''", normalizePath(file.path(out_dir, "estabelecimentos", "**", "*.parquet"), winslash = "/", mustWork = FALSE), fixed = TRUE)
  estab <- DBI::dbGetQuery(con, sprintf("SELECT * FROM read_parquet('%s', hive_partitioning=true)", estab_glob))
  expect_equal(nrow(estab), 2L)
  expect_setequal(estab$uf, c("DF", "SP"))
  expect_true("COMÉRCIO" %in% estab$nome_fantasia)
  expect_true("SÃO PAULO" %in% estab$logradouro)
  expect_true("LOJA BRASÍLIA" %in% estab$nome_fantasia)
  expect_true("A B" %in% estab$complemento)
})
