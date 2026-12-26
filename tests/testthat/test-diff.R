test_that("rfb_diff_competencias reconciles active stock, detects UF moves, socios changes, sharding, and watchlist", {
  raw_ant <- tempfile("diff_raw_ant_")
  raw_atu <- tempfile("diff_raw_atu_")
  brz_ant <- tempfile("diff_brz_ant_")
  brz_atu <- tempfile("diff_brz_atu_")
  out_full <- tempfile("diff_out_full_")
  out_shard <- tempfile("diff_out_shard_")
  out_wl <- tempfile("diff_out_wl_")
  tmp_dir <- tempfile("diff_tmp_")
  dir.create(raw_ant, recursive = TRUE)
  dir.create(raw_atu, recursive = TRUE)
  on.exit(unlink(c(raw_ant, raw_atu, brz_ant, brz_atu, out_full, out_shard, out_wl, tmp_dir), recursive = TRUE), add = TRUE)

  mk_estab <- function(basico, sit, dt_sit, uf, cnae, lograd, cep, ddd, tel, email) {
    paste0('"', c(
      basico, "0001", "00", "1", "NOME", sit, dt_sit, "00", "", "", "20200101",
      cnae, "", "RUA", lograd, "10", "", "CENTRO", cep, uf, "9701",
      ddd, tel, "", "", "", "", email, "", ""
    ), '"', collapse = ";")
  }
  mk_soc <- function(basico, nome, cpf, qual) {
    paste0('"', c(basico, "2", nome, cpf, qual, "20200101", "", "", "", "00", "4"), '"', collapse = ";")
  }

  # Month 1 (2026-11): 6 active (11..66) + 1 inactive (77)
  estab_1 <- c(
    mk_estab("11111111", "02", "20200101", "DF", "5611201", "A", "70040010", "61", "33210001", "a@x.com"), # baixa -> 08
    mk_estab("22222222", "02", "20200101", "DF", "5611201", "A", "70040010", "61", "33210002", "b@x.com"), # inativacao_outra -> 04
    mk_estab("33333333", "02", "20200101", "DF", "5611201", "A", "70040010", "61", "33210003", "c@x.com"), # removido_base
    mk_estab("44444444", "02", "20200101", "DF", "5611201", "A", "70040010", "61", "33210004", "d@x.com"), # mudou_uf DF->SP + endereco
    mk_estab("55555555", "02", "20200101", "DF", "5611201", "A", "70040010", "61", "33210005", "e@x.com"), # mudou_cnae + contato
    mk_estab("66666666", "02", "20200101", "SP", "5611201", "A", "01001000", "11", "33210006", "f@x.com"), # unchanged
    mk_estab("77777777", "04", "20210101", "DF", "5611201", "A", "70040010", "61", "33210007", "g@x.com")  # reativacao 04->02
  )
  # Month 2 (2026-12): 5 active (44, 55, 66, 77, 88) + 2 inactive (11, 22)
  estab_2 <- c(
    mk_estab("11111111", "08", "20261201", "DF", "5611201", "A", "70040010", "61", "33210001", "a@x.com"),
    mk_estab("22222222", "04", "20261201", "DF", "5611201", "A", "70040010", "61", "33210002", "b@x.com"),
    mk_estab("44444444", "02", "20200101", "SP", "5611201", "B", "01001000", "61", "33210004", "d@x.com"),
    mk_estab("55555555", "02", "20200101", "DF", "4711302", "A", "70040010", "61", "33219999", "e@x.com"),
    mk_estab("66666666", "02", "20200101", "SP", "5611201", "A", "01001000", "11", "33210006", "f@x.com"),
    mk_estab("77777777", "02", "20261201", "DF", "5611201", "A", "70040010", "61", "33210007", "g@x.com"),
    mk_estab("88888888", "02", "20261205", "DF", "5611201", "A", "70040010", "61", "33210008", "h@x.com")  # abertura
  )

  soc_1 <- c(
    mk_soc("44444444", "SOCIO SAIU", "***111111**", "49"),
    mk_soc("55555555", "SOCIO MUDOU", "***222222**", "22")
  )
  soc_2 <- c(
    mk_soc("44444444", "SOCIO ENTROU", "***333333**", "49"),
    mk_soc("55555555", "SOCIO MUDOU", "***222222**", "49")
  )

  writeLines(estab_1, file.path(raw_ant, "Estabelecimentos0.csv"))
  writeLines(soc_1, file.path(raw_ant, "Socios0.csv"))
  writeLines(estab_2, file.path(raw_atu, "Estabelecimentos0.csv"))
  writeLines(soc_2, file.path(raw_atu, "Socios0.csv"))

  con <- rfb_duckdb_connect(memory_limit = "1GB", threads = 2L, temp_directory = tmp_dir)
  on.exit(rfb_duckdb_disconnect(con), add = TRUE)
  rfb_bronze_build(raw_ant, brz_ant, con = con, competencia = "2026-11", tmp_dir = tmp_dir)
  rfb_bronze_build(raw_atu, brz_atu, con = con, competencia = "2026-12", tmp_dir = tmp_dir)

  res <- rfb_diff_competencias(brz_ant, brz_atu, out_full, con = con, ufs = "ALL")
  expect_true(file.exists(attr(res, "summary_path")))
  expect_true(res$reconciliacao_ok)
  expect_equal(res$ativos_ant, 6)
  expect_equal(res$ativos_atu, 5)
  expect_equal(res$n_aberturas, 1)
  expect_equal(res$n_reativacoes, 1)
  expect_equal(res$n_baixas, 1)
  expect_equal(res$n_inativacoes_outras, 1)
  expect_equal(res$n_removidos_ativos, 1)
  expect_equal(res$n_mudou_uf, 1)
  expect_equal(res$n_mudou_endereco, 1)
  expect_equal(res$n_mudou_cnae, 1)
  expect_equal(res$n_mudou_contato, 1)
  expect_equal(res$n_estab_eventos, 7)
  expect_equal(res$socios$n_entrada, 1)
  expect_equal(res$socios$n_saida, 1)
  expect_equal(res$socios$n_mudou_qualificacao, 1)

  # Sharded run yields identical totals
  res_sh <- rfb_diff_competencias(brz_ant, brz_atu, out_shard, con = con, ufs = "ALL", chunk_rows = 2L)
  expect_true(res_sh$reconciliacao_ok)
  expect_equal(res_sh$n_chunks_estab, 4L)
  expect_equal(res_sh$n_estab_eventos, res$n_estab_eventos)
  expect_equal(res_sh$n_mudou_uf, res$n_mudou_uf)
  expect_equal(res_sh$socios$n_entrada, 1)

  # A UF filter must not turn moves into openings or removals
  res_df <- rfb_diff_competencias(brz_ant, brz_atu, tempfile("diff_df_"), con = con, ufs = "DF")
  expect_equal(res_df$ativos_ant, 5)
  expect_equal(res_df$ativos_atu, 3)
  expect_equal(res_df$n_aberturas, 1)
  expect_equal(res_df$n_removidos_ativos, 1)
  expect_equal(res_df$n_transferencias_saida, 1)
  expect_equal(res_df$n_transferencias_entrada, 0)
  expect_equal(res_df$n_mudou_uf, 1)

  res_sp <- rfb_diff_competencias(brz_ant, brz_atu, tempfile("diff_sp_"), con = con, ufs = "SP", chunk_rows = 2L)
  expect_equal(res_sp$ativos_ant, 1)
  expect_equal(res_sp$ativos_atu, 2)
  expect_equal(res_sp$n_aberturas, 0)
  expect_equal(res_sp$n_transferencias_entrada, 1)
  expect_equal(res$n_transferencias_entrada + res$n_transferencias_saida, 0)

  # Watchlist filter accepts 14-char CNPJ + 8-char root
  res_wl <- rfb_diff_competencias(
    brz_ant, brz_atu, out_wl, con = con,
    cnpjs = c("44444444000100", "55555555")
  )
  expect_true(res_wl$reconciliacao_ok)
  expect_equal(res_wl$ativos_ant, 2)
  expect_equal(res_wl$ativos_atu, 2)
  expect_equal(res_wl$n_estab_eventos, 2)
  expect_equal(res_wl$socios$n_entrada, 1)
  expect_equal(res_wl$socios$n_saida, 1)
  expect_equal(res_wl$socios$n_mudou_qualificacao, 1)

  # Strict watchlist errors
  expect_error(
    rfb_diff_competencias(brz_ant, brz_atu, tempfile(), con = con, cnpjs = file.path(tmp_dir, "missing.csv")),
    "Watchlist file not found"
  )
  expect_error(
    rfb_diff_competencias(brz_ant, brz_atu, tempfile(), con = con, cnpjs = "1234"),
    "8- or 14-char"
  )
})
