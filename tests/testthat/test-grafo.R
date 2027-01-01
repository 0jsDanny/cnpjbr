# Six business groups (two companies, same partner) and six accountants (three
# unrelated companies each). Group 1 also has a holding as partner of company
# 90000001, a homonym without CPF digits, and a reopening after a closure.
criar_warehouse <- function() {
  root <- tempfile("grafo_")
  raw <- file.path(root, "raw")
  dir.create(raw, recursive = TRUE)
  con <- rfb_duckdb_connect(memory_limit = "1GB", threads = 2L, temp_directory = file.path(root, "tmp"))

  linha <- function(...) paste0('"', c(...), '"', collapse = ";")
  estab <- function(basico, email = "", tel = "", situacao = "02", data_sit = "20200101", inicio = "20200101", uf = "DF") {
    linha(basico, "0001", "00", "1", "X", situacao, data_sit, "00", "", "", inicio, "4711302", "",
          "RUA", "A", "1", "", "B", "70040010", uf, "9701", if (nzchar(tel)) "61" else "", tel,
          "", "", "", "", email, "", "")
  }
  socio <- function(basico, nome, doc, tipo = "2") {
    linha(basico, tipo, nome, doc, "49", "20200101", "", "", "", "", "5")
  }
  e <- s <- character()
  for (i in 1:6) {
    for (j in 1:2) {
      b <- sprintf("1000%02d%02d", i, j)
      e <- c(e, estab(
        b, sprintf("grupo%d@x.com", i), sprintf("3000%02d00", i),
        situacao = if (i == 1 && j == 1) "08" else "02",
        data_sit = if (i == 1 && j == 1) "20250601" else "20200101",
        inicio = if (i == 1 && j == 2) "20260301" else "20200101"
      ))
      s <- c(s, socio(b, sprintf("DONO %d", i), sprintf("***1234%02d**", i)))
    }
    for (j in 1:3) {
      b <- sprintf("2000%02d%02d", i, j)
      e <- c(e, estab(b, sprintf("contab%d@y.com", i)))
      s <- c(s, socio(b, sprintf("PESSOA %d %d", i, j), sprintf("***%02d%02d99**", i, j)))
    }
  }
  # Company in another UF owned by the partner of group 2
  e <- c(e, estab("90000001"), estab("90000002"), estab("90000003", uf = "SP"))
  s <- c(s, socio("90000003", "DONO 2", "***123402**"))
  s <- c(s, socio("90000001", "GRUPO UM LTDA", "10000102000100", tipo = "1"))
  writeLines(e, file.path(raw, "Estabelecimentos0.csv"))
  writeLines(s, file.path(raw, "Socios0.csv"))
  # Sole proprietor registered after 2022: name only, no CPF digits
  writeLines(linha("90000002", "90.000.002 DONO 1", "2135", "50", "1,00", "01", ""), file.path(raw, "Empresas0.csv"))

  bronze <- file.path(root, "bronze")
  silver <- file.path(root, "silver")
  rfb_bronze_build(raw, bronze, con = con, competencia = "2026-12", tmp_dir = file.path(root, "tmp"))
  rfb_silver_emails(bronze, silver, con = con, dns_check = FALSE, offline = TRUE)
  rfb_silver_phones(bronze, silver, con = con)
  rfb_silver_shared_contacts(bronze, silver, con = con)
  list(root = root, bronze = bronze, silver = silver, grafo = file.path(root, "grafo"), con = con)
}

fechar <- function(w) {
  rfb_duckdb_disconnect(w$con)
  unlink(w$root, recursive = TRUE)
}

salt_teste <- "salt-de-teste-0123456789"

test_that("rfb_grafo_build links companies, flags accountants, and writes only hashes", {
  w <- criar_warehouse()
  on.exit(fechar(w), add = TRUE)
  m <- rfb_grafo_build(w$bronze, w$silver, w$grafo, w$con, uf = "DF", salt = salt_teste, contador_min = 3L)

  expect_equal(m$totais$n_empresas, 32)
  # 6 group emails + 6 group phones + 6 accountant emails
  expect_equal(m$totais$n_contatos, 18)
  expect_equal(m$totais$n_contatos_contador, 6)

  emp <- as.data.frame(arrow::read_parquet(file.path(w$grafo, "uf=DF", "empresas.parquet")))
  lig <- as.data.frame(arrow::read_parquet(file.path(w$grafo, "uf=DF", "ligacoes.parquet")))
  tam <- stats::setNames(emp$tamanho_componente, emp$cnpj_basico)
  # Group 1 plus the company owned by its holding
  expect_equal(unname(tam[c("10000101", "10000102", "90000001")]), c(3L, 3L, 3L))
  expect_equal(unname(tam["10000201"]), 2L)
  # Without the accountant's contact its clients are unrelated
  expect_equal(unname(tam["20000101"]), 1L)
  # Same name without CPF digits must not link
  expect_equal(unname(tam["90000002"]), 1L)
  expect_false("90000002" %in% lig$cnpj_basico)

  expect_named(lig, c("cnpj_basico", "no_id", "tipo", "n_raizes", "is_provavel_contador"))
  expect_true(all(grepl("^[0-9a-f]{32}$", lig$no_id)))

  expect_equal(m$reaberturas$ano, 2026L)
  expect_equal(m$reaberturas$n_empresas_novas, 1)
  expect_equal(m$reaberturas$n_com_contato_de_encerrada_sem_contador, 1)

  outro <- file.path(w$root, "grafo2")
  rfb_grafo_build(w$bronze, w$silver, outro, w$con, uf = "DF", salt = "outro-salt-0123456789", contador_min = 3L)
  lig2 <- as.data.frame(arrow::read_parquet(file.path(outro, "uf=DF", "ligacoes.parquet")))
  expect_length(intersect(lig$no_id, lig2$no_id), 0L)
  expect_error(rfb_grafo_build(w$bronze, w$silver, outro, w$con, uf = "DF", salt = "curto"), "salt")
})

test_that(".rfb_componentes matches igraph on random graphs", {
  set.seed(1)
  for (n_ligacoes in c(0L, 50L, 300L, 900L)) {
    lig <- unique(data.frame(no = sample.int(200L, n_ligacoes, TRUE), empresa = sample.int(500L, n_ligacoes, TRUE)))
    lig <- lig[order(lig$no, lig$empresa), ]
    r <- .rfb_componentes(lig$empresa, lig$no, 500L)
    g <- igraph::add_edges(igraph::make_empty_graph(700, directed = FALSE), rbind(lig$empresa, 500L + lig$no))
    membro <- igraph::components(g)$membership[1:500]
    expect_equal(r$tamanho, as.integer(table(membro)[as.character(membro)]))
    expect_equal(match(r$componente, unique(r$componente)), match(membro, unique(membro)))
    expect_equal(r$maior, max(r$tamanho))
  }
})

test_that("the national graph sees links that cross UFs", {
  w <- criar_warehouse()
  on.exit(fechar(w), add = TRUE)
  m <- rfb_grafo_build(w$bronze, w$silver, w$grafo, w$con, uf = "ALL", salt = salt_teste, contador_min = 3L)
  expect_equal(m$totais$n_empresas, 33)
  expect_equal(basename(attr(m, "metrics_path")), "grafo_metrics_ALL.json")

  r <- rfb_grafo_consultar("10000201", w$grafo, w$con, uf = "ALL")
  expect_setequal(r$cnpj_basico, c("10000201", "10000202", "90000003"))
  expect_error(rfb_grafo_build(w$bronze, w$silver, w$grafo, w$con, uf = "BRASIL", salt = salt_teste), "two-letter")
})

test_that("rfb_grafo_consultar explains links, walks hops, and hides accountants by default", {
  w <- criar_warehouse()
  on.exit(fechar(w), add = TRUE)
  rfb_grafo_build(w$bronze, w$silver, w$grafo, w$con, uf = "DF", salt = salt_teste, contador_min = 3L)

  r1 <- rfb_grafo_consultar("10.000.101/0001-00", w$grafo, w$con, uf = "DF")
  expect_equal(r1$cnpj_basico, c("10000101", "10000102"))
  expect_equal(r1$vias[2], "email, socio, telefone")
  expect_equal(r1$situacao_cadastral, c("08", "02"))

  r2 <- rfb_grafo_consultar("10000101", w$grafo, w$con, uf = "DF", saltos = 2L)
  expect_equal(r2$distancia, 0:2)
  expect_equal(r2$vias[3], "socio")
  expect_equal(r2$grau, c(1, 2, 1))
  # The holding sits between its group and the company it owns
  expect_equal(which.max(r2$intermediacao), 2L)
  expect_s3_class(attr(r2, "grafo"), "igraph")

  expect_equal(nrow(rfb_grafo_consultar("20000101", w$grafo, w$con, uf = "DF")), 1L)
  expect_equal(nrow(rfb_grafo_consultar("20000101", w$grafo, w$con, uf = "DF", incluir_contador = TRUE)), 3L)
  expect_warning(
    trunc <- rfb_grafo_consultar("20000101", w$grafo, w$con, uf = "DF", incluir_contador = TRUE, max_empresas = 2L),
    "truncated"
  )
  expect_equal(nrow(trunc), 2L)
  expect_error(rfb_grafo_consultar("99999999", w$grafo, w$con, uf = "DF"), "not found")
  expect_error(rfb_grafo_consultar("123", w$grafo, w$con, uf = "DF"), "8 or 14")
})

test_that("rfb_grafo_salt creates one secret, reuses it, and honors the environment", {
  dir <- tempfile("salt_")
  antes <- Sys.getenv("RFB_GRAFO_SALT", NA)
  on.exit({
    unlink(dir, recursive = TRUE)
    if (is.na(antes)) Sys.unsetenv("RFB_GRAFO_SALT") else Sys.setenv(RFB_GRAFO_SALT = antes)
  }, add = TRUE)
  Sys.unsetenv("RFB_GRAFO_SALT")
  s1 <- rfb_grafo_salt(dir)
  expect_match(s1, "^[0-9a-f]{64}$")
  expect_identical(rfb_grafo_salt(dir), s1)
  Sys.setenv(RFB_GRAFO_SALT = "segredo-do-ambiente")
  expect_identical(rfb_grafo_salt(dir), "segredo-do-ambiente")
  Sys.setenv(RFB_GRAFO_SALT = "curto")
  expect_error(rfb_grafo_salt(dir), "16 characters")
})

test_that("rfb_contador_atributos measures how much a contact holds companies together", {
  w <- criar_warehouse()
  on.exit(fechar(w), add = TRUE)
  at <- rfb_contador_atributos(
    data.frame(tipo_contato = c("email", "telefone", "email"),
               contato_norm = c("contab1@y.com", "6130000200", "grupo2@x.com")),
    w$bronze, w$silver, w$con
  )
  expect_equal(at$n_raizes_total, c(3, 2, 2))
  # Accountant: three separate companies. Group: still linked by the partner.
  expect_equal(at$ponte, c(2 / 3, 0, 0))
  expect_equal(at$maior_grupo, c(1 / 3, 1, 1))
  expect_error(
    rfb_contador_atributos(data.frame(tipo_contato = "email", contato_norm = "nao@existe.com"), w$bronze, w$silver, w$con),
    "shared_contacts"
  )
})

test_that("rfb_contador_avaliar compares models out of fold and returns a usable one", {
  w <- criar_warehouse()
  on.exit(fechar(w), add = TRUE)
  csv <- file.path(w$root, "amostra.csv")
  amostra <- rfb_sample_shared_contacts(w$bronze, w$silver, w$con, csv, n_total = 100L)
  rotulos <- rfb_read_csv_any(csv)
  rotulos$rotulo_manual <- ifelse(grepl("contab", rotulos$contato), "contador_terceiro", "grupo")
  utils::write.csv(rotulos, csv, row.names = FALSE)

  ev <- rfb_contador_avaliar(csv, w$bronze, w$silver, w$con, corte = 10L, n_folds = 3L, repeticoes = 2L)
  expect_equal(ev$n_labeled, nrow(amostra))
  expect_equal(ev$n_contador, 6L)
  cmp <- ev$comparacao
  expect_setequal(cmp$metodo, c("regra", "logistica_sem_grafo", "logistica", "perceptron", "adaline", "mlp"))
  # The cutoff of 10 finds none of these three-company accountants
  expect_equal(cmp$recall[cmp$metodo == "regra"], 0)
  expect_equal(cmp$auc[cmp$metodo == "logistica"], 1)

  at <- rfb_contador_atributos(
    data.frame(tipo_contato = "email", contato_norm = c("contab1@y.com", "grupo2@x.com")),
    w$bronze, w$silver, w$con
  )
  prob <- rfb_contador_prever(ev$modelo, at)
  expect_gt(prob[1], 0.5)
  expect_lt(prob[2], 0.5)
})

test_that("classifiers learn, and only the MLP solves XOR", {
  set.seed(1)
  x <- matrix(stats::rnorm(400), ncol = 2)
  y <- x[, 1] + x[, 2] > 0
  acerto <- function(ajustar, x, y) mean((ajustar(x, y)(x) > 0) == y)
  for (f in list(.rfb_logistica, .rfb_perceptron, .rfb_adaline, .rfb_mlp)) {
    expect_gt(acerto(f, x, y), 0.9)
  }
  xor <- x[, 1] * x[, 2] > 0
  expect_lt(acerto(.rfb_logistica, x, xor), 0.7)
  expect_gt(acerto(function(x, y) .rfb_mlp(x, y, decay = 0.01), x, xor), 0.9)
  # Ties share rank; a perfect order scores 1
  expect_equal(.rfb_auc(c(TRUE, TRUE, FALSE), c(3, 2, 1)), 1)
  expect_equal(.rfb_auc(c(TRUE, FALSE), c(1, 1)), 0.5)
})
