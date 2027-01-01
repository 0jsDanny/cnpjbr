# Phase 8: Link graph between companies through shared partners, emails, and phones

#' Load or Create the Secret Salt Used to Pseudonymize Graph Nodes
#'
#' Partner names, emails, and phones enter the graph only as salted SHA-256
#' hashes. The salt comes from the `RFB_GRAFO_SALT` environment variable or from
#' a random file created once inside the git-ignored warehouse. Whoever holds the
#' salt can re-identify nodes, so never publish it.
#'
#' @param cache_dir Warehouse cache directory where `grafo_salt.txt` is kept.
#'
#' @return Character scalar with the salt.
#' @export
rfb_grafo_salt <- function(cache_dir) {
  salt <- Sys.getenv("RFB_GRAFO_SALT", "")
  path <- file.path(cache_dir, "grafo_salt.txt")
  if (!nzchar(salt)) {
    if (!file.exists(path)) {
      fs::dir_create(cache_dir, recurse = TRUE)
      writeLines(paste(as.character(openssl::rand_bytes(32L)), collapse = ""), path)
    }
    salt <- readLines(path, n = 1L, warn = FALSE)
  }
  if (length(salt) != 1L || nchar(salt) < 16L) {
    cli::cli_abort("The graph salt must have at least 16 characters.")
  }
  salt
}

# Distinct (tipo, chave, cnpj_basico, n_raizes) for valid emails and both phones.
# `raizes_tbl` (cnpj_basico) and `contatos_tbl` (tipo, chave) restrict each scan
# before deduplication, so a national search does not hold every contact at once.
.rfb_contatos_sql <- function(silver_dir, ufs = NULL, raizes_tbl = NULL, contatos_tbl = NULL) {
  em <- rfb_estab_parquet_sql(silver_dir, ufs = ufs, subdir = "emails")
  ph <- rfb_estab_parquet_sql(silver_dir, ufs = ufs, subdir = "phones")
  parte <- function(src, tipo, col, n_col, where) {
    semi <- c(
      if (!is.null(raizes_tbl)) sprintf("SEMI JOIN %s r ON r.cnpj_basico = t.cnpj_basico", raizes_tbl),
      if (!is.null(contatos_tbl)) sprintf("SEMI JOIN %s c ON c.tipo = '%s' AND c.chave = t.%s", contatos_tbl, tipo, col)
    )
    sprintf(
      "SELECT DISTINCT '%s' AS tipo, t.%s AS chave, t.cnpj_basico, t.%s AS n_raizes FROM %s t %s WHERE %s",
      tipo, col, n_col, src, paste(semi, collapse = " "), where
    )
  }
  paste(
    parte(em, "email", "email_norm", "n_raizes_por_email", "t.email_norm IS NOT NULL AND t.email_sintaxe_ok"),
    parte(ph, "telefone", "telefone_norm", "n_raizes_por_telefone", "t.telefone_norm IS NOT NULL"),
    parte(ph, "telefone", "telefone_2_norm", "n_raizes_por_telefone_2", "t.telefone_2_norm IS NOT NULL"),
    sep = " UNION "
  )
}

# Component of each company; companies without any edge keep a component of size 1.
# Rows must be sorted by `no`: companies of the same node are chained in pairs, then
# the larger root hooks onto the smaller one until every pair has the same root.
# Plain integer vectors, because {igraph} would need about 15 GB for the whole country.
.rfb_componentes <- function(empresa, no, n_empresas) {
  i <- which(no[-1L] == no[-length(no)])
  a <- empresa[i]
  b <- empresa[i + 1L]
  raiz <- seq_len(n_empresas)
  repeat {
    a <- raiz[a]
    b <- raiz[b]
    abertas <- a != b
    if (!any(abertas)) break
    a <- a[abertas]
    b <- b[abertas]
    raiz[pmax(a, b)] <- pmin(a, b)
    while (!identical(raiz, avo <- raiz[raiz])) raiz <- avo
  }
  tamanho <- tabulate(raiz, n_empresas)
  list(componente = raiz, tamanho = tamanho[raiz], maior = max(tamanho))
}

#' Build the Company Link Graph for One UF or the Whole Country
#'
#' Bipartite graph between companies (`cnpj_basico` with an establishment in
#' `uf`) and the partners, emails, and phones they share. Partners without CPF
#' middle digits are left out, because the name alone would merge homonyms.
#' Addresses are not used: office buildings would become false hubs. Only nodes
#' shared by 2 or more companies are written, and only as salted hashes.
#'
#' Contacts used by `contador_min` or more companies are flagged as probable
#' accountants. Components are computed without them.
#'
#' @param bronze_dir Root Bronze directory of one competencia.
#' @param silver_dir Root Silver directory (must contain `emails/` and `phones/`).
#' @param grafo_dir Output directory of the same competencia.
#' @param con Active DuckDB connection from [rfb_duckdb_connect()].
#' @param uf Single UF, or `"ALL"` for one national graph. The graph of a single
#'   UF does not see links that cross UFs; the national one needs about
#'   10 GB of RAM beyond DuckDB's `memory_limit`.
#' @param salt Salt from [rfb_grafo_salt()].
#' @param contador_min Companies per contact from which it is a probable accountant.
#' @param janela_meses Months before an opening in which a closed company counts
#'   in `reaberturas`.
#' @param seed Seed for the random-removal baseline.
#'
#' @return Named list of aggregated metrics, carrying `attr(., "metrics_path")`.
#'   Writes `uf=XX/empresas.parquet`, `uf=XX/ligacoes.parquet`, and
#'   `grafo_metrics_XX.json`.
#' @export
rfb_grafo_build <- function(bronze_dir,
                            silver_dir,
                            grafo_dir,
                            con,
                            uf,
                            salt,
                            contador_min = 10L,
                            janela_meses = 24L,
                            seed = 202612L) {
  t0 <- proc.time()[["elapsed"]]
  uf <- toupper(trimws(as.character(uf)))
  if (length(uf) != 1L || !grepl("^([A-Z]{2}|ALL)$", uf)) {
    cli::cli_abort("{.arg uf} must be a single two-letter UF or {.val ALL}.")
  }
  if (!is.character(salt) || length(salt) != 1L || nchar(salt) < 16L) {
    cli::cli_abort("{.arg salt} must come from {.fn rfb_grafo_salt}.")
  }
  contador_min <- as.integer(contador_min)
  janela_meses <- as.integer(janela_meses)

  on.exit({
    for (tbl in c("tmp_gr_empresas", "tmp_gr_pessoas", "tmp_gr_brutas", "tmp_gr_nos", "tmp_gr_ligacoes", "tmp_gr_comp")) {
      try(DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", tbl)), silent = TRUE)
    }
  }, add = TRUE)

  # 1. Companies: status and dates come from the head office when it is in the UF
  DBI::dbExecute(con, sprintf(
    "CREATE OR REPLACE TEMP TABLE tmp_gr_empresas AS
     SELECT
       CAST(ROW_NUMBER() OVER (ORDER BY cnpj_basico) AS INTEGER) AS empresa_id,
       cnpj_basico,
       BOOL_OR(identificador_matriz_filial = '1') AS matriz_na_uf,
       ARG_MIN(situacao_cadastral, ordem_chave) AS situacao_cadastral,
       ARG_MIN(data_situacao_cadastral, ordem_chave) AS data_situacao_cadastral,
       ARG_MIN(data_inicio_atividade, ordem_chave) AS data_inicio_atividade
     FROM (
       SELECT *, CASE WHEN identificador_matriz_filial = '1' THEN '' ELSE cnpj_ordem END AS ordem_chave
       FROM %s
     )
     GROUP BY cnpj_basico",
    rfb_estab_parquet_sql(bronze_dir, ufs = uf)
  ))

  # 2. Partners stay in DuckDB temporary memory; only their hashes are written
  DBI::dbExecute(con, paste(
    "CREATE OR REPLACE TEMP TABLE tmp_gr_pessoas AS",
    .rfb_pessoas_sql(
      normalizePath(file.path(bronze_dir, "socios", "*.parquet"), winslash = "/", mustWork = FALSE),
      normalizePath(file.path(bronze_dir, "empresas", "*.parquet"), winslash = "/", mustWork = FALSE),
      "tmp_gr_empresas"
    )
  ))

  # 3. Edges. A company that is itself a partner also links to its own node.
  DBI::dbExecute(con, sprintf(
    "CREATE OR REPLACE TEMP TABLE tmp_gr_brutas AS
     SELECT tipo, chave, cnpj_basico, n_raizes FROM (%s)
     UNION ALL
     SELECT DISTINCT 'socio', 'PF:' || pessoa_nome_norm || '#' || cpf_miolo, cnpj_basico, NULL
     FROM tmp_gr_pessoas
     WHERE cnpj_basico_socio IS NULL AND cpf_miolo IS NOT NULL AND cpf_miolo <> '000000'
     UNION ALL
     SELECT 'socio', 'PJ:' || cnpj_basico_socio, cnpj_basico, NULL
     FROM (
       SELECT cnpj_basico_socio, cnpj_basico FROM tmp_gr_pessoas WHERE cnpj_basico_socio IS NOT NULL
       UNION
       SELECT p.cnpj_basico_socio, p.cnpj_basico_socio
       FROM tmp_gr_pessoas p
       INNER JOIN tmp_gr_empresas e ON e.cnpj_basico = p.cnpj_basico_socio
     )",
    .rfb_contatos_sql(silver_dir, ufs = uf)
  ))

  DBI::dbExecute(con, sprintf(
    "CREATE OR REPLACE TEMP TABLE tmp_gr_nos AS
     SELECT
       CAST(ROW_NUMBER() OVER (ORDER BY tipo, chave) AS INTEGER) AS no_idx,
       tipo, chave, n_raizes, n_empresas_uf,
       tipo <> 'socio' AND n_raizes >= %d AS is_provavel_contador
     FROM (
       SELECT tipo, chave, MAX(n_raizes) AS n_raizes, COUNT(DISTINCT cnpj_basico) AS n_empresas_uf
       FROM tmp_gr_brutas
       GROUP BY tipo, chave
     )
     WHERE n_empresas_uf >= 2",
    contador_min
  ))
  DBI::dbExecute(con, "
    CREATE OR REPLACE TEMP TABLE tmp_gr_ligacoes AS
    SELECT DISTINCT e.empresa_id, b.cnpj_basico, n.no_idx, n.tipo, n.chave, n.n_raizes, n.is_provavel_contador
    FROM tmp_gr_brutas b
    INNER JOIN tmp_gr_nos n USING (tipo, chave)
    INNER JOIN tmp_gr_empresas e USING (cnpj_basico)")

  totais <- DBI::dbGetQuery(con, sprintf(
    "SELECT
       (SELECT COUNT(*) FROM tmp_gr_empresas)::DOUBLE AS n_empresas,
       (SELECT COUNT(DISTINCT (tipo, chave)) FROM tmp_gr_brutas WHERE tipo <> 'socio')::DOUBLE AS n_contatos,
       (SELECT COUNT(DISTINCT chave) FROM tmp_gr_brutas WHERE tipo = 'socio')::DOUBLE AS n_socios,
       (SELECT COUNT(*) FROM tmp_gr_brutas)::DOUBLE AS n_ligacoes,
       (SELECT COUNT(*) FROM tmp_gr_ligacoes)::DOUBLE AS n_ligacoes_compartilhadas,
       (SELECT COUNT(*) FROM tmp_gr_nos)::DOUBLE AS n_nos_compartilhados,
       (SELECT COUNT(DISTINCT (tipo, chave)) FROM tmp_gr_brutas
        WHERE tipo <> 'socio' AND n_raizes >= %d)::DOUBLE AS n_contatos_contador",
    contador_min
  ))

  # 4. Giant component: full, without accountants, and with a random removal of
  #    the same number of shared contacts as baseline
  lig <- DBI::dbGetQuery(con, "SELECT empresa_id, no_idx, tipo, is_provavel_contador FROM tmp_gr_ligacoes ORDER BY no_idx, empresa_id")
  n_emp <- as.integer(totais$n_empresas)
  contador <- unique(lig$no_idx[lig$is_provavel_contador])
  contatos <- unique(lig$no_idx[lig$tipo != "socio"])
  set.seed(as.integer(seed))
  sorteados <- contatos[sample.int(length(contatos), length(contador))]
  comp <- function(fora) {
    keep <- !lig$no_idx %in% fora
    .rfb_componentes(lig$empresa_id[keep], lig$no_idx[keep], n_emp)
  }
  completa <- comp(integer())
  sem_contador <- comp(contador)
  sem_sorteados <- comp(sorteados)
  pct <- function(x) round(100 * x$maior / n_emp, 2)

  # 5. Outputs: hashes only, no name, email, phone, or CPF digits
  out_dir <- file.path(grafo_dir, paste0("uf=", uf))
  fs::dir_create(out_dir, recurse = TRUE)
  DBI::dbWriteTable(
    con, "tmp_gr_comp",
    data.frame(
      empresa_id = seq_len(n_emp),
      componente = as.integer(sem_contador$componente),
      tamanho_componente = as.integer(sem_contador$tamanho)
    ),
    temporary = TRUE, overwrite = TRUE
  )
  DBI::dbExecute(con, sprintf(
    "COPY (
       SELECT cnpj_basico, matriz_na_uf, situacao_cadastral, data_situacao_cadastral,
              data_inicio_atividade, componente, tamanho_componente
       FROM tmp_gr_empresas INNER JOIN tmp_gr_comp USING (empresa_id)
       ORDER BY cnpj_basico
     ) TO %s (FORMAT PARQUET, COMPRESSION ZSTD)",
    .rfb_path_sql(file.path(out_dir, "empresas.parquet"))
  ))
  DBI::dbExecute(con, sprintf(
    "COPY (
       SELECT cnpj_basico, substr(sha256(%s || '|' || tipo || '|' || chave), 1, 32) AS no_id,
              tipo, n_raizes, is_provavel_contador
       FROM tmp_gr_ligacoes
       ORDER BY cnpj_basico, no_id
     ) TO %s (FORMAT PARQUET, COMPRESSION ZSTD)",
    .rfb_sql_quote(salt), .rfb_path_sql(file.path(out_dir, "ligacoes.parquet"))
  ))

  # 6. Companies opened in the year of the base that share an email or phone with
  #    a company closed shortly before. This is a link, not evidence of fraud.
  ano <- DBI::dbGetQuery(con, sprintf(
    "SELECT COALESCE(TRY_CAST(substr(MAX(competencia), 1, 4) AS INTEGER), YEAR(MAX(data_inicio_atividade))) AS ano
     FROM %s",
    rfb_estab_parquet_sql(bronze_dir, ufs = uf)
  ))$ano
  reab <- DBI::dbGetQuery(con, sprintf(
    "WITH novas AS (
       SELECT cnpj_basico, data_inicio_atividade AS ini
       FROM tmp_gr_empresas
       WHERE matriz_na_uf AND YEAR(data_inicio_atividade) = %d
     ),
     novas_lig AS (
       SELECT n.cnpj_basico, n.ini, a.no_idx, a.is_provavel_contador
       FROM novas n
       INNER JOIN tmp_gr_ligacoes a ON a.cnpj_basico = n.cnpj_basico AND a.tipo <> 'socio'
     ),
     fech_dates AS (
       SELECT b.no_idx, f.data_situacao_cadastral AS d_fech,
              MIN(f.cnpj_basico) AS min_f, MAX(f.cnpj_basico) AS max_f
       FROM tmp_gr_ligacoes b
       INNER JOIN tmp_gr_empresas f ON f.cnpj_basico = b.cnpj_basico
       WHERE b.tipo <> 'socio' AND f.matriz_na_uf AND f.situacao_cadastral = '08'
         AND f.data_situacao_cadastral IS NOT NULL
       GROUP BY 1, 2
     ),
     pares AS (
       SELECT a.cnpj_basico, a.is_provavel_contador
       FROM novas_lig a
       ASOF JOIN fech_dates f
         ON a.no_idx = f.no_idx AND a.ini > f.d_fech
       WHERE f.d_fech >= a.ini - to_months(%d)
         AND (f.min_f <> a.cnpj_basico OR f.max_f <> a.cnpj_basico)
     )
     SELECT
       (SELECT COUNT(*) FROM novas)::DOUBLE AS n_empresas_novas,
       (SELECT COUNT(DISTINCT cnpj_basico) FROM pares)::DOUBLE AS n_com_contato_de_encerrada,
       (SELECT COUNT(DISTINCT cnpj_basico) FROM pares WHERE NOT is_provavel_contador)::DOUBLE
         AS n_com_contato_de_encerrada_sem_contador",
    as.integer(ano), janela_meses
  ))

  metrics <- list(
    generated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    uf = uf,
    contador_min = contador_min,
    elapsed_sec = round(proc.time()[["elapsed"]] - t0, 2),
    totais = as.list(totais),
    maior_componente_pct = list(
      completa = pct(completa),
      sem_contador = pct(sem_contador),
      sem_contatos_sorteados = pct(sem_sorteados)
    ),
    reaberturas = c(list(ano = as.integer(ano), janela_meses = janela_meses), as.list(reab))
  )
  metrics_path <- file.path(grafo_dir, sprintf("grafo_metrics_%s.json", uf))
  jsonlite::write_json(metrics, metrics_path, auto_unbox = TRUE, pretty = TRUE, digits = NA)
  attr(metrics, "metrics_path") <- normalizePath(metrics_path, winslash = "/", mustWork = FALSE)
  metrics
}

#' List the Companies Linked to a CNPJ and Why
#'
#' Walks the graph from [rfb_grafo_build()] around one company. Results point to
#' links for a person to review. They do not say that a company is fraudulent.
#'
#' @param cnpj CNPJ with 8 (root) or 14 characters, formatted or not.
#' @param grafo_dir Graph directory of one competencia.
#' @param con Active DuckDB connection from [rfb_duckdb_connect()].
#' @param uf UF of the graph to search, or `"ALL"` for the national one.
#' @param saltos Maximum distance: `1` lists companies that share a partner or
#'   contact with the CNPJ, `2` adds the companies linked to those, and so on.
#' @param incluir_contador Logical; also follow probable accountant contacts?
#' @param max_empresas Stop expanding after this many companies.
#'
#' @return `data.frame` with one row per company (the searched one has
#'   `distancia = 0`): `vias` (link types that reach it), `grau` (companies
#'   directly linked to it in the result), `intermediacao` (normalized
#'   betweenness), status, and dates. `attr(., "grafo")` holds the `igraph`
#'   object, ready to plot.
#' @export
rfb_grafo_consultar <- function(cnpj,
                                grafo_dir,
                                con,
                                uf,
                                saltos = 1L,
                                incluir_contador = FALSE,
                                max_empresas = 500L) {
  raiz <- gsub("[./[:space:]-]", "", toupper(as.character(cnpj)))
  if (length(raiz) != 1L || is.na(raiz) || !grepl("^([A-Z0-9]{8}|[A-Z0-9]{14})$", raiz)) {
    cli::cli_abort("{.arg cnpj} must have 8 or 14 alphanumeric characters.")
  }
  raiz <- substr(raiz, 1L, 8L)
  dir_uf <- file.path(grafo_dir, paste0("uf=", toupper(uf)))
  if (!file.exists(file.path(dir_uf, "ligacoes.parquet"))) {
    cli::cli_abort("Graph not found in {.path {dir_uf}}. Run {.fn rfb_grafo_build} first.")
  }
  lig_sql <- sprintf(
    "(SELECT cnpj_basico, no_id, tipo FROM read_parquet(%s) WHERE %s)",
    .rfb_path_sql(file.path(dir_uf, "ligacoes.parquet")),
    if (isTRUE(incluir_contador)) "TRUE" else "NOT is_provavel_contador"
  )
  emp_sql <- sprintf("read_parquet(%s)", .rfb_path_sql(file.path(dir_uf, "empresas.parquet")))
  in_sql <- function(x) paste(.rfb_sql_quote(x), collapse = ", ")

  if (DBI::dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM %s WHERE cnpj_basico = %s", emp_sql, .rfb_sql_quote(raiz)))$n == 0) {
    cli::cli_abort("Company {.val {raiz}} not found in the {toupper(uf)} graph.")
  }

  achadas <- data.frame(cnpj_basico = raiz, distancia = 0L, vias = NA_character_, stringsAsFactors = FALSE)
  for (d in seq_len(as.integer(saltos))) {
    fronteira <- achadas$cnpj_basico[achadas$distancia == d - 1L]
    novas <- DBI::dbGetQuery(con, sprintf(
      "SELECT b.cnpj_basico, string_agg(DISTINCT b.tipo, ', ' ORDER BY b.tipo) AS vias
       FROM %1$s a INNER JOIN %1$s b USING (no_id)
       WHERE a.cnpj_basico IN (%2$s) AND b.cnpj_basico NOT IN (%3$s)
       GROUP BY 1 ORDER BY 1",
      lig_sql, in_sql(fronteira), in_sql(achadas$cnpj_basico)
    ))
    if (nrow(novas) == 0L) break
    sobra <- max_empresas - nrow(achadas)
    if (nrow(novas) > sobra) {
      cli::cli_warn("Result truncated at {max_empresas} companies; raise {.arg max_empresas} or lower {.arg saltos}.")
      novas <- utils::head(novas, max(0L, sobra))
    }
    if (nrow(novas) == 0L) break
    achadas <- rbind(achadas, data.frame(
      cnpj_basico = novas$cnpj_basico, distancia = d, vias = novas$vias, stringsAsFactors = FALSE
    ))
  }

  arestas <- DBI::dbGetQuery(con, sprintf(
    "SELECT cnpj_basico, no_id, tipo FROM %s
     WHERE cnpj_basico IN (%s)
     QUALIFY COUNT(*) OVER (PARTITION BY no_id) >= 2",
    lig_sql, in_sql(achadas$cnpj_basico)
  ))
  nos <- unique(arestas[, c("no_id", "tipo")])
  g <- igraph::graph_from_data_frame(
    arestas[, c("cnpj_basico", "no_id")],
    directed = FALSE,
    vertices = data.frame(
      name = c(achadas$cnpj_basico, nos$no_id),
      tipo = c(rep("empresa", nrow(achadas)), nos$tipo),
      stringsAsFactors = FALSE
    )
  )
  achadas$grau <- vapply(
    igraph::ego(g, order = 2L, nodes = achadas$cnpj_basico),
    function(v) sum(igraph::vertex_attr(g, "tipo", v) == "empresa") - 1L,
    numeric(1)
  )
  achadas$intermediacao <- round(unname(
    igraph::betweenness(g, v = achadas$cnpj_basico, directed = FALSE, normalized = TRUE)
  ), 4)
  achadas$intermediacao[is.nan(achadas$intermediacao)] <- 0

  info <- DBI::dbGetQuery(con, sprintf(
    "SELECT cnpj_basico, situacao_cadastral, data_situacao_cadastral, data_inicio_atividade
     FROM %s WHERE cnpj_basico IN (%s)",
    emp_sql, in_sql(achadas$cnpj_basico)
  ))
  out <- cbind(achadas, info[match(achadas$cnpj_basico, info$cnpj_basico), -1L, drop = FALSE])
  rownames(out) <- NULL
  attr(out, "grafo") <- g
  out
}
