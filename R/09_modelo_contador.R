# Phase 9: Is a shared contact an accountant? Graph features + logistic regression

.rfb_atributos_modelo <- c(
  "log_n_raizes", "is_email", "fracao_com_socio", "fracao_mesma_pessoa", "log_max_mesma_pessoa",
  "ponte", "fracao_grupos", "maior_grupo", "pessoas_por_empresa"
)

#' Compute Graph Features for Shared Contacts
#'
#' For each contact, looks at the companies that use it and asks whether they
#' would stay linked to each other, through partners or other contacts, if that
#' contact did not exist. An accountant's contact holds together companies that
#' have nothing else in common; the contact of a business group does not.
#'
#' `ponte` is the share of company pairs linked only through the contact, a local
#' version of betweenness. Partners are matched by name inside one contact's
#' neighborhood. Names stay in DuckDB temporary memory and in the R session.
#'
#' @param contatos `data.frame` with `tipo_contato` (`email` or `telefone`) and
#'   `contato_norm`, both present in Silver `shared_contacts`.
#' @param bronze_dir Root Bronze directory of one competencia.
#' @param silver_dir Root Silver directory of the same competencia.
#' @param con Active DuckDB connection from [rfb_duckdb_connect()].
#' @param contador_min Other contacts used by this many companies or more are
#'   ignored, so that one accountant does not hide another.
#'
#' @return `data.frame` in the order of `contatos`, with the contact,
#'   `n_raizes_total`, and the model features. It has personal data.
#' @export
rfb_contador_atributos <- function(contatos,
                                   bronze_dir,
                                   silver_dir,
                                   con,
                                   contador_min = 10L) {
  if (!is.data.frame(contatos) || !all(c("tipo_contato", "contato_norm") %in% names(contatos)) || nrow(contatos) == 0L) {
    cli::cli_abort("{.arg contatos} must be a non-empty data.frame with {.field tipo_contato} and {.field contato_norm}.")
  }
  on.exit({
    for (tbl in c("tmp_mc_contatos", "tmp_mc_ligacoes", "tmp_mc_raizes", "tmp_mc_outros", "tmp_mc_pessoas")) {
      try(DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", tbl)), silent = TRUE)
    }
  }, add = TRUE)

  n <- nrow(contatos)
  DBI::dbWriteTable(con, "tmp_mc_contatos", data.frame(
    contato_id = seq_len(n),
    tipo = as.character(contatos$tipo_contato),
    chave = as.character(contatos$contato_norm),
    stringsAsFactors = FALSE
  ), temporary = TRUE, overwrite = TRUE)

  base <- DBI::dbGetQuery(con, sprintf(
    "SELECT c.contato_id, s.n_raizes_total, s.n_raizes_com_socio, s.max_raizes_mesma_pessoa, s.fracao_mesma_pessoa
     FROM tmp_mc_contatos c
     LEFT JOIN read_parquet(%s) s ON s.tipo_contato = c.tipo AND s.contato_norm = c.chave
     ORDER BY c.contato_id",
    .rfb_path_sql(file.path(silver_dir, "shared_contacts", "shared_contacts.parquet"))
  ))
  if (nrow(base) != n || anyNA(base$n_raizes_total)) {
    cli::cli_abort("Every contact must appear exactly once in Silver {.path shared_contacts}.")
  }

  DBI::dbExecute(con, sprintf(
    "CREATE OR REPLACE TEMP TABLE tmp_mc_ligacoes AS
     SELECT DISTINCT c.contato_id, l.cnpj_basico
     FROM (%s) l INNER JOIN tmp_mc_contatos c USING (tipo, chave)",
    .rfb_contatos_sql(silver_dir, contatos_tbl = "tmp_mc_contatos")
  ))
  DBI::dbExecute(con, "CREATE OR REPLACE TEMP TABLE tmp_mc_raizes AS SELECT DISTINCT cnpj_basico FROM tmp_mc_ligacoes")
  DBI::dbExecute(con, sprintf(
    "CREATE OR REPLACE TEMP TABLE tmp_mc_outros AS SELECT * FROM (%s) WHERE n_raizes < %d",
    .rfb_contatos_sql(silver_dir, raizes_tbl = "tmp_mc_raizes"), as.integer(contador_min)
  ))
  DBI::dbExecute(con, paste(
    "CREATE OR REPLACE TEMP TABLE tmp_mc_pessoas AS",
    .rfb_pessoas_sql(
      normalizePath(file.path(bronze_dir, "socios", "*.parquet"), winslash = "/", mustWork = FALSE),
      normalizePath(file.path(bronze_dir, "empresas", "*.parquet"), winslash = "/", mustWork = FALSE),
      "tmp_mc_raizes"
    )
  ))

  empresas <- DBI::dbGetQuery(con, "SELECT contato_id, cnpj_basico FROM tmp_mc_ligacoes ORDER BY 1, 2")
  arestas <- DBI::dbGetQuery(con, "
    SELECT l.contato_id, l.cnpj_basico, 'P:' || p.pessoa_nome_norm AS no
    FROM tmp_mc_ligacoes l INNER JOIN tmp_mc_pessoas p USING (cnpj_basico)
    UNION
    SELECT l.contato_id, l.cnpj_basico, o.tipo || ':' || o.chave
    FROM tmp_mc_ligacoes l
    INNER JOIN tmp_mc_outros o USING (cnpj_basico)
    INNER JOIN tmp_mc_contatos c USING (contato_id)
    WHERE (o.tipo, o.chave) <> (c.tipo, c.chave)")

  # One disjoint subgraph per contact, so components are computed only once
  emp_key <- paste(empresas$contato_id, empresas$cnpj_basico)
  g <- igraph::graph_from_data_frame(
    data.frame(
      from = paste(arestas$contato_id, arestas$cnpj_basico),
      to = paste(arestas$contato_id, arestas$no),
      stringsAsFactors = FALSE
    ),
    directed = FALSE,
    vertices = unique(c(emp_key, paste(arestas$contato_id, arestas$no)))
  )
  grupo <- igraph::components(g)$membership[emp_key]
  id <- factor(empresas$contato_id, levels = seq_len(n))
  partes <- lapply(split(grupo, id), function(x) as.numeric(table(x)) / length(x))
  n_empresas <- as.numeric(table(id))
  eh_pessoa <- startsWith(arestas$no, "P:")
  pessoas <- unique(arestas[eh_pessoa, c("contato_id", "no")])
  n_pessoas <- as.numeric(table(factor(pessoas$contato_id, levels = seq_len(n))))

  data.frame(
    tipo_contato = contatos$tipo_contato,
    contato_norm = contatos$contato_norm,
    n_raizes_total = base$n_raizes_total,
    log_n_raizes = log1p(base$n_raizes_total),
    is_email = as.numeric(contatos$tipo_contato == "email"),
    fracao_com_socio = base$n_raizes_com_socio / base$n_raizes_total,
    fracao_mesma_pessoa = ifelse(is.na(base$fracao_mesma_pessoa), 0, base$fracao_mesma_pessoa),
    log_max_mesma_pessoa = log1p(ifelse(is.na(base$max_raizes_mesma_pessoa), 0, base$max_raizes_mesma_pessoa)),
    ponte = unname(vapply(partes, function(p) 1 - sum(p^2), numeric(1))),
    fracao_grupos = unname(lengths(partes)) / n_empresas,
    maior_grupo = unname(vapply(partes, max, numeric(1))),
    pessoas_por_empresa = n_pessoas / n_empresas,
    stringsAsFactors = FALSE
  )
}

# The models below take a standardized matrix `x` and a logical `y`, and return a
# scoring function whose positive values mean "accountant".

.rfb_sigmoide <- function(z) 1 / (1 + exp(-z))

# Logistic regression with L2 penalty, fitted by Newton's method
.rfb_logistica <- function(x, y, lambda = 2, n_iter = 50L) {
  x1 <- cbind(1, x)
  pen <- diag(c(0, rep(lambda, ncol(x))))
  b <- rep(0, ncol(x1))
  for (i in seq_len(n_iter)) {
    p <- .rfb_sigmoide(drop(x1 %*% b))
    passo <- solve(crossprod(x1, x1 * (p * (1 - p))) + pen, crossprod(x1, y - p) - pen %*% b)
    b <- b + drop(passo)
    if (max(abs(passo)) < 1e-8) break
  }
  structure(function(z) drop(cbind(1, z) %*% b), coef = b)
}

# Rosenblatt's rule: weights move only when the step function gets a row wrong
.rfb_perceptron <- function(x, y, taxa = 0.01, epocas = 100L) {
  x1 <- cbind(1, x)
  alvo <- ifelse(y, 1, -1)
  w <- rep(0, ncol(x1))
  for (e in seq_len(epocas)) {
    for (i in sample.int(nrow(x1))) {
      if (alvo[i] * sum(w * x1[i, ]) <= 0) w <- w + taxa * alvo[i] * x1[i, ]
    }
  }
  function(z) drop(cbind(1, z) %*% w)
}

# Delta rule: gradient descent on the squared error of the linear output
.rfb_adaline <- function(x, y, taxa = 0.05, epocas = 1000L) {
  x1 <- cbind(1, x)
  alvo <- ifelse(y, 1, -1)
  w <- rep(0, ncol(x1))
  for (e in seq_len(epocas)) {
    w <- w + taxa * drop(crossprod(x1, alvo - drop(x1 %*% w))) / nrow(x1)
  }
  function(z) drop(cbind(1, z) %*% w)
}

# One hidden layer with sigmoid units, trained on cross-entropy plus weight decay
.rfb_mlp <- function(x, y, ocultos = 8L, decay = 1, n_iter = 300L) {
  x1 <- cbind(1, x)
  nw <- ncol(x1) * ocultos
  separa <- function(w) list(h = matrix(w[seq_len(nw)], ncol = ocultos), s = w[-seq_len(nw)])
  perda <- function(w) {
    m <- separa(w)
    z <- drop(cbind(1, .rfb_sigmoide(x1 %*% m$h)) %*% m$s)
    sum(log1p(exp(-abs(z))) + pmax(z, 0) - z * y) + decay * sum(w^2) / 2
  }
  grad <- function(w) {
    m <- separa(w)
    a <- .rfb_sigmoide(x1 %*% m$h)
    erro <- .rfb_sigmoide(drop(cbind(1, a) %*% m$s)) - y
    volta <- (erro %o% m$s[-1L]) * a * (1 - a)
    c(crossprod(x1, volta), crossprod(cbind(1, a), erro)) + decay * w
  }
  w0 <- stats::rnorm(nw + ocultos + 1L, sd = 0.3)
  m <- separa(stats::optim(w0, perda, grad, method = "BFGS", control = list(maxit = n_iter))$par)
  function(z) drop(cbind(1, .rfb_sigmoide(cbind(1, z) %*% m$h)) %*% m$s)
}

.rfb_padronizar <- function(x) {
  centro <- colMeans(x)
  escala <- apply(x, 2L, stats::sd)
  escala[!is.finite(escala) | escala == 0] <- 1
  list(centro = centro, escala = escala)
}

.rfb_auc <- function(y, escore) {
  r <- rank(escore)
  (sum(r[y]) - sum(y) * (sum(y) + 1) / 2) / (sum(y) * sum(!y))
}

#' Compare Accountant Classifiers on the Labeled Sample
#'
#' Evaluates the current cutoff rule, logistic regression with and without graph
#' features, Perceptron, Adaline, and a small neural network (MLP) by repeated
#' stratified cross-validation, so every model is judged on rows it was not trained
#' on. Metrics are computed in each repetition and then averaged. Averaging the
#' scores instead would evaluate an ensemble, not the single model one would use.
#'
#' `precision`, `recall`, `f1`, and `fpr` are weighted by stratum, as in
#' [rfb_eval_contact_labels()]; `*_amostra` columns are unweighted. The `recall`
#' interval comes from resampling the labeled rows.
#'
#' @param labeled_csv Labeled sample (see [rfb_eval_contact_labels()]).
#' @param bronze_dir Root Bronze directory of the competencia of the sample.
#' @param silver_dir Root Silver directory of the same competencia.
#' @param con Active DuckDB connection from [rfb_duckdb_connect()].
#' @param key_csv Answer key; defaults to `<labeled_csv>_chave.csv`.
#' @param corte `n_raizes_total` cutoff of the rule used as baseline.
#' @param n_folds,repeticoes Cross-validation folds and repetitions.
#' @param seed Random seed.
#'
#' @return Named list with `n_labeled`, `n_contador`, `comparacao` (one row per
#'   method), and `modelo`, the logistic regression fitted on all labeled rows
#'   for [rfb_contador_prever()].
#' @export
rfb_contador_avaliar <- function(labeled_csv,
                                 bronze_dir,
                                 silver_dir,
                                 con,
                                 key_csv = rfb_label_key_path(labeled_csv),
                                 corte = 10L,
                                 n_folds = 5L,
                                 repeticoes = 20L,
                                 seed = 202612L) {
  lab <- .rfb_ler_rotulos(labeled_csv, key_csv)
  y <- lab$y
  if (min(sum(y), sum(!y)) < n_folds) {
    cli::cli_abort("Each class needs at least {n_folds} labeled rows.")
  }
  lab$df$contato_norm <- as.character(lab$df$contato_norm)
  atributos <- rfb_contador_atributos(lab$df, bronze_dir, silver_dir, con)
  x <- as.matrix(atributos[, .rfb_atributos_modelo])
  sem_grafo <- .rfb_atributos_modelo[1:5]

  modelos <- list(
    logistica_sem_grafo = list(cols = sem_grafo, ajustar = .rfb_logistica),
    logistica = list(cols = .rfb_atributos_modelo, ajustar = .rfb_logistica),
    perceptron = list(cols = .rfb_atributos_modelo, ajustar = .rfb_perceptron),
    adaline = list(cols = .rfb_atributos_modelo, ajustar = .rfb_adaline),
    mlp = list(cols = .rfb_atributos_modelo, ajustar = .rfb_mlp)
  )

  set.seed(as.integer(seed))
  escores <- lapply(modelos, function(m) matrix(0, length(y), repeticoes))
  for (r in seq_len(repeticoes)) {
    fold <- integer(length(y))
    for (classe in c(TRUE, FALSE)) {
      i <- which(y == classe)
      fold[i] <- sample(rep_len(seq_len(n_folds), length(i)))
    }
    for (f in seq_len(n_folds)) {
      tr <- fold != f
      p <- .rfb_padronizar(x[tr, , drop = FALSE])
      z <- scale(x, center = p$centro, scale = p$escala)
      for (nm in names(modelos)) {
        cols <- modelos[[nm]]$cols
        prever <- modelos[[nm]]$ajustar(z[tr, cols, drop = FALSE], y[tr])
        escores[[nm]][!tr, r] <- prever(z[!tr, cols, drop = FALSE])
      }
    }
  }
  escores <- c(list(regra = matrix(atributos$n_raizes_total - corte + 0.5)), escores)

  # How many times each labeled row appears in each bootstrap resample
  boot <- stats::rmultinom(2000L, length(y), rep(1, length(y)))
  comparacao <- do.call(rbind, lapply(names(escores), function(nm) {
    e <- escores[[nm]]
    media <- function(w) {
      colMeans(do.call(rbind, lapply(seq_len(ncol(e)), function(r) .rfb_metricas_ponderadas(y, e[, r] > 0, w))))
    }
    pond <- media(lab$w)
    am <- media(rep(1, length(y)))
    recall_boot <- rowMeans(crossprod(boot, lab$w * y * (e > 0)) / drop(crossprod(boot, lab$w * y)))
    ic <- stats::quantile(recall_boot, c(0.025, 0.975), names = FALSE, na.rm = TRUE)
    data.frame(
      metodo = nm,
      auc = round(mean(apply(e, 2L, function(col) .rfb_auc(y, col))), 3),
      precision = round(pond[["precision"]], 3), recall = round(pond[["recall"]], 3),
      f1 = round(pond[["f1"]], 3), fpr = round(pond[["fpr"]], 4),
      recall_ic_min = round(ic[[1L]], 3), recall_ic_max = round(ic[[2L]], 3),
      precision_amostra = round(am[["precision"]], 3), recall_amostra = round(am[["recall"]], 3),
      fpr_amostra = round(am[["fpr"]], 4),
      stringsAsFactors = FALSE
    )
  }))

  p <- .rfb_padronizar(x)
  final <- .rfb_logistica(scale(x, center = p$centro, scale = p$escala), y)
  list(
    n_labeled = length(y),
    n_contador = sum(y),
    comparacao = comparacao,
    modelo = list(
      coef = stats::setNames(attr(final, "coef"), c("intercepto", .rfb_atributos_modelo)),
      centro = p$centro,
      escala = p$escala
    )
  )
}

#' Score Contacts With the Fitted Accountant Model
#'
#' @param modelo `modelo` element returned by [rfb_contador_avaliar()].
#' @param atributos Features from [rfb_contador_atributos()].
#'
#' @return Numeric vector with the probability of each contact being an accountant.
#' @export
rfb_contador_prever <- function(modelo, atributos) {
  z <- scale(as.matrix(atributos[, names(modelo$centro)]), center = modelo$centro, scale = modelo$escala)
  .rfb_sigmoide(drop(cbind(1, z) %*% modelo$coef))
}
