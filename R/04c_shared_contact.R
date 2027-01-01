# SELECT with one row per company root and partner, from Bronze `socios` plus the
# sole-proprietor owners (`2135`) found in `empresas.razao_social`. It exposes CPF
# middle digits, so its result must stay in DuckDB temporary memory.
.rfb_pessoas_sql <- function(socios_glob, emp_glob, roots_tbl) {
  sprintf(
    "WITH qsa AS (
     SELECT
       s.cnpj_basico,
       NULLIF(UPPER(TRIM(regexp_replace(COALESCE(s.nome_socio, ''), '\\s+', ' ', 'g'))), '') AS pessoa_nome_norm,
       CASE
         WHEN regexp_matches(COALESCE(s.cnpj_cpf_socio, ''), '^\\*{3}[0-9]{6}\\*{2}$')
           THEN substr(s.cnpj_cpf_socio, 4, 6)
         ELSE NULL
       END AS cpf_miolo,
       CASE
         WHEN s.identificador_socio = '1'
           THEN NULLIF(substr(s.cnpj_cpf_socio, 1, 8), '')
         ELSE NULL
       END AS cnpj_basico_socio,
       'qsa' AS origem_socio
     FROM read_parquet(%s) s
     INNER JOIN %s r USING (cnpj_basico)
   ),
   qsa_roots AS (
     SELECT DISTINCT cnpj_basico FROM qsa
   ),
   ei_raw AS (
     SELECT
       e.cnpj_basico,
       TRIM(COALESCE(e.razao_social, '')) AS rs
     FROM read_parquet(%s) e
     INNER JOIN %s r USING (cnpj_basico)
     LEFT JOIN qsa_roots q USING (cnpj_basico)
     WHERE e.natureza_juridica = '2135' AND q.cnpj_basico IS NULL
   ),
   ei AS (
     SELECT
       cnpj_basico,
       NULLIF(UPPER(TRIM(regexp_replace(
         regexp_replace(
           regexp_replace(
             regexp_replace(rs, '^[0-9]{2}\\.?[0-9]{3}\\.?[0-9]{3}\\s+', ''),
             '\\s+[0-9]{3}\\.[0-9]{3}\\.[0-9]{3}-[0-9]{2}\\s*$', ''
           ),
           '(?:^|\\s)[0-9]{11}\\s*$', ''
         ),
         '\\s+(ME|EPP|EIRELI)$', '', 'i'
       ))), '') AS pessoa_nome_norm,
       CASE
         WHEN regexp_matches(rs, '[0-9]{3}\\.[0-9]{3}\\.[0-9]{3}-[0-9]{2}\\s*$')
           THEN substr(regexp_replace(
             regexp_extract(rs, '[0-9]{3}\\.[0-9]{3}\\.[0-9]{3}-[0-9]{2}'),
             '[^0-9]', '', 'g'
           ), 4, 6)
         WHEN regexp_matches(rs, '(?:^|[^0-9])[0-9]{11}\\s*$')
           THEN substr(regexp_extract(rs, '([0-9]{11})\\s*$', 1), 4, 6)
         ELSE NULL
       END AS cpf_miolo,
       CAST(NULL AS VARCHAR) AS cnpj_basico_socio,
       'titular' AS origem_socio
     FROM ei_raw
   )
   SELECT cnpj_basico, regexp_replace(pessoa_nome_norm, '\\s+', ' ', 'g') AS pessoa_nome_norm, cpf_miolo, cnpj_basico_socio, origem_socio
   FROM (SELECT * FROM qsa UNION ALL SELECT * FROM ei)
   WHERE pessoa_nome_norm IS NOT NULL",
    .rfb_sql_quote(socios_glob), roots_tbl, .rfb_sql_quote(emp_glob), roots_tbl
  )
}

#' Classify Shared Emails and Phones via QSA + `2135` Owner Crossing
#'
#' For every email or phone shared by 2 or more distinct `cnpj_basico` roots,
#' cross-checks partners from Bronze `socios` (`origem_socio = 'qsa'`) plus
#' sole-proprietor owners extracted from Bronze `empresas.razao_social` where
#' `natureza_juridica = '2135'` (`origem_socio = 'titular'`). CPF middle digits
#' (positions 4..9) exist strictly in DuckDB temporary memory during matching
#' and are never written to Parquet or JSON outputs. Phones from both RFB phone
#' fields are considered.
#'
#' Classes: `grupo` (one person in every root), `parcial` (one person in at
#' least `parcial_min_frac` of the roots, never fewer than 2),
#' `terceiro_provavel` (otherwise) and `indeterminado` (fewer than 2 roots with
#' known partners). `fracao_mesma_pessoa` keeps the ratio for recalibration.
#'
#' @param bronze_dir Root Bronze directory (must contain `socios/` and `empresas/`).
#' @param silver_dir Root Silver directory (must contain `emails/` and/or `phones/`).
#' @param con Active DuckDB connection from [rfb_duckdb_connect()].
#' @param ufs Optional character vector of UFs, or `"ALL"` / `NULL`.
#' @param only_active Logical; restrict shared links to active establishments
#'   (`situacao_cadastral = '02'`)? Default `FALSE`.
#' @param parcial_min_frac Minimum share of roots with the same person for a
#'   contact to be `parcial` (default `0.5`, pending calibration with labels).
#'
#' @return Named list of summary metrics, carrying `attr(., "parquet_path")`
#'   and `attr(., "metrics_path")`.
#' @export
rfb_silver_shared_contacts <- function(bronze_dir,
                                       silver_dir,
                                       con,
                                       ufs = NULL,
                                       only_active = FALSE,
                                       parcial_min_frac = 0.5) {
  t0 <- proc.time()[["elapsed"]]
  has_emails <- dir.exists(file.path(silver_dir, "emails"))
  has_phones <- dir.exists(file.path(silver_dir, "phones"))
  if (!has_emails && !has_phones) {
    cli::cli_abort("Neither {.path emails/} nor {.path phones/} found in {.path {silver_dir}}.")
  }

  socios_glob <- normalizePath(file.path(bronze_dir, "socios", "*.parquet"), winslash = "/", mustWork = FALSE)
  emp_glob <- normalizePath(file.path(bronze_dir, "empresas", "*.parquet"), winslash = "/", mustWork = FALSE)
  active_where <- if (isTRUE(only_active)) "AND situacao_cadastral = '02'" else ""

  on.exit({
    for (tbl in c("tmp_sc_links", "tmp_sc_roots", "tmp_sc_pessoas", "tmp_sc_name_cpfs", "tmp_sc_person_id")) {
      try(DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", tbl)), silent = TRUE)
    }
  }, add = TRUE)

  # 1. Build distinct (tipo_contato, contato_norm, cnpj_basico) for shared contacts (>= 2 roots)
  link_parts <- character()
  if (has_emails) {
    em_src <- rfb_estab_parquet_sql(silver_dir, ufs = ufs, subdir = "emails")
    link_parts <- c(link_parts, sprintf(
      "SELECT DISTINCT 'email' AS tipo_contato, email_norm AS contato_norm, cnpj_basico
       FROM %s
       WHERE email_norm IS NOT NULL AND n_raizes_por_email >= 2 %s",
      em_src, active_where
    ))
  }
  if (has_phones) {
    ph_src <- rfb_estab_parquet_sql(silver_dir, ufs = ufs, subdir = "phones")
    for (suf in c("", "_2")) {
      tel <- paste0("telefone", suf, "_norm")
      link_parts <- c(link_parts, sprintf(
        "SELECT DISTINCT 'telefone' AS tipo_contato, %s AS contato_norm, cnpj_basico
         FROM %s
         WHERE %s IS NOT NULL AND n_raizes_por_telefone%s >= 2 %s",
        tel, ph_src, tel, suf, active_where
      ))
    }
  }

  DBI::dbExecute(con, sprintf(
    "CREATE OR REPLACE TEMP TABLE tmp_sc_links AS
     WITH unioned AS (%s),
     shared AS (
       SELECT tipo_contato, contato_norm
       FROM unioned
       GROUP BY tipo_contato, contato_norm
       HAVING COUNT(DISTINCT cnpj_basico) >= 2
     )
     SELECT u.tipo_contato, u.contato_norm, u.cnpj_basico
     FROM unioned u
     INNER JOIN shared s USING (tipo_contato, contato_norm)",
    paste(link_parts, collapse = " UNION ")
  ))

  DBI::dbExecute(con, "CREATE OR REPLACE TEMP TABLE tmp_sc_roots AS SELECT DISTINCT cnpj_basico FROM tmp_sc_links")

  # 2. In-memory unified person table (CPF middle digits NEVER written to disk)
  DBI::dbExecute(con, paste(
    "CREATE OR REPLACE TEMP TABLE tmp_sc_pessoas AS",
    .rfb_pessoas_sql(socios_glob, emp_glob, "tmp_sc_roots")
  ))

  # 3. Homonym-safe person_id per (tipo_contato, contato_norm)
  DBI::dbExecute(con, "
    CREATE OR REPLACE TEMP TABLE tmp_sc_name_cpfs AS
    SELECT
      l.tipo_contato,
      l.contato_norm,
      p.pessoa_nome_norm,
      COUNT(DISTINCT p.cpf_miolo) FILTER (WHERE p.cpf_miolo IS NOT NULL) AS n_cpfs
    FROM tmp_sc_links l
    INNER JOIN tmp_sc_pessoas p USING (cnpj_basico)
    GROUP BY l.tipo_contato, l.contato_norm, p.pessoa_nome_norm
  ")

  DBI::dbExecute(con, "
    CREATE OR REPLACE TEMP TABLE tmp_sc_person_id AS
    SELECT DISTINCT
      l.tipo_contato,
      l.contato_norm,
      l.cnpj_basico,
      CASE
        WHEN nc.n_cpfs > 1 AND p.cpf_miolo IS NOT NULL THEN p.pessoa_nome_norm || '#' || p.cpf_miolo
        WHEN nc.n_cpfs > 1 AND p.cpf_miolo IS NULL THEN p.pessoa_nome_norm || '#NO_CPF_' || l.cnpj_basico
        ELSE p.pessoa_nome_norm
      END AS person_id
    FROM tmp_sc_links l
    INNER JOIN tmp_sc_pessoas p USING (cnpj_basico)
    INNER JOIN tmp_sc_name_cpfs nc
      ON l.tipo_contato = nc.tipo_contato
      AND l.contato_norm = nc.contato_norm
      AND p.pessoa_nome_norm = nc.pessoa_nome_norm
  ")

  out_dir <- file.path(silver_dir, "shared_contacts")
  fs::dir_create(out_dir, recurse = TRUE)
  out_file <- file.path(out_dir, "shared_contacts.parquet")
  out_norm <- normalizePath(out_file, winslash = "/", mustWork = FALSE)
  out_sql <- gsub("'", "''", out_norm, fixed = TRUE)

  DBI::dbExecute(con, sprintf(
    "COPY (
       WITH contact_totals AS (
         SELECT
           l.tipo_contato,
           l.contato_norm,
           COUNT(DISTINCT l.cnpj_basico)::INTEGER AS n_raizes_total,
           COUNT(DISTINCT p.cnpj_basico)::INTEGER AS n_raizes_com_socio,
           BOOL_OR(p.origem_socio = 'qsa') AS has_qsa,
           BOOL_OR(p.origem_socio = 'titular') AS has_titular
         FROM tmp_sc_links l
         LEFT JOIN tmp_sc_pessoas p USING (cnpj_basico)
         GROUP BY l.tipo_contato, l.contato_norm
       ),
       person_counts AS (
         SELECT
           tipo_contato,
           contato_norm,
           person_id,
           COUNT(DISTINCT cnpj_basico)::INTEGER AS n_raizes_pessoa
         FROM tmp_sc_person_id
         GROUP BY tipo_contato, contato_norm, person_id
       ),
       max_person AS (
         SELECT
           tipo_contato,
           contato_norm,
           MAX(n_raizes_pessoa)::INTEGER AS max_raizes_mesma_pessoa
         FROM person_counts
         GROUP BY tipo_contato, contato_norm
       )
       SELECT
         t.tipo_contato,
         t.contato_norm,
         t.n_raizes_total,
         t.n_raizes_com_socio,
         COALESCE(m.max_raizes_mesma_pessoa, 0)::INTEGER AS max_raizes_mesma_pessoa,
         (COALESCE(m.max_raizes_mesma_pessoa, 0) / t.n_raizes_total::DOUBLE) AS fracao_mesma_pessoa,
         CASE
           WHEN t.has_qsa AND t.has_titular THEN 'misto'
           WHEN t.has_qsa THEN 'qsa'
           WHEN t.has_titular THEN 'titular'
           ELSE 'nenhum'
         END AS origem_socio,
         CASE
           WHEN t.n_raizes_com_socio < 2 THEN 'indeterminado'
           WHEN COALESCE(m.max_raizes_mesma_pessoa, 0) >= t.n_raizes_total THEN 'grupo'
           WHEN COALESCE(m.max_raizes_mesma_pessoa, 0) >= 2
             AND COALESCE(m.max_raizes_mesma_pessoa, 0) >= %.6f * t.n_raizes_total THEN 'parcial'
           ELSE 'terceiro_provavel'
         END AS tipo_compartilhamento
       FROM contact_totals t
       LEFT JOIN max_person m USING (tipo_contato, contato_norm)
     ) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD)",
    parcial_min_frac, out_sql
  ))

  breakdown <- DBI::dbGetQuery(con, sprintf(
    "SELECT
       tipo_contato,
       tipo_compartilhamento,
       origem_socio,
       COUNT(*)::DOUBLE AS n_contatos,
       SUM(n_raizes_total)::DOUBLE AS sum_raizes
     FROM read_parquet('%s')
     GROUP BY 1, 2, 3
     ORDER BY 1, 2, 3",
    out_sql
  ))

  n_contacts <- sum(breakdown$n_contatos)
  elapsed <- round(proc.time()[["elapsed"]] - t0, 2)
  metrics <- list(
    generated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    ufs = if (is.null(ufs)) "ALL" else as.character(ufs),
    only_active = isTRUE(only_active),
    parcial_min_frac = parcial_min_frac,
    elapsed_sec = elapsed,
    n_shared_contacts = n_contacts,
    breakdown = breakdown,
    parquet_path = out_norm
  )

  metrics_path <- file.path(silver_dir, "shared_contacts_metrics.json")
  jsonlite::write_json(metrics, metrics_path, auto_unbox = TRUE, pretty = TRUE)
  attr(metrics, "parquet_path") <- out_norm
  attr(metrics, "metrics_path") <- normalizePath(metrics_path, winslash = "/", mustWork = FALSE)
  metrics
}

#' Generate a Blind Stratified Labeling Sample of Shared Contacts
#'
#' Strata are class x partner origin x size band (2-4, 5-14, 15+ roots), with
#' the sample spread evenly over them so large contacts are represented. Two
#' files are written inside `warehouse_dir` (personal data, never commit):
#' `out_csv`, to be filled in by the labeler, which carries no algorithm output,
#' and `<out_csv>_chave.csv`, with the classification and stratum sizes used to
#' weight the metrics. Both use `;` and a UTF-8 BOM so pt-BR Excel opens them.
#'
#' @param bronze_dir Root Bronze directory.
#' @param silver_dir Root Silver directory containing `shared_contacts/`.
#' @param con Active DuckDB connection from [rfb_duckdb_connect()].
#' @param out_csv Destination CSV path (should be inside `warehouse_dir`).
#' @param n_total Target total sample size (default `300L`).
#' @param seed Random seed for reproducibility.
#'
#' @return Invisibly returns the sample `data.frame` with both files' columns.
#' @export
rfb_sample_shared_contacts <- function(bronze_dir,
                                       silver_dir,
                                       con,
                                       out_csv,
                                       n_total = 300L,
                                       seed = 202612L) {
  sc_path <- file.path(silver_dir, "shared_contacts", "shared_contacts.parquet")
  if (!file.exists(sc_path)) {
    cli::cli_abort("Shared contacts Parquet not found: {.path {sc_path}}")
  }
  sc_sql <- gsub("'", "''", normalizePath(sc_path, winslash = "/"), fixed = TRUE)
  banded <- sprintf(
    "SELECT *, CASE WHEN n_raizes_total >= 15 THEN '15+'
                    WHEN n_raizes_total >= 5 THEN '5-14'
                    ELSE '2-4' END AS faixa
     FROM read_parquet('%s')",
    sc_sql
  )

  strata <- DBI::dbGetQuery(con, sprintf(
    "SELECT tipo_compartilhamento, origem_socio, faixa, COUNT(*)::DOUBLE AS n
     FROM (%s)
     GROUP BY 1, 2, 3
     ORDER BY 1, 2, 3",
    banded
  ))
  if (nrow(strata) == 0L) {
    cli::cli_abort("No shared contacts available to sample.")
  }

  set.seed(as.integer(seed))
  alloc <- integer(nrow(strata))
  left <- min(as.integer(n_total), sum(strata$n))
  visit <- sample.int(nrow(strata))
  while (left > 0L) {
    for (i in visit) {
      if (left > 0L && alloc[i] < strata$n[[i]]) {
        alloc[i] <- alloc[i] + 1L
        left <- left - 1L
      }
    }
  }
  if (any(alloc == 0L)) {
    cli::cli_warn("{sum(alloc == 0L)} strata got no rows; increase {.arg n_total}.")
  }

  quote_sql <- function(x) gsub("'", "''", x, fixed = TRUE)
  picks <- lapply(which(alloc > 0L), function(i) {
    st <- strata[i, , drop = FALSE]
    rows <- DBI::dbGetQuery(con, sprintf(
      "SELECT * FROM (%s)
       WHERE tipo_compartilhamento = '%s' AND origem_socio = '%s' AND faixa = '%s'
       ORDER BY hash(tipo_contato || contato_norm, %d)
       LIMIT %d",
      banded,
      quote_sql(st$tipo_compartilhamento),
      quote_sql(st$origem_socio),
      quote_sql(st$faixa),
      as.integer(seed) + i, alloc[i]
    ))
    rows$pop_estrato <- st$n
    rows
  })
  samp <- do.call(rbind, picks)
  # Shuffle so row order says nothing about the class
  samp <- samp[sample.int(nrow(samp)), , drop = FALSE]
  samp$id <- seq_len(nrow(samp))

  # Up to 5 example companies per contact (masked name + CNAE)
  DBI::dbWriteTable(con, "tmp_sample_sc", samp[, c("tipo_contato", "contato_norm"), drop = FALSE], temporary = TRUE, overwrite = TRUE)
  on.exit(try(DBI::dbExecute(con, "DROP TABLE IF EXISTS tmp_sample_sc"), silent = TRUE), add = TRUE)

  emp_glob <- quote_sql(normalizePath(file.path(bronze_dir, "empresas", "*.parquet"), winslash = "/", mustWork = FALSE))
  estab_src <- rfb_estab_parquet_sql(bronze_dir, ufs = "ALL")

  ctx_select <- function(tipo, col, src) {
    sprintf(
      "SELECT '%s' AS tipo_contato, t.%s AS contato_norm, t.cnpj_basico, t.situacao_cadastral
       FROM %s t
       INNER JOIN tmp_sample_sc s ON s.tipo_contato = '%s' AND t.%s = s.contato_norm",
      tipo, col, src, tipo, col
    )
  }
  ctx_parts <- character()
  if (dir.exists(file.path(silver_dir, "emails")) && any(samp$tipo_contato == "email")) {
    em_src <- rfb_estab_parquet_sql(silver_dir, ufs = "ALL", subdir = "emails")
    ctx_parts <- c(ctx_parts, ctx_select("email", "email_norm", em_src))
  }
  if (dir.exists(file.path(silver_dir, "phones")) && any(samp$tipo_contato == "telefone")) {
    ph_src <- rfb_estab_parquet_sql(silver_dir, ufs = "ALL", subdir = "phones")
    ctx_parts <- c(
      ctx_parts,
      ctx_select("telefone", "telefone_norm", ph_src),
      ctx_select("telefone", "telefone_2_norm", ph_src)
    )
  }

  ctx_raw <- DBI::dbGetQuery(con, sprintf(
    "WITH matches AS (
       SELECT tipo_contato, contato_norm, cnpj_basico,
              MIN(CASE WHEN situacao_cadastral = '02' THEN 0 ELSE 1 END) AS inactive_rank
       FROM (%s)
       GROUP BY 1, 2, 3
       QUALIFY ROW_NUMBER() OVER (PARTITION BY tipo_contato, contato_norm ORDER BY inactive_rank, cnpj_basico) <= 5
     ),
     cnaes AS (
       SELECT cnpj_basico, ANY_VALUE(cnae_fiscal_principal) AS cnae
       FROM %s
       WHERE cnpj_basico IN (SELECT DISTINCT cnpj_basico FROM matches)
       GROUP BY 1
     )
     SELECT m.tipo_contato, m.contato_norm, e.razao_social, c.cnae
     FROM matches m
     LEFT JOIN read_parquet('%s') e ON m.cnpj_basico = e.cnpj_basico
     LEFT JOIN cnaes c ON m.cnpj_basico = c.cnpj_basico
     ORDER BY m.tipo_contato, m.contato_norm, m.inactive_rank, m.cnpj_basico",
    paste(ctx_parts, collapse = " UNION ALL "),
    estab_src,
    emp_glob
  ))

  ctx_raw$razao_social <- rfb_mask_mei_cpf(ctx_raw$razao_social)
  ctx_key <- paste(ctx_raw$tipo_contato, ctx_raw$contato_norm)
  samp_key <- paste(samp$tipo_contato, samp$contato_norm)
  join_values <- function(col) {
    by_key <- split(ifelse(is.na(ctx_raw[[col]]), "?", ctx_raw[[col]]), ctx_key)
    unname(vapply(samp_key, function(k) paste(by_key[[k]], collapse = " | "), character(1)))
  }
  samp$amostra_razoes <- join_values("razao_social")
  samp$amostra_cnaes <- join_values("cnae")
  samp$contato <- ifelse(
    samp$tipo_contato == "telefone",
    sub("^([0-9]{2})([0-9]{4,5})([0-9]{4})$", "(\\1) \\2-\\3", samp$contato_norm),
    samp$contato_norm
  )
  samp$rotulo_manual <- ""
  rownames(samp) <- NULL

  blind_cols <- c("id", "tipo_contato", "contato", "amostra_razoes", "amostra_cnaes", "rotulo_manual")
  key_cols <- c(
    "id", "tipo_contato", "contato_norm", "n_raizes_total", "n_raizes_com_socio",
    "max_raizes_mesma_pessoa", "fracao_mesma_pessoa", "origem_socio",
    "tipo_compartilhamento", "faixa", "pop_estrato"
  )
  fs::dir_create(dirname(out_csv), recurse = TRUE)
  rfb_write_csv_excel(samp[, blind_cols, drop = FALSE], out_csv)
  rfb_write_csv_excel(samp[, key_cols, drop = FALSE], rfb_label_key_path(out_csv))

  invisible(samp)
}

# Path of the answer key written next to a labeling sample
rfb_label_key_path <- function(csv) paste0(sub("[.]csv$", "", csv), "_chave.csv")

# Semicolon CSV with UTF-8 BOM, the form pt-BR Excel opens into columns
rfb_write_csv_excel <- function(df, path) {
  lines <- utils::capture.output(
    utils::write.table(df, sep = ";", row.names = FALSE, quote = TRUE, qmethod = "double", na = "")
  )
  out <- file(path, open = "wb")
  on.exit(close(out), add = TRUE)
  writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), out)
  writeLines(enc2utf8(lines), out, sep = "\r\n", useBytes = TRUE)
}

# Reads a CSV saved by Excel or R: `;` or `,`, UTF-8 (with or without BOM) or Latin-1
rfb_read_csv_any <- function(path) {
  lines <- readLines(path, warn = FALSE)
  if (all(validUTF8(lines))) {
    Encoding(lines) <- "UTF-8"
  } else {
    lines <- iconv(lines, "latin1", "UTF-8")
  }
  lines[1L] <- sub("^\ufeff", "", lines[1L])
  sep <- if (grepl(";", lines[1L], fixed = TRUE)) ";" else ","
  utils::read.csv(text = lines, sep = sep, stringsAsFactors = FALSE)
}

# Labeled sample joined to its answer key. Returns the rows with a valid label, the
# truth (`y`: is it an accountant?), stratum weights (`w`), and `cobertura`.
.rfb_ler_rotulos <- function(labeled_csv, key_csv) {
  for (f in c(labeled_csv, key_csv)) {
    if (!file.exists(f)) cli::cli_abort("File not found: {.path {f}}")
  }
  labels <- rfb_read_csv_any(labeled_csv)
  key <- rfb_read_csv_any(key_csv)
  df <- merge(key, labels[, c("id", "rotulo_manual"), drop = FALSE], by = "id")

  lbl <- tolower(trimws(as.character(df$rotulo_manual)))
  lbl[is.na(lbl)] <- ""
  valid <- lbl %in% c("contador_terceiro", "grupo", "familiar")
  unknown <- unique(lbl[!valid & !lbl %in% c("", "incerto")])
  if (length(unknown) > 0L) {
    cli::cli_warn("Ignoring unknown labels: {.val {unknown}}.")
  }
  if (!any(valid)) {
    cli::cli_abort("No valid labeled rows found (expected 'contador_terceiro', 'grupo', or 'familiar').")
  }

  stratum <- paste(df$tipo_compartilhamento, df$origem_socio, df$faixa)
  pop <- tapply(df$pop_estrato, stratum, function(x) x[[1L]])
  labeled_per_stratum <- table(stratum[valid])
  cobertura <- sum(pop[names(labeled_per_stratum)]) / sum(pop)
  if (cobertura < 1) {
    cli::cli_warn("Labels cover strata holding {round(100 * cobertura, 1)}% of the sampled population.")
  }

  df <- df[valid, , drop = FALSE]
  stratum <- stratum[valid]
  w <- as.numeric(pop[stratum]) / as.numeric(labeled_per_stratum[stratum])
  list(df = df, y = lbl[valid] == "contador_terceiro", w = w, cobertura = cobertura)
}

# Precision, recall, F1, and FPR of `p` against `y`, weighted by `w`
.rfb_metricas_ponderadas <- function(y, p, w) {
  tp <- sum(w[y & p])
  fp <- sum(w[!y & p])
  fn <- sum(w[y & !p])
  tn <- sum(w[!y & !p])
  prec <- if ((tp + fp) > 0) tp / (tp + fp) else NA_real_
  rec <- if ((tp + fn) > 0) tp / (tp + fn) else NA_real_
  f1 <- if (!is.na(prec) && !is.na(rec) && (prec + rec) > 0) 2 * prec * rec / (prec + rec) else NA_real_
  fpr <- if ((fp + tn) > 0) fp / (fp + tn) else NA_real_
  data.frame(n = length(y), precision = round(prec, 4), recall = round(rec, 4),
             f1 = round(f1, 4), fpr = round(fpr, 4))
}

#' Evaluate Manual Shared-Contact Labels Against Algorithmic Classifications
#'
#' Metrics are weighted by stratum (`pop_estrato` / labeled rows), so they refer
#' to the population of shared contacts and not to the sample mix.
#'
#' @param labeled_csv Labeled copy of the sample written by
#'   [rfb_sample_shared_contacts()], with `rotulo_manual` equal to
#'   `contador_terceiro`, `grupo`, `familiar` or `incerto`. Blank and `incerto`
#'   rows are excluded.
#' @param thresholds Integer vector of `n_raizes_total` cutoffs to compare.
#' @param key_csv Answer key; defaults to `<labeled_csv>_chave.csv`.
#'
#' @return Named list with `n_labeled`, `cobertura` (population share of the
#'   strata that have at least one label), `by_origin` (precision, recall, F1
#'   and FPR of `tipo_compartilhamento == 'terceiro_provavel'`) and
#'   `by_threshold` (the same for `n_raizes_total >= cutoff`). `n` counts
#'   labeled rows.
#' @export
rfb_eval_contact_labels <- function(labeled_csv,
                                    thresholds = c(5L, 10L, 15L, 20L, 30L),
                                    key_csv = rfb_label_key_path(labeled_csv)) {
  lab <- .rfb_ler_rotulos(labeled_csv, key_csv)
  df <- lab$df
  calc_metrics <- function(idx, pred) .rfb_metricas_ponderadas(lab$y[idx], pred[idx], lab$w[idx])

  pred_third <- df$tipo_compartilhamento == "terceiro_provavel"
  origins <- c("ALL", sort(unique(as.character(df$origem_socio))))
  by_origin <- do.call(rbind, lapply(origins, function(orig) {
    idx <- if (orig == "ALL") seq_len(nrow(df)) else which(df$origem_socio == orig)
    cbind(data.frame(origem_socio = orig, stringsAsFactors = FALSE), calc_metrics(idx, pred_third))
  }))
  rownames(by_origin) <- NULL

  by_threshold <- do.call(rbind, lapply(as.integer(thresholds), function(th) {
    pred <- as.integer(df$n_raizes_total) >= th
    cbind(data.frame(threshold = th), calc_metrics(seq_len(nrow(df)), pred))
  }))
  rownames(by_threshold) <- NULL

  list(
    n_labeled = nrow(df),
    cobertura = lab$cobertura,
    by_origin = by_origin,
    by_threshold = by_threshold
  )
}
