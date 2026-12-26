#' Built-in allowlist of legitimate major email providers
RFB_EMAIL_ALLOWLIST <- c(
  "gmail.com", "hotmail.com", "outlook.com", "yahoo.com", "yahoo.com.br",
  "uol.com.br", "bol.com.br", "terra.com.br", "ig.com.br", "globo.com",
  "live.com", "icloud.com", "protonmail.com", "proton.me", "msn.com",
  "oi.com.br", "r7.com", "zipmail.com.br"
)

#' Built-in role-based email prefixes (including common Brazilian terms)
RFB_ROLE_BASED_BUILTIN <- c(
  "contato", "financeiro", "fiscal", "contabilidade", "admin", "sac",
  "vendas", "rh", "dp", "juridico", "noreply", "no-reply", "suporte",
  "info", "comercial", "atendimento", "faturamento", "cobranca", "compras",
  "diretoria", "gerencia", "secretaria", "escritorio", "cadastro", "nfe",
  "nfse", "xml"
)

#' Built-in fallback disposable domains for offline/CI runs
RFB_DISPOSABLE_BUILTIN <- c(
  "mailinator.com", "guerrillamail.com", "10minutemail.com", "yopmail.com",
  "tempmail.com", "throwawaymail.com", "trashmail.com"
)

#' Parse Plain-Text Domain or Prefix Lists
#'
#' @param lines Character vector of raw lines.
#'
#' @return Lowercase unique non-empty character vector excluding comments.
#' @keywords internal
rfb_parse_wordlist <- function(lines) {
  x <- tolower(trimws(as.character(lines)))
  x <- x[!is.na(x) & nzchar(x) & !startsWith(x, "#")]
  unique(x)
}

#' Fetch Open-Source Disposable and Role-Based Email Lists with Local Caching
#'
#' @param cache_dir Optional directory to cache downloaded lists.
#' @param ttl_days Cache TTL in days (default `30`).
#' @param offline Logical; skip network downloads and use built-in fallback lists?
#'
#' @return Named list with character vectors `disposable`, `role_based`, and
#'   `allowlist`.
#' @export
rfb_fetch_email_lists <- function(cache_dir = NULL,
                                  ttl_days = 30,
                                  offline = FALSE) {
  fetch_or_cache <- function(url, fname, fallback) {
    if (isTRUE(offline)) {
      return(unique(fallback))
    }
    cache_file <- if (!is.null(cache_dir) && nzchar(cache_dir)) {
      fs::dir_create(cache_dir, recurse = TRUE)
      file.path(cache_dir, fname)
    } else {
      NULL
    }

    if (!is.null(cache_file) && file.exists(cache_file)) {
      age_days <- as.numeric(difftime(Sys.time(), file.info(cache_file)$mtime, units = "days"))
      if (!is.na(age_days) && age_days <= ttl_days) {
        return(unique(c(fallback, rfb_parse_wordlist(readLines(cache_file, warn = FALSE, encoding = "UTF-8")))))
      }
    }

    lines <- tryCatch(
      {
        resp <- httr2::request(url) |>
          httr2::req_retry(max_tries = 3L) |>
          httr2::req_timeout(seconds = 30) |>
          httr2::req_perform()
        strsplit(httr2::resp_body_string(resp, encoding = "UTF-8"), "\r?\n")[[1L]]
      },
      error = function(e) {
        cli::cli_warn("Could not fetch email list {.url {url}}: {conditionMessage(e)}. Using fallback.")
        NULL
      }
    )

    if (!is.null(lines) && length(lines) > 0L) {
      cleaned <- rfb_parse_wordlist(lines)
      if (!is.null(cache_file)) {
        writeLines(cleaned, cache_file, useBytes = TRUE)
      }
      return(unique(c(fallback, cleaned)))
    }
    unique(fallback)
  }

  disp_url <- "https://raw.githubusercontent.com/disposable-email-domains/disposable-email-domains/main/disposable_email_blocklist.conf"
  role_url <- "https://raw.githubusercontent.com/mbalatsko/role-based-email-addresses-list/master/list.txt"

  list(
    disposable = fetch_or_cache(disp_url, "disposable_domains.txt", RFB_DISPOSABLE_BUILTIN),
    role_based = fetch_or_cache(role_url, "role_based_prefixes.txt", RFB_ROLE_BASED_BUILTIN),
    allowlist = RFB_EMAIL_ALLOWLIST
  )
}

#' Check Domains Hierarchically Against a Disposable Blocklist
#'
#' Matches exact domains and any parent suffix (e.g., `sub.mailinator.com`
#' matches `mailinator.com`) while honoring `allowlist`.
#'
#' @param domains Lowercase character vector of domains.
#' @param disposable_domains Lowercase disposable blocklist vector.
#' @param allowlist Lowercase allowlist vector.
#'
#' @return Logical vector of the same length as `domains`.
#' @keywords internal
rfb_is_disposable_domain <- function(domains,
                                     disposable_domains = character(),
                                     allowlist = RFB_EMAIL_ALLOWLIST) {
  n <- length(domains)
  if (n == 0L || length(disposable_domains) == 0L) {
    return(rep(FALSE, n))
  }
  dom <- tolower(trimws(as.character(domains)))
  is_allowed <- !is.na(dom) & (dom %in% tolower(allowlist))
  disp_env <- new.env(hash = TRUE, parent = emptyenv(), size = length(disposable_domains))
  for (d in unique(tolower(disposable_domains))) {
    assign(d, TRUE, envir = disp_env)
  }

  res <- rep(FALSE, n)
  check_idx <- which(!is.na(dom) & nzchar(dom) & !is_allowed)
  for (i in check_idx) {
    cand <- dom[i]
    repeat {
      if (exists(cand, envir = disp_env, inherits = FALSE)) {
        res[i] <- TRUE
        break
      }
      dot_pos <- regexpr(".", cand, fixed = TRUE)[[1L]]
      if (dot_pos < 0L) break
      cand <- substr(cand, dot_pos + 1L, nchar(cand))
      if (!grepl(".", cand, fixed = TRUE)) break
    }
  }
  res
}

#' Validate Unique Email Domains via `{punycoder}`, Blocklists, and Cached DNS
#'
#' @param domains Character vector of email domains.
#' @param cache_path Optional Parquet cache file path (ZSTD compressed).
#' @param ttl_days Cache TTL in days (default `30`).
#' @param dns_check Logical; run parallel DoH MX validation on uncached valid domains?
#' @param dns_workers Integer max concurrent HTTP requests for DoH MX checks (default `64L`).
#' @param disposable_domains Character vector of disposable domains.
#' @param allowlist Character vector of allowlisted legitimate providers.
#' @param dns_batch_size Integer batch size for incremental cache flushing (default `1000L`).
#' @param doh_url DNS-over-HTTPS JSON endpoint URL.
#' @param write_cache Logical; persist newly checked entries back to `cache_path`?
#'   Set `FALSE` to passively reuse cached `dns_ok` values without modifying the cache.
#'
#' @return Data frame with `email_domain`, `punycode_ok`, `dns_ok`,
#'   `is_disposable`, `email_dominio_valido`, and `checked_at`.
#' @export
rfb_validate_email_domains <- function(domains,
                                       cache_path = NULL,
                                       ttl_days = 30,
                                       dns_check = TRUE,
                                       dns_workers = 64L,
                                       disposable_domains = character(),
                                       allowlist = RFB_EMAIL_ALLOWLIST,
                                       dns_batch_size = 1000L,
                                       doh_url = "https://cloudflare-dns.com/dns-query",
                                       write_cache = TRUE) {
  doms <- unique(tolower(trimws(as.character(domains))))
  doms <- doms[!is.na(doms) & nzchar(doms)]
  if (length(doms) == 0L) {
    return(data.frame(
      email_domain = character(),
      punycode_ok = logical(),
      dns_ok = logical(),
      is_disposable = logical(),
      email_dominio_valido = logical(),
      checked_at = as.POSIXct(character(), tz = "UTC"),
      stringsAsFactors = FALSE
    ))
  }

  now_utc <- as.POSIXct(Sys.time(), tz = "UTC")
  cached_fresh <- NULL
  cached_all_fresh <- NULL

  if (!is.null(cache_path) && file.exists(cache_path)) {
    raw_cache <- as.data.frame(arrow::read_parquet(cache_path), stringsAsFactors = FALSE)
    if (nrow(raw_cache) > 0L && "checked_at" %in% names(raw_cache)) {
      age_days <- as.numeric(difftime(now_utc, as.POSIXct(raw_cache$checked_at, tz = "UTC"), units = "days"))
      keep_fresh <- !is.na(age_days) & age_days <= ttl_days
      # If dns_check is requested, do not treat cached dns_ok = NA entries as fresh
      if (isTRUE(dns_check) && "dns_ok" %in% names(raw_cache)) {
        keep_fresh <- keep_fresh & !is.na(raw_cache$dns_ok)
      }
      cached_all_fresh <- raw_cache[keep_fresh, , drop = FALSE]
      cached_fresh <- cached_all_fresh[cached_all_fresh$email_domain %in% doms, , drop = FALSE]
    }
  }

  already <- if (!is.null(cached_fresh)) cached_fresh$email_domain else character()
  to_check <- setdiff(doms, already)

  cols <- c("email_domain", "punycode_ok", "dns_ok", "is_disposable", "email_dominio_valido", "checked_at")
  flush_cache <- function(rows_df) {
    if (!isTRUE(write_cache) || is.null(cache_path) || !nzchar(cache_path) || is.null(rows_df) || nrow(rows_df) == 0L) {
      return(invisible(NULL))
    }
    fs::dir_create(dirname(cache_path), recurse = TRUE)
    full_cache <- if (!is.null(cached_all_fresh) && nrow(cached_all_fresh) > 0L) {
      keep_prev <- cached_all_fresh[!(cached_all_fresh$email_domain %in% rows_df$email_domain), cols, drop = FALSE]
      rbind(keep_prev, rows_df[, cols, drop = FALSE])
    } else {
      rows_df[, cols, drop = FALSE]
    }
    rownames(full_cache) <- NULL
    arrow::write_parquet(full_cache, cache_path, compression = "zstd")
    invisible(NULL)
  }

  new_df <- NULL
  if (length(to_check) > 0L) {
    puny_raw <- tryCatch(punycoder::validate_domain(to_check), error = function(e) NULL)
    puny_vec <- if (is.list(puny_raw) && "valid" %in% names(puny_raw)) puny_raw$valid else if (is.logical(puny_raw)) puny_raw else rep(FALSE, length(to_check))
    puny_ok <- !is.na(puny_vec) & as.logical(puny_vec)
    is_disp <- rfb_is_disposable_domain(to_check, disposable_domains = disposable_domains, allowlist = allowlist)

    dns_ok <- rep(NA, length(to_check))
    if (isTRUE(dns_check)) {
      dns_idx <- which(puny_ok)
      dns_ok[!puny_ok] <- FALSE
      if (length(dns_idx) > 0L) {
        to_dns <- to_check[dns_idx]
        max_active <- max(1L, as.integer(dns_workers))
        batch_size <- max(1L, as.integer(dns_batch_size))
        n_total <- length(to_dns)
        t0 <- proc.time()[["elapsed"]]
        cli::cli_inform(
          "Resolving DoH MX for {format(n_total, big.mark = ',')} uncached domains (max_active={max_active}, batch={batch_size})..."
        )

        # Pre-populate non-punycode rows before incremental batch flushes
        n_batches <- ceiling(n_total / batch_size)
        rate_limited <- FALSE
        for (b in seq_len(n_batches)) {
          s_idx <- ((b - 1L) * batch_size + 1L):min(b * batch_size, n_total)
          batch_doms <- to_dns[s_idx]
          reqs <- lapply(batch_doms, function(d) {
            httr2::request(paste0(doh_url, "?name=", utils::URLencode(d, reserved = TRUE), "&type=MX")) |>
              httr2::req_headers(Accept = "application/dns-json") |>
              httr2::req_timeout(3)
          })
          resps <- httr2::req_perform_parallel(
            reqs,
            on_error = "continue",
            progress = FALSE,
            max_active = max_active
          )

          n_429 <- 0L
          batch_ok <- vapply(resps, function(r) {
            if (inherits(r, "error")) {
              if (grepl("429", conditionMessage(r), fixed = TRUE)) n_429 <<- n_429 + 1L
              return(FALSE)
            }
            st <- httr2::resp_status(r)
            if (st == 429L) {
              n_429 <<- n_429 + 1L
              return(FALSE)
            }
            if (st != 200L) return(FALSE)
            j <- tryCatch(jsonlite::fromJSON(httr2::resp_body_string(r)), error = function(e) NULL)
            is.list(j) && identical(j$Status, 0L) && !is.null(j$Answer) && length(j$Answer) > 0L
          }, logical(1), USE.NAMES = FALSE)

          if (n_429 > 0L) {
            rate_limited <- TRUE
            cli::cli_warn("DoH batch {b}/{n_batches} hit {n_429} HTTP 429 response(s).")
          }
          dns_ok[dns_idx[s_idx]] <- batch_ok

          if (b %% 5L == 0L || b == n_batches) {
            done_n <- max(s_idx)
            valid_so_far <- sum(dns_ok[dns_idx[seq_len(done_n)]], na.rm = TRUE)
            elapsed_b <- round(proc.time()[["elapsed"]] - t0, 1)
            cli::cli_inform(
              "DoH MX progress: {format(done_n, big.mark = ',')}/{format(n_total, big.mark = ',')} ({valid_so_far} valid, {elapsed_b}s)"
            )
            # Incremental cache flush of all checked entries so far
            done_mask <- !is.na(dns_ok)
            partial_df <- data.frame(
              email_domain = to_check[done_mask],
              punycode_ok = puny_ok[done_mask],
              dns_ok = as.logical(dns_ok[done_mask]),
              is_disposable = is_disp[done_mask],
              email_dominio_valido = puny_ok[done_mask] & as.logical(dns_ok[done_mask]) & !is_disp[done_mask],
              checked_at = rep(now_utc, sum(done_mask)),
              stringsAsFactors = FALSE
            )
            flush_cache(partial_df)
          }
          if (rate_limited) {
            cli::cli_abort("DoH endpoint returned HTTP 429 rate-limit responses; partial progress flushed to cache.")
          }
        }
        elapsed <- round(proc.time()[["elapsed"]] - t0, 1)
        cli::cli_inform(
          "DoH MX check complete in {elapsed}s: {sum(dns_ok[dns_idx])}/{n_total} valid MX."
        )
      }
    }

    valid_dom <- puny_ok & (is.na(dns_ok) | as.logical(dns_ok)) & !is_disp
    new_df <- data.frame(
      email_domain = to_check,
      punycode_ok = puny_ok,
      dns_ok = as.logical(dns_ok),
      is_disposable = is_disp,
      email_dominio_valido = valid_dom,
      checked_at = rep(now_utc, length(to_check)),
      stringsAsFactors = FALSE
    )
  }

  flush_cache(new_df)

  out <- if (!is.null(cached_fresh) && !is.null(new_df)) {
    rbind(cached_fresh[, cols, drop = FALSE], new_df[, cols, drop = FALSE])
  } else if (!is.null(new_df)) {
    new_df[, cols, drop = FALSE]
  } else {
    cached_fresh[, cols, drop = FALSE]
  }
  rownames(out) <- NULL
  out
}

#' Build Silver Email Table with Lexical, Heuristic, Blocklist, and DNS Signals
#'
#' @param bronze_dir Root Bronze directory.
#' @param silver_dir Root Silver output directory.
#' @param con Active DuckDB connection from [rfb_duckdb_connect()].
#' @param ufs Optional character vector of UFs, or `"ALL"` / `NULL`.
#' @param cache_dir Optional cache directory for blocklists and domain DNS Parquet cache.
#' @param accountant_threshold Minimum distinct CNPJ roots sharing an email to
#'   flag `is_provavel_contador` (default `10L`, calibrated on `n = 260` sample).
#' @param dns_check Logical; perform async DoH MX validation on unique domains?
#' @param dns_workers Integer max concurrent HTTP requests for DoH MX checks.
#' @param dns_min_estab Integer minimum establishments sharing a domain to
#'   trigger remote DoH MX lookup (default `1L`). Domains below this threshold
#'   still undergo `{punycoder}` and disposable blocklist checks (`dns_ok = NA`).
#' @param offline Logical; skip downloading remote blocklists?
#'
#' @return Named list of email funnel summary metrics, carrying
#'   `attr(., "metrics_path")`.
#' @export
rfb_silver_emails <- function(bronze_dir,
                              silver_dir,
                              con,
                              ufs = NULL,
                              cache_dir = NULL,
                              accountant_threshold = 10L,
                              dns_check = TRUE,
                              dns_workers = 64L,
                              dns_min_estab = 1L,
                              offline = FALSE) {
  t0 <- proc.time()[["elapsed"]]
  accountant_threshold <- as.integer(accountant_threshold)
  dns_min_estab <- max(1L, as.integer(dns_min_estab))
  src_sql <- rfb_estab_parquet_sql(bronze_dir, ufs = ufs)
  e_sql <- rfb_clean_email_sql("correio_eletronico")

  DBI::dbExecute(con, sprintf(
    "CREATE OR REPLACE TEMP TABLE tmp_email_norm AS
     SELECT
       cnpj,
       cnpj_basico,
       uf,
       situacao_cadastral,
       correio_eletronico AS email_raw,
       %s AS email_norm,
       %s AS email_domain,
       %s AS email_sintaxe_ok
     FROM %s",
    e_sql$email_norm, e_sql$email_domain, e_sql$email_sintaxe_ok, src_sql
  ))
  on.exit({
    try(DBI::dbExecute(con, "DROP TABLE IF EXISTS tmp_email_norm"), silent = TRUE)
    try(DBI::dbExecute(con, "DROP TABLE IF EXISTS tmp_email_counts"), silent = TRUE)
    try(DBI::dbExecute(con, "DROP TABLE IF EXISTS tmp_email_domains"), silent = TRUE)
    try(DBI::dbExecute(con, "DROP TABLE IF EXISTS tmp_role_prefixes"), silent = TRUE)
  }, add = TRUE)

  DBI::dbExecute(con, "
    CREATE OR REPLACE TEMP TABLE tmp_email_counts AS
    SELECT email_norm, COUNT(DISTINCT cnpj_basico)::INTEGER AS n_raizes_por_email
    FROM tmp_email_norm
    WHERE email_norm IS NOT NULL
    GROUP BY email_norm
  ")

  dom_counts <- DBI::dbGetQuery(con, "
    SELECT email_domain, COUNT(*)::DOUBLE AS n_estab
    FROM tmp_email_norm
    WHERE email_sintaxe_ok AND email_domain IS NOT NULL
    GROUP BY email_domain
  ")
  uniq_doms <- dom_counts$email_domain

  lists <- rfb_fetch_email_lists(cache_dir = cache_dir, offline = offline)
  dom_cache_path <- if (!is.null(cache_dir) && nzchar(cache_dir)) {
    file.path(cache_dir, "email_domains.parquet")
  } else {
    NULL
  }

  if (isTRUE(dns_check) && dns_min_estab > 1L) {
    head_doms <- dom_counts$email_domain[dom_counts$n_estab >= dns_min_estab]
    tail_doms <- dom_counts$email_domain[dom_counts$n_estab < dns_min_estab]
    cli::cli_inform(
      "Domain DNS threshold n >= {dns_min_estab}: {format(length(head_doms), big.mark = ',')} DoH MX targets, {format(length(tail_doms), big.mark = ',')} tail domains (punycoder + blocklist only)."
    )
    dom_head <- rfb_validate_email_domains(
      domains = head_doms,
      cache_path = dom_cache_path,
      dns_check = TRUE,
      dns_workers = dns_workers,
      disposable_domains = lists$disposable,
      allowlist = lists$allowlist
    )
    dom_tail <- rfb_validate_email_domains(
      domains = tail_doms,
      cache_path = dom_cache_path,
      dns_check = FALSE,
      disposable_domains = lists$disposable,
      allowlist = lists$allowlist,
      write_cache = FALSE
    )
    dom_df <- rbind(dom_head, dom_tail)
  } else {
    dom_df <- rfb_validate_email_domains(
      domains = uniq_doms,
      cache_path = dom_cache_path,
      dns_check = dns_check,
      dns_workers = dns_workers,
      disposable_domains = lists$disposable,
      allowlist = lists$allowlist
    )
  }

  DBI::dbWriteTable(
    con, "tmp_email_domains",
    dom_df[, c("email_domain", "punycode_ok", "dns_ok", "is_disposable", "email_dominio_valido"), drop = FALSE],
    temporary = TRUE, overwrite = TRUE
  )
  DBI::dbWriteTable(
    con, "tmp_role_prefixes",
    data.frame(email_local = unique(lists$role_based), stringsAsFactors = FALSE),
    temporary = TRUE, overwrite = TRUE
  )

  out_dir <- file.path(silver_dir, "emails")
  fs::dir_create(out_dir, recurse = TRUE)
  # Clean target partitions before rewriting so reruns stay exact
  if (!is.null(ufs) && !identical(toupper(ufs), "ALL")) {
    for (u in unique(toupper(trimws(as.character(ufs))))) {
      pdir <- file.path(out_dir, paste0("uf=", u))
      if (dir.exists(pdir)) unlink(pdir, recursive = TRUE)
    }
  } else {
    existing_parts <- list.dirs(out_dir, recursive = FALSE, full.names = TRUE)
    if (length(existing_parts) > 0L) unlink(existing_parts, recursive = TRUE)
  }

  out_norm <- normalizePath(out_dir, winslash = "/", mustWork = TRUE)
  out_sql <- gsub("'", "''", out_norm, fixed = TRUE)

  copy_sql <- sprintf(
    "COPY (
       SELECT
         n.cnpj,
         n.cnpj_basico,
         n.uf,
         n.situacao_cadastral,
         n.email_raw,
         n.email_norm,
         n.email_domain,
         n.email_sintaxe_ok,
         d.punycode_ok,
         d.dns_ok,
         COALESCE(d.is_disposable, FALSE) AS is_disposable,
         COALESCE(d.email_dominio_valido, FALSE) AS email_dominio_valido,
         (r.email_local IS NOT NULL) AS is_role_based,
         COALESCE(c.n_raizes_por_email, 0) AS n_raizes_por_email,
         (COALESCE(c.n_raizes_por_email, 0) >= %d) AS is_provavel_contador,
         (COALESCE(c.n_raizes_por_email, 0) >= 2 AND COALESCE(c.n_raizes_por_email, 0) < %d) AS is_zona_cinzenta
       FROM tmp_email_norm n
       LEFT JOIN tmp_email_counts c ON n.email_norm = c.email_norm
       LEFT JOIN tmp_email_domains d ON n.email_domain = d.email_domain
       LEFT JOIN tmp_role_prefixes r ON split_part(n.email_norm, '@', 1) = r.email_local
     ) TO '%s' (FORMAT PARQUET, COMPRESSION ZSTD, PARTITION_BY (uf), OVERWRITE_OR_IGNORE true)",
    accountant_threshold, accountant_threshold, out_sql
  )
  DBI::dbExecute(con, copy_sql)

  out_glob <- rfb_estab_parquet_sql(silver_dir, ufs = ufs, subdir = "emails")
  metrics_row <- DBI::dbGetQuery(con, sprintf("
    SELECT
      COUNT(*)::DOUBLE AS n_rows,
      COUNT(*) FILTER (WHERE email_norm IS NOT NULL)::DOUBLE AS n_with_email,
      COUNT(*) FILTER (WHERE email_sintaxe_ok)::DOUBLE AS n_sintaxe_ok,
      COUNT(*) FILTER (WHERE email_dominio_valido)::DOUBLE AS n_dominio_valido,
      COUNT(*) FILTER (WHERE is_disposable)::DOUBLE AS n_disposable,
      COUNT(*) FILTER (WHERE is_role_based)::DOUBLE AS n_role_based,
      COUNT(*) FILTER (WHERE is_provavel_contador)::DOUBLE AS n_provavel_contador,
      COUNT(*) FILTER (WHERE is_zona_cinzenta)::DOUBLE AS n_zona_cinzenta
    FROM %s
  ", out_glob))

  elapsed <- round(proc.time()[["elapsed"]] - t0, 2)
  metrics <- list(
    generated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    ufs = if (is.null(ufs)) "ALL" else as.character(ufs),
    accountant_threshold = accountant_threshold,
    dns_check = isTRUE(dns_check),
    dns_min_estab = dns_min_estab,
    elapsed_sec = elapsed,
    n_rows = metrics_row$n_rows[[1L]],
    n_with_email = metrics_row$n_with_email[[1L]],
    n_unique_domains = length(uniq_doms),
    n_sintaxe_ok = metrics_row$n_sintaxe_ok[[1L]],
    n_dominio_valido = metrics_row$n_dominio_valido[[1L]],
    n_disposable = metrics_row$n_disposable[[1L]],
    n_role_based = metrics_row$n_role_based[[1L]],
    n_provavel_contador = metrics_row$n_provavel_contador[[1L]],
    n_zona_cinzenta = metrics_row$n_zona_cinzenta[[1L]],
    pct_provavel_contador = if (metrics_row$n_with_email[[1L]] > 0) {
      round(100 * metrics_row$n_provavel_contador[[1L]] / metrics_row$n_with_email[[1L]], 2)
    } else {
      0
    },
    output_dir = out_norm
  )

  metrics_path <- file.path(silver_dir, "emails_metrics.json")
  jsonlite::write_json(metrics, metrics_path, auto_unbox = TRUE, pretty = TRUE)
  attr(metrics, "metrics_path") <- normalizePath(metrics_path, winslash = "/", mustWork = FALSE)
  metrics
}
