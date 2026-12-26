# Note (verified 2026-12-25 against competencia 2026-12):
# RFB serves CNPJ open data via Nextcloud public WebDAV using the share token
# below as the HTTP Basic username (empty password). Endpoint, auth scheme, and
# directory layout are upstream-managed and subject to change by Receita Federal.

#' Default RFB Nextcloud public WebDAV endpoint
RFB_WEBDAV_BASE_URL <- "https://arquivos.receitafederal.gov.br/public.php/webdav/"

#' Default RFB public share token (used as HTTP Basic auth username with empty password)
RFB_WEBDAV_TOKEN <- "YggdBLfdninEJX9"

#' Parse Available Competencias from a WebDAV PROPFIND XML Response
#'
#' Extracts folder names matching `YYYY-MM` and ignores non-competencia entries
#' such as `cnpj.tar.gz`.
#'
#' @param xml_text Character scalar containing WebDAV XML.
#'
#' @return Sorted unique character vector of `YYYY-MM` competencia identifiers.
#' @keywords internal
rfb_parse_webdav_competencias <- function(xml_text) {
  doc <- xml2::read_xml(xml_text)
  ns <- c(d = "DAV:")
  hrefs <- xml2::xml_text(xml2::xml_find_all(doc, ".//d:response/d:href", ns = ns))
  if (length(hrefs) == 0L) {
    return(character())
  }
  decoded <- utils::URLdecode(hrefs)
  # Only consider trailing directory segments matching YYYY-MM
  trimmed <- sub("/+$", "", decoded)
  segs <- basename(trimmed)
  comps <- unique(segs[grepl("^\\d{4}-\\d{2}$", segs)])
  sort(comps)
}

#' Classify an RFB ZIP Filename into Its Logical Group
#'
#' @param filename Character vector of filenames.
#'
#' @return Character vector of group names.
#' @keywords internal
rfb_classify_file_group <- function(filename) {
  base <- basename(as.character(filename))
  out <- rep("outros", length(base))
  out[grepl("^Empresas", base, ignore.case = TRUE)] <- "empresas"
  out[grepl("^Estabelecimentos", base, ignore.case = TRUE)] <- "estabelecimentos"
  out[grepl("^Socios", base, ignore.case = TRUE)] <- "socios"
  out[grepl("^Simples", base, ignore.case = TRUE)] <- "simples"
  out[grepl(
    "^(Cnaes|Motivos|Municipios|Naturezas|Paises|Qualificacoes)",
    base,
    ignore.case = TRUE
  )] <- "auxiliares"
  out
}

#' Parse File Metadata from a Competencia WebDAV PROPFIND XML Response
#'
#' @param xml_text Character scalar containing WebDAV XML.
#' @param competencia Competencia folder name (`YYYY-MM`).
#' @param base_url Base WebDAV URL ending in `/`.
#'
#' @return A `data.frame` sorted by `filename`.
#' @keywords internal
rfb_parse_webdav_files <- function(xml_text, competencia, base_url = RFB_WEBDAV_BASE_URL) {
  doc <- xml2::read_xml(xml_text)
  ns <- c(d = "DAV:")
  nodes <- xml2::xml_find_all(doc, ".//d:response", ns = ns)

  base_url <- paste0(sub("/+$", "", base_url), "/")
  rows <- vector("list", length(nodes))
  n_keep <- 0L

  for (node in nodes) {
    # Skip collections (directories)
    is_col <- length(xml2::xml_find_all(node, ".//d:resourcetype/d:collection", ns = ns)) > 0L
    if (is_col) next

    href <- xml2::xml_text(xml2::xml_find_first(node, ".//d:href", ns = ns))
    if (is.na(href) || !nzchar(href)) next

    filename <- basename(utils::URLdecode(href))
    if (!grepl("\\.zip$", filename, ignore.case = TRUE)) next

    len_txt <- xml2::xml_text(xml2::xml_find_first(node, ".//d:getcontentlength", ns = ns))
    etag_txt <- xml2::xml_text(xml2::xml_find_first(node, ".//d:getetag", ns = ns))
    mod_txt <- xml2::xml_text(xml2::xml_find_first(node, ".//d:getlastmodified", ns = ns))

    etag_clean <- if (!is.na(etag_txt)) gsub('^"|"$', "", trimws(etag_txt)) else NA_character_
    size_num <- if (!is.na(len_txt) && nzchar(len_txt)) suppressWarnings(as.numeric(len_txt)) else NA_real_

    n_keep <- n_keep + 1L
    rows[[n_keep]] <- data.frame(
      competencia = competencia,
      filename = filename,
      group = rfb_classify_file_group(filename),
      url = paste0(base_url, competencia, "/", utils::URLencode(filename, reserved = TRUE)),
      size_bytes = size_num,
      etag = etag_clean,
      last_modified = if (!is.na(mod_txt)) trimws(mod_txt) else NA_character_,
      stringsAsFactors = FALSE
    )
  }

  if (n_keep == 0L) {
    return(data.frame(
      competencia = character(),
      filename = character(),
      group = character(),
      url = character(),
      size_bytes = numeric(),
      etag = character(),
      last_modified = character(),
      stringsAsFactors = FALSE
    ))
  }

  out <- do.call(rbind, rows[seq_len(n_keep)])
  out <- out[order(out$filename), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Perform a WebDAV PROPFIND Request
#'
#' @param url Target WebDAV URL.
#' @param token Public share token for HTTP Basic auth.
#'
#' @return Character scalar response body.
#' @keywords internal
rfb_webdav_propfind <- function(url, token = RFB_WEBDAV_TOKEN) {
  req <- httr2::request(url) |>
    httr2::req_method("PROPFIND") |>
    httr2::req_headers(Depth = "1") |>
    httr2::req_auth_basic(username = token, password = "") |>
    httr2::req_retry(max_tries = 3L) |>
    httr2::req_timeout(seconds = 60)

  resp <- httr2::req_perform(req)
  httr2::resp_body_string(resp, encoding = "UTF-8")
}

#' List Available RFB CNPJ Competencias via WebDAV
#'
#' @param base_url Base RFB WebDAV URL.
#' @param token Public share token for Basic authentication.
#'
#' @return Sorted character vector of `YYYY-MM` competencias.
#' @export
rfb_webdav_list_competencias <- function(base_url = RFB_WEBDAV_BASE_URL,
                                         token = RFB_WEBDAV_TOKEN) {
  url <- paste0(sub("/+$", "", base_url), "/")
  xml_text <- rfb_webdav_propfind(url, token = token)
  rfb_parse_webdav_competencias(xml_text)
}

#' Resolve a Competencia String (`"latest"` or `"YYYY-MM"`)
#'
#' @param competencia Competencia string or `"latest"`.
#' @param base_url Base RFB WebDAV URL.
#' @param token Public share token for Basic authentication.
#'
#' @return Character scalar `YYYY-MM`.
#' @export
rfb_webdav_resolve_competencia <- function(competencia = "latest",
                                           base_url = RFB_WEBDAV_BASE_URL,
                                           token = RFB_WEBDAV_TOKEN) {
  comps <- rfb_webdav_list_competencias(base_url = base_url, token = token)
  if (length(comps) == 0L) {
    cli::cli_abort("No competencias found at {.url {base_url}}.")
  }
  if (is.null(competencia) || !nzchar(competencia) || identical(competencia, "latest")) {
    return(max(comps))
  }
  if (!competencia %in% comps) {
    cli::cli_abort(
      "Competencia {.val {competencia}} not found on WebDAV. Latest available: {.val {max(comps)}}."
    )
  }
  competencia
}

#' List ZIP Files Inside an RFB Competencia Folder
#'
#' @param competencia Competencia string (`YYYY-MM`) or `"latest"`.
#' @param base_url Base RFB WebDAV URL.
#' @param token Public share token for Basic authentication.
#'
#' @return A `data.frame` with columns `competencia`, `filename`, `group`,
#'   `url`, `size_bytes`, `etag`, and `last_modified`.
#' @export
rfb_webdav_list_files <- function(competencia = "latest",
                                  base_url = RFB_WEBDAV_BASE_URL,
                                  token = RFB_WEBDAV_TOKEN) {
  base_norm <- paste0(sub("/+$", "", base_url), "/")
  comp <- rfb_webdav_resolve_competencia(
    competencia = competencia,
    base_url = base_norm,
    token = token
  )
  url <- paste0(base_norm, comp, "/")
  xml_text <- rfb_webdav_propfind(url, token = token)
  rfb_parse_webdav_files(xml_text, competencia = comp, base_url = base_norm)
}

#' Quote a Shell Argument Safely on Windows/Unix for `system2`
#'
#' @param x Character scalar.
#'
#' @return Quoted character scalar when needed.
#' @keywords internal
rfb_quote_arg <- function(x) {
  if (.Platform$OS.type == "windows") {
    shQuote(x, type = "cmd")
  } else {
    shQuote(x)
  }
}

#' Compute Streaming SHA-256 Digest for a File
#'
#' @param path File path.
#'
#' @return Lowercase hex SHA-256 string.
#' @keywords internal
rfb_file_sha256 <- function(path) {
  con <- file(path, open = "rb")
  on.exit(close(con), add = TRUE)
  as.character(openssl::sha256(con))
}

#' Download RFB ZIP Files Resumably and Write a Manifest
#'
#' Uses system `curl` (`-C -`) for reliable resumable downloads of multi-GB
#' archives with automatic retries, falling back to `httr2` if `curl` is not
#' on `PATH`. Merges entries into `<dest_dir>/manifest.json` so subset
#' downloads preserve previously recorded metadata.
#'
#' @param files_df Data frame returned by [rfb_webdav_list_files()].
#' @param dest_dir Destination directory for ZIP files and `manifest.json`.
#' @param token Public share token for Basic authentication.
#' @param groups Optional character vector of groups to download.
#' @param filenames Optional character vector of specific filenames to download.
#' @param compute_sha256 Logical; compute streaming SHA-256 hashes?
#' @param overwrite Logical; re-download even if local file matches `size_bytes`?
#' @param max_concurrent Integer; max parallel downloads via `curl -Z`
#'   (default `6L`). Set to `1L` for sequential downloads.
#'
#' @return Data frame of processed files with `local_path`, `local_size_bytes`,
#'   and `sha256`, carrying `attr(., "manifest_path")`.
#' @export
rfb_webdav_download <- function(files_df,
                                dest_dir,
                                token = RFB_WEBDAV_TOKEN,
                                groups = NULL,
                                filenames = NULL,
                                compute_sha256 = TRUE,
                                overwrite = FALSE,
                                max_concurrent = 6L) {
  if (!is.data.frame(files_df) || nrow(files_df) == 0L) {
    cli::cli_abort("{.arg files_df} must be a non-empty data frame from {.fn rfb_webdav_list_files}.")
  }
  max_concurrent <- max(1L, as.integer(max_concurrent))

  sel <- files_df
  if (!is.null(groups)) {
    sel <- sel[sel$group %in% groups, , drop = FALSE]
  }
  if (!is.null(filenames)) {
    sel <- sel[sel$filename %in% filenames, , drop = FALSE]
  }
  if (nrow(sel) == 0L) {
    cli::cli_abort("No files matched the requested {.arg groups}/{.arg filenames} filter.")
  }

  fs::dir_create(dest_dir, recurse = TRUE)
  curl_bin <- Sys.which("curl.exe")
  if (!nzchar(curl_bin)) curl_bin <- Sys.which("curl")

  manifest_path <- file.path(dest_dir, "manifest.json")
  prev_manifest_df <- NULL
  if (file.exists(manifest_path)) {
    prev <- tryCatch(jsonlite::read_json(manifest_path, simplifyVector = TRUE), error = function(e) NULL)
    if (is.list(prev) && is.data.frame(prev$files) && nrow(prev$files) > 0L) {
      prev_manifest_df <- prev$files
    }
  }

  n <- nrow(sel)
  local_paths <- file.path(dest_dir, sel$filename)
  part_paths <- paste0(local_paths, ".part")
  local_sizes <- rep(NA_real_, n)
  sha256_vals <- rep(NA_character_, n)
  pending_idx <- integer()

  for (i in seq_len(n)) {
    fname <- sel$filename[[i]]
    expected <- sel$size_bytes[[i]]
    target_path <- local_paths[[i]]
    cur_size <- if (file.exists(target_path)) as.numeric(file.info(target_path)$size) else NA_real_
    already_ok <- !overwrite &&
      !is.na(cur_size) &&
      (is.na(expected) || cur_size == expected)

    if (already_ok) {
      cli::cli_inform("[{i}/{n}] Skipping {.file {fname}} (already verified, {sprintf('%.2f MB', cur_size / 1048576)})")
    } else {
      if (overwrite && file.exists(part_paths[[i]])) {
        unlink(part_paths[[i]])
      }
      pending_idx <- c(pending_idx, i)
    }
  }

  # Download largest files first so Estabelecimentos0.zip starts at t=0
  if (length(pending_idx) > 0L) {
    ord <- order(sel$size_bytes[pending_idx], decreasing = TRUE, na.last = TRUE)
    pending_idx <- pending_idx[ord]
  }

  download_single_clean <- function(idx, resume = FALSE) {
    fname <- sel$filename[[idx]]
    url <- sel$url[[idx]]
    expected <- sel$size_bytes[[idx]]
    part_path <- part_paths[[idx]]
    target_path <- local_paths[[idx]]

    if (!resume && file.exists(part_path)) {
      unlink(part_path)
    }
    if (nzchar(curl_bin)) {
      args <- c(
        "-fSL",
        "--retry", "5",
        "--retry-delay", "5",
        "--speed-limit", "10240",
        "--speed-time", "60",
        if (resume) c("-C", "-"),
        "-u", rfb_quote_arg(paste0(token, ":")),
        "-o", rfb_quote_arg(part_path),
        rfb_quote_arg(url)
      )
      status <- system2(curl_bin, args = args)
      if (status != 0L && resume) {
        cli::cli_warn("curl exited with status {status} for {.file {fname}}; retrying cleanly.")
        unlink(part_path)
        args_clean <- args[!(args %in% c("-C", "-"))]
        status <- system2(curl_bin, args = args_clean)
      }
      if (status != 0L) {
        cli::cli_abort("Failed to download {.file {fname}} (curl exit status {status}).")
      }
    } else {
      req <- httr2::request(url) |>
        httr2::req_auth_basic(username = token, password = "") |>
        httr2::req_retry(max_tries = 5L)
      httr2::req_perform(req, path = part_path)
    }

    part_size <- if (file.exists(part_path)) as.numeric(file.info(part_path)$size) else NA_real_
    if (is.na(part_size) || (!is.na(expected) && part_size != expected)) {
      cli::cli_abort(
        "Size mismatch for {.file {fname}}: expected {expected} bytes, got {part_size} bytes."
      )
    }
    if (file.exists(target_path)) unlink(target_path)
    if (!file.rename(part_path, target_path)) {
      cli::cli_abort("Failed to move {.path {part_path}} to {.path {target_path}}.")
    }
  }

  # Note (verified 2026-12-25 against competencia 2026-12):
  # WebDAV currently throttles per TCP connection (~1.5 MB/s/stream) rather than
  # globally per IP, so max_concurrent = 6L (~8.4 MB/s aggregate) speeds up full
  # ingestion. Adjust down (e.g. 1-3) if RFB changes rate-limiting policies.
  if (length(pending_idx) > 1L && max_concurrent > 1L && nzchar(curl_bin)) {
    total_mb <- sum(sel$size_bytes[pending_idx], na.rm = TRUE) / 1048576
    cli::cli_inform(
      "Downloading {length(pending_idx)} files ({sprintf('%.1f MB', total_mb)}) with max_concurrent={max_concurrent} (largest first)..."
    )
    cfg_path <- tempfile("rfb_curl_", fileext = ".cfg")
    on.exit(unlink(cfg_path), add = TRUE)

    esc_cfg <- function(x) gsub('"', '\\"', gsub("\\\\", "/", as.character(x)), fixed = TRUE)
    blocks <- vapply(pending_idx, function(idx) {
      part_norm <- normalizePath(part_paths[[idx]], winslash = "/", mustWork = FALSE)
      paste(
        sprintf('url = "%s"', esc_cfg(sel$url[[idx]])),
        sprintf('output = "%s"', esc_cfg(part_norm)),
        sprintf('user = "%s:"', esc_cfg(token)),
        'continue-at = "-"',
        "fail",
        "show-error",
        "location",
        "retry = 5",
        "retry-delay = 5",
        "speed-limit = 10240",
        "speed-time = 60",
        sep = "\n"
      )
    }, character(1))
    writeLines(paste(blocks, collapse = "\nnext\n"), cfg_path, useBytes = TRUE)

    status <- system2(
      curl_bin,
      args = c(
        "-Z",
        "--parallel-max", as.character(max_concurrent),
        "--parallel-immediate",
        "-K", rfb_quote_arg(cfg_path)
      )
    )
    if (status != 0L) {
      cli::cli_warn("curl -Z exited with status {status}; verifying and retrying any incomplete files individually.")
    }

    for (idx in pending_idx) {
      fname <- sel$filename[[idx]]
      expected <- sel$size_bytes[[idx]]
      part_path <- part_paths[[idx]]
      target_path <- local_paths[[idx]]
      part_size <- if (file.exists(part_path)) as.numeric(file.info(part_path)$size) else NA_real_

      if (!is.na(part_size) && (is.na(expected) || part_size == expected)) {
        if (file.exists(target_path)) unlink(target_path)
        if (!file.rename(part_path, target_path)) {
          cli::cli_abort("Failed to move {.path {part_path}} to {.path {target_path}}.")
        }
      } else {
        cli::cli_inform("Retrying incomplete file {.file {fname}} cleanly...")
        download_single_clean(idx, resume = FALSE)
      }
    }
  } else if (length(pending_idx) > 0L) {
    for (k in seq_along(pending_idx)) {
      idx <- pending_idx[[k]]
      cli::cli_inform(
        "[{k}/{length(pending_idx)}] Downloading {.file {sel$filename[[idx]]}} ({sprintf('%.2f MB', sel$size_bytes[[idx]] / 1048576)})..."
      )
      download_single_clean(idx, resume = TRUE)
    }
  }

  for (i in seq_len(n)) {
    target_path <- local_paths[[i]]
    local_sizes[i] <- as.numeric(file.info(target_path)$size)

    if (isTRUE(compute_sha256)) {
      reused <- NULL
      if (!overwrite && !is.null(prev_manifest_df) && all(c("filename", "local_size_bytes", "etag", "sha256") %in% names(prev_manifest_df))) {
        hit <- which(prev_manifest_df$filename == sel$filename[[i]])
        if (length(hit) >= 1L) {
          h <- hit[[1L]]
          same_size <- isTRUE(as.numeric(prev_manifest_df$local_size_bytes[[h]]) == local_sizes[i])
          same_etag <- identical(as.character(prev_manifest_df$etag[[h]]), as.character(sel$etag[[i]]))
          prev_sha <- as.character(prev_manifest_df$sha256[[h]])
          if (same_size && same_etag && !is.na(prev_sha) && nzchar(prev_sha)) {
            reused <- prev_sha
          }
        }
      }
      sha256_vals[i] <- if (!is.null(reused)) reused else rfb_file_sha256(target_path)
    }
  }

  out <- sel
  out$local_path <- normalizePath(local_paths, winslash = "/", mustWork = FALSE)
  out$local_size_bytes <- local_sizes
  out$sha256 <- sha256_vals
  rownames(out) <- NULL

  # Merge with existing manifest if present
  comp <- unique(out$competencia)[[1L]]
  merged_df <- out

  if (!is.null(prev_manifest_df)) {
    keep <- prev_manifest_df[!prev_manifest_df$filename %in% out$filename, , drop = FALSE]
    if (nrow(keep) > 0L) {
      all_cols <- union(names(keep), names(out))
      for (cc in setdiff(all_cols, names(keep))) keep[[cc]] <- NA
      for (cc in setdiff(all_cols, names(out))) out[[cc]] <- NA
      merged_df <- rbind(keep[, all_cols, drop = FALSE], out[, all_cols, drop = FALSE])
      merged_df <- merged_df[order(merged_df$filename), , drop = FALSE]
      rownames(merged_df) <- NULL
    }
  }

  manifest <- list(
    competencia = comp,
    updated_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    n_files = nrow(merged_df),
    total_size_bytes = sum(merged_df$local_size_bytes, na.rm = TRUE),
    files = merged_df
  )
  jsonlite::write_json(manifest, manifest_path, auto_unbox = TRUE, pretty = TRUE)

  attr(out, "manifest_path") <- normalizePath(manifest_path, winslash = "/", mustWork = FALSE)
  out
}
