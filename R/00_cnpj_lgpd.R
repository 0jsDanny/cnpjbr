#' Compute Check Digits for Numeric or Alphanumeric CNPJ (IN RFB 2.229/2024)
#'
#' Uses the official Receita Federal modulo-11 rule where each of the first 12
#' characters maps to `ASCII(char) - 48` (`'0'..'9' -> 0..9`, `'A'..'Z' -> 17..42`).
#'
#' @param base12 Character vector of 12-character CNPJ bases (`[A-Z0-9]{12}`).
#'
#' @return Character vector of 2-digit check digits (`"00"`..`"99"`), or
#'   `NA_character_` for invalid entries.
#' @export
rfb_cnpj_check_digits <- function(base12) {
  x <- toupper(trimws(as.character(base12)))
  out <- rep(NA_character_, length(x))
  valid_shape <- !is.na(x) & grepl("^[A-Z0-9]{12}$", x)
  if (!any(valid_shape)) {
    return(out)
  }

  w1 <- c(5L, 4L, 3L, 2L, 9L, 8L, 7L, 6L, 5L, 4L, 3L, 2L)
  w2 <- c(6L, 5L, 4L, 3L, 2L, 9L, 8L, 7L, 6L, 5L, 4L, 3L, 2L)

  idx <- which(valid_shape)
  # utf8ToInt on concatenated valid 12-char ASCII strings is fully vectorized
  vals <- matrix(
    utf8ToInt(paste0(x[idx], collapse = "")) - 48L,
    nrow = 12L,
    ncol = length(idx)
  )

  r1 <- as.integer(crossprod(w1, vals)) %% 11L
  dv1 <- ifelse(r1 < 2L, 0L, 11L - r1)

  vals2 <- rbind(vals, dv1)
  r2 <- as.integer(crossprod(w2, vals2)) %% 11L
  dv2 <- ifelse(r2 < 2L, 0L, 11L - r2)

  out[idx] <- sprintf("%d%d", dv1, dv2)
  out
}

#' Validate Numeric and Alphanumeric CNPJs
#'
#' Strips common formatting punctuation (`.`, `/`, `-`, whitespace), checks the
#' 14-character pattern `^[A-Z0-9]{12}[0-9]{2}$`, rejects repeated single-digit
#' numeric placeholders, and verifies check digits using IN RFB 2.229/2024 rules.
#'
#' @param cnpj Character vector of CNPJs (formatted or unformatted).
#'
#' @return Logical vector of the same length as `cnpj` (`FALSE` for `NA`).
#' @export
rfb_validate_cnpj <- function(cnpj) {
  x <- gsub("[./[:space:]-]", "", toupper(as.character(cnpj)))
  ok <- !is.na(x) &
    grepl("^[A-Z0-9]{12}[0-9]{2}$", x) &
    !grepl("^([0-9])\\1{13}$", x)

  out <- rep(FALSE, length(x))
  if (any(ok)) {
    dv_expected <- rfb_cnpj_check_digits(substr(x[ok], 1L, 12L))
    out[ok] <- !is.na(dv_expected) & (substr(x[ok], 13L, 14L) == dv_expected)
  }
  out
}

# Up to three characters that are neither digits nor letters may sit between CPF
# groups ("999.999.999 -99", "999,999,999-99", "999. 999..999-99").
.rfb_cpf_sep <- "[^0-9\\p{L}]{0,3}"

# Digits grouped 3-3-3-2, the CPF layout. Valid in both PCRE and RE2.
.rfb_cpf_grouped <- paste0(
  "[0-9]{3}", .rfb_cpf_sep, "[0-9]{3}", .rfb_cpf_sep,
  "[0-9]{3}", .rfb_cpf_sep, "[0-9]{2}"
)

#' Redact Exposed CPFs Inside MEI / Sole Proprietor `razao_social`
#'
#' Masks 11 digits grouped 3-3-3-2 with up to three non-alphanumeric characters
#' between groups, including CPFs stuck to adjacent letters, while leaving
#' 8-digit CEPs, 14-digit CNPJs, and `NA` untouched. Other digit groupings are
#' only caught by the check-digit pass of [rfb_gold_build()].
#'
#' @param razao_social Character vector of company names.
#'
#' @return Character vector with matched CPFs replaced by `"[CPF_REDACTED]"`.
#' @export
rfb_mask_mei_cpf <- function(razao_social) {
  x <- enc2utf8(as.character(razao_social))
  na_idx <- is.na(razao_social)
  res <- x
  res[!na_idx] <- gsub(
    paste0("(?<![0-9])", .rfb_cpf_grouped, "(?![0-9])"),
    "[CPF_REDACTED]",
    res[!na_idx],
    perl = TRUE
  )
  res[na_idx] <- NA_character_
  res
}

#' Build DuckDB SQL Expression to Redact Exposed CPFs in `razao_social`
#'
#' RE2-safe DuckDB SQL equivalent of [rfb_mask_mei_cpf()] applied in two passes
#' (so adjacent CPFs separated by a single character are both masked), without
#' lookbehind assertions.
#'
#' @param col Column name (or SQL expression) containing `razao_social`.
#'
#' @return Character scalar containing a DuckDB SQL expression.
#' @export
rfb_mask_mei_cpf_sql <- function(col = "razao_social") {
  pat <- paste0("(^|[^0-9])", .rfb_cpf_grouped, "([^0-9]|$)")
  s1 <- sprintf("regexp_replace(%s, '%s', '\\1[CPF_REDACTED]\\2', 'g')", col, pat)
  sprintf("regexp_replace(%s, '%s', '\\1[CPF_REDACTED]\\2', 'g')", s1, pat)
}

#' Build DuckDB SQL Expression for Defensive CEP Cleaning
#'
#' Left-pads numeric CEPs of length 1..8 with zeros and maps malformed values
#' (letters, punctuation, >8 digits) to `NULL` so downstream `enderecobr` calls
#' never abort.
#'
#' @param col Column name (or SQL expression) containing raw CEP values.
#'
#' @return Character scalar containing a DuckDB SQL expression.
#' @export
rfb_clean_cep_sql <- function(col = "cep") {
  sprintf(
    "CASE WHEN regexp_matches(TRIM(%s), '^[0-9]{1,8}$') THEN LPAD(TRIM(%s), 8, '0') ELSE NULL END",
    col, col
  )
}

#' Build DuckDB SQL Expressions for Lexical Email Sanitization
#'
#' Returns reusable SQL expressions executed out-of-core in DuckDB for trimming,
#' lowercasing, removing internal whitespace, correcting conservative major-provider
#' typos (`gamil.com`, `hotmial.com`), extracting domains, and checking RFC-pragmatic
#' syntax.
#'
#' @param col Column name (or SQL expression) containing raw email values.
#'
#' @return Named list with character scalars `email_norm`, `email_domain`, and
#'   `email_sintaxe_ok`.
#' @export
rfb_clean_email_sql <- function(col = "correio_eletronico") {
  base_norm <- sprintf(
    "regexp_replace(LOWER(TRIM(COALESCE(%s, ''))), '\\s+', '', 'g')",
    col
  )
  email_norm <- sprintf(
    paste0(
      "CASE WHEN %s = '' THEN NULL ELSE ",
      "regexp_replace(",
      "regexp_replace(%s, '@gamil\\.com$', '@gmail.com'), ",
      "'@hotmial\\.com$', '@hotmail.com') ",
      "END"
    ),
    base_norm, base_norm
  )
  email_domain <- sprintf(
    "CASE WHEN %s IS NOT NULL AND contains(%s, '@') THEN split_part(%s, '@', 2) ELSE NULL END",
    email_norm, email_norm, email_norm
  )
  email_sintaxe_ok <- sprintf(
    "COALESCE(regexp_matches(%s, '^[a-z0-9._%%+\\-]+@[a-z0-9\\-]+(\\.[a-z0-9\\-]+)+$'), FALSE)",
    email_norm
  )
  list(
    email_norm = email_norm,
    email_domain = email_domain,
    email_sintaxe_ok = email_sintaxe_ok
  )
}
