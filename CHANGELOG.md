# Changelog

All notable changes to `cnpjbr` will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [0.2.0] - 2027-01-01

### Added
- Company link graph, per UF or national (`ALL`), from shared partners, emails, and phones, written only as salted hashes, with giant-component and reopening metrics (`R/08_grafo.R`, `grafo_ufs` in `config.yml`).
- `rfb_grafo_consultar()` lists the companies linked to a CNPJ, the link types, degree, and betweenness.
- Graph features and cross-validated comparison of accountant classifiers: cutoff rule, logistic regression, Perceptron, Adaline, and MLP (`R/09_modelo_contador.R`).

### Changed
- Partner extraction and label reading in `R/04c_shared_contact.R` moved to internal helpers reused by the new modules; results are unchanged.
- Replaced quadratic self-join in reopening detection (`R/08_grafo.R`) with an out-of-core `ASOF JOIN`.

## [0.1.0] - 2026-12-25

### Added
- Resumable RFB WebDAV downloader with SHA-256 verification and JSON manifest (`R/01_ingest_webdav.R`).
- Out-of-core DuckDB Bronze layer converting `latin-1` ZIPs to ZSTD Parquet partitioned by `uf`, plus versioned `TOM -> IBGE` mapping (`R/02_bronze_to_parquet.R`).
- Lazy `{pointblank}` data quality contracts (`R/03_validate_contracts.R`).
- Silver email sanitization with syntax, `{punycoder}`, cached DNS MX checks, disposable/role-based flags, and sharing counts (`R/04_sanitize_emails.R`).
- Silver phone normalization (DDD, 9th digit, placeholder filtering) and partner-based shared contact classification (`R/04b_sanitize_phones.R`, `R/04c_shared_contact.R`).
- Silver CNEFE geocoding via `{geocodebr}` isolated per UF using `callr::r()` (`R/05_sanitize_geocode.R`).
- Queryable, LGPD-safe Gold layer with CPF redaction, `opt_out` enforcement, atomic staging, and `rfb_buscar()` helper (`R/06_gold.R`).
- Cross-competencia diff engine with national `FULL OUTER JOIN`, watchlist filtering, and stock reconciliation (`R/07_diff_competencias.R`).
- Synthetic fixtures test suite and GitHub Actions CI (`RFB_PROFILE=fixtures`).
