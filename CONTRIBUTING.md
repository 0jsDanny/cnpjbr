# Contributing to `cnpjbr`

Contributions are welcome! Please read the [Code of Conduct](CODE_OF_CONDUCT.md) before opening an issue or pull request.

## Development Setup

1. Fork the repository and create a branch from `main`.
2. Restore the pinned R environment:

```powershell
Rscript -e "renv::restore()"
```

3. Use `RFB_PROFILE=fixtures` during local development and tests so nothing is downloaded from Receita Federal:

```powershell
$env:RFB_PROFILE = "fixtures"
Rscript -e "pkgload::load_all(); testthat::test_local(stop_on_failure = TRUE)"
```

## Pull Request Checklist

- Changes stay focused on a single feature, bug fix, or documentation improvement.
- Unit tests cover new or modified logic using synthetic fixtures in `tests/fixtures/` (never commit real CNPJ, CPF, email, or phone records).
- CI (`R Tests (Fixtures)`) passes.
- `README.md` or `docs/ARCHITECTURE.md` is updated when public functions, schemas, or defaults change.
- Commit messages follow Conventional Commits (`feat:`, `fix:`, `docs:`, `refactor:`, `test:`).

## Reporting Bugs & Suggesting Features

Use the issue forms under `.github/ISSUE_TEMPLATE/` and include your R version, OS, `RFB_PROFILE`, and minimal reproducible steps.
