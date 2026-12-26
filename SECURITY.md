# Security Policy

## Supported Versions

| Version | Supported |
| --- | --- |
| `0.1.x` (`main`) | :white_check_mark: |

## Reporting a Vulnerability

Please **do not** open a public issue for security vulnerabilities or potential personal data exposure.

Send details privately to **0jsdanny@gmail.com** with:
- A description of the issue and affected file/function.
- Steps to reproduce using synthetic data (do not send real personal data).
- Suggested mitigation, if known.

You will receive an acknowledgment within 72 hours and updates as a fix is prepared.

## Data Privacy (LGPD) Notice

The Receita Federal CNPJ Open Data contains partner names, emails, phone numbers, and in some MEI records CPF digits embedded in `razao_social`:

- **Bronze and Silver** outputs are **not masked** and must never be committed or redistributed publicly.
- **Gold** masks CPFs via module-11 validation and supports an explicit `opt_out` list, with automated checks before atomic promotion. However, automated redaction cannot detect every obfuscated pattern (e.g., digits split across fields or interrupted by letters).
- Downstream users remain responsible for LGPD compliance when storing, combining, or publishing derived datasets.
