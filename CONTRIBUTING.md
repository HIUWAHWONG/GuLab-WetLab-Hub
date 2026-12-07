# Contributing to Gu Lab Wet Lab Hub

Thank you for your interest! Wet Lab Hub is used every day in a working lab, so stability and data safety come first.

## Ask a question or report a problem

Open an [issue](https://github.com/HIUWAHWONG/GuLab-WetLab-Hub/issues). For a bug, please include:

- the version (sidebar, or the `VERSION` file) and your operating system / R version
- what you did, what you expected and what happened instead
- the error text or a screenshot

**Never attach real lab data, user lists, PINs, network paths or anything from your `site_config.R`.** Describe the problem with made-up values instead.

## Suggest a feature

Open an issue that describes the lab task you want to make easier (for example "find every vial of a cell line across both tanks") before writing code, so we can agree on the approach.

## Contribute code

1. Fork the repository and create a branch from `main`.
2. Keep institution-specific values out of the code: use `site_cfg("key", default)` or an `@@key@@` marker (see `R/site_config.R`) and document the key in `docs/site_config.example.R`.
3. Keep stored data compatible: never rename existing columns or stored values; add new columns through the start-up initialisers so existing data folders are upgraded in place.
4. Run the tests from the app folder: `Rscript tests/testthat.R`.
5. Add a line to the top of `CHANGELOG.md` and open a pull request.

User-facing text is in plain English and the same words are used for the same actions everywhere (for example "Update", "Roll back").

## Code of conduct

Be kind and constructive. Harassment or disrespectful behaviour is not tolerated in issues, pull requests or discussions.
