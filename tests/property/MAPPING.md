# Property-test mapping for gglogger

- Repo: gglogger
- Branch: property-tests
- Base: origin/master
- Run command: `cd /home/pwwang/github/.r-opt-run/gglogger/prop && /home/pwwang/miniconda3/bin/Rscript --vanilla -e 'testthat::test_local("/home/pwwang/github/.r-opt-run/gglogger/prop", filter="property", reporter="summary", stop_on_failure=FALSE)'`
- Test count: 6
- Pre-fix verification: each test was run in a detached worktree at its primary fix's parent commit (see tests/property/verification.json for the raw outcomes).
- Pre-fix outcomes: {'failed_pre_fix': 5, 'errored_pre_fix': 1}

## Per-test invariants

### `tests/testthat/test-property-s7-hooks.R::namespace exposes callable load, attach, and unload lifecycle hooks`

- Invariant: The package namespace defines callable .onLoad, .onAttach, and .onUnload lifecycle hooks, and unloading is safe when newer S7 hooks are unavailable.
- Primary fix: `c2fddee7112f55c4a247761b656712dd5c4bbd1f` (fix: preserve logged expressions and update S7 (v0.2.2.9000) package hooks (#2))
- Pre-fix commit: `d245539d8025cc5a96a0255b4c7f726e7edac5f4`
- Pre-fix demonstration: confirmed: FAILED at pre-fix d245539d80
- Related commits: `c2fddee7112f55c4a247761b656712dd5c4bbd1f`

### `tests/testthat/test-property-register-class.R::register preserves ggplot classes, adds gg_logs, and logs the call`

- Invariant: Wrapping any function that returns a ggplot with register() preserves its ggplot classes, appends the gg_logs class, and logs the invoked call expression.
- Primary fix: `9316bcf4fd4c9327958b90048717c8b6025f5eef` (fix: adopt ggplot2 with version > 3.5.2 (#1))
- Pre-fix commit: `9f38930d34d79763f0e328b38755436e04b13f8d`
- Pre-fix demonstration: confirmed: FAILED at pre-fix 9f38930d34
- Related commits: `9316bcf4fd4c9327958b90048717c8b6025f5eef`

### `tests/testthat/test-property-theme-addition.R::adding themes to a logged ggplot succeeds and logs the theme call`

- Invariant: Adding any ggplot2 theme to a logged ggplot succeeds, preserves ggplot class, increments the log count, and logs the deparsed theme expression in order.
- Primary fix: `8a4319781b96ac025103e6b4d685d225601d1a5c` (fix: fix function call to add_theme in gglogger.R)
- Pre-fix commit: `c2afe43d69599038d1254192a9e7b8a845486a08`
- Pre-fix demonstration: confirmed: FAILED at pre-fix c2afe43d69
- Related commits: `8a4319781b96ac025103e6b4d685d225601d1a5c`, `47c4c0f133af030f6108ac2b9a456fd7a9725cf0`

### `tests/testthat/test-property-add-error.R::adding an incompatible object raises a 'Cannot add' error`

- Invariant: Adding an object that is neither a theme, ggplot, nor ggproto to an invalid left-hand operand always aborts with a 'Cannot add' error.
- Primary fix: `c52b04b399cf3d6786d2a737417e5c5ae8c85f1f` (fix: add error handling for adding different object types)
- Pre-fix commit: `5761969200760e0078bd1823cf8c54ff868e0420`
- Pre-fix demonstration: confirmed: FAILED at pre-fix 5761969200
- Related commits: `c52b04b399cf3d6786d2a737417e5c5ae8c85f1f`

### `tests/testthat/test-property-print-contract.R::print methods emit and invisibly return stringify plus newline`

- Invariant: print() on any GGLogs or GGLog object writes stringify(x) followed by a newline to stdout and invisibly returns that same string.
- Primary fix: `787efef0c35fedf9412343343db1871a680dc904` (style: fix cran issues)
- Pre-fix commit: `ab1611db75cafcf8a3e88e569e36a86c893b9074`
- Pre-fix demonstration: confirmed: FAILED at pre-fix ab1611db75
- Related commits: `a6583c68f2fd6fe0b515d1b7ca37fa4446673630`, `787efef0c35fedf9412343343db1871a680dc904`

### `tests/testthat/test-property-evaluate-logs.R::evaluating logs returns a ggplot that keeps the same logs`

- Invariant: Evaluating a plot's logs returns a ggplot that retains the identical GGLogs object, and re-evaluating those logs is idempotent.
- Primary fix: `9b2c0bcfb24414e06e28e2e30cd351760a9d114c` (fix: keep the logs for evaluated plots)
- Pre-fix commit: `3f56bf12f1a4fb982cb958376cac0f3e399cee52`
- Pre-fix demonstration: confirmed: ERRORED at pre-fix 3f56bf12f1
- Related commits: `9b2c0bcfb24414e06e28e2e30cd351760a9d114c`

## Per-commit mapping

| sha | date | module | subject | test / reason |
|---|---|---|---|---|
| c2fddee711 | 2026-10-16 | R/zzz.R | fix: preserve logged expressions and update S7 (v0.2.2.9000) package hooks (#2) | tests/testthat/test-property-s7-hooks.R::namespace exposes callable load, attach, and unload lifecycle hooks |
| 9316bcf4fd | 2025-06-19 | R/gglogger.R | fix: adopt ggplot2 with version > 3.5.2 (#1) | tests/testthat/test-property-register-class.R::register preserves ggplot classes, adds gg_logs, and logs the call |
| 9f38930d34 | 2024-10-24 | - | style: fix typos in DESCRIPTION | unmapped: Documentation/metadata typos only (DESCRIPTION and conda/meta.yaml); no R code changed. |
| 787efef0c3 | 2024-10-23 | R/gglogger.R | style: fix cran issues | tests/testthat/test-property-print-contract.R::print methods emit and invisibly return stringify plus newline |
| a6583c68f2 | 2024-10-18 | R/gglogger.R | style: fix cran submission | tests/testthat/test-property-print-contract.R::print methods emit and invisibly return stringify plus newline |
| 48d1e7da1b | 2024-09-26 | - | style: fix cran submission | unmapped: CRAN submission/build metadata files only (.Rbuildignore, DESCRIPTION, conda build.sh/meta.yaml, CRAN-SUBMISSION); no R code changed. |
| c52b04b399 | 2024-08-30 | R/gglogger.R | fix: add error handling for adding different object types | tests/testthat/test-property-add-error.R::adding an incompatible object raises a 'Cannot add' error |
| 47c4c0f133 | 2024-08-20 | R/gglogger.R | style: fix cran checks | tests/testthat/test-property-theme-addition.R::adding themes to a logged ggplot succeeds and logs the theme call |
| 8a4319781b | 2024-08-19 | R/gglogger.R | fix: fix function call to add_theme in gglogger.R | tests/testthat/test-property-theme-addition.R::adding themes to a logged ggplot succeeds and logs the theme call |
| 9b2c0bcfb2 | 2024-08-19 | R/gglogger.R | fix: keep the logs for evaluated plots | tests/testthat/test-property-evaluate-logs.R::evaluating logs returns a ggplot that keeps the same logs |
