# Property tests for gglogger

These tests turn historical gglogger bug fixes into deterministic property tests covering logged call expressions, class/registration behaviour, theme and layer addition, invalid `+` operands, print contracts, log retention after evaluation, and package lifecycle hooks.

They live in `tests/testthat/test-property-*.R`, with shared base-R generators in `tests/testthat/helper-property.R`. Each test fixes the seed `20261216`, generates 10-50 cases with `sample()`, `runif()`, and `sprintf()`, and asserts the invariant for every case. No extra package dependencies are used; tests are offline and use no temp files.

Run only the property suite from the worktree root:

```bash
/home/pwwang/miniconda3/bin/Rscript --vanilla -e 'testthat::test_local(".", filter="property", reporter="summary", stop_on_failure=FALSE)'
```

`mapping.json` maps every historical fix commit to a test or records why no test applies (noncode metadata only).
