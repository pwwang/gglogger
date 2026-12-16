test_that("namespace exposes callable load, attach, and unload lifecycle hooks", {
  set.seed(20261216)
  ns <- asNamespace("gglogger")
  hook_names <- c(".onLoad", ".onAttach", ".onUnload")
  sampled <- sample(hook_names, 12, replace = TRUE)
  for (nm in unique(c(hook_names, sampled))) {
    expect_true(exists(nm, envir = ns, inherits = FALSE))
    expect_true(is.function(get(nm, envir = ns)))
  }
  # The unload hook must be safe to invoke when newer S7 hooks are unavailable.
  expect_error(get(".onUnload", envir = ns)(), NA)
})
