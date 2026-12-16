test_that("namespace exposes callable load, attach, and unload lifecycle hooks", {
  set.seed(20261216)
  ns <- asNamespace("gglogger")
  hook_names <- c(".onLoad", ".onAttach", ".onUnload")
  sampled <- sample(hook_names, 12, replace = TRUE)
  for (nm in unique(c(hook_names, sampled))) {
    expect_true(exists(nm, envir = ns, inherits = FALSE))
    expect_true(is.function(get(nm, envir = ns)))
  }
  # Do not invoke .onUnload() here: it calls S7_on_unload() and unregisters the
  # S7 + methods, mutating package state for the tests that run after this file.
  expect_true("..." %in% names(formals(get(".onUnload", envir = ns))))
})
