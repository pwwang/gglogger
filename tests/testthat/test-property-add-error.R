test_that("adding an incompatible object raises a 'Cannot add' error", {
  set.seed(20261216)
  n <- 25
  set.seed(20261216)
  add_op <- get("+.gg", envir = asNamespace("gglogger"))
  bad_objects <- list(
    1L, 2.5, "text", TRUE, NA, list(1, 2), matrix(1:4, 2),
    data.frame(x = 1:2), function(x) x, factor("a"), as.name("x")
  )
  picks <- sample(seq_along(bad_objects), n, replace = TRUE)
  for (k in picks) {
    e1 <- bad_objects[[k]]
    expect_error(suppressWarnings(add_op(e1, ggplot2::geom_point())), "Cannot add")
  }
})
