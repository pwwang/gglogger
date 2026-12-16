test_that("adding themes to a logged ggplot succeeds and logs the theme call", {
  set.seed(20261216)
  n <- 20
  set.seed(20261216)
  vals <- sample(1:5, n, replace = TRUE)
  theme_codes <- vapply(vals, function(v) {
    c(
      sprintf("ggplot2::theme_bw(base_size = %d)", v + 8L),
      sprintf("ggplot2::theme_minimal(base_size = %d)", v + 9L),
      sprintf("ggplot2::theme(legend.position = \"%s\")", c("none", "bottom", "top")[(v %% 3L) + 1L])
    )[((v - 1L) %% 3L) + 1L]
  }, character(1))
  for (code in theme_codes) {
    p <- ggplot() + ggplot2::geom_point()
    q <- prop_component_fn(code)(p)
    expect_s3_class(q, "ggplot")
    expect_length(q$logs$logs, 3L)
    expect_equal(q$logs$logs[[3]]$stringify(), prop_deparse_code(code))
  }
})
