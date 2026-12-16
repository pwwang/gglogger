test_that("evaluating logs returns a ggplot that keeps the same logs", {
  set.seed(20261216)
  n <- 16
  set.seed(20261216)
  codes <- prop_gen_components(n)
  for (code in codes) {
    p <- ggplot()
    p <- prop_component_fn(code)(p)
    before <- p$logs$stringify()
    q <- p$logs$evaluate()
    expect_s3_class(q, "ggplot")
    expect_true(is(q$logs, "GGLogs"))
    expect_equal(q$logs$stringify(), before)
    expect_identical(q$logs, p$logs)
    # Re-evaluating kept logs is stable (idempotent round-trip).
    q2 <- q$logs$evaluate()
    expect_equal(q2$logs$stringify(), before)
  }
})
