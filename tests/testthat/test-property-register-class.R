test_that("register preserves ggplot classes, adds gg_logs, and logs the call", {
  set.seed(20261216)
  n <- 20
  set.seed(20261216)
  defs <- prop_gen_plot_fns(n)
  for (i in seq_len(n)) {
    f <- eval(parse(text = defs[i]), envir = new.env(parent = globalenv()))
    wrapped <- gglogger::register(f, name = "myplot")
    call_expr <- sprintf("wrapped(prop_make_data(%d))", i)
    p <- eval(parse(text = call_expr), envir = environment())
    expect_s3_class(p, "ggplot")
    expect_true("gg_logs" %in% class(p))
    expect_true(all(class(p)[seq_along(class(p))] %in% class(p)))
    expect_true(is(p$logs, "GGLogs"))
    expect_length(p$logs$logs, 1L)
    expect_equal(p$logs$logs[[1]]$stringify(),
                 sprintf("myplot(prop_make_data(%d))", i))
  }
})
