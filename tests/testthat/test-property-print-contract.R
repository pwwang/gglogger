test_that("print methods emit and invisibly return stringify plus newline", {
  set.seed(20261216)
  n <- 15
  set.seed(20261216)
  codes <- prop_gen_components(n)
  for (code in codes) {
    p <- ggplot() + ggplot2::geom_point()
    p <- prop_component_fn(code)(p)
    logs <- p$logs

    vis_logs <- NULL
    cap_logs <- capture.output(vis_logs <- withVisible(print(logs)))
    expect_false(vis_logs$visible)
    expect_equal(vis_logs$value, paste0(logs$stringify(), "\n"))
    expect_equal(paste0(paste(cap_logs, collapse = "\n"), "\n"),
                 paste0(logs$stringify(), "\n"))

    log <- logs$logs[[length(logs$logs)]]
    vis_log <- NULL
    cap_log <- capture.output(vis_log <- withVisible(print(log)))
    expect_false(vis_log$visible)
    expect_equal(vis_log$value, paste0(log$stringify(), "\n"))
    expect_equal(paste0(paste(cap_log, collapse = "\n"), "\n"),
                 paste0(log$stringify(), "\n"))
  }
})
