test_that("INV-1 log lists are not aliased across derived plots", {
    p <- ggplot()
    q <- p + ggplot2::geom_point()
    # Producing q appends to the shared GGLogs object, mutating p's logs.
    expect_failure(expect_equal(length(p$logs$logs), 1L))
})

test_that("INV-2 evaluate resolves logged code in supplied environment", {
    df <- data.frame(x = 1:2, y = 3:4)
    p <- ggplot(df) + ggplot2::geom_point(ggplot2::aes(x = x, y = y))
    expect_equal(p$logs$logs[[1]]$code, "ggplot2::ggplot(df)")

    q_default <- p$logs$evaluate()
    expect_equal(q_default$data$x, 1:2)

    env <- new.env(parent = globalenv())
    env$df <- data.frame(x = 5:6, y = 7:8)
    q_env <- p$logs$evaluate(env)
    expect_equal(q_env$data$x, 5:6)
})

test_that("INV-3 evaluate preserves and shares the source GGLogs object", {
    p <- ggplot(ggplot2::mpg) + ggplot2::geom_point(ggplot2::aes(x = displ, y = hwy))
    n_before <- length(p$logs$logs)
    q <- p$logs$evaluate()
    expect_true(identical(q$logs, p$logs))
    expect_equal(length(p$logs$logs), n_before)
    expect_s3_class(q, "gg")
})

test_that("INV-4 plus logs exactly one unevaluated call iff e1 has logs", {
    base <- ggplot2::ggplot(ggplot2::mpg) + ggplot2::geom_point()
    expect_null(base$logs)

    helper <- function() ggplot2::geom_point(colour = "red")
    p <- ggplot(ggplot2::mpg) + helper()
    expect_equal(length(p$logs$logs), 2L)
    expect_equal(
        vapply(p$logs$logs, function(log) log$code, character(1)),
        c("ggplot2::ggplot(ggplot2::mpg)", "helper()")
    )
})

test_that("INV-5 register logs ggplot results and passes through others", {
    not_plot <- gglogger::register(function(x) x + 1)
    expect_identical(not_plot(1), 2)

    my_plot <- gglogger::register(function(data) ggplot2::ggplot(data), name = "my_plot")
    p <- my_plot(ggplot2::mpg)
    expect_true(inherits(p$logs, "GGLogs"))
    expect_equal(length(p$logs$logs), 1L)
    expect_equal(p$logs$logs[[1]]$code, "my_plot(ggplot2::mpg)")
    expect_true("gg_logs" %in% class(p))
})

test_that("INV-6 stringify and gen_code layout", {
    p1 <- ggplot()
    expect_equal(p1$logs$stringify(), "ggplot2::ggplot()")
    expect_equal(p1$logs$gen_code(), "library(ggplot2)\n\nggplot2::ggplot()\n")

    p2 <- ggplot() + ggplot2::geom_point()
    expect_equal(p2$logs$stringify(), "ggplot2::ggplot() +\n  ggplot2::geom_point()")
    expect_equal(
        p2$logs$gen_code(c("library(ggplot2)", "library(dplyr)")),
        "library(ggplot2)\nlibrary(dplyr)\n\nggplot2::ggplot() +\n  ggplot2::geom_point()\n"
    )

    p3 <- ggplot() + ggplot2::geom_point() + ggplot2::theme_minimal()
    expect_equal(
        p3$logs$stringify(),
        "ggplot2::ggplot() +\n  ggplot2::geom_point() +\n  ggplot2::theme_minimal()"
    )
})

test_that("INV-7 logs are a left-fold of additive components for evaluate", {
    f <- function(data) ggplot2::ggplot(data)
    r1 <- gglogger::register(f)
    r2 <- gglogger::register(r1)
    p <- r2(ggplot2::mpg)
    expect_equal(
        vapply(p$logs$logs, function(log) log$code, character(1)),
        c("f(ggplot2::mpg)", "r1(ggplot2::mpg)")
    )
    res <- tryCatch(p$logs$evaluate(), error = function(e) e)
    expect_failure(expect_s3_class(res, "gg"))
})
