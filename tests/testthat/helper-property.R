# Deterministic generators for gglogger property tests.
# Pure function definitions only; no side effects and no library() calls.

prop_make_data <- function(n) {
  data.frame(
    x = round(runif(n), 3),
    y = round(runif(n), 3),
    g = sample(letters[1:4], n, replace = TRUE),
    stringsAsFactors = FALSE
  )
}

# Draw n valid ggplot2 component call strings from layers, themes, scales and
# facets, deterministically from the caller's RNG state.
prop_gen_components <- function(n) {
  vals <- sample(1:5, n, replace = TRUE)
  kinds <- sample(c("layer", "theme", "scale", "facet"), n, replace = TRUE)
  vapply(seq_len(n), function(i) {
    v <- vals[i]
    switch(kinds[i],
      layer = sample(c(
        sprintf("ggplot2::geom_point(size = %d)", v),
        sprintf("ggplot2::geom_line(linewidth = %d)", v),
        sprintf("ggplot2::geom_point(alpha = %s)", c("0.2", "0.5", "0.8")[((v - 1) %% 3L) + 1L])
      ), 1),
      theme = sample(c(
        "ggplot2::theme_minimal()",
        "ggplot2::theme_bw()",
        sprintf("ggplot2::theme(legend.position = \"%s\")", c("none", "bottom", "top")[(v %% 3L) + 1L])
      ), 1),
      scale = sample(c(
        sprintf("ggplot2::scale_x_continuous(limits = c(%d, %d))", v, v + 5L),
        sprintf("ggplot2::scale_y_continuous(breaks = seq(%d, %d))", v, v + 4L),
        "ggplot2::scale_color_discrete()"
      ), 1),
      facet = sample(c("ggplot2::facet_wrap(~g)", "ggplot2::facet_grid(. ~ g)"), 1)
    )
  }, character(1))
}

# Turn a generated component call string into a function(p) p + <component>.
prop_component_fn <- function(code, envir = parent.frame()) {
  eval(parse(text = paste0("function(p) p + ", code)), envir = envir)
}

# Canonical deparsed form expected for a logged component expression.
prop_deparse_code <- function(code) {
  paste(deparse(parse(text = code)[[1]]), collapse = "\n")
}

# Generate function definitions that build a plain ggplot2 plot, with a
# varying argument name so register()'s logged call text varies.
prop_gen_plot_fns <- function(n) {
  args <- sample(c("d", "data", "df", "dat"), n, replace = TRUE)
  sizes <- sample(1:6, n, replace = TRUE)
  vapply(seq_len(n), function(i) {
    sprintf("function(%s) ggplot2::ggplot(%s) + ggplot2::geom_point(size = %d)",
            args[i], args[i], sizes[i])
  }, character(1))
}
