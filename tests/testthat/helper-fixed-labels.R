# These figures have fixed labels and no encoded variable names. Running
# the column decoder on them rebuilds guides and drops legend overrides.
# Use the same SVG comparison and structural fallback on the original plot.
expect_equal_plots_fixed_labels <- function(plot, name) {
  testthat::expect_true(inherits(plot, "ggplot"))
  jaspTools:::expect_plot_with_fallback(name, plot)
}
