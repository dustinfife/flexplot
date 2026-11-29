# Keep all guide positions, including empty boxes used by hidden-legend checks.
flexplot_test_legend_boxes = function(plot) {
  grob = ggplot2::ggplotGrob(plot)
  grob$grobs[grepl("^guide-box",grob$layout$name)]
}
