#' @title Global Variable Declarations
#' @description Declare global variables to avoid R CMD check NOTEs.
#' @name utils-globals
#' @keywords internal
#' @noRd
NULL

# Declare global variables used in ggplot2 aes() calls and other NSE contexts
# This prevents "no visible binding for global variable" NOTEs
utils::globalVariables(c(
  "x", "y", "id", "group", "color", "fill", "label",
  "xmin", "xmax", "ymin", "ymax", "value", "total",
  "line_color", "flow_color", "lw",
  # plot-transitions.R: node label/value columns and the column x position
  "x_pos", "total_label", "value_label",
  # blob-direction.R: ring gradient wedges, arrowhead triangles, legend text
  "sector", "step", "label_text"
))
