#' ImagePlotR: tidy image analysis and image plotting
#'
#' Load a folder of images with [load_images()], measure them with
#' [color_analysis()], [edge_analysis()], [symmetry_analysis()],
#' [thirds_images()], [measure_images()] or [fluency()], join the results
#' with dplyr, and plot the images themselves with [imageplot_output()].
#'
#' @keywords internal
#' @importFrom utils globalVariables
"_PACKAGE"

# Column names used inside dplyr verbs. Declaring them stops
# R CMD check from warning about "no visible binding for global variable".
utils::globalVariables(c(
  "local_path", "x", "y", "x_frac", "y_frac", "value", "grid_row",
  "grid_col", "region", "edge", "edge_dev", "kurtosis", "skewness",
  "mean_red", "mean_green", "mean_blue", "low_hor", "high_hor",
  "left_vert", "right_vert"
))
