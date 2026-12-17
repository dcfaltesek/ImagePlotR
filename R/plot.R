# ---------------------------------------------------------------------------
# plot.R — draw each image as a point on a ggplot.
# ---------------------------------------------------------------------------


#' Image plot
#'
#' Makes a ggplot where every image is drawn at its own x / y position,
#' for example average hue against luminance. Needs the `ggimage` package.
#'
#' Columns can be given bare (`x = mean_hue`) as in dplyr and ggplot2, or
#' as strings (`x = "mean_hue"`), so older scripts still work. The old
#' version built the plot by pasting code into a string and running it with
#' `eval(parse())`, which only worked when the data frame was passed by name.
#'
#' @param data A data frame with one row per image, containing the path
#'   column and the columns to plot (for example, the output of
#'   [color_analysis()]). A data frame's name as a string also works.
#' @param x,y Columns for the horizontal and vertical position.
#' @param alpha Opacity of the images, from 0 (invisible) to 1 (solid).
#' @param image Column holding the image file paths. Default `local_path`.
#' @param size Image size as a share of the plot width (passed to
#'   `ggimage::geom_image()`).
#'
#' @return A ggplot object, which you can add to with `+`.
#' @export
#'
#' @examples
#' \dontrun{
#' images |>
#'   color_analysis() |>
#'   imageplot_output(x = mean_hue, y = luminance, alpha = 0.7)
#' }
imageplot_output <- function(data, x, y, alpha = 1,
                             image = local_path, size = 0.05) {
  if (!requireNamespace("ggimage", quietly = TRUE)) {
    stop("imageplot_output() needs the `ggimage` package.", call. = FALSE)
  }

  # Old style: imageplot_output("my_data", "x", "y", 0.5)
  if (is.character(data)) {
    data <- get(data, envir = parent.frame())
  }

  # Make every image partly transparent by scaling its alpha channel
  make_transparent <- function(img) {
    magick::image_fx(img, expression = paste0(alpha, "*a"), channel = "alpha")
  }

  ggplot2::ggplot(
    data,
    ggplot2::aes(
      x     = !!as_column(rlang::enquo(x)),
      y     = !!as_column(rlang::enquo(y)),
      image = !!as_column(rlang::enquo(image))
    )
  ) +
    ggimage::geom_image(image_fun = make_transparent, size = size)
}


# Let a column be given bare (mean_hue) or as a string ("mean_hue") ----------
as_column <- function(quo) {
  expr <- rlang::quo_get_expr(quo)
  if (is.character(expr)) rlang::sym(expr) else quo
}
