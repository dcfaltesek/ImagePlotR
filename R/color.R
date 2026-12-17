# ---------------------------------------------------------------------------
# color.R — average colour, brightness and hue region of each image.
# ---------------------------------------------------------------------------


#' Colour analysis
#'
#' Summarises the colours of each image: mean and standard deviation of the
#' red, green and blue channels (0-255) and of hue, saturation and value
#' (0-1), plus overall luminance and contrast, and a `hue_region` label.
#'
#' `hue_region` names which of the six tertiary colour regions the image's
#' average colour falls in (see
#' <https://en.wikipedia.org/wiki/Tertiary_color>): Orange, Chartreuse,
#' Spring green, Azure, Violet or Rose. It depends on which channel is
#' strongest and which is second.
#'
#' Hue is an angle (0 and 1 are both red), so its mean and deviation are
#' circular: an image of reds near 0.02 and 0.98 averages to red, not cyan.
#'
#' Fully transparent pixels are ignored. Images are shrunk to at most
#' `max_size` pixels on each side first, which keeps it fast and makes the
#' result the same on every run (the old version used a random sample).
#'
#' @param images A tibble from [load_images()].
#' @param max_size Longest side, in pixels, to shrink images to before
#'   measuring. Use `Inf` to measure every pixel.
#'
#' @return A tibble with `image_id`, `local_path`, the colour columns and
#'   `hue_region`.
#' @export
#'
#' @examples
#' \dontrun{
#' colors_results <- images |> color_analysis()
#' }
color_analysis <- function(images, max_size = 250) {
  map_images(images, function(path) color_one_image(path, max_size)) |>
    dplyr::mutate(hue_region = hue_region(mean_red, mean_green, mean_blue))
}

color_one_image <- function(path, max_size) {
  img <- magick::image_read(path)

  # Shrink large images (">" means only shrink, never enlarge)
  if (is.finite(max_size)) {
    img <- magick::image_resize(img, sprintf("%dx%d>", max_size, max_size))
  }

  # Array of [height, width, channel] with values 0-255
  px <- as.integer(magick::image_data(img, channels = "rgba"))

  # Keep pixels that are not fully transparent
  visible <- as.vector(px[, , 4]) > 0
  red     <- as.vector(px[, , 1])[visible]
  green   <- as.vector(px[, , 2])[visible]
  blue    <- as.vector(px[, , 3])[visible]

  # Convert to hue / saturation / value, each 0-1
  hsv <- grDevices::rgb2hsv(red, green, blue, maxColorValue = 255)
  hue <- circular_summary(hsv["h", ])

  # Channel averages and spreads (0-255)
  mean_red        <- mean(red)
  mean_green      <- mean(green)
  mean_blue       <- mean(blue)
  deviation_red   <- stats::sd(red)
  deviation_green <- stats::sd(green)
  deviation_blue  <- stats::sd(blue)

  tibble::tibble(
    mean_red, deviation_red,
    mean_blue, deviation_blue,
    mean_green, deviation_green,
    mean_hue             = hue$mean,
    deviation_hue        = hue$sd,
    mean_saturation      = mean(hsv["s", ]),
    deviation_saturation = stats::sd(hsv["s", ]),
    mean_value           = mean(hsv["v", ]),
    # Was missing before: deviation_saturation appeared twice instead
    deviation_value      = stats::sd(hsv["v", ]),
    # Simple brightness: average of the three channel means
    luminance            = (mean_red + mean_green + mean_blue) / 3,
    # Simple contrast: average of the three channel deviations
    lum_contrast         = (deviation_red + deviation_green + deviation_blue) / 3
  )
}


# Label the tertiary hue region from the average R, G, B ----------------------
#
# The region is set by the strongest channel and the second strongest:
#   red   > green > blue  -> Orange        (between red and yellow)
#   green > red   > blue  -> Chartreuse    (between yellow and green)
#   green > blue  > red   -> Spring green  (between green and cyan)
#   blue  > green > red   -> Azure         (between cyan and blue)
#   blue  > red   > green -> Violet        (between blue and magenta)
#   red   > blue  > green -> Rose          (between magenta and red)
#
# The old nested ifelse() could never return "Azure" and labelled
# blue-dominant images (like a clear sky) as "Rose". Ties go to the first
# matching line, so a perfectly grey image is "Orange".
hue_region <- function(r, g, b) {
  dplyr::case_when(
    r >= g & g >= b ~ "Orange",
    g >  r & r >= b ~ "Chartreuse",
    g >= b & b >  r ~ "Spring green",
    b >  g & g >= r ~ "Azure",
    b >  r & r >  g ~ "Violet",
    r >= b & b >  g ~ "Rose"
  )
}


# Mean and spread of an angle measured in turns (0-1) ------------------------
#
# Each hue is treated as a point on a circle; we average the points and read
# off the angle (mean) and how tightly they cluster (circular sd).
circular_summary <- function(turns) {
  angle  <- turns * 2 * pi
  s      <- mean(sin(angle))
  c      <- mean(cos(angle))
  length <- sqrt(s^2 + c^2)   # 1 = all the same hue, 0 = spread evenly

  list(
    mean = (atan2(s, c) / (2 * pi)) %% 1,
    sd   = sqrt(-2 * log(length)) / (2 * pi)
  )
}
