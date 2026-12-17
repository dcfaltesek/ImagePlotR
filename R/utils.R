# ---------------------------------------------------------------------------
# utils.R — small internal helpers shared by the analysis functions.
#
# None of these are exported. They exist so that every analysis function
# reads an image the same way and measures position the same way.
# ---------------------------------------------------------------------------


# Check that the input is a data frame with a `local_path` column -----------
#
# Every analysis function takes the tibble made by load_images() (or by
# convert_and_import()). This gives a clear error message when it doesn't.
check_images <- function(images) {
  if (!is.data.frame(images) || !"local_path" %in% names(images)) {
    stop(
      "`images` must be a data frame with a `local_path` column, ",
      "such as the output of load_images().",
      call. = FALSE
    )
  }
  # Add an image_id if the user built their own data frame without one
  if (!"image_id" %in% names(images)) {
    images$image_id <- seq_len(nrow(images))
  }
  images
}


# Run one function over every image and stack the results -------------------
#
# `.f` receives one file path and must return a one-row data frame.
# The result keeps `image_id` and `local_path` in front so it can be joined
# back to the original images tibble with dplyr::left_join().
map_images <- function(images, .f) {
  images <- check_images(images)
  purrr::map(images$local_path, .f) |>
    dplyr::bind_rows() |>
    dplyr::mutate(
      image_id   = images$image_id,
      local_path = images$local_path,
      .before    = 1
    )
}


# Turn an image into a tibble of Canny edge pixels ---------------------------
#
# Returns one row per pixel with:
#   x       column number, 1 = left edge of the image   (width direction)
#   y       row number,    1 = top edge of the image    (height direction)
#   x_frac  x as a share of the width, 0 to 1
#   y_frac  y as a share of the height, 0 to 1
#   value   1 if the pixel is on an edge, 0 if not
#
# The original code mixed up width and height when it built its regions.
# Using x_frac / y_frac everywhere means a region like "left third" is
# always measured against the width, and "top half" against the height,
# whatever shape the image is.
edge_pixels <- function(path) {
  img <- magick::image_read(path) |>
    magick::image_convert(type = "Grayscale") |>
    magick::image_canny()

  # as.integer() on image_data() gives an array of [height, width, channel]
  pixels <- as.integer(magick::image_data(img, channels = "gray"))[, , 1]
  height <- nrow(pixels)
  width  <- ncol(pixels)

  tibble::tibble(
    # Matrices are stored column by column, so rows (y) cycle fastest
    y     = rep(seq_len(height), times = width),
    x     = rep(seq_len(width),  each  = height),
    value = as.vector(pixels) / 255
  ) |>
    dplyr::mutate(
      # Use the pixel centre so a pixel is never exactly on a boundary
      x_frac = (x - 0.5) / width,
      y_frac = (y - 0.5) / height
    )
}


# Shape statistics ------------------------------------------------------------
#
# Same definitions as moments::skewness() and moments::kurtosis()
# (population moments, not excess kurtosis), written out here so the
# package needs one less dependency.
skewness <- function(v) {
  centred <- v - mean(v)
  mean(centred^3) / mean(centred^2)^1.5
}

kurtosis <- function(v) {
  centred <- v - mean(v)
  mean(centred^4) / mean(centred^2)^2
}
