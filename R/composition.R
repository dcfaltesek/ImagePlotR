# ---------------------------------------------------------------------------
# composition.R — edge-based measures of where the "ink" is in an image.
#
# All three functions start the same way: run a Canny edge detector, giving
# a 0/1 value for every pixel (1 = edge), then compare regions of the image.
# Regions are defined with x_frac (share of the WIDTH, 0 = left) and
# y_frac (share of the HEIGHT, 0 = top) from edge_pixels() in utils.R.
# ---------------------------------------------------------------------------


#' Edge analysis on a 4 x 4 grid
#'
#' Splits each image into a 4 x 4 grid and describes the Canny edges in
#' each of the 16 cells. Cells are numbered left to right, top to bottom:
#' `R1` is the top-left cell, `R4` the top-right, `R16` the bottom-right.
#'
#' The total edge count shows how much "ink" is in a cell; the standard
#' deviation, kurtosis and skewness describe its character. Totals grow
#' with image size, so compare images of similar size (or resize them first).
#'
#' @param images A tibble from [load_images()].
#'
#' @return A tibble with `image_id`, `local_path`, then for each cell `n`:
#'   `Rn_edge` (total edges), `Rn_edge_dev` (standard deviation),
#'   `Rn_kurtosis` and `Rn_skewness`.
#' @export
#'
#' @examples
#' \dontrun{
#' edged_images <- images |> edge_analysis()
#' }
edge_analysis <- function(images) {
  map_images(images, edge_one_image)
}

edge_one_image <- function(path) {
  edge_pixels(path) |>
    dplyr::mutate(
      # Which row / column of the 4 x 4 grid each pixel falls in (1 to 4)
      grid_row = grid_cell(y_frac, 4),
      grid_col = grid_cell(x_frac, 4),
      # Number cells 1-16, reading left to right then top to bottom
      region   = (grid_row - 1) * 4 + grid_col
    ) |>
    dplyr::group_by(region) |>
    dplyr::summarise(
      edge     = sum(value),
      edge_dev = stats::sd(value),
      kurtosis = kurtosis(value),
      skewness = skewness(value),
      .groups  = "drop"
    ) |>
    # One row per image: R1_edge, R1_edge_dev, R1_kurtosis, R1_skewness, R2_...
    tidyr::pivot_wider(
      names_from  = region,
      values_from = c(edge, edge_dev, kurtosis, skewness),
      names_glue  = "R{region}_{.value}",
      names_vary  = "slowest"
    )
}


#' Image symmetry along three axes
#'
#' Compares the amount of edge "ink" on opposite sides of the image.
#' Values near zero mean balanced (symmetrical).
#'
#' * `horiz`: top half minus bottom half. Positive = more ink at the top.
#' * `vert`: left half minus right half. Positive = more ink on the left.
#' * The diagonal measures compare regions that mirror each other across
#'   the diagonal running from the bottom-left to the top-right corner.
#'   Positive = more ink on the upper-left side. `central_diagonal` uses the
#'   top-left and bottom-right quarters, `corners_diagonal` uses smaller
#'   regions nearer the corners, and `diagonal_overall` averages both.
#'
#' @param images A tibble from [load_images()].
#'
#' @return A tibble with `image_id`, `local_path`, `horiz`, `sd_top`,
#'   `sd_bottom`, `vert`, `sd_left`, `sd_right`, `central_diagonal`,
#'   `corners_diagonal` and `diagonal_overall`.
#' @export
#'
#' @examples
#' \dontrun{
#' symmetry_images <- images |> symmetry_analysis()
#' }
symmetry_analysis <- function(images) {
  map_images(images, symmetry_one_image)
}

symmetry_one_image <- function(path) {
  edges <- edge_pixels(path)

  # Split into halves. Every pixel lands in exactly one half.
  # (The old code's "bottom" half was a single row, and its "right" half
  # was almost the whole image.)
  top    <- edges$value[edges$y_frac <  0.5]
  bottom <- edges$value[edges$y_frac >= 0.5]
  left   <- edges$value[edges$x_frac <  0.5]
  right  <- edges$value[edges$x_frac >= 0.5]

  # Mean edges in a rectangle, given as shares of width (x) and height (y)
  box_mean <- function(x0, x1, y0, y1) {
    inside <- edges$x_frac >= x0 & edges$x_frac < x1 &
              edges$y_frac >= y0 & edges$y_frac < y1
    mean(edges$value[inside])
  }

  # Each pair = a region and its mirror image across the bottom-left to
  # top-right diagonal. A point (x, y) mirrors to (1 - y, 1 - x).
  A <- box_mean(0, .5, 0, .5)             - box_mean(.5, 1, .5, 1)        # quarters
  B <- box_mean(.5, .75, 0, .25)          - box_mean(.75, 1, .25, .5)
  C <- box_mean(0, .25, .5, .75)          - box_mean(.25, .5, .75, 1)
  D <- box_mean(0, .125, .75, .875)       - box_mean(.125, .25, .875, 1)  # small corners
  E <- box_mean(.75, .875, 0, .125)       - box_mean(.875, 1, .125, .25)

  tibble::tibble(
    horiz     = mean(top) - mean(bottom),
    sd_top    = stats::sd(top),
    sd_bottom = stats::sd(bottom),
    vert      = mean(left) - mean(right),
    sd_left   = stats::sd(left),
    sd_right  = stats::sd(right),
    central_diagonal = A,
    # Brackets fixed: the old code divided only the last term by 3
    corners_diagonal = (B + C + (D + E) / 2) / 3,
    diagonal_overall = (A + (B + C) / 2 + (D + E) / 2) / 3
  )
}


#' Rule of thirds
#'
#' Measures how much edge activity sits on each of the four rule-of-thirds
#' lines of a traditional photographic layout. For each line, a band one
#' third of the image wide is centred on it, and the score is the mean
#' edges inside the band minus the mean edges in the rest of the image.
#' Positive = more activity on that line than elsewhere.
#'
#' @param images A tibble from [load_images()].
#'
#' @return A tibble with `image_id`, `local_path`, `low_hor` (lower
#'   horizontal line), `high_hor` (upper horizontal line), `left_vert`,
#'   `right_vert`, and the stronger of each pair as `vert_focal`
#'   ("High"/"Low") and `hor_focal` ("Left"/"Right").
#' @export
#'
#' @examples
#' \dontrun{
#' thirds_results <- images |> thirds_images()
#' }
thirds_images <- function(images) {
  map_images(images, thirds_one_image) |>
    dplyr::mutate(
      vert_focal = dplyr::if_else(low_hor > high_hor, "Low", "High"),
      hor_focal  = dplyr::if_else(left_vert > right_vert, "Left", "Right")
    )
}

thirds_one_image <- function(path) {
  # Edge detection runs once per image (it used to run four times)
  edges <- edge_pixels(path)

  # Score for one line: edges near the line minus edges everywhere else.
  # `position` is a share of the image (1/3 or 2/3) along `frac`.
  line_score <- function(frac, position) {
    near_line <- abs(frac - position) < 1 / 6
    mean(edges$value[near_line]) - mean(edges$value[!near_line])
  }

  tibble::tibble(
    low_hor    = line_score(edges$y_frac, 2 / 3),  # y runs top to bottom
    high_hor   = line_score(edges$y_frac, 1 / 3),
    left_vert  = line_score(edges$x_frac, 1 / 3),
    right_vert = line_score(edges$x_frac, 2 / 3)
  )
}


# Which of `n` equal slices a 0-1 share falls in (1 to n) --------------------
grid_cell <- function(frac, n) {
  pmin(floor(frac * n) + 1, n)
}
