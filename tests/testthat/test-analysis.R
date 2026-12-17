# Each test below checks a result we know in advance from how the test image
# was drawn. Several would have failed on the original code.

# --- Loading -----------------------------------------------------------------

test_that("load_images returns a tibble and skips non-image files", {
  images <- make_test_images(a = black_box(.1, .2, .1, .2),
                             b = black_box(.6, .7, .6, .7))
  folder <- dirname(images$local_path[1])
  writeLines("not an image", file.path(folder, ".DS_Store"))

  reloaded <- load_images(folder)
  expect_s3_class(reloaded, "tbl_df")
  expect_equal(reloaded$file_name, c("a.png", "b.png"))
  expect_equal(reloaded$image_id, 1:2)
  # Nothing is written into the global environment any more
  expect_false(exists("images", envir = globalenv()))
})

test_that("convert_and_import keeps each converted file on its original's row", {
  # Names chosen so random renaming + sorting would have reordered them
  images <- make_test_images(z_red  = solid_colour(255, 0, 0),
                             a_blue = solid_colour(0, 0, 255),
                             m_green = solid_colour(0, 255, 0))
  out <- withr::local_tempfile()

  converted <- convert_and_import(images, out_dir = out)

  expect_equal(converted$old_local_path, images$local_path)
  expect_true(all(file.exists(converted$local_path)))
  # The colour of each converted file matches the original on that row
  expect_equal(color_analysis(converted)$hue_region,
               color_analysis(images)$hue_region)
  expect_identical(convert_and_importB(images, out_dir = out)$local_path,
                   converted$local_path)
})

# --- Rule of thirds ----------------------------------------------------------

test_that("thirds_images finds a shape on the LEFT third of a wide image", {
  images <- make_test_images(left = black_box(.28, .38, .1, .9))
  res <- thirds_images(images)

  expect_gt(res$left_vert, 0)
  expect_gt(res$left_vert, res$right_vert)
  expect_equal(res$hor_focal, "Left")
})

test_that("thirds_images tells the upper third from the lower third", {
  images <- make_test_images(a_high = black_box(.1, .9, .28, .38),
                             b_low  = black_box(.1, .9, .62, .72))
  res <- thirds_images(images)

  expect_equal(res$vert_focal, c("High", "Low"))
  expect_gt(res$high_hor[1], 0)
  expect_gt(res$low_hor[2], 0)
})

# --- Symmetry ----------------------------------------------------------------

test_that("symmetry_analysis signs match where the shape is", {
  # Files load in alphabetical order, so prefix names to fix the row order
  images <- make_test_images(a_top_left     = black_box(.1, .3, .1, .3),
                             b_bottom_right = black_box(.7, .9, .7, .9),
                             c_top_right    = black_box(.7, .9, .1, .3))
  res <- symmetry_analysis(images)

  # Top-left shape: more ink at the top, on the left, above the diagonal
  expect_gt(res$horiz[1], 0)
  expect_gt(res$vert[1], 0)
  expect_gt(res$central_diagonal[1], 0)

  # Bottom-right shape: everything flips
  expect_lt(res$horiz[2], 0)
  expect_lt(res$vert[2], 0)
  expect_lt(res$central_diagonal[2], 0)

  # Top-right shape: top but NOT left
  expect_gt(res$horiz[3], 0)
  expect_lt(res$vert[3], 0)
})

test_that("a perfectly mirrored image scores zero", {
  both <- function(canvas) {
    canvas <- black_box(.1, .3, .2, .4)(canvas)
    black_box(.7, .9, .2, .4)(canvas)
  }
  res <- symmetry_analysis(make_test_images(mirrored = both))
  expect_equal(res$vert, 0, tolerance = 1e-3)
})

# --- Edge grid ---------------------------------------------------------------

test_that("edge_analysis puts a top-right shape in cell R4", {
  images <- make_test_images(top_right = black_box(.8, .95, .05, .2))
  res <- edge_analysis(images)

  edge_cols <- paste0("R", 1:16, "_edge")
  totals <- unlist(res[edge_cols])

  expect_equal(names(which.max(totals)), "R4_edge")
  expect_equal(sum(totals[-4]), 0)
  # image_id, local_path, then 4 measures x 16 cells; one row per image
  expect_equal(dim(res), c(1, 2 + 64))
  expect_equal(names(res)[3:6],
               c("R1_edge", "R1_edge_dev", "R1_kurtosis", "R1_skewness"))
})

# --- Colour ------------------------------------------------------------------

test_that("hue_region labels all six tertiary regions", {
  images <- make_test_images(
    a_orange     = solid_colour(230, 120, 20),
    b_chartreuse = solid_colour(120, 230, 20),
    c_spring     = solid_colour(20, 230, 120),
    d_azure      = solid_colour(10, 50, 200),   # clear sky: was "Rose" before
    e_violet     = solid_colour(120, 20, 230),
    f_rose       = solid_colour(230, 20, 120)
  )
  res <- color_analysis(images)

  expect_equal(res$hue_region, c("Orange", "Chartreuse", "Spring green",
                                 "Azure", "Violet", "Rose"))
})

test_that("color_analysis returns each column once, including deviation_value", {
  res <- color_analysis(make_test_images(red = solid_colour(255, 0, 0)))

  expect_false(anyDuplicated(names(res)) > 0)
  expect_true("deviation_value" %in% names(res))
  expect_equal(res$mean_red, 255)
  expect_equal(res$mean_blue, 0)
})

test_that("mean hue of reds either side of 0 is red, not cyan", {
  half_and_half <- function(canvas) {
    canvas <- solid_colour(255, 0, 25)(canvas)            # hue just below 1
    w <- dim(canvas)[2]
    canvas[, 1:(w / 2), ] <- rep(c(1, 25 / 255, 0), each = dim(canvas)[1] * w / 2)
    canvas                                                 # hue just above 0
  }
  res <- color_analysis(make_test_images(reds = half_and_half))

  # Distance from red (0 or 1) on the colour wheel
  distance_from_red <- min(res$mean_hue, 1 - res$mean_hue)
  expect_lt(distance_from_red, 0.02)
})

# --- Metadata ----------------------------------------------------------------

test_that("measure_images reports width and height the right way round", {
  res <- measure_images(make_test_images(a = black_box(.1, .2, .1, .2)),
                        ocr = FALSE)
  expect_equal(res$width, 300)
  expect_equal(res$height, 120)
  expect_true(is.na(res$text))
})

# --- Plotting ----------------------------------------------------------------

test_that("imageplot_output accepts bare and quoted column names", {
  skip_if_not_installed("ggimage")
  colours <- color_analysis(make_test_images(a = solid_colour(255, 0, 0),
                                             b = solid_colour(0, 0, 255)))

  bare   <- imageplot_output(colours, x = mean_hue, y = luminance, alpha = .5)
  quoted <- imageplot_output(colours, "mean_hue", "luminance", .5)
  expect_s3_class(bare, "ggplot")
  expect_s3_class(quoted, "ggplot")
})
