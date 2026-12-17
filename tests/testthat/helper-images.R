# ---------------------------------------------------------------------------
# Helpers that build small test images with known answers.
# Images are deliberately NOT square (wide: 300 x 120) because the original
# bugs mixed up width and height, which square images would hide.
# ---------------------------------------------------------------------------

# Write an image to a temp folder and return a load_images()-style tibble.
#
# `draw` is a function that takes a white [height, width, 3] array (values
# 0-1) and returns it with something drawn on it.
make_test_images <- function(..., width = 300, height = 120,
                             .env = parent.frame()) {
  draws <- list(...)

  # Fresh temp folder, deleted automatically when the test finishes
  folder <- withr::local_tempfile(.local_envir = .env)
  dir.create(folder)

  purrr::iwalk(draws, function(draw, name) {
    canvas <- array(1, dim = c(height, width, 3))   # white
    canvas <- draw(canvas)
    magick::image_write(magick::image_read(canvas),
                        file.path(folder, paste0(name, ".png")))
  })

  load_images(folder)
}

# Draw a black filled rectangle. Positions are shares of width / height.
black_box <- function(x0, x1, y0, y1) {
  function(canvas) {
    h <- dim(canvas)[1]
    w <- dim(canvas)[2]
    rows <- max(1, round(y0 * h)):round(y1 * h)
    cols <- max(1, round(x0 * w)):round(x1 * w)
    canvas[rows, cols, ] <- 0
    canvas
  }
}

# Fill the whole image with one colour (values 0-255)
solid_colour <- function(r, g, b) {
  function(canvas) {
    canvas[, , 1] <- r / 255
    canvas[, , 2] <- g / 255
    canvas[, , 3] <- b / 255
    canvas
  }
}
