# ---------------------------------------------------------------------------
# measure.R — file metadata, OCR text, and imagefluency scores.
# ---------------------------------------------------------------------------


#' Measure image metadata and read any text (OCR)
#'
#' Returns one row per image with its format, size and colour space, plus
#' the text found by optical character recognition.
#'
#' @param images A tibble from [load_images()].
#' @param ocr Run OCR? Needs the `tesseract` package. Set to `FALSE` to skip
#'   it, which is much faster. OCR text may be noise for images with no text.
#'
#' @return A tibble with `image_id`, `local_path`, `format`, `width`,
#'   `height`, `colorspace`, `matte`, `filesize`, `density` and `text`.
#' @export
#'
#' @examples
#' \dontrun{
#' measured_images <- images |> measure_images()
#' }
measure_images <- function(images, ocr = TRUE) {
  # Only try OCR if tesseract is actually installed
  if (ocr && !requireNamespace("tesseract", quietly = TRUE)) {
    warning("Install the `tesseract` package to read text; ",
            "returning NA for `text`.", call. = FALSE)
    ocr <- FALSE
  }

  map_images(images, function(path) {
    img  <- magick::image_read(path)
    info <- magick::image_info(img)
    info$text <- if (ocr) magick::image_ocr(img) else NA_character_
    info
  })
}


#' Processing-fluency scores (contrast, self-similarity, symmetry, complexity)
#'
#' Runs four tests from the `imagefluency` package on each image. This is
#' slow on large images.
#'
#' @param images A tibble from [load_images()].
#'
#' @return A tibble with `image_id`, `local_path`, `contrast`,
#'   `self_similarity`, `symmetry_vertical`, `symmetry_horizontal` and
#'   `complexity`.
#' @export
#'
#' @examples
#' \dontrun{
#' fluency_results <- images |> fluency()
#' }
fluency <- function(images) {
  if (!requireNamespace("imagefluency", quietly = TRUE)) {
    stop("fluency() needs the `imagefluency` package.", call. = FALSE)
  }

  map_images(images, function(path) {
    img <- imagefluency::img_read(path)

    # img_symmetry() returns TWO numbers (vertical and horizontal).
    # The old code put both in one column, which doubled every row and was
    # then patched with unique(). Here each gets its own column.
    sym <- imagefluency::img_symmetry(img)

    tibble::tibble(
      contrast            = imagefluency::img_contrast(img),
      self_similarity     = imagefluency::img_self_similarity(img),
      symmetry_vertical   = pick_named(sym, "vertical"),
      symmetry_horizontal = pick_named(sym, "horizontal"),
      complexity          = imagefluency::img_complexity(img)
    )
  })
}


# Take one named value from a vector, or NA if that name is missing
pick_named <- function(v, name) {
  if (name %in% names(v)) unname(v[[name]]) else NA_real_
}
