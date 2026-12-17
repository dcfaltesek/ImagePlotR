# ---------------------------------------------------------------------------
# loading.R — find images on disk and (optionally) convert them to PNG.
# ---------------------------------------------------------------------------


#' Load all images in a folder
#'
#' Lists the image files in a folder and returns them as a tibble, one row
#' per image. Every other function in the package takes this tibble.
#'
#' Unlike earlier versions, the result is *returned* rather than written to
#' a global variable called `images`, so assign it yourself:
#' `images <- load_images("Images")`.
#'
#' @param folder Folder where the images are stored.
#' @param pattern Regular expression for the files to keep. The default
#'   keeps common image formats and skips stray files such as `.DS_Store`.
#'
#' @return A tibble with columns `image_id`, `file_name`, `local_path`
#'   (the path as given) and `global_path` (the full absolute path).
#' @export
#'
#' @examples
#' \dontrun{
#' images <- load_images("Images")
#' }
load_images <- function(folder,
                        pattern = "\\.(png|jpe?g|gif|bmp|tiff?|webp)$") {
  if (!dir.exists(folder)) {
    stop("Folder not found: ", folder, call. = FALSE)
  }

  # List matching files in a stable (alphabetical) order
  paths <- list.files(folder, pattern = pattern,
                      full.names = TRUE, ignore.case = TRUE)

  if (length(paths) == 0) {
    warning("No image files found in ", folder, call. = FALSE)
  }

  tibble::tibble(
    image_id    = seq_along(paths),
    file_name   = basename(paths),
    local_path  = paths,
    # normalizePath() works whether `folder` was relative or absolute
    # (the old version pasted here::here() in front of an absolute path)
    global_path = normalizePath(paths, winslash = "/", mustWork = FALSE)
  )
}


#' Convert images to clean PNG files
#'
#' Reads every image, converts it to PNG, strips metadata (which fixes
#' files with corrupted colour profiles), and writes it to `out_dir`.
#'
#' Each converted file is named after its image id and original file name
#' (for example `0007_beach.png`), and the new path is added as a column on
#' the same row. The original version saved files under random names and
#' then matched them back to the originals by sort order, which mixed up
#' which converted file belonged to which original.
#'
#' @param images A tibble from [load_images()].
#' @param out_dir Folder to write the PNG files to. Created if needed.
#'
#' @return The `images` tibble with `local_path` now pointing at the
#'   converted PNG and the original path kept in `old_local_path`.
#' @export
#'
#' @examples
#' \dontrun{
#' converted_images <- load_images("Images") |> convert_and_import()
#' }
convert_and_import <- function(images, out_dir = "converted") {
  images <- check_images(images)
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

  # Build one predictable output name per input file
  stem      <- tools::file_path_sans_ext(basename(images$local_path))
  new_paths <- file.path(out_dir, sprintf("%04d_%s.png", images$image_id, stem))

  # Convert each file; walk2() is used because we only want the side effect
  purrr::walk2(images$local_path, new_paths, convert_one_image)

  images |>
    dplyr::mutate(
      old_local_path = local_path,
      local_path     = new_paths,
      global_path    = normalizePath(new_paths, winslash = "/", mustWork = FALSE)
    )
}


#' @rdname convert_and_import
#' @details `convert_and_importB()` is kept so older scripts still run. It
#'   was written to keep the original file order, which
#'   `convert_and_import()` now always does, so the two are identical.
#' @export
convert_and_importB <- function(images, out_dir = "converted") {
  convert_and_import(images, out_dir = out_dir)
}


# Read one image, convert to PNG, strip metadata, write it out --------------
convert_one_image <- function(from, to) {
  magick::image_read(from) |>
    magick::image_convert(format = "png", matte = TRUE) |>
    magick::image_strip() |>
    magick::image_write(path = to, format = "png")
  invisible(to)
}
