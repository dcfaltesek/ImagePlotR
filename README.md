# ImagePlotR
# OBSOLETE - function calls are the same; rewriting for the refactoring
A tidyverse aligned visual analysis package.

A [full tutorial](http://www.danielfaltesek.com/image_tutorial.html) is available. The purpose of this package is to put the power of image plotting in the hands of anyone who can operate in the tidyverse.

The name of this package was changed due to the abuse of the letter X by Elon Musk. The X in the context of this package was about version control, not anything else.

## Usage

Every function takes a tibble with one row per image and **returns** a tibble
(nothing is written to your global environment), so results can be piped and
joined by `image_id`.

```r
library(ImagePlotR)
library(dplyr)

images <- load_images("Images") |>
  convert_and_import()            # optional: clean PNG copies

colours  <- color_analysis(images)
thirds   <- thirds_images(images)
symmetry <- symmetry_analysis(images)
edges    <- edge_analysis(images)

# One row per image with every measure
all_measures <- images |>
  left_join(colours,  by = c("image_id", "local_path")) |>
  left_join(thirds,   by = c("image_id", "local_path")) |>
  left_join(symmetry, by = c("image_id", "local_path"))

# Plot the images themselves (needs the ggimage package)
all_measures |>
  imageplot_output(x = mean_hue, y = luminance, alpha = 0.8)
```

## Changes in 0.1.0

* Functions return their results instead of assigning global variables
  (`images`, `colors_results`, ...). Write `images <- load_images("Images")`.
* Width and height were swapped when building regions, so thirds, edge and
  symmetry results were wrong for non-square images. Fixed.
* Fixed region typos (missing `* width` / `* height`), the one-row "bottom
  half" and near-whole-image "right half" in `symmetry_analysis()`, and the
  bracket errors in the diagonal averages.
* `thirds_images()` compared the wrong bands for the lower line and weighted
  the rest of the image inversely to its area. It now compares the band
  around each line with the rest of the image, and runs edge detection once
  per image instead of four times.
* `color_analysis()`: `hue_region` could never return "Azure" and called
  blue images "Rose"; mean hue is now circular; `deviation_value` was
  missing; results no longer depend on a random sample.
* `convert_and_import()` now names files predictably, so converted files
  stay matched to their originals.
* `fluency()` gives vertical and horizontal symmetry their own columns
  instead of duplicating rows.
* `imageplot_output()` uses tidy evaluation instead of `eval(parse())`, and
  accepts bare or quoted column names.
* Package is now named `ImagePlotR` (was `ImagePlotX`), has a valid MIT
  license, declares all its dependencies, and no longer needs `imager`,
  `colordistance`, `moments` or `here`. `ggimage`, `imagefluency` and
  `tesseract` are optional.
* Added tests with synthetic images.
