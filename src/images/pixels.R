box::use(
  gg = ggplot2
)

# Images are designed at the width they are shown at in the email: the 660
# pixel column minus the 24 pixel padding of the text blocks on each side.
# A 6 inch wide canvas is shown at that width. Narrower canvases are shown at
# the same width, so their sizes are scaled down with `scale`, the width of
# the canvas over 6 inches, to look the same.
canvas_inches <- 6

#' Width of the images as shown in the email, in pixels
#'
#' @export
display_pixels <- 612

# images are saved at twice the display size, to stay sharp on dense screens
export_pixels <- 2 * display_pixels

#' Pixels of the image as shown in the email, in inches of canvas
#'
#' @param pixels Size in pixels
#' @param scale Width of the canvas over 6 inches
#'
#' @returns Size in inches
#'
#' @export
px <- function(pixels, scale = 1) {
  pixels * scale * canvas_inches / display_pixels
}

#' Font size in pixels as points, for theme elements
#'
#' @inheritParams px
#'
#' @returns Size in points
#'
#' @export
px_pt <- function(pixels, scale = 1) {
  px(pixels, scale) * 72
}

#' Font size in pixels as the `size` of a text layer
#'
#' @inheritParams px
#'
#' @returns Size in millimetres
#'
#' @export
px_text <- function(pixels, scale = 1) {
  px_pt(pixels, scale) / gg$.pt
}

#' Line width in pixels as the `linewidth` of a layer
#'
#' @inheritParams px
#'
#' @returns Line width in the units of ggplot2
#'
#' @export
px_line <- function(pixels, scale = 1) {
  px(pixels, scale) * 96 / gg$.pt
}

#' Resolution that saves a canvas at twice its display width
#'
#' @param width Width of the canvas in inches
#'
#' @returns Dots per inch
#'
#' @export
export_dpi <- function(width) {
  export_pixels / width
}
