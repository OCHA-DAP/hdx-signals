box::use(
  base64enc,
  httr2,
  ggplot2,
  png,
  grid,
  knitr,
  magick, # nolint silent requirement for cropping file
  gt,
  showtext
)

box::use(
  src/email/mailchimp/base_api,
  src/email/mailchimp/folders,
  src/images/pixels,
  src/utils/hs_local,
  src/utils/temp_file
)

#' Upload image to Mailchimp
#'
#' Upload image to Mailchimp. Since Mailchimp requires that images within mails are
#' provided as links to the Mailchimp storage of the image itself, this is done
#' by encoding it and uploading it to Mailchimp using
#' the API. This function then returns the URL that can be used in the email
#' to link in the image using href.
#'
#' @param fp File path to the image
#' @param name Name of the object to be passed into the Mailchimp system.
#' @param folder Name of the file folder on Mailchimp.
#' @param preview Whether or not to preview the saved plot when `hs_local()`
#'     is `TRUE`.
#'
#' @returns URL string to reference object on Mailchimp servers
#'
#' @export
mc_upload_image <- function(fp, name, folder, preview = FALSE) {
  encoded_image <- encode_image(fp)
  # upload image to Mailchimp
  req <- base_api$mc_api(lists_api = FALSE) |>
    httr2$req_url_path_append(
      "file-manager",
      "files"
    ) |>
    httr2$req_body_json(
      data = list(
        file_data = encoded_image,
        name = name,
        folder_id = folders$mc_file_folder_id(folder)
      )
    )

  if (hs_local$hs_local()) {
    # print out the image and return the dry run
    data.frame(
      id = "test-image-id",
      url = mc_test_image_view(
        fp = fp,
        preview = preview
      )
    )
  } else {
    # upload the image and extract URL
    resp <- req |>
      httr2$req_perform() |>
      httr2$resp_body_json()

    data.frame(
      id = as.character(resp$id),
      url = resp$full_size_url
    )
  }
}

#' Upload table to Mailchimp
#'
#' Saves tables as a plot, and then uploads them to mailchimp
#' using `mc_upload_image()`.
#'
#' @param table table object
#' @param name Name of the object to be passed into the Mailchimp system.
#' @param folder Name of the file folder on Mailchimp.
#' @param height Height of the plot (in inches)
#' @param width Width of the plot (in inches)
#' @param crop Whether or not to run `knitr::plot_crop()` is run on the image
#'     to crop white space around the image automatically.
#' @param preview Whether or not to preview the saved plot when `hs_local()`
#'     is `TRUE`.
#'
#' @returns URL string to reference object on Mailchimp servers
#'
#' @export
mc_upload_table <- function(table, name, folder, height, width, crop = FALSE, preview = FALSE) {
  # Create a temporary file for the image
  fp <- temp_file$temp_file(fileext = ".png")

  gt$gtsave(data = table, filename = fp)
  # Optionally crop the image
  if (crop) {
    knitr$plot_crop(fp)
  }

  # Upload the image
  mc_upload_image(
    fp = fp,
    name = name,
    folder = folder,
    preview = preview
  )
}

#' Upload plot to Mailchimp
#'
#' Saves plots out with `ggplot2::ggsave()`, and then uploads them to mailchimp
#' using `mc_upload_image()`.
#'
#' @param plot `ggplot2::gplot` object
#' @param name Name of the object to be passed into the Mailchimp system.
#' @param folder Name of the file folder on Mailchimp.
#' @param height Height of the plot (in inches)
#' @param width Width of the plot (in inches)
#' @param crop Whether or not to run `knitr::plot_crop()` is run on the image
#'     to crop white space around the image automatically.
#' @param preview Whether or not to preview the saved plot when `hs_local()`
#'     is `TRUE`.
#'
#' @returns URL string to reference object on Mailchimp servers
#'
#' @examples
#' library(ggplot2)
#'
#'
#' p <- ggplot(mtcars) + geom_point(aes(x = mpg, y = wt))
#' mc_upload_plot(p, "test.jpg")
#'
#' @export
mc_upload_plot <- function(plot, name, folder, height, width, crop = FALSE, preview = FALSE, ...) {
  fp <- temp_file$temp_file(fileext = ".png")

  # saved at twice the width the image is shown at in the email; showtext
  # draws the text at the resolution it is told, which has to match
  # The plot is built first, as building it sets the resolution of its own.
  force(plot)
  dpi <- pixels$export_dpi(width)
  showtext$showtext_opts(dpi = dpi)

  ggplot2$ggsave(
    filename = fp,
    plot = plot,
    height = height,
    width = width,
    units = "in",
    dpi = dpi,
    ...
  )

  if (crop) {
    knitr$plot_crop(fp)
  }

  mc_upload_image(
    fp = fp,
    name = name,
    folder = folder,
    preview = preview
  )
}

#' Save and encode image
#'
#' Saves image to temporary filepath and then encodes this in base 64. Mailchimp
#' requires file uploads in base 64, so is a way to convert any image on the system
#' into the necessary format
#'
#' @param fp File path to the image
#'
#' @returns Raw encoded string of the image
encode_image <- function(fp) {
  # read image binary and encode
  image_binary <- readBin(
    con = fp,
    what = "raw",
    n = file.info(fp)$size
  )

  base64enc$base64encode(image_binary)
}

#' View image for testing
#'
#' Used if `hs_local()`, will read a saved out image and view directly the
#' png on the active graphics device for interactive testing.
#'
#' @returns `fp` directly
mc_test_image_view <- function(fp, preview = FALSE) {
  # read and view new plot
  if (preview) {
    png$readPNG(fp) |>
      grid$grid.raster()
  }

  paste0("file://", fp)
}
