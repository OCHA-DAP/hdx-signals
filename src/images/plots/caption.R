box::use(glue)

box::use(
  src/utils/location_codes,
  src/utils/formatters,
  cs = src/utils/cloud_storage
)

#' Generate caption based on ISO3 code and dataset
#'
#' Takes in an `indicator_id` and `iso3` code, and returns a caption based on these
#' values. Indicator sourcing pulled from `input/indicator_mapping.parquet`. If
#' `map` is true, then adds in boundary information from
#' `input/locations_metadata.parquet`. Both files are read on the first call
#' that needs them and cached, so loading the module does not connect to Azure.
#'
#' @param indicator_id Indicator ID
#' @param iso3 ISO3 code
#' @param map Whether or not it's for a map. If `TRUE`, adds in boundary data
#'     sourcing.
#' @param extra_boundary_source Extra boundary source, if mapping data from
#'     outside the admin0 shape, such as IPC areas. Only used if `map` is `TRUE`
#'     and `!is.null(extra_boundary_source)`.
#' @param extra_caption Extra caption to add as the first line.
#'
#' @export
caption <- function(
    indicator_id,
    iso3,
    map = FALSE,
    extra_boundary_source = NULL,
    extra_caption = NULL) {
  df_ind <- cs$read_az_file_cached("input/indicator_mapping.parquet")
  ind_source <- df_ind$data_source[df_ind$indicator_id == indicator_id]
  if (map) {
    df_metadata <- cs$read_az_file_cached("input/locations_metadata.parquet")
    map_source <- paste0(
      "; Boundaries - ",
      df_metadata$boundary_source[df_metadata$iso3 == iso3]
    )

    if (!is.null(extra_boundary_source)) {
      map_source <- paste(map_source, extra_boundary_source, sep = ", ")
    }

    map_caveat <- paste(
      "The boundaries and names shown and the designations used on this map",
      "do not imply official endorsement or acceptance by the United Nations.",
      sep = "\n"
    )
  } else {
    map_source <- ""
    map_caveat <- ""
  }

  if (is.null(extra_caption)) {
    extra_txt <- ""
  } else {
    extra_txt <- paste0(wrap_lines(extra_caption), "\n")
  }

  glue$glue(
    "{extra_txt}",
    "Data source: {ind_source}{map_source}\n",
    "{location_codes$iso3_to_names(iso3)}, created {formatters$format_date(Sys.Date())}",
    "\n{map_caveat}"
  )
}

# characters of the caption that fit on a line of the image
caption_width <- 100

#' Wrap the lines of a note to the width of the image
#'
#' @param text Note, possibly of several lines
#'
#' @returns Note with every line wrapped to `caption_width` characters
wrap_lines <- function(text) {
  lines <- strsplit(text, "\n", fixed = TRUE)[[1]]
  paste(unlist(lapply(lines, strwrap, width = caption_width)), collapse = "\n")
}
