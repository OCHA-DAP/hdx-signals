box::use(
  dplyr,
  purrr
)

box::use(
  src/email/mailchimp/segments,
  src/email/mailchimp/audience,
  src/utils/location_codes,
  src/utils/get_env,
  cs = src/utils/cloud_storage,
  src/utils/hs_dry_run
)

#' Generate email segmentation
#'
#' Generates the email segment to send with the specific campaign. There are
#' limitations in the Mailchimp API that prevents us from segmenting by complex
#' conditions. Since it only allows joining segment conditions with "any" or "all",
#' it is not able to capture our use case. This is because our interest groups
#' (the indicators and regions/locations) are stored as separate categories
#' in Mailchimp, so subsetting the audience by indicators and each region requires
#' a separate segment condition. So, segmenting with the "any" condition doesn't
#' work because that doesn't require the user subscribed to that indicator, it
#' just checks that it meets any of the region/indicator conditions. And using
#' "all" doesn't work because if we are trying to send for multiple regions, it
#' would only send to users subscribed to every region we are sending to.
#'
#' Thus, we need to create custom static segments (lists of emails to send to) by
#' filtering our audience manually. This function creates a manual segment for
#' the `indicator_id` and locations covered in the alert. The static segment is
#' saved with the `indicator_id` as its name, and overwritten every time, because
#' we do not need to maintain this segmentation in the long run.
#'
#' Who counts as subscribed to the indicator depends on the indicator's row in
#' `input/indicator_mapping.parquet`, see `mc_subscriber_emails()`.
#'
#' If `HS_DRY_RUN` is `TRUE`, the segment only keeps the subscribers that also
#' have the `hdx-signals-test` tag in Mailchimp, so a dry run never emails the
#' public audience. The tag is added to a contact by hand in Mailchimp.
#'
#' @param indicator_id Unique indicator ID
#' @param iso3 Vector of ISO3 codes to generate conditions for
#'
#' @returns Static segment ID from mailchimp.
#'
#' @export
mc_email_segment <- function(indicator_id, iso3) {
  df_ind <- cs$read_az_file_cached("input/indicator_mapping.parquet") |>
    dplyr$filter(indicator_id == !!indicator_id)

  emails <- mc_subscriber_emails(
    df_ind = df_ind,
    iso3 = iso3
  )

  # first we empty the segment before updating it
  segments$mc_update_static_segment(
    segment_id = df_ind$static_segment,
    segment_name = indicator_id,
    emails = list()
  )

  # then add back to it
  segments$mc_update_static_segment(
    segment_id = df_ind$static_segment,
    segment_name = indicator_id,
    emails = as.list(emails)
  )

  list(
    list_id = "e908cb9d48",
    segment_opts = list(
      saved_segment_id = df_ind$static_segment
    )
  )
}

#' Filter member emails for segmentation
#'
#' Filters out members from the full Mailchimp registration, and gets their
#' emails if they have subscribed to receive signals about a specific indicator
#' and to at least one of the locations, or regions of the locations, in `iso3`.
#'
#' The subscription to the indicator is read in one of two ways:
#'
#' * Public indicators have an interest that users tick on the sign-up form,
#'   stored in the `mc_interest` column of the mapping: `interest_emails()`.
#' * Indicators that are not on the sign-up form have `mc_interest` missing.
#'   Their recipients are contacts given the tag in the `mc_tag` column by hand
#'   in Mailchimp: `tag_emails()`.
#'
#' Both apply the `HS_DRY_RUN` restriction to the `hdx-signals-test` tag.
#'
#' @param df_ind Row of `input/indicator_mapping.parquet` for the indicator
#' @param iso3 Vector of ISO3 codes in the campaign
#'
#' @returns Character vector of email addresses
mc_subscriber_emails <- function(df_ind, iso3) {
  df_interests <- audience$mc_groups()

  # first we get the list of interest ids based on the iso3 codes
  regions <- unique(location_codes$iso3_to_regions(iso3))
  locations <- location_codes$iso3_to_names(iso3)
  # get the regional subscription IDs
  region_ids <- df_interests |>
    dplyr$filter(
      title %in% regions,
      name == "All locations in the region"
    ) |>
    dplyr$pull(
      interest_id
    )

  # find any IDs for subscribing to the specific location
  location_ids <- df_interests$interest_id[match(locations, df_interests$name, nomatch = 0)]
  geo_ids <- c(region_ids, location_ids)

  # filter members to the specific indicator, by interest if a public subscription
  # otherwise we filter by manual tagging for indicators that are privately added
  if (!is.na(df_ind$mc_interest)) {
    member_emails <- interest_emails(interest = df_ind$mc_interest, geo_ids = geo_ids)
  } else {
    # keeps members tagged with this indicator
    member_emails <- tag_emails(interest_tag = df_ind$mc_tag, geo_ids = geo_ids)
  }
  member_emails[!is.na(member_emails)]
}

#' Returns emails for specific indicator interest
#'
#' Gets the emails of members subscribed to the `interest` of the indicator
#' and to any of the `geo_ids`. If `HS_DRY_RUN` is `TRUE`, members without the
#' `hdx-signals-test` tag are dropped.
#'
#' @param interest Name of the indicator interest in Mailchimp
#' @param geo_ids Interest IDs of the locations and regions in the campaign
#'
#' @returns Character vector with the email of each member to send to and `NA`
#'     for the others
interest_emails <- function(interest, geo_ids) {
  df_interests <- audience$mc_groups()
  member_list <- audience$mc_members()

  interest_id <- df_interests$interest_id[match(tolower(interest), tolower(df_interests$name))]
  dry_run <- hs_dry_run$hs_dry_run()

  purrr$map_chr(
    .x = member_list,
    .f = \(member) {
      ind_interest <- member$interests[[interest_id]]
      if (ind_interest && (!dry_run || "hdx-signals-test" %in% purrr$map_chr(member$tags, \(tag) tag$name))) {
        # only check for locations if they were interested in the indicator
        # returns email if they were signed up to any of the geographies signalled
        # otherwise it returns an empty character vector
        if (any(as.logical(member$interests[geo_ids]))) {
          return(
            member$email_address
          )
        }
      }
      NA_character_
    }
  )
}

#' Returns emails for indicator tags
#'
#' Gets the emails of members that have the `interest_tag` of the indicator
#' and are subscribed to any of the `geo_ids`. If `HS_DRY_RUN` is `TRUE`, members
#' without the `hdx-signals-test` tag are dropped.
#'
#' @param interest_tag Name of the indicator tag in Mailchimp
#' @param geo_ids Interest IDs of the locations and regions in the campaign
#'
#' @returns Character vector with the email of each member to send to and `NA`
#'     for the others
tag_emails <- function(interest_tag, geo_ids) {
  member_list <- audience$mc_members()

  purrr$map_chr(
    .x = member_list,
    .f = \(member) {
      member_tags <- purrr$map_chr(member$tags, \(tag) tag$name)
      interest_tag <- interest_tag %in% member_tags
      if (interest_tag && (!hs_dry_run$hs_dry_run() || "hdx-signals-test" %in% member_tags)) {
        # only check for locations if they were interested in the indicator
        # returns email if they were signed up to any of the geographies signalled
        # otherwise it returns an empty character vector
        if (any(as.logical(member$interests[geo_ids]))) {
          return(
            member$email_address
          )
        }
      }
      NA_character_
    }
  )
}

#' Returns the archive segment ID
#'
#' Checks that the archive segment has just one member, and updates it if not.
#' Used to send the `_archive` campaign simply back to the HDX Signals email
#' address, not to any external recipients, see the `src/email` README.
#'
#' @returns Segment conditions for `hdx-signals-archive`, which is always ID 25085.
#'
#' @export
mc_archive_segment <- function() {
  # always ensure the segment just has one member
  if (segments$mc_segment_member_count(25085) != 1) {
    segments$mc_update_static_segment(
      segment_id = 25085,
      segment_name = "hdx-signals-archive",
      emails = list(get_env$get_env("HS_EMAIL"))
    )
  }

  list(
    list_id = "e908cb9d48",
    segment_opts = list(
      saved_segment_id = 25085
    )
  )
}
