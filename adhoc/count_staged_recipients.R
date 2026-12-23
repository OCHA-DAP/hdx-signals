#' One-off, read-only: number of recipients of the staged ACAPS drafts
#'
#' Prints totals only, never email addresses.

box::use(
  dplyr,
  httr2
)

box::use(
  src/email/mailchimp/base_api,
  cs = src/utils/cloud_storage
)

get_mc <- function(..., lists_api, query = list()) {
  base_api$mc_api(lists_api = lists_api) |>
    httr2$req_url_path_append(...) |>
    httr2$req_url_query(!!!query) |>
    httr2$req_perform() |>
    httr2$resp_body_json()
}

indicator_id <- "acaps_inform_severity"
df <- cs$read_az_file(cs$signals_path(indicator_id, dry_run = FALSE))
campaign_id <- unique(df$campaign_id_email)

info <- get_mc("campaigns", campaign_id, lists_api = FALSE)
segment_id <- info$recipients$segment_opts$saved_segment_id
cat("\nDraft status: ", info$status, " | recipients: ", info$recipients$recipient_count, "\n", sep = "")

df_ind <- dplyr$filter(cs$read_az_file("input/indicator_mapping.parquet"), indicator_id == !!indicator_id)
cat("Segment in draft: ", segment_id, " | segment in mapping: ", df_ind$static_segment, "\n", sep = "")

segment <- get_mc("segments", segment_id, lists_api = TRUE)
cat("Segment: ", segment$name, " | type: ", segment$type, " | member_count: ", segment$member_count,
    " | updated: ", segment$updated_at, "\n", sep = "")

# the members themselves, which does not rely on the stored total
members <- get_mc("segments", segment_id, "members", lists_api = TRUE,
                  query = list(count = 1000, fields = "total_items,members.status"))
cat("Members listed: ", length(members$members), " | total_items: ", members$total_items, "\n", sep = "")
print(table(vapply(members$members, \(x) x$status, character(1))))

checklist <- get_mc("campaigns", campaign_id, "send-checklist", lists_api = FALSE)
cat("Ready to send: ", checklist$is_ready, "\n", sep = "")
for (item in checklist$items) {
  if (item$type != "success") cat("  ", item$type, " | ", item$heading, "\n", sep = "")
}
