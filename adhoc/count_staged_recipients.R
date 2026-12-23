#' One-off, read-only: number of recipients of the staged ACAPS drafts
#'
#' Prints totals only, never email addresses.

box::use(dplyr)

box::use(
  src/email/mailchimp/campaigns,
  src/email/mailchimp/segments,
  cs = src/utils/cloud_storage
)

indicator_id <- "acaps_inform_severity"
df <- cs$read_az_file(cs$signals_path(indicator_id, dry_run = FALSE))
cat("\nStaged locations: ", paste(df$iso3, collapse = ", "), "\n", sep = "")

for (col in c("campaign_id_email", "campaign_id_archive")) {
  info <- campaigns$mc_campaign_info(unique(df[[col]]))
  cat(col, " | status: ", info$status, " | recipients: ", info$recipients$recipient_count, "\n", sep = "")
}

df_ind <- dplyr$filter(cs$read_az_file("input/indicator_mapping.parquet"), indicator_id == !!indicator_id)
cat("Members in the email segment: ", segments$mc_segment_member_count(df_ind$static_segment), "\n", sep = "")
