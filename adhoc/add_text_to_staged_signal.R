#' One-off: add a text to the summary of a staged signal
#'
#' Adds `new_text`, word for word, as a new paragraph at the end of
#' `summary_long` for one location in `output/{indicator_id}/signals.parquet`,
#' and rebuilds the two Mailchimp drafts from the stored content. The AI
#' summary, the images and the other locations are kept as they are. Nothing is
#' sent: the signal still has to be triaged.
#'
#' `PATCH_MODE` is `PREVIEW` (default, changes nothing) or `APPLY`.

box::use(
  dplyr,
  janitor
)

box::use(
  src/email/components/create_template,
  src/email/components/email_body,
  src/email/mailchimp/campaigns,
  src/signals/create_campaigns,
  src/signals/delete_campaign_content,
  src/signals/template_data,
  src/utils/hs_dry_run,
  src/utils/hs_first_run,
  src/utils/hs_local,
  cs = src/utils/cloud_storage
)

indicator_id <- "acaps_inform_severity"
iso3 <- "BGD"
signal_date <- as.Date("2026-12-01") # only this signal can be changed
new_text <- paste(
  "The increase reflects ACAPS' bi-annual update of humanitarian access, part of the index's Operating",
  "environment component. Since mid-September, the suspension of biometric enrolment has prevented new",
  "Rohingya arrivals from obtaining the cards they need to access assistance. Serious security incidents in",
  "the camps rose by 39% between July and September, and July floods damaged roads and bridges, disrupting",
  "aid delivery. These developments increased the Access score from moderate to high."
)

apply_patch <- identical(Sys.getenv("PATCH_MODE", unset = "PREVIEW"), "APPLY")
fn_signals <- cs$signals_path(indicator_id, dry_run = FALSE)

# 1. read the staged signals and add the text
df_old <- cs$read_az_file(fn_signals)
row <- which(df_old$iso3 == iso3 & df_old$date == signal_date)
if (length(row) != 1) {
  stop("Expected 1 staged signal for ", iso3, " on ", signal_date, ", found ", length(row), ". Nothing changed.", call. = FALSE)
}
if (is.na(df_old$summary_long[row])) {
  stop("The staged signal for ", iso3, " has no summary. Nothing changed.", call. = FALSE)
}
if (grepl(new_text, df_old$summary_long[row], fixed = TRUE)) {
  stop("The text is already in the staged signal. Nothing changed.", call. = FALSE)
}

df_new <- df_old
df_new$summary_long[row] <- paste0(df_old$summary_long[row], "<br><br>", new_text)

cat("\nStaged signals:\n")
cat(paste0("  ", df_old$iso3, " | ", df_old$date, " | ", df_old$alert_level, " | ", df_old$summary_short, "\n"), sep = "")
cat("\n--- BEFORE (", iso3, ") ---\n", df_old$summary_long[row], "\n", sep = "")
cat("\n--- AFTER (", iso3, ") ---\n", df_new$summary_long[row], "\n", sep = "")

# 2. check that the email can be built with the new text
content_cols <- c(names(template_data$alerts_template_full), names(template_data$campaign_content_template))
df_content <- df_new[, content_cols]
for (use_conditions in c(FALSE, TRUE)) {
  html <- email_body$create_body(
    campaign_details = list(title = "Check"),
    df_campaign_content = df_content,
    use_conditions = use_conditions
  ) |>
    create_template$create_template(banner_url = "")
  if (!grepl(new_text, html, fixed = TRUE)) {
    stop("The text is missing from the email. Nothing changed.", call. = FALSE)
  }
}
cat("\nThe email builds correctly with the new text.\n")

if (!apply_patch) {
  cat("\nPREVIEW only: nothing was changed.\n")
  quit(status = 0)
}

# 3. rebuild the drafts, which needs the settings of a live run
if (hs_local$hs_local() || hs_dry_run$hs_dry_run() || hs_first_run$hs_first_run()) {
  stop("HS_LOCAL, HS_DRY_RUN and HS_FIRST_RUN must all be FALSE. Nothing changed.", call. = FALSE)
}

fn_backup <- paste0("output/", indicator_id, "/backup/signals_", format(Sys.time(), "%Y%m%dT%H%M%S"), ".parquet")
cs$update_az_file(df_old, fn_backup)
cat("\nBackup saved to ", fn_backup, "\n", sep = "")

id_cols <- c("template_id_archive", "template_id_email", "campaign_id_archive", "campaign_id_email")
df_campaigns <- create_campaigns$create_campaigns(df_content, indicator_id)

df_new <- df_new |>
  dplyr$select(-dplyr$any_of(setdiff(names(df_campaigns), c("iso3", "date")))) |>
  dplyr$left_join(df_campaigns, by = c("iso3", "date")) |>
  dplyr$select(dplyr$all_of(names(df_old)))

changed_cols <- c("summary_long", setdiff(names(df_campaigns), c("iso3", "date")))
kept_cols <- setdiff(names(df_old), changed_cols)
new_ids <- unlist(df_new[, id_cols])
valid <- !anyNA(new_ids) &&
  !any(new_ids == "ERROR") &&
  nrow(df_new) == nrow(df_old) &&
  janitor$compare_df_cols_same(df_new, df_old, bind_method = "rbind") &&
  isTRUE(all.equal(df_new[, kept_cols], df_old[, kept_cols])) &&
  identical(df_new$summary_long[-row], df_old$summary_long[-row])

if (!valid) {
  # remove the new drafts only, the staged signal and its drafts stay in place
  delete_campaign_content$delete_campaign_content(df_campaigns[, id_cols])
  stop("The new drafts were not valid and have been removed. The staged signal is unchanged.", call. = FALSE)
}

# 4. save the staged signals, then delete the old drafts. Only the template and
# campaign IDs are passed, because the images are still in use
cs$update_az_file(df_new, fn_signals)
cat("\nStaged signals updated. New archive draft: ", unique(sub("#.*$", "", df_new$campaign_url_archive)), "\n", sep = "")
delete_campaign_content$delete_campaign_content(df_old[, id_cols])
cat("\nOld drafts deleted. Nothing was sent.\n")

# 5. read everything back to confirm what was saved
df_saved <- cs$read_az_file(fn_signals)
if (!isTRUE(all.equal(df_saved, df_new))) {
  stop("The staged signals on Azure differ from what was written, please check them.", call. = FALSE)
}
cat("\nChecked: the staged signals on Azure match, with ", nrow(df_saved), " locations.\n", sep = "")
for (id in unique(unlist(df_saved[, c("campaign_id_archive", "campaign_id_email")]))) {
  info <- campaigns$mc_campaign_info(id)
  cat("Draft: ", info$settings$title, " | status: ", info$status, " | subject: ", info$settings$subject_line, "\n", sep = "")
}
