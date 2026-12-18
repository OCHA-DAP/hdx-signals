box::use(reticulate,
         logger)

box::use(
  src/utils/hs_local
)
# Decide Python dynamically
python_path <- Sys.getenv("PYTHON_BIN", unset = NA)

if (!is.na(python_path) && nzchar(python_path)) {
  # GitHub Actions (or any CI)
  reticulate$use_python(python_path, required = TRUE)
} else {
  python_path <- Sys.getenv("PYTHON_PATH", unset = NA)
  # Local development
  reticulate$use_python(python_path, required = TRUE
  )
}

# Load Python functions, from a path relative to this module so that it does
# not depend on the working directory, which `{testthat}` changes
reticulate$source_python(box::file("..", "python_scripts", "azure_script.py"))

#' @export
get_summary_r <- function(system_prompt, user_prompt, info, location = NULL) {
  if (hs_local$hs_local()) {
    logger$log_debug(
      "`get_summary_r()` returning static output as `hs_local()` is `TRUE`. ",
      "Set `HS_LOCAL` env variable to `FALSE` if you want `get_summary_r()` ",
      "to ping the OpenAI API via Azure, but be wary of saving data and emailing."
    )

    "Test output."
  } else {
    reticulate::py$get_summary(
      system_prompt = system_prompt,
      user_prompt = user_prompt,
      info = info,
      location = location
    )
  }
}

#' Summaries of several inputs with the same prompts
#'
#' Sends the requests at the same time instead of one after the other, see
#' `get_summaries()` in `src/python_scripts/azure_script.py`. Returns static
#' output if `hs_local()` is `TRUE`, as `get_summary_r()`.
#'
#' @param system_prompt System prompt
#' @param user_prompt Instructions for the summaries, placed before each input
#' @param info Character vector with the information to summarise
#' @param reasoning_effort Reasoning effort of the model, such as `"low"`. The
#'     default of the model when `NULL`.
#' @param timeout Seconds to wait for each reply before the request is retried.
#'     The default of the client when `NULL`.
#'
#' @returns Character vector of summaries, in the order of `info`
#'
#' @export
get_summaries_r <- function(system_prompt, user_prompt, info, reasoning_effort = NULL, timeout = NULL) {
  if (hs_local$hs_local()) {
    logger$log_debug("`get_summaries_r()` returning static output as `hs_local()` is `TRUE`.")
    rep("Test output.", length(info))
  } else {
    reticulate::py$get_summaries(
      system_prompt = system_prompt,
      user_prompt = user_prompt,
      # unnamed, as a named list would reach Python as a dictionary
      infos = as.list(unname(info)),
      reasoning_effort = reasoning_effort,
      timeout = timeout
    ) |>
      as.character()
  }
}
