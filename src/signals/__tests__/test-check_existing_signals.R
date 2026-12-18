# not exported, and `stub()` cannot reach them through
# `check_existing_signals()` because the module environment is locked
check_ind_signals <- environment(check_existing_signals)$check_ind_signals
check_overall_signals <- environment(check_existing_signals)$check_overall_signals

fn_signals <- "output/ind_a/signals.parquet"
fn_overall <- "output/signals.parquet"
df_overall <- data.frame(indicator_id = c("ind_a", "ind_a", "ind_b"))

test_that("no file on Azure is listed in a dry run", {
  local_envvar(HS_DRY_RUN = "TRUE")
  mock_detect <- mock()
  stub(check_existing_signals, "cs$az_file_detect", mock_detect)

  expect_null(check_existing_signals("ind_a", fn_signals))
  expect_called(mock_detect, 0)
})

test_that("the files on Azure are listed once when monitoring", {
  local_envvar(HS_DRY_RUN = "FALSE")
  mock_detect <- mock(c(fn_signals, fn_overall))
  mock_ind <- mock()
  mock_overall <- mock()
  stub(check_existing_signals, "cs$az_file_detect", mock_detect)
  stub(check_existing_signals, "check_ind_signals", mock_ind)
  stub(check_existing_signals, "check_overall_signals", mock_overall)

  check_existing_signals("ind_a", fn_signals)

  expect_called(mock_detect, 1)
  expect_args(
    mock_ind, 1,
    indicator_id = "ind_a", fn_signals = fn_signals, az_files = c(fn_signals, fn_overall)
  )
  expect_args(mock_overall, 1, indicator_id = "ind_a", az_files = c(fn_signals, fn_overall))
})

test_that("indicator signals waiting for triage raise an error", {
  mock_read <- mock(data.frame(iso3 = "ETH"), data.frame(iso3 = character()))
  stub(check_ind_signals, "cs$read_az_file", mock_read)

  expect_error(check_ind_signals("ind_a", fn_signals, fn_signals), "non-empty")
  expect_no_error(check_ind_signals("ind_a", fn_signals, fn_signals))
  # a file that does not exist is not read
  expect_no_error(check_ind_signals("ind_a", fn_signals, character()))
  expect_called(mock_read, 2)
})

test_that("a first run is refused when the indicator already has signals", {
  local_envvar(HS_FIRST_RUN = "TRUE")
  stub(check_overall_signals, "cs$read_az_file", df_overall)

  expect_error(check_overall_signals("ind_a", fn_overall), "HS_FIRST_RUN = TRUE")
  expect_no_error(check_overall_signals("ind_c", fn_overall))
  expect_no_error(check_overall_signals("ind_a", character()))
})

test_that("a monitoring run is refused when the indicator has no signals yet", {
  local_envvar(HS_FIRST_RUN = "FALSE")
  stub(check_overall_signals, "cs$read_az_file", df_overall)

  expect_error(check_overall_signals("ind_c", fn_overall), "HS_FIRST_RUN = FALSE")
  expect_error(check_overall_signals("ind_a", character()), "HS_FIRST_RUN = FALSE")
  expect_no_error(check_overall_signals("ind_a", fn_overall))
})
