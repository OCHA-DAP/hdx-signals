box::use(
  src/utils/python_setup,
  reticulate
)

impl <- attr(python_setup, "namespace")

test_that("get_summary_r returns mocked value", {

  fn <- impl$get_summary_r

  mock_py_get_summary <- mock("Result from Python")
  Sys.setenv("HS_LOCAL"=FALSE)
  stub( fn, "reticulate::py$get_summary", mock_py_get_summary )
  result <- fn(system_prompt = "sys", user_prompt = "user", info = "info", location = NULL )

  expect_equal(result, "Result from Python")
  expect_called(mock_py_get_summary, n = 1)
})

test_that("get_summaries_r passes the inputs as an unnamed list", {
  fn <- impl$get_summaries_r

  mock_py_get_summaries <- mock(list("First", "Second"))
  Sys.setenv("HS_LOCAL" = FALSE)
  stub(fn, "reticulate::py$get_summaries", mock_py_get_summaries)
  result <- fn(system_prompt = "sys", user_prompt = "user", info = c(`1` = "a", `2` = "b"))

  expect_equal(result, c("First", "Second"))
  expect_equal(mock_args(mock_py_get_summaries)[[1]]$infos, list("a", "b"))
})
