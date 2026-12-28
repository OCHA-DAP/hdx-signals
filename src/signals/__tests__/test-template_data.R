test_that("HDX short summaries omit email emphasis and retain plain text", {
  input <- bind_rows(
    signals_template,
    tibble(
      summary_short = c(
        "<b><i>Phase 5 alert<b></i> - old",
        "<b><i>Phase 5 alert</i></b> - new",
        "<B>New</B> risk",
        "rates < 5% and > 3%",
        NA_character_
      ),
      summary_long = "<b>Detail</b><br>Next"
    )
  )

  output <- format_signals_hdx(input)

  expect_identical(names(output), names(signals_hdx_template))
  expect_identical(
    output$summary_short,
    c("Phase 5 alert - old", "Phase 5 alert - new", "New risk", "rates < 5% and > 3%", NA_character_)
  )
  expect_identical(output$summary_long, input$summary_long)
  expect_identical(input$summary_short[[2]], "<b><i>Phase 5 alert</i></b> - new")
})
