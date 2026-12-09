skip_if_not_installed("ordinal")
skip_on_cran()

test_that("report.clmm", {
  model <- ordinal::clmm(
    rating ~ temp + contact + (1 | judge),
    data = ordinal::wine
  )
  r <- suppressMessages(report(model))
  expect_s3_class(r, "report")
  txt <- paste(as.character(r), collapse = " ")
  expect_match(txt, "predict rating with temp and contact", fixed = TRUE)
  expect_match(txt, "judge as random effect", fixed = TRUE)
  expect_match(txt, "The effect of temp [warm]", fixed = TRUE)

  expect_s3_class(report_random(model), "report_random")
  tab <- suppressMessages(report_table(model))
  expect_true("temp [warm]" %in% tab$Parameter)
})
