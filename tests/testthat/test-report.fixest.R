skip_if_not_installed("fixest")
skip_on_cran()

test_that("report.fixest", {
  model <- suppressMessages(fixest::feols(mpg ~ wt + hp | cyl, data = mtcars))
  r <- suppressMessages(report(model))
  expect_s3_class(r, "report")
  txt <- paste(as.character(r), collapse = " ")
  expect_match(txt, "predict mpg with wt, hp and cyl", fixed = TRUE)
  expect_match(txt, "The effect of wt is statistically significant", fixed = TRUE)

  # standardized coefficients match a manually standardized fit
  tab <- suppressMessages(report_table(model))
  ref <- coef(lm(scale(mpg) ~ scale(wt) + scale(hp) + factor(cyl), data = mtcars))
  expect_equal(
    tab$Std_Coefficient[tab$Parameter %in% c("wt", "hp")],
    unname(ref[c("scale(wt)", "scale(hp)")]),
    tolerance = 1e-4
  )
})
