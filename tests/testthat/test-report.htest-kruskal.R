test_that("report.htest-kruskal report", {
  x <- kruskal.test(airquality$Ozone ~ as.factor(airquality$Month))

  set.seed(100)
  expect_snapshot(
    variant = "windows",
    report(x, verbose = FALSE)
  )
})

test_that("Kruskal-Wallis reports omit the grouping factor wrapper", {
  x <- kruskal.test(airquality$Ozone ~ as.factor(airquality$Month))
  result <- as.character(report(x, verbose = FALSE))
  expect_match(
    result,
    "between airquality$Ozone and airquality$Month suggests",
    fixed = TRUE
  )

  x <- kruskal.test(
    airquality$Ozone ~ base::as.factor(cut(
      airquality$Month,
      breaks = c(4, 6, 9)
    ))
  )
  result <- as.character(report(x, verbose = FALSE))
  expect_match(
    result,
    "between airquality$Ozone and cut(airquality$Month, breaks = c(4, 6, 9)) suggests",
    fixed = TRUE
  )
})

test_that("Kruskal-Wallis reports work when the data cannot be retrieved", {
  # numeric groups: the effect size cannot be computed
  x <- kruskal.test(mtcars$mpg, mtcars$cyl)
  expect_no_error(report_table(x))
  result <- as.character(report(x, verbose = FALSE))
  expect_match(result, "Kruskal-Wallis chi2 = 25.75, p < .001", fixed = TRUE)
  expect_no_match(result, "Epsilon", fixed = TRUE)
  expect_no_match(result, "NA", fixed = TRUE)

  # formula interface without the data
  x <- kruskal.test(mpg ~ cyl, data = mtcars)
  result <- as.character(suppressMessages(report(x)))
  expect_match(result, "Kruskal-Wallis chi2 = 25.75, p < .001", fixed = TRUE)

  # effect size is reported when the data is available
  result <- as.character(report(x, data = mtcars, verbose = FALSE))
  expect_match(result, "Epsilon squared (rank) = 0.83", fixed = TRUE)
})
