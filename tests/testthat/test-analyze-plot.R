rule_status <- function(report, rule_id) {
  stats::setNames(report$rule_results$status, report$rule_results$rule_id)[[rule_id]]
}

test_that("analyze_plot accepts ggplot objects", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  report <- analyze_plot(p)
  expect_s3_class(report, "goldenviz_report")
  expect_equal(report$summary$checked_rules, 25L)
})

test_that("analyze_plot rejects non-ggplot objects", {
  expect_error(analyze_plot(list()), "ggplot2 plot object")
})

test_that("analyze_plot uses legend mappings as evidence for R4", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg, colour = factor(cyl))) +
    ggplot2::geom_point()

  report <- analyze_plot(p)

  expect_equal(rule_status(report, "R4"), "PASS")
})

test_that("analyze_plot warns for R3 when plotted data contains missing values", {
  plotted_data <- data.frame(
    group = c("A", "B", "C"),
    value = c(10, NA, 12)
  )
  p <- ggplot2::ggplot(plotted_data, ggplot2::aes(group, value)) +
    ggplot2::geom_col()

  report <- analyze_plot(p)

  expect_equal(rule_status(report, "R3"), "WARNING")
})

test_that("analyze_plot warns or fails R18 for truncated geom_col baseline", {
  p <- ggplot2::ggplot(
    data.frame(group = c("A", "B", "C"), value = c(92, 95, 99)),
    ggplot2::aes(group, value)
  ) +
    ggplot2::geom_col() +
    ggplot2::coord_cartesian(ylim = c(90, 100))

  report <- analyze_plot(p)

  expect_true(rule_status(report, "R18") %in% c("WARNING", "FAIL"))
})

test_that("analyze_plot can implement all 25 checks for a rich ggplot", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg, colour = factor(cyl))) +
    ggplot2::geom_point() +
    ggplot2::geom_smooth() +
    ggplot2::labs(
      title = "Fuel economy by weight",
      subtitle = "Motor Trend cars",
      x = "Weight",
      y = "Miles per gallon",
      colour = "Cylinders",
      caption = "Source: mtcars"
    )

  report <- analyze_plot(p)

  expect_equal(report$summary$checked_rules, 25L)
  expect_equal(report$summary$implemented_checks, 25L)
  expect_equal(report$summary$info, 0L)
  expect_equal(rule_status(report, "R13"), "PASS")
  expect_equal(rule_status(report, "R17"), "PASS")
  expect_equal(rule_status(report, "R21"), "PASS")
  expect_equal(rule_status(report, "R22"), "PASS")
})

test_that("analyze_plot surfaces derived warnings for readability and integrity", {
  p <- ggplot2::ggplot(
    data.frame(group = c("A", "B", "C"), value = c(1, 3, 2)),
    ggplot2::aes(group, value)
  ) +
    ggplot2::geom_line(group = 1, linewidth = 0.5) +
    ggplot2::labs(title = "Shocking collapse", x = "Group", y = "Value") +
    ggplot2::theme(axis.text = ggplot2::element_text(size = 6))

  report <- analyze_plot(p)

  expect_equal(rule_status(report, "R7"), "WARNING")
  expect_equal(rule_status(report, "R12"), "WARNING")
  expect_equal(rule_status(report, "R24"), "WARNING")
  expect_equal(rule_status(report, "R25"), "WARNING")
})
