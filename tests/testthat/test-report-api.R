expected_summary_status <- function(status_counts) {
  if (unname(status_counts[["FAIL"]]) > 0L) {
    "fail"
  } else if (unname(status_counts[["WARNING"]]) > 0L) {
    "warning"
  } else if (unname(status_counts[["INFO"]]) > 0L) {
    "pending_checks"
  } else {
    "pass"
  }
}

test_that("analyze_plot returns a structured report", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point() +
    ggplot2::labs(
      title = "Fuel economy by weight",
      x = "Weight",
      y = "Miles per gallon"
    )

  report <- analyze_plot(p)

  expect_s3_class(report, "goldenviz_report")
  expect_named(
    report,
    c("plot_summary", "rule_results", "status_counts", "summary")
  )
  expect_equal(report$plot_summary$title, "Fuel economy by weight")
  expect_equal(report$plot_summary$x_label, "Weight")
  expect_equal(report$plot_summary$y_label, "Miles per gallon")
  expect_equal(report$plot_summary$layer_count, 1L)
  expect_equal(report$plot_summary$geoms, "Point")
})

test_that("rule results include every registered rule in order", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  report <- analyze_plot(p)
  rules <- goldenviz_rules()

  expect_s3_class(report$rule_results, "data.frame")
  expect_named(
    report$rule_results,
    c("rule_id", "family", "rule", "status", "message", "suggestion")
  )
  expect_equal(report$rule_results$rule_id, rules$id)
  expect_equal(report$rule_results$family, rules$family)
  expect_equal(report$rule_results$rule, rules$rule)
  expect_true(all(report$rule_results$status %in% c(
    "PASS",
    "WARNING",
    "FAIL",
    "INFO"
  )))
})

test_that("status counts and summary match rule results", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  report <- analyze_plot(p)
  expected_counts <- table(factor(
    report$rule_results$status,
    levels = c("PASS", "WARNING", "FAIL", "INFO")
  ))

  expect_equal(names(report$status_counts), c("PASS", "WARNING", "FAIL", "INFO"))
  expect_equal(unname(report$status_counts), as.integer(expected_counts))
  expect_equal(sum(report$status_counts), nrow(report$rule_results))
  expect_equal(report$summary$checked_rules, 25L)
  expect_equal(report$summary$info, unname(report$status_counts["INFO"]))
  expect_equal(
    report$summary$implemented_checks,
    sum(report$rule_results$status != "INFO")
  )
  expect_equal(
    report$summary$status,
    derive_report_status(report$rule_results$status)
  )
})

test_that("inspection adapter flattens report rule inputs", {
  plot_summary <- list(
    title = "Summary title",
    x_label = "Weight",
    y_label = "Miles per gallon",
    layer_count = 1L,
    geoms = "Point"
  )
  inspection <- list(
    title = "Inspection title",
    layers = list(list(geom = "Point"), list(geom = "Smooth")),
    geoms = c("Point", "Smooth"),
    guide_hints = list(
      has_legend_mapping = TRUE,
      mapped_legend_aesthetics = "colour"
    ),
    scales = list(list(name = "Cylinders", labels = c("4", "6", "8"))),
    palette_accessible = TRUE
  )

  adapted <- adapt_inspection_for_rules(plot_summary, inspection)

  expect_equal(adapted$title, "Inspection title")
  expect_equal(adapted$x_label, "Weight")
  expect_equal(adapted$y_label, "Miles per gallon")
  expect_equal(adapted$layer_count, 2L)
  expect_equal(adapted$chart_type, "Point, Smooth")
  expect_true(adapted$has_legend)
  expect_equal(adapted$legend_title, "Cylinders")
  expect_equal(adapted$legend_labels, c("4", "6", "8"))
  expect_true(adapted$palette_accessible)
})

test_that("report status is derived from rule statuses by severity", {
  expect_equal(derive_report_status(c("PASS", "INFO")), "pending_checks")
  expect_equal(derive_report_status(c("PASS", "WARNING", "INFO")), "warning")
  expect_equal(derive_report_status(c("PASS", "FAIL", "WARNING")), "fail")
  expect_equal(derive_report_status(c("PASS", "PASS")), "pass")
})

test_that("summary status follows rule outcomes", {
  p <- ggplot2::ggplot(
    data.frame(group = c("A", "B", "C"), value = c(92, 95, 99)),
    ggplot2::aes(group, value)
  ) +
    ggplot2::geom_col() +
    ggplot2::coord_cartesian(ylim = c(90, 100))

  report <- analyze_plot(p)

  expect_equal(
    report$summary$status,
    expected_summary_status(report$status_counts)
  )
})

test_that("goldenviz reports have a compact print method", {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) + ggplot2::geom_point()
  report <- analyze_plot(p)

  expect_output(print(report), "GoldenViz report")
  expect_output(print(report), "Checked rules: 25")
})
