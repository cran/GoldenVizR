test_that("rule checks return the required 25-row schema", {
  checks <- goldenviz_check_rules()

  expect_s3_class(checks, "data.frame")
  expect_equal(nrow(checks), 25)
  expect_equal(names(checks), c("id", "family", "rule", "status", "message"))
  expect_equal(checks$id, paste0("R", 1:25))
  expect_equal(checks$family, goldenviz_rules()$family)
  expect_equal(checks$rule, goldenviz_rules()$rule)
  expect_true(all(checks$status %in% c("PASS", "WARNING", "FAIL", "INFO")))
  expect_true(all(nzchar(checks$message)))
  expect_true(all(checks$status == "INFO"))
})

test_that("rule checks reject non-list info", {
  expect_error(goldenviz_check_rules("not a list"), "`info` must be a list")
})

test_that("rule checks use supplied inspection fields", {
  checks <- goldenviz_check_rules(list(
    title = "Sales by month",
    x_label = "Month",
    y_label = "Sales",
    missing_values = TRUE,
    has_legend = TRUE,
    legend_labels = c("Retail", "Wholesale"),
    text_size = 6,
    palette_accessible = FALSE,
    clutter_score = 0.9,
    formatting_consistent = TRUE,
    chart_type_appropriate = FALSE,
    overplotting = FALSE,
    scale_truthful = FALSE,
    baseline_required = TRUE,
    baseline_zero = FALSE,
    misleading_encoding = TRUE,
    outliers = TRUE,
    outliers_handled = FALSE,
    area_encoding = TRUE,
    areas_proportional = FALSE,
    uncertainty_needed = TRUE,
    uncertainty_shown = FALSE,
    cherry_picking_risk = TRUE,
    granularity_respected = FALSE,
    framing_neutral = FALSE
  ))

  status_by_id <- stats::setNames(checks$status, checks$id)
  expect_equal(status_by_id[["R1"]], "PASS")
  expect_equal(status_by_id[["R3"]], "WARNING")
  expect_equal(status_by_id[["R8"]], "FAIL")
  expect_equal(status_by_id[["R17"]], "FAIL")
  expect_equal(status_by_id[["R18"]], "FAIL")
  expect_equal(status_by_id[["R21"]], "FAIL")
  expect_equal(status_by_id[["R25"]], "WARNING")
})
