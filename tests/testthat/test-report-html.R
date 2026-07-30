html_report_fixture <- function() {
  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point() +
    ggplot2::labs(title = "Fuel economy by weight")

  analyze_plot(p)
}

html_report_text <- function(report, include_passed = TRUE) {
  rendered <- render_report(report, include_passed = include_passed)
  as.character(htmltools::renderTags(rendered)$html)
}

test_that("render_report returns an htmltools browsable tag object", {
  testthat::skip_if_not_installed("htmltools")

  rendered <- render_report(html_report_fixture())

  expect_true(isTRUE(attr(rendered, "browsable_html")))
  expect_true(inherits(rendered, "shiny.tag.list") || inherits(rendered, "shiny.tag"))
})

test_that("render_report validates report input clearly", {
  testthat::skip_if_not_installed("htmltools")

  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point()

  expect_error(render_report(p), "Expected a goldenviz_report, not a ggplot")
  expect_error(render_report(raw(1)), "Expected a goldenviz_report, not a raw")
  expect_error(render_report(list()), "Expected a goldenviz_report")
})

test_that("render_report includes expected title and status text", {
  testthat::skip_if_not_installed("htmltools")

  html <- html_report_text(html_report_fixture())

  expect_match(html, "GoldenVizR report", fixed = TRUE)
  expect_match(html, "Visual QA for the 25 Golden Rules", fixed = TRUE)
  expect_match(html, "Needs attention", fixed = TRUE)
  expect_match(html, "Passed checks", fixed = TRUE)
  expect_match(html, "Info / not assessed", fixed = TRUE)
  expect_match(html, "<details", fixed = TRUE)
  expect_match(html, "<table", fixed = TRUE)
  expect_match(html, "gv-col-status", fixed = TRUE)
  expect_match(html, "PASS", fixed = TRUE)
  expect_match(html, "WARNING|FAIL|INFO")
})

test_that("save_report writes standalone HTML and returns path invisibly", {
  testthat::skip_if_not_installed("htmltools")

  report <- html_report_fixture()
  path <- tempfile(fileext = ".html")

  expect_identical(save_report(report, path), path)
  expect_true(file.exists(path))

  html <- paste(readLines(path, warn = FALSE), collapse = "\n")
  expect_match(html, "GoldenVizR report", fixed = TRUE)
  expect_match(html, "<style>", fixed = TRUE)
})

test_that("include_passed FALSE hides passed rule cards", {
  testthat::skip_if_not_installed("htmltools")

  report <- html_report_fixture()
  pass_rule <- report$rule_results[report$rule_results$status == "PASS", ][1, ]
  testthat::skip_if(nrow(pass_rule) == 0L, "fixture has no passed rules")

  html <- html_report_text(report, include_passed = FALSE)

  expect_false(grepl("Passed checks", html, fixed = TRUE))
  expect_false(grepl(pass_rule$rule[[1]], html, fixed = TRUE))
})
