#' Analyze a ggplot object with GoldenViz
#'
#' Analyze a ggplot object and return structured GoldenViz feedback. The current
#' implementation returns a plot-level summary and 25 ordered heuristic rule
#' results with status counts.
#'
#' @param plot A `ggplot2` plot object.
#' @return A `goldenviz_report` object. See `goldenviz_report` for the report
#'   schema and status definitions.
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   p <- ggplot2::ggplot(
#'     mtcars,
#'     ggplot2::aes(wt, mpg, colour = factor(cyl))
#'   ) +
#'     ggplot2::geom_point() +
#'     ggplot2::labs(
#'       title = "Fuel economy by weight",
#'       subtitle = "Motor Trend cars",
#'       x = "Weight",
#'       y = "Miles per gallon",
#'       colour = "Cylinders",
#'       caption = "Source: mtcars"
#'     )
#'
#'   report <- analyze_plot(p)
#'   report$summary
#'   subset(report$rule_results, status != "PASS")
#' }
#' @export
analyze_plot <- function(plot) {
  if (!inherits(plot, "ggplot")) {
    stop("`plot` must be a ggplot2 plot object.", call. = FALSE)
  }

  new_goldenviz_report(plot)
}
