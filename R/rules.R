#' GoldenViz rule registry
#'
#' Returns the current 25-rule structure used by GoldenViz, grouped into
#' Completeness, Readability, and Integrity.
#'
#' @return A data frame with one row per rule and columns:
#'
#' * `id`: stable rule identifier, currently `R1` through `R25`.
#' * `family`: rule family, one of `Completeness`, `Readability`, or
#'   `Integrity`.
#' * `rule`: human-readable rule label.
#' @examples
#' rules <- goldenviz_rules()
#' rules
#'
#' split(rules[, c("id", "rule")], rules$family)
#' @export
goldenviz_rules <- function() {
  data.frame(
    id = paste0("R", seq_len(25)),
    family = c(
      rep("Completeness", 6),
      rep("Readability", 10),
      rep("Integrity", 9)
    ),
    rule = c(
      "Clear title",
      "Axis labels",
      "Missing values and gaps",
      "Legend clarity",
      "Source and context",
      "Annotation for key message",
      "Readable text",
      "Accessible color choices",
      "Avoid clutter",
      "Grid and guide balance",
      "Consistent formatting",
      "Appropriate chart type",
      "Readable scale labels",
      "Overplotting management",
      "Direct labeling when useful",
      "Visual hierarchy",
      "Truthful scale",
      "No distorted baseline",
      "Avoid misleading encodings",
      "Handle outliers honestly",
      "Proportional areas",
      "Uncertainty when needed",
      "Avoid cherry picking",
      "Respect data granularity",
      "Neutral framing"
    ),
    stringsAsFactors = FALSE
  )
}
