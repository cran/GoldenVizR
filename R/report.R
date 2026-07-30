#' GoldenViz report objects
#'
#' A `goldenviz_report` is the structured result returned by `analyze_plot()`.
#' It is a list with stable top-level fields intended for programmatic use.
#'
#' @section Report schema:
#' A report contains:
#'
#' * `plot_summary`: a named list of plot metadata, including labels, layer
#'   count, geom names, data dimensions, facet class, and coordinate class.
#' * `rule_results`: a data frame with one row per GoldenViz rule and columns
#'   `rule_id`, `family`, `rule`, `status`, `message`, and `suggestion`. The
#'   `rule_id` column is the public rule identifier.
#' * `status_counts`: a named integer vector with counts for `PASS`,
#'   `WARNING`, `FAIL`, and `INFO`.
#' * `summary`: a one-row data frame with aggregate counts and the current
#'   report-level `status`.
#'
#' @section Rule result statuses:
#' Rule-level `status` values are:
#'
#' * `PASS`: the available inspection data satisfied the rule.
#' * `WARNING`: the rule found a potential issue to review.
#' * `FAIL`: the rule found a stronger integrity or accessibility issue.
#' * `INFO`: the rule could not be assessed from the available inspection data.
#'
#' Report-level `summary$status` values are derived from rule-level statuses:
#' `fail` if any rule fails, `warning` if any rule warns, `pending_checks` if
#' any rule remains informational, and `pass` otherwise.
#'
#' @name goldenviz_report
NULL

#' Build a GoldenViz report
#'
#' @param plot A `ggplot2` plot object.
#' @return A `goldenviz_report` object. See `goldenviz_report` for the schema.
#' @noRd
new_goldenviz_report <- function(plot) {
  plot_summary <- summarize_ggplot(plot)
  inspection <- if (exists(".inspect_plot", mode = "function")) {
    .inspect_plot(plot)
  } else {
    list()
  }
  check_info <- adapt_inspection_for_rules(plot_summary, inspection)

  checked_rules <- goldenviz_check_rules(check_info)
  rule_results <- data.frame(
    rule_id = checked_rules$id,
    family = checked_rules$family,
    rule = checked_rules$rule,
    status = checked_rules$status,
    message = checked_rules$message,
    suggestion = rep(NA_character_, nrow(checked_rules)),
    stringsAsFactors = FALSE
  )

  status_counts <- count_rule_statuses(rule_results$status)

  structure(
    list(
      plot_summary = plot_summary,
      rule_results = rule_results,
      status_counts = status_counts,
      summary = data.frame(
        checked_rules = nrow(rule_results),
        implemented_checks = sum(rule_results$status != "INFO"),
        pass = unname(status_counts[["PASS"]]),
        warning = unname(status_counts[["WARNING"]]),
        fail = unname(status_counts[["FAIL"]]),
        info = unname(status_counts[["INFO"]]),
        status = derive_report_status(rule_results$status),
        stringsAsFactors = FALSE
      )
    ),
    class = "goldenviz_report"
  )
}

adapt_inspection_for_rules <- function(plot_summary, inspection = list()) {
  if (!is.list(inspection)) {
    inspection <- list()
  }

  guide_hints <- list_value(inspection, "guide_hints", list())
  scales <- list_value(inspection, "scales", list())
  layers <- list_value(inspection, "layers")
  geoms <- first_non_null(
    list_value(inspection, "geoms"),
    list_value(plot_summary, "geoms")
  )

  flat <- inspection
  flat$title <- first_non_null(
    list_value(inspection, "title"),
    list_value(plot_summary, "title")
  )
  flat$subtitle <- first_non_null(
    list_value(inspection, "subtitle"),
    list_value(plot_summary, "subtitle")
  )
  flat$caption <- first_non_null(
    list_value(inspection, "caption"),
    list_value(plot_summary, "caption")
  )
  flat$x_label <- first_non_null(
    list_value(inspection, "x_label"),
    list_value(plot_summary, "x_label")
  )
  flat$y_label <- first_non_null(
    list_value(inspection, "y_label"),
    list_value(plot_summary, "y_label")
  )
  flat$layer_count <- first_non_null(
    length_or_null(layers),
    list_value(plot_summary, "layer_count")
  )
  flat$chart_type <- paste(geoms, collapse = ", ")
  flat$has_legend <- first_non_null(
    list_value(guide_hints, "has_legend_mapping"),
    list_value(inspection, "has_legend")
  )
  flat$legend_title <- first_non_null(
    list_value(inspection, "legend_title"),
    scale_text_field(scales, "name")
  )
  flat$legend_labels <- first_non_null(
    list_value(inspection, "legend_labels"),
    scale_text_field(scales, "labels"),
    list_value(guide_hints, "mapped_legend_aesthetics")
  )

  flat
}

list_value <- function(x, name, default = NULL) {
  if (is.list(x) && name %in% names(x)) {
    x[[name]]
  } else {
    default
  }
}

first_non_null <- function(...) {
  values <- list(...)
  for (value in values) {
    if (!is.null(value)) {
      return(value)
    }
  }

  NULL
}

length_or_null <- function(x) {
  if (is.null(x)) {
    return(NULL)
  }

  length(x)
}

scale_text_field <- function(scales, field) {
  if (!is.list(scales) || length(scales) == 0L) {
    return(NULL)
  }

  values <- unlist(lapply(scales, function(scale) {
    value <- list_value(scale, field)
    if (is.null(value) || identical(value, "waiver")) {
      return(NULL)
    }

    as.character(value)
  }), use.names = FALSE)
  values <- values[nzchar(values)]
  if (length(values) == 0L) {
    return(NULL)
  }

  unique(values)
}

derive_report_status <- function(status) {
  if (any(status == "FAIL", na.rm = TRUE)) {
    return("fail")
  }
  if (any(status == "WARNING", na.rm = TRUE)) {
    return("warning")
  }
  if (any(status == "INFO", na.rm = TRUE)) {
    return("pending_checks")
  }

  "pass"
}

summarize_ggplot <- function(plot) {
  plot_data <- plot$data
  labels <- if (requireNamespace("ggplot2", quietly = TRUE)) {
    ggplot2::get_labs(plot)
  } else {
    plot$labels
  }

  list(
    plot_class = class(plot),
    title = label_or_null(labels$title),
    subtitle = label_or_null(labels$subtitle),
    caption = label_or_null(labels$caption),
    x_label = label_or_null(labels$x),
    y_label = label_or_null(labels$y),
    layer_count = length(plot$layers),
    geoms = unname(vapply(plot$layers, layer_geom_name, character(1))),
    data_rows = if (is.data.frame(plot_data)) nrow(plot_data) else NA_integer_,
    data_columns = if (is.data.frame(plot_data)) ncol(plot_data) else NA_integer_,
    facet = class(plot$facet)[[1]],
    coordinates = class(plot$coordinates)[[1]]
  )
}

label_or_null <- function(label) {
  if (is.null(label)) {
    return(NULL)
  }

  as.character(label)
}

layer_geom_name <- function(layer) {
  sub("^Geom", "", class(layer$geom)[[1]])
}

count_rule_statuses <- function(status) {
  known_statuses <- c("PASS", "WARNING", "FAIL", "INFO")
  counts <- table(factor(status, levels = known_statuses))
  stats::setNames(as.integer(counts), known_statuses)
}

#' Print a GoldenViz report
#'
#' @param x A `goldenviz_report` object.
#' @param ... Unused.
#' @return Invisibly returns `x`.
#' @export
#' @keywords internal
#' @noRd
print.goldenviz_report <- function(x, ...) {
  cat("GoldenViz report\n")
  cat("Checked rules:", x$summary$checked_rules, "\n")
  cat(
    "Status counts:",
    paste(names(x$status_counts), x$status_counts, sep = "=", collapse = ", "),
    "\n"
  )

  invisible(x)
}
