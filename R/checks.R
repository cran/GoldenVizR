#' Run GoldenViz heuristic rule checks
#'
#' Evaluates the 25 GoldenViz rules using a lightweight inspection list. The
#' function is intentionally tolerant of missing fields: rules that cannot be
#' assessed from the supplied `info` return `INFO` rather than failing.
#'
#' @param info A named list produced by a plot inspection layer. Missing fields
#'   are allowed. Common fields include plot labels (`title`, `x_label`,
#'   `y_label`, `caption`), structural metadata (`layer_count`, `chart_type`),
#'   and optional inspection signals such as `palette_accessible`,
#'   `overplotting`, `scale_truthful`, and `framing_neutral`.
#' @return A data frame with columns `id`, `family`, `rule`, `status`, and
#'   `message`. Exactly 25 rows are returned.
#'
#' @section Status values:
#' Rule statuses are:
#'
#' * `PASS`: the supplied `info` satisfied the rule.
#' * `WARNING`: a potential issue was detected.
#' * `FAIL`: a stronger integrity or accessibility issue was detected.
#' * `INFO`: the rule could not be assessed from the supplied `info`.
#' @examples
#' # Advanced use: provide an inspection-like list directly.
#' # Most users should call analyze_plot() instead.
#' checks <- goldenviz_check_rules(list(
#'   title = "Fuel economy by weight",
#'   x_label = "Weight",
#'   y_label = "Miles per gallon",
#'   missing_values = FALSE,
#'   text_size = 11,
#'   scale_truthful = TRUE,
#'   framing_neutral = TRUE
#' ))
#'
#' checks[checks$status != "PASS", ]
#' @export
goldenviz_check_rules <- function(info = list()) {
  if (!is.list(info)) {
    stop("`info` must be a list.", call. = FALSE)
  }

  checks <- list(
    check_clear_title,
    check_axis_labels,
    check_missing_values,
    check_legend_clarity,
    check_source_context,
    check_key_annotation,
    check_readable_text,
    check_accessible_color,
    check_clutter,
    check_grid_balance,
    check_consistent_formatting,
    check_chart_type,
    check_scale_labels,
    check_overplotting,
    check_direct_labeling,
    check_visual_hierarchy,
    check_truthful_scale,
    check_distorted_baseline,
    check_misleading_encodings,
    check_outliers,
    check_proportional_areas,
    check_uncertainty,
    check_cherry_picking,
    check_data_granularity,
    check_neutral_framing
  )

  rules <- goldenviz_rules()
  results <- Map(function(check, i) check(info, rules[i, ]), checks, seq_len(nrow(rules)))
  out <- do.call(rbind, results)
  row.names(out) <- NULL
  out
}

rule_result <- function(rule, status, message) {
  status <- toupper(status)
  allowed <- c("PASS", "WARNING", "FAIL", "INFO")
  if (!status %in% allowed) {
    status <- "INFO"
  }

  data.frame(
    id = rule$id,
    family = rule$family,
    rule = rule$rule,
    status = status,
    message = message,
    stringsAsFactors = FALSE
  )
}

info_value <- function(info, name, default = NULL) {
  if (is.list(info) && name %in% names(info)) {
    info[[name]]
  } else {
    default
  }
}

has_text <- function(x) {
  is.character(x) && length(x) > 0L && any(nzchar(trimws(x)))
}

is_true <- function(x) {
  isTRUE(x) || (is.numeric(x) && length(x) == 1L && !is.na(x) && x > 0)
}

is_false <- function(x) {
  identical(x, FALSE) || (is.numeric(x) && length(x) == 1L && !is.na(x) && x <= 0)
}

is_high <- function(x, threshold) {
  is.numeric(x) && length(x) == 1L && !is.na(x) && x > threshold
}

is_low <- function(x, threshold) {
  is.numeric(x) && length(x) == 1L && !is.na(x) && x < threshold
}

check_clear_title <- function(info, rule) {
  title <- info_value(info, "title")
  if (has_text(title)) {
    rule_result(rule, "PASS", "Title text is present.")
  } else if (is.null(title)) {
    rule_result(rule, "INFO", "Title information was not supplied.")
  } else {
    rule_result(rule, "WARNING", "No clear title was found.")
  }
}

check_axis_labels <- function(info, rule) {
  x_label <- info_value(info, "x_label")
  y_label <- info_value(info, "y_label")
  if (has_text(x_label) && has_text(y_label)) {
    rule_result(rule, "PASS", "Both axis labels are present.")
  } else if (is.null(x_label) && is.null(y_label)) {
    rule_result(rule, "INFO", "Axis label fields were not supplied.")
  } else {
    rule_result(rule, "WARNING", "One or more axis labels appear to be missing.")
  }
}

check_missing_values <- function(info, rule) {
  missing <- info_value(info, "missing_values", info_value(info, "data_has_missing"))
  if (is_true(missing)) {
    rule_result(rule, "WARNING", "Missing values or gaps were reported.")
  } else if (is_false(missing)) {
    rule_result(rule, "PASS", "No missing values or gaps were reported.")
  } else {
    rule_result(rule, "INFO", "Missing value information was not supplied.")
  }
}

check_legend_clarity <- function(info, rule) {
  title <- info_value(info, "legend_title")
  labels <- info_value(info, "legend_labels")
  has_legend <- is_true(info_value(info, "has_legend")) || has_text(title) || has_text(labels)

  if (!has_legend) {
    rule_result(rule, "INFO", "No legend information was supplied.")
  } else if (has_text(title) || has_text(labels)) {
    rule_result(rule, "PASS", "Legend text appears to be available.")
  } else {
    rule_result(rule, "WARNING", "Legend is present but lacks clear text.")
  }
}

check_source_context <- function(info, rule) {
  caption <- info_value(info, "caption")
  source <- info_value(info, "source")
  if (has_text(caption) || has_text(source)) {
    rule_result(rule, "PASS", "Source or contextual caption is present.")
  } else {
    rule_result(rule, "INFO", "Source and context fields were not supplied.")
  }
}

check_key_annotation <- function(info, rule) {
  annotations <- info_value(info, "annotations")
  needs_annotation <- info_value(info, "needs_annotation")
  if (has_text(annotations) || is_true(info_value(info, "has_annotations"))) {
    rule_result(rule, "PASS", "Annotation information was found.")
  } else if (is_false(needs_annotation)) {
    rule_result(rule, "PASS", "No annotation need was reported.")
  } else if (is.null(needs_annotation)) {
    rule_result(rule, "INFO", "Annotation need was not supplied.")
  } else {
    rule_result(rule, "WARNING", "No key-message annotation was found.")
  }
}

check_readable_text <- function(info, rule) {
  size <- info_value(info, "text_size")
  if (is_low(size, 8)) {
    rule_result(rule, "WARNING", "Text size appears small.")
  } else if (is.numeric(size) && length(size) == 1L && !is.na(size)) {
    rule_result(rule, "PASS", "Text size appears readable.")
  } else {
    rule_result(rule, "INFO", "Text size information was not supplied.")
  }
}

check_accessible_color <- function(info, rule) {
  accessible <- info_value(info, "palette_accessible")
  color_count <- info_value(info, "color_count")
  if (is_false(accessible)) {
    rule_result(rule, "FAIL", "Color choices were reported as inaccessible.")
  } else if (is_true(accessible)) {
    rule_result(rule, "PASS", "Color choices were reported as accessible.")
  } else if (is_high(color_count, 8)) {
    rule_result(rule, "WARNING", "Many colors were reported; accessibility should be checked.")
  } else {
    rule_result(rule, "INFO", "Color accessibility information was not supplied.")
  }
}

check_clutter <- function(info, rule) {
  clutter <- info_value(info, "clutter_score")
  layers <- info_value(info, "layer_count", info_value(info, "layers"))
  if (is_high(clutter, 0.7) || is_high(layers, 8)) {
    rule_result(rule, "WARNING", "The chart may contain visual clutter.")
  } else if (is.numeric(clutter) || is.numeric(layers)) {
    rule_result(rule, "PASS", "No high clutter signal was reported.")
  } else {
    rule_result(rule, "INFO", "Clutter information was not supplied.")
  }
}

check_grid_balance <- function(info, rule) {
  grid <- info_value(info, "grid_balance", info_value(info, "gridlines"))
  if (identical(grid, "heavy") || identical(grid, "none_needed")) {
    rule_result(rule, "WARNING", "Grid or guide balance may need review.")
  } else if (has_text(grid) || is.logical(grid)) {
    rule_result(rule, "PASS", "Grid or guide information was supplied.")
  } else {
    rule_result(rule, "INFO", "Grid and guide information was not supplied.")
  }
}

check_consistent_formatting <- function(info, rule) {
  consistent <- info_value(info, "formatting_consistent")
  if (is_false(consistent)) {
    rule_result(rule, "WARNING", "Formatting was reported as inconsistent.")
  } else if (is_true(consistent)) {
    rule_result(rule, "PASS", "Formatting was reported as consistent.")
  } else {
    rule_result(rule, "INFO", "Formatting consistency information was not supplied.")
  }
}

check_chart_type <- function(info, rule) {
  appropriate <- info_value(info, "chart_type_appropriate")
  chart_type <- info_value(info, "chart_type")
  if (is_false(appropriate)) {
    rule_result(rule, "WARNING", "Chart type was reported as potentially inappropriate.")
  } else if (is_true(appropriate) || has_text(chart_type)) {
    rule_result(rule, "PASS", "Chart type information was supplied.")
  } else {
    rule_result(rule, "INFO", "Chart type information was not supplied.")
  }
}

check_scale_labels <- function(info, rule) {
  labels <- info_value(info, "scale_labels")
  clear <- info_value(info, "scale_labels_readable")
  if (is_false(clear)) {
    rule_result(rule, "WARNING", "Scale labels were reported as hard to read.")
  } else if (is_true(clear) || has_text(labels)) {
    rule_result(rule, "PASS", "Scale label information appears readable.")
  } else {
    rule_result(rule, "INFO", "Scale label information was not supplied.")
  }
}

check_overplotting <- function(info, rule) {
  overplotting <- info_value(info, "overplotting")
  points <- info_value(info, "point_count")
  if (is_true(overplotting) || is_high(points, 5000)) {
    rule_result(rule, "WARNING", "Overplotting may need mitigation.")
  } else if (is_false(overplotting) || is.numeric(points)) {
    rule_result(rule, "PASS", "No overplotting signal was reported.")
  } else {
    rule_result(rule, "INFO", "Overplotting information was not supplied.")
  }
}

check_direct_labeling <- function(info, rule) {
  direct <- info_value(info, "direct_labels")
  if (is_true(direct)) {
    rule_result(rule, "PASS", "Direct labels were reported.")
  } else if (is_false(direct) && is_true(info_value(info, "direct_labels_useful"))) {
    rule_result(rule, "WARNING", "Direct labels may improve readability.")
  } else {
    rule_result(rule, "INFO", "Direct-labeling need was not supplied.")
  }
}

check_visual_hierarchy <- function(info, rule) {
  hierarchy <- info_value(info, "visual_hierarchy")
  if (identical(hierarchy, "weak") || is_false(hierarchy)) {
    rule_result(rule, "WARNING", "Visual hierarchy was reported as weak.")
  } else if (has_text(hierarchy) || is_true(hierarchy)) {
    rule_result(rule, "PASS", "Visual hierarchy information was supplied.")
  } else {
    rule_result(rule, "INFO", "Visual hierarchy information was not supplied.")
  }
}

check_truthful_scale <- function(info, rule) {
  truthful <- info_value(info, "scale_truthful")
  if (is_false(truthful)) {
    rule_result(rule, "FAIL", "Scale was reported as potentially untruthful.")
  } else if (is_true(truthful)) {
    rule_result(rule, "PASS", "Scale was reported as truthful.")
  } else {
    rule_result(rule, "INFO", "Scale truthfulness information was not supplied.")
  }
}

check_distorted_baseline <- function(info, rule) {
  required <- info_value(info, "baseline_required")
  zero <- info_value(info, "baseline_zero", info_value(info, "scale_starts_at_zero"))
  if (is_true(required) && is_false(zero)) {
    rule_result(rule, "FAIL", "A zero baseline appears required but was not reported.")
  } else if (is_true(required) && is_true(zero)) {
    rule_result(rule, "PASS", "Required baseline appears to be present.")
  } else if (is_false(required)) {
    rule_result(rule, "PASS", "No zero-baseline requirement was reported.")
  } else {
    rule_result(rule, "INFO", "Baseline requirement information was not supplied.")
  }
}

check_misleading_encodings <- function(info, rule) {
  misleading <- info_value(info, "misleading_encoding")
  if (is_true(misleading)) {
    rule_result(rule, "FAIL", "A misleading encoding was reported.")
  } else if (is_false(misleading)) {
    rule_result(rule, "PASS", "No misleading encoding was reported.")
  } else {
    rule_result(rule, "INFO", "Encoding integrity information was not supplied.")
  }
}

check_outliers <- function(info, rule) {
  outliers <- info_value(info, "outliers")
  handled <- info_value(info, "outliers_handled")
  if (is_true(outliers) && is_false(handled)) {
    rule_result(rule, "WARNING", "Outliers were reported without handling context.")
  } else if (is_true(outliers) && is_true(handled)) {
    rule_result(rule, "PASS", "Outliers were reported with handling context.")
  } else if (is_false(outliers)) {
    rule_result(rule, "PASS", "No outliers were reported.")
  } else {
    rule_result(rule, "INFO", "Outlier information was not supplied.")
  }
}

check_proportional_areas <- function(info, rule) {
  area <- info_value(info, "area_encoding")
  proportional <- info_value(info, "areas_proportional")
  if (is_true(area) && is_false(proportional)) {
    rule_result(rule, "FAIL", "Area encoding was reported as non-proportional.")
  } else if (is_true(area) && is_true(proportional)) {
    rule_result(rule, "PASS", "Area encoding was reported as proportional.")
  } else if (is_false(area)) {
    rule_result(rule, "PASS", "No area encoding was reported.")
  } else {
    rule_result(rule, "INFO", "Area encoding information was not supplied.")
  }
}

check_uncertainty <- function(info, rule) {
  needed <- info_value(info, "uncertainty_needed")
  shown <- info_value(info, "uncertainty_shown")
  if (is_true(needed) && is_false(shown)) {
    rule_result(rule, "WARNING", "Uncertainty appears needed but was not reported.")
  } else if (is_true(needed) && is_true(shown)) {
    rule_result(rule, "PASS", "Uncertainty information was reported.")
  } else if (is_false(needed)) {
    rule_result(rule, "PASS", "No uncertainty display need was reported.")
  } else {
    rule_result(rule, "INFO", "Uncertainty need was not supplied.")
  }
}

check_cherry_picking <- function(info, rule) {
  cherry <- info_value(info, "cherry_picking_risk")
  context <- info_value(info, "full_context")
  if (is_true(cherry) || is_false(context)) {
    rule_result(rule, "WARNING", "Data selection context may be incomplete.")
  } else if (is_false(cherry) || is_true(context)) {
    rule_result(rule, "PASS", "No cherry-picking risk was reported.")
  } else {
    rule_result(rule, "INFO", "Data selection context was not supplied.")
  }
}

check_data_granularity <- function(info, rule) {
  respected <- info_value(info, "granularity_respected")
  if (is_false(respected)) {
    rule_result(rule, "WARNING", "Data granularity was reported as mismatched.")
  } else if (is_true(respected)) {
    rule_result(rule, "PASS", "Data granularity was reported as respected.")
  } else {
    rule_result(rule, "INFO", "Data granularity information was not supplied.")
  }
}

check_neutral_framing <- function(info, rule) {
  neutral <- info_value(info, "framing_neutral")
  if (is_false(neutral)) {
    rule_result(rule, "WARNING", "Framing was reported as non-neutral.")
  } else if (is_true(neutral)) {
    rule_result(rule, "PASS", "Framing was reported as neutral.")
  } else {
    rule_result(rule, "INFO", "Framing information was not supplied.")
  }
}
