.inspect_plot <- function(plot) {
  if (!inherits(plot, "ggplot")) {
    stop("`plot` must be a ggplot2 plot object.", call. = FALSE)
  }
  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("Package `ggplot2` is required to inspect ggplot objects.", call. = FALSE)
  }

  built <- ggplot2::ggplot_build(plot)
  labels <- ggplot2::get_labs(plot)
  scales <- .inspect_scales(built$plot$scales)
  guide_hints <- .inspect_guide_hints(plot, built)
  legend <- .inspect_legend(plot, built, labels, guide_hints)
  missing_values <- .inspect_missing_values(plot, built)
  baseline <- .inspect_baseline(plot, built)
  scale_summary <- .inspect_scale_summary(scales, labels)
  derived <- .inspect_rule_signals(plot, built, labels, scales, guide_hints, legend, baseline)

  c(list(
    title = .label_value(labels$title),
    subtitle = .label_value(labels$subtitle),
    caption = .label_value(labels$caption),
    x_label = .label_value(labels$x),
    y_label = .label_value(labels$y),
    layers = .inspect_layers(plot),
    geoms = unname(vapply(plot$layers, .layer_geom_name, character(1))),
    mapping_names = .inspect_mapping_names(plot),
    scales = scales,
    scale_labels = scale_summary$labels,
    scale_limits = scale_summary$limits,
    scale_labels_readable = scale_summary$labels_readable,
    scale_truthful = baseline$scale_truthful,
    theme_hints = .inspect_theme_hints(plot$theme),
    guide_hints = guide_hints,
    has_legend = legend$has_legend,
    legend_title = legend$title,
    legend_labels = legend$labels,
    missing_values = missing_values,
    data_has_missing = missing_values,
    baseline_required = baseline$required,
    baseline_zero = baseline$zero,
    scale_starts_at_zero = baseline$zero,
    built_data_dimensions = .inspect_built_data_dimensions(built$data)
  ), derived)
}

.label_value <- function(value) {
  if (is.null(value)) {
    return(NULL)
  }

  as.character(value)[1]
}

.inspect_layers <- function(plot) {
  lapply(seq_along(plot$layers), function(index) {
    layer <- plot$layers[[index]]

    list(
      index = index,
      geom = .layer_geom_name(layer),
      stat = .layer_stat_name(layer),
      position = .layer_position_name(layer),
      mapping_names = names(layer$mapping),
      show_legend = layer$show.legend,
      inherit_aes = isTRUE(layer$inherit.aes)
    )
  })
}

.layer_geom_name <- function(layer) {
  .ggproto_class_name(layer$geom, "^Geom")
}

.layer_stat_name <- function(layer) {
  .ggproto_class_name(layer$stat, "^Stat")
}

.layer_position_name <- function(layer) {
  .ggproto_class_name(layer$position, "^Position")
}

.ggproto_class_name <- function(object, prefix_pattern) {
  class_name <- class(object)[1]
  sub(prefix_pattern, "", class_name)
}

.inspect_mapping_names <- function(plot) {
  layer_mapping_names <- lapply(plot$layers, function(layer) names(layer$mapping))

  list(
    global = names(plot$mapping),
    layers = layer_mapping_names,
    all = unique(c(names(plot$mapping), unlist(layer_mapping_names, use.names = FALSE)))
  )
}

.inspect_scales <- function(scales) {
  lapply(scales$scales, function(scale) {
    list(
      aesthetics = scale$aesthetics,
      class = class(scale)[1],
      name = .scale_field(scale, "name"),
      limits = .scale_field(scale, "limits"),
      breaks = .scale_field(scale, "breaks"),
      labels = .scale_field(scale, "labels"),
      guide = .scale_field(scale, "guide")
    )
  })
}

.scale_field <- function(scale, field) {
  value <- scale[[field]]
  if (is.function(value) || inherits(value, "waiver")) {
    return(class(value)[1])
  }

  value
}

.inspect_theme_hints <- function(theme) {
  list(
    explicit_theme_elements = names(theme),
    legend_position = .theme_field(theme, "legend.position"),
    plot_title = .theme_element_class(theme, "plot.title"),
    axis_title_x = .theme_element_class(theme, "axis.title.x"),
    axis_title_y = .theme_element_class(theme, "axis.title.y"),
    axis_text_x = .theme_element_class(theme, "axis.text.x"),
    axis_text_y = .theme_element_class(theme, "axis.text.y"),
    panel_grid_major = .theme_element_class(theme, "panel.grid.major"),
    panel_grid_minor = .theme_element_class(theme, "panel.grid.minor")
  )
}

.theme_field <- function(theme, field) {
  value <- theme[[field]]
  if (is.null(value)) {
    return(NULL)
  }

  value
}

.theme_element_class <- function(theme, field) {
  element <- theme[[field]]
  if (is.null(element)) {
    return(NULL)
  }

  .short_class_name(class(element)[1])
}

.short_class_name <- function(class_name) {
  sub("^.*::", "", class_name)
}

.inspect_guide_hints <- function(plot, built) {
  mapped_aesthetics <- .mapped_aesthetics(plot)
  legend_aesthetics <- intersect(
    mapped_aesthetics,
    c("colour", "color", "fill", "shape", "linetype", "linewidth", "size", "alpha")
  )
  layer_show_legend <- vapply(plot$layers, function(layer) {
    !identical(layer$show.legend, FALSE)
  }, logical(1))

  list(
    mapped_legend_aesthetics = legend_aesthetics,
    explicit_guides = names(plot$guides$guides),
    scale_guides = .scale_guides(built$plot$scales),
    has_legend_mapping = length(legend_aesthetics) > 0L && any(layer_show_legend)
  )
}

.mapped_aesthetics <- function(plot) {
  unique(c(
    names(plot$mapping),
    unlist(lapply(plot$layers, function(layer) names(layer$mapping)), use.names = FALSE)
  ))
}

.scale_guides <- function(scales) {
  guides <- lapply(scales$scales, function(scale) {
    list(
      aesthetics = scale$aesthetics,
      guide = .scale_field(scale, "guide")
    )
  })

  Filter(function(guide) !is.null(guide$guide), guides)
}

.inspect_built_data_dimensions <- function(data) {
  lapply(seq_along(data), function(index) {
    layer_data <- data[[index]]

    list(
      index = index,
      rows = nrow(layer_data),
      columns = ncol(layer_data),
      column_names = names(layer_data)
    )
  })
}

.inspect_missing_values <- function(plot, built) {
  data_has_missing <- .data_has_missing(plot$data)
  layer_has_missing <- any(vapply(built$data, .built_data_has_missing, logical(1)))

  isTRUE(data_has_missing) || isTRUE(layer_has_missing)
}

.data_has_missing <- function(data) {
  if (is.null(data) || !is.data.frame(data)) {
    return(FALSE)
  }

  anyNA(data)
}

.built_data_has_missing <- function(data) {
  if (is.null(data) || !is.data.frame(data)) {
    return(FALSE)
  }

  columns <- intersect(names(data), c("x", "y", "xmin", "xmax", "ymin", "ymax"))
  length(columns) > 0L && anyNA(data[columns])
}

.inspect_legend <- function(plot, built, labels, guide_hints) {
  legend_aesthetics <- guide_hints$mapped_legend_aesthetics
  scale_guides <- unlist(lapply(guide_hints$scale_guides, `[[`, "guide"), use.names = FALSE)
  legend_position <- .theme_field(plot$theme, "legend.position")
  legend_disabled <- identical(legend_position, "none") ||
    any(scale_guides == "none") ||
    .explicit_guides_disable_all(plot)

  has_legend <- isTRUE(guide_hints$has_legend_mapping) && !legend_disabled
  titles <- .legend_titles(labels, built$plot$scales, legend_aesthetics)
  legend_labels <- .legend_labels(plot, built$plot$scales, legend_aesthetics)

  list(
    has_legend = has_legend,
    title = .collapse_unique_text(titles),
    labels = legend_labels
  )
}

.explicit_guides_disable_all <- function(plot) {
  if (is.null(plot$guides) || is.null(plot$guides$guides)) {
    return(FALSE)
  }

  guides <- plot$guides$guides
  length(guides) > 0L && all(vapply(guides, function(guide) {
    identical(guide, "none") || inherits(guide, "GuideNone")
  }, logical(1)))
}

.legend_titles <- function(labels, scales, aesthetics) {
  titles <- unlist(lapply(aesthetics, function(aesthetic) .label_value(labels[[aesthetic]])))
  scale_titles <- unlist(lapply(scales$scales, function(scale) {
    if (!any(scale$aesthetics %in% aesthetics)) {
      return(NULL)
    }

    name <- .scale_field(scale, "name")
    if (is.null(name) || inherits(name, "waiver") || identical(name, "waiver")) {
      return(NULL)
    }

    as.character(name)[1]
  }))

  c(titles, scale_titles)
}

.legend_labels <- function(plot, scales, aesthetics) {
  scale_labels <- unlist(lapply(scales$scales, function(scale) {
    if (!any(scale$aesthetics %in% aesthetics)) {
      return(NULL)
    }

    labels <- .scale_field(scale, "labels")
    if (is.null(labels) || length(labels) == 0L || identical(labels, "waiver") || is.function(labels)) {
      return(NULL)
    }

    as.character(labels)
  }), use.names = FALSE)

  if (length(scale_labels) > 0L) {
    return(unique(scale_labels[!is.na(scale_labels) & nzchar(scale_labels)]))
  }

  values <- unlist(lapply(aesthetics, function(aesthetic) {
    variable <- .mapped_variable(plot, aesthetic)
    if (is.null(variable)) {
      return(NULL)
    }

    .data_values(plot$data, variable)
  }), use.names = FALSE)

  unique(as.character(values[!is.na(values)]))
}

.mapped_variable <- function(plot, aesthetic) {
  mapping <- plot$mapping[[aesthetic]]
  if (is.null(mapping) && identical(aesthetic, "color")) {
    mapping <- plot$mapping[["colour"]]
  }
  if (is.null(mapping) && identical(aesthetic, "colour")) {
    mapping <- plot$mapping[["color"]]
  }

  if (is.null(mapping)) {
    mapping <- .first_layer_mapping(plot, aesthetic)
  }
  if (is.null(mapping)) {
    return(NULL)
  }

  label <- tryCatch(ggplot2::as_label(mapping), error = function(...) NULL)
  if (is.null(label) || grepl("\\$", label)) {
    return(NULL)
  }

  if (grepl("^factor\\([^()]+\\)$", label)) {
    label <- sub("^factor\\(([^()]+)\\)$", "\\1", label)
  }

  if (grepl("[()]", label)) {
    return(NULL)
  }

  label
}

.first_layer_mapping <- function(plot, aesthetic) {
  for (layer in plot$layers) {
    mapping <- layer$mapping[[aesthetic]]
    if (!is.null(mapping)) {
      return(mapping)
    }
  }

  NULL
}

.data_values <- function(data, variable) {
  if (is.null(data) || !is.data.frame(data) || !variable %in% names(data)) {
    return(NULL)
  }

  data[[variable]]
}

.collapse_unique_text <- function(values) {
  values <- unique(as.character(values[!is.na(values) & nzchar(values)]))
  if (length(values) == 0L) {
    return(NULL)
  }
  if (length(values) == 1L) {
    return(values)
  }

  values
}

.inspect_baseline <- function(plot, built) {
  baseline_geoms <- c("Bar", "Col", "Area")
  geoms <- unname(vapply(plot$layers, .layer_geom_name, character(1)))
  required <- any(geoms %in% baseline_geoms)
  zero <- if (required) .baseline_zero_present(plot, built) else NULL

  list(
    required = required,
    zero = zero,
    scale_truthful = if (required && identical(zero, FALSE)) FALSE else TRUE
  )
}

.baseline_zero_present <- function(plot, built) {
  limits <- .baseline_limits(plot, built)
  if (is.null(limits)) {
    return(TRUE)
  }

  limits[1] <= 0 && limits[2] >= 0
}

.baseline_limits <- function(plot, built) {
  y_limits <- .numeric_pair(.scale_limits_for_aesthetic(built$plot$scales, "y"))
  coord_limits <- .numeric_pair(.coord_limit(plot$coordinates, "y"))

  if (!is.null(coord_limits)) {
    return(coord_limits)
  }
  if (!is.null(y_limits)) {
    return(y_limits)
  }

  NULL
}

.scale_limits_for_aesthetic <- function(scales, aesthetic) {
  for (scale in scales$scales) {
    if (aesthetic %in% scale$aesthetics) {
      return(.scale_field(scale, "limits"))
    }
  }

  NULL
}

.coord_limit <- function(coord, aesthetic) {
  if (is.null(coord) || is.null(coord$limits)) {
    return(NULL)
  }

  coord$limits[[aesthetic]]
}

.numeric_pair <- function(value) {
  if (is.null(value) || is.function(value) || inherits(value, "waiver")) {
    return(NULL)
  }
  if (!is.numeric(value) || length(value) != 2L || any(is.na(value))) {
    return(NULL)
  }

  sort(value)
}

.inspect_scale_summary <- function(scales, plot_labels = list()) {
  scale_labels <- unique(unlist(lapply(scales, function(scale) {
    label <- scale$name
    if (is.null(label) || identical(label, "waiver") || is.function(label)) {
      return(NULL)
    }

    as.character(label)[1]
  }), use.names = FALSE))
  axis_labels <- c(.label_value(plot_labels$x), .label_value(plot_labels$y))
  labels <- unique(c(scale_labels, axis_labels))
  labels <- labels[!is.na(labels) & nzchar(labels)]

  limits <- lapply(scales, function(scale) {
    limits <- scale$limits
    if (is.null(limits) || is.function(limits) || identical(limits, "waiver")) {
      return(NULL)
    }

    list(aesthetics = scale$aesthetics, limits = limits)
  })
  limits <- Filter(Negate(is.null), limits)

  list(
    labels = labels,
    limits = limits,
    labels_readable = if (length(labels) > 0L) all(nzchar(labels)) else NULL
  )
}

.inspect_rule_signals <- function(plot, built, labels, scales, guide_hints, legend, baseline) {
  geoms <- unname(vapply(plot$layers, .layer_geom_name, character(1)))
  mapped <- .mapped_aesthetics(plot)
  text_sizes <- .text_sizes(plot)
  point_count <- .geom_row_count(built$data, geoms, "Point")
  outlier_signal <- .inspect_outliers(built$data)
  uncertainty_shown <- .has_uncertainty_layer(plot, geoms)
  needs_direct_labels <- isTRUE(legend$has_legend) && length(legend$labels) <= 8L

  list(
    annotations = .annotation_labels(plot),
    has_annotations = any(geoms %in% c("Text", "Label", "RichText", "TextRepel", "LabelRepel")),
    needs_annotation = .needs_annotation(plot, built, labels),
    text_size = if (length(text_sizes) > 0L) min(text_sizes, na.rm = TRUE) else 11,
    color_count = .color_count(plot, built, scales, legend),
    palette_accessible = .palette_accessible(plot, built, scales, legend),
    clutter_score = .clutter_score(plot, built, geoms),
    grid_balance = .grid_balance(plot),
    formatting_consistent = .formatting_consistent(plot, scales),
    chart_type_appropriate = .chart_type_appropriate(plot, geoms),
    overplotting = point_count > 5000L,
    point_count = point_count,
    direct_labels = any(geoms %in% c("Text", "Label", "RichText", "TextRepel", "LabelRepel")),
    direct_labels_useful = needs_direct_labels,
    visual_hierarchy = .visual_hierarchy(labels, geoms, text_sizes),
    scale_truthful = if (!is.null(baseline$scale_truthful)) baseline$scale_truthful else TRUE,
    misleading_encoding = identical(baseline$scale_truthful, FALSE) || .uses_high_risk_encoding(geoms, mapped),
    outliers = outlier_signal$outliers,
    outliers_handled = outlier_signal$handled,
    area_encoding = .uses_area_encoding(geoms, mapped),
    areas_proportional = !.uses_size_area_mapping(mapped),
    uncertainty_needed = uncertainty_shown || any(geoms %in% c("Smooth", "Boxplot", "Violin")),
    uncertainty_shown = uncertainty_shown,
    cherry_picking_risk = .cherry_picking_risk(plot, built),
    full_context = .has_context(labels, plot),
    granularity_respected = .granularity_respected(plot, built, geoms),
    framing_neutral = .framing_neutral(labels)
  )
}

.annotation_labels <- function(plot) {
  labels <- unlist(lapply(plot$layers, function(layer) {
    geom <- .layer_geom_name(layer)
    if (!geom %in% c("Text", "Label", "RichText", "TextRepel", "LabelRepel")) {
      return(NULL)
    }

    label <- layer$mapping[["label"]]
    if (!is.null(label)) {
      return(ggplot2::as_label(label))
    }
    if (!is.null(layer$aes_params$label)) {
      return(as.character(layer$aes_params$label))
    }
    NULL
  }), use.names = FALSE)

  .collapse_unique_text(labels)
}

.needs_annotation <- function(plot, built, labels) {
  outliers <- .inspect_outliers(built$data)$outliers
  missing <- .inspect_missing_values(plot, built)
  no_subtitle <- !has_text(.label_value(labels$subtitle))
  isTRUE(outliers) || (isTRUE(missing) && no_subtitle)
}

.text_sizes <- function(plot) {
  sizes <- unlist(lapply(plot$layers, function(layer) {
    c(layer$aes_params$size, layer$geom_params$size)
  }), use.names = FALSE)
  theme_sizes <- unlist(lapply(plot$theme, function(element) {
    if (inherits(element, "element_text") && !is.null(element$size)) {
      return(element$size)
    }
    NULL
  }), use.names = FALSE)

  values <- suppressWarnings(as.numeric(c(sizes, theme_sizes)))
  values[!is.na(values)]
}

.color_count <- function(plot, built, scales, legend) {
  legend_count <- length(legend$labels)
  if (legend_count > 0L) {
    return(legend_count)
  }

  colour_columns <- c("colour", "color", "fill")
  values <- unlist(lapply(built$data, function(layer_data) {
    columns <- intersect(names(layer_data), colour_columns)
    unlist(layer_data[columns], use.names = FALSE)
  }), use.names = FALSE)
  values <- values[!is.na(values) & nzchar(as.character(values))]
  length(unique(values))
}

.palette_accessible <- function(plot, built, scales, legend) {
  count <- .color_count(plot, built, scales, legend)
  if (count > 8L) {
    return(FALSE)
  }

  TRUE
}

.clutter_score <- function(plot, built, geoms) {
  layers <- length(plot$layers)
  rows <- sum(vapply(built$data, nrow, integer(1)))
  min(1, (layers / 10) + (rows / 10000) + (length(unique(geoms)) / 20))
}

.grid_balance <- function(plot) {
  major <- .theme_element_class(plot$theme, "panel.grid.major")
  minor <- .theme_element_class(plot$theme, "panel.grid.minor")
  if (identical(major, "element_line") && identical(minor, "element_line")) {
    return("heavy")
  }
  if (identical(major, "element_blank") && identical(minor, "element_blank")) {
    return("none_needed")
  }

  "balanced"
}

.formatting_consistent <- function(plot, scales) {
  duplicated_scale_aes <- duplicated(unlist(lapply(scales, `[[`, "aesthetics"), use.names = FALSE))
  !any(duplicated_scale_aes)
}

.chart_type_appropriate <- function(plot, geoms) {
  if ("Line" %in% geoms && .x_mapping_is_discrete(plot)) {
    return(FALSE)
  }

  TRUE
}

.geom_row_count <- function(data, geoms, geom) {
  indexes <- which(geoms == geom)
  if (length(indexes) == 0L) {
    return(0L)
  }

  sum(vapply(data[indexes], nrow, integer(1)))
}

.visual_hierarchy <- function(labels, geoms, text_sizes) {
  if (!has_text(.label_value(labels$title))) {
    return("weak")
  }
  if (length(text_sizes) > 0L && min(text_sizes, na.rm = TRUE) < 8) {
    return("weak")
  }

  TRUE
}

.uses_high_risk_encoding <- function(geoms, mapped) {
  any(c("Pie", "Map", "Sf") %in% geoms) || .uses_size_area_mapping(mapped)
}

.inspect_outliers <- function(data) {
  values <- unlist(lapply(data, function(layer_data) {
    columns <- intersect(names(layer_data), c("x", "y"))
    unlist(layer_data[columns], use.names = FALSE)
  }), use.names = FALSE)
  values <- suppressWarnings(as.numeric(values))
  values <- values[!is.na(values)]

  if (length(values) < 8L) {
    return(list(outliers = FALSE, handled = TRUE))
  }

  q <- stats::quantile(values, probs = c(0.25, 0.75), names = FALSE)
  iqr <- q[2] - q[1]
  if (iqr == 0) {
    return(list(outliers = FALSE, handled = TRUE))
  }

  outliers <- any(values < (q[1] - 1.5 * iqr) | values > (q[2] + 1.5 * iqr))
  list(outliers = outliers, handled = !outliers)
}

.uses_area_encoding <- function(geoms, mapped) {
  any(geoms %in% c("Area", "Tile", "Rect", "Polygon", "Sf")) || .uses_size_area_mapping(mapped)
}

.uses_size_area_mapping <- function(mapped) {
  any(mapped %in% c("size", "linewidth", "area"))
}

.has_uncertainty_layer <- function(plot, geoms) {
  if (any(geoms %in% c("Errorbar", "Errorbarh", "Ribbon", "Crossbar", "Linerange", "Pointrange"))) {
    return(TRUE)
  }

  any(vapply(plot$layers, function(layer) {
    identical(.layer_geom_name(layer), "Smooth") && !identical(layer$stat_params$se, FALSE)
  }, logical(1)))
}

.cherry_picking_risk <- function(plot, built) {
  has_limits <- !is.null(.baseline_limits(plot, built))
  has_limits && !.has_context(ggplot2::get_labs(plot), plot)
}

.has_context <- function(labels, plot) {
  has_text(.label_value(labels$caption)) || has_text(.label_value(labels$subtitle)) ||
    inherits(plot$facet, "FacetWrap") || inherits(plot$facet, "FacetGrid")
}

.granularity_respected <- function(plot, built, geoms) {
  if ("Line" %in% geoms && .x_mapping_is_discrete(plot)) {
    return(FALSE)
  }

  TRUE
}

.x_mapping_is_discrete <- function(plot) {
  variable <- .mapped_variable(plot, "x")
  values <- .data_values(plot$data, variable)
  is.factor(values) || is.character(values)
}

.framing_neutral <- function(labels) {
  text <- paste(
    .label_value(labels$title),
    .label_value(labels$subtitle),
    sep = " "
  )
  if (!has_text(text)) {
    return(NULL)
  }

  loaded_words <- paste(c(
    "obvious", "obviously", "shocking", "disaster", "catastrophe", "catastrophic",
    "skyrocket", "skyrockets", "plummet", "plummets", "collapse", "collapses",
    "massive", "huge", "terrible", "amazing", "only"
  ), collapse = "|")
  !grepl(paste0("\\b(", loaded_words, ")\\b"), tolower(text))
}
