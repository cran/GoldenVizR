test_that(".inspect_plot returns a plain ggplot inspection list", {
  skip_if_not_installed("ggplot2")

  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg, colour = factor(cyl))) +
    ggplot2::geom_point(ggplot2::aes(shape = factor(am))) +
    ggplot2::scale_x_continuous(name = "Weight") +
    ggplot2::scale_colour_discrete(name = "Cylinders") +
    ggplot2::labs(
      title = "Fuel efficiency",
      subtitle = "Motor Trend cars",
      caption = "Source: mtcars",
      y = "Miles per gallon"
    ) +
    ggplot2::theme(
      legend.position = "bottom",
      plot.title = ggplot2::element_text(face = "bold"),
      panel.grid.minor = ggplot2::element_blank()
    )

  inspection <- .inspect_plot(p)

  expect_type(inspection, "list")
  expect_identical(class(inspection), "list")
  expect_equal(inspection$title, "Fuel efficiency")
  expect_equal(inspection$subtitle, "Motor Trend cars")
  expect_equal(inspection$caption, "Source: mtcars")
  expect_equal(inspection$x_label, "Weight")
  expect_equal(inspection$y_label, "Miles per gallon")
  expect_equal(inspection$geoms, "Point")
  expect_equal(inspection$layers[[1]]$geom, "Point")
  expect_equal(inspection$layers[[1]]$stat, "Identity")
  expect_equal(inspection$layers[[1]]$position, "Identity")
  expect_equal(inspection$mapping_names$global, c("x", "y", "colour"))
  expect_equal(inspection$mapping_names$layers[[1]], "shape")
  expect_setequal(inspection$mapping_names$all, c("x", "y", "colour", "shape"))
  expect_true(any(vapply(
    inspection$scales,
    function(scale) "x" %in% scale$aesthetics,
    logical(1)
  )))
  expect_equal(inspection$theme_hints$legend_position, "bottom")
  expect_equal(inspection$theme_hints$plot_title, "element_text")
  expect_equal(inspection$theme_hints$panel_grid_minor, "element_blank")
  expect_setequal(
    inspection$guide_hints$mapped_legend_aesthetics,
    c("colour", "shape")
  )
  expect_true(inspection$guide_hints$has_legend_mapping)
  expect_true(inspection$has_legend)
  expect_true("Cylinders" %in% inspection$legend_title)
  expect_setequal(inspection$legend_labels, c("0", "1", "4", "6", "8"))
  expect_false(inspection$missing_values)
  expect_false(inspection$data_has_missing)
  expect_false(inspection$baseline_required)
  expect_null(inspection$baseline_zero)
  expect_setequal(inspection$scale_labels, c("Weight", "Miles per gallon", "Cylinders"))
  expect_equal(inspection$built_data_dimensions[[1]]$rows, nrow(mtcars))
  expect_true(inspection$built_data_dimensions[[1]]$columns > 0)
  expect_true("x" %in% inspection$built_data_dimensions[[1]]$column_names)
})

test_that(".inspect_plot records multiple built data layers", {
  skip_if_not_installed("ggplot2")

  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point() +
    ggplot2::geom_smooth(se = FALSE)

  inspection <- .inspect_plot(p)

  expect_equal(inspection$geoms, c("Point", "Smooth"))
  expect_length(inspection$built_data_dimensions, 2)
  expect_equal(inspection$built_data_dimensions[[1]]$rows, nrow(mtcars))
  expect_true(inspection$built_data_dimensions[[2]]$rows > 0)
})

test_that(".inspect_plot derives missing data signals", {
  skip_if_not_installed("ggplot2")

  data <- data.frame(
    x = c(1, 2, NA),
    y = c(3, NA, 5)
  )
  p <- ggplot2::ggplot(data, ggplot2::aes(x, y)) +
    ggplot2::geom_point()

  inspection <- .inspect_plot(p)

  expect_true(inspection$missing_values)
  expect_true(inspection$data_has_missing)
})

test_that(".inspect_plot derives baseline signals for bars", {
  skip_if_not_installed("ggplot2")

  p <- ggplot2::ggplot(mtcars, ggplot2::aes(factor(cyl))) +
    ggplot2::geom_bar() +
    ggplot2::coord_cartesian(ylim = c(10, 20))

  inspection <- .inspect_plot(p)

  expect_true(inspection$baseline_required)
  expect_false(inspection$baseline_zero)
  expect_false(inspection$scale_truthful)
})

test_that(".inspect_plot summarizes scale limits", {
  skip_if_not_installed("ggplot2")

  p <- ggplot2::ggplot(mtcars, ggplot2::aes(wt, mpg)) +
    ggplot2::geom_point() +
    ggplot2::scale_y_continuous(name = "Miles", limits = c(10, 35))

  inspection <- .inspect_plot(p)

  expect_setequal(inspection$scale_labels, c("wt", "Miles"))
  expect_length(inspection$scale_limits, 1)
  expect_true("y" %in% inspection$scale_limits[[1]]$aesthetics)
  expect_equal(inspection$scale_limits[[1]]$limits, c(10, 35))
})

test_that(".inspect_plot derives rule signals for all rule families", {
  skip_if_not_installed("ggplot2")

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

  inspection <- .inspect_plot(p)

  expect_true(inspection$palette_accessible)
  expect_true(is.numeric(inspection$color_count))
  expect_true(is.numeric(inspection$clutter_score))
  expect_equal(inspection$grid_balance, "balanced")
  expect_true(inspection$formatting_consistent)
  expect_true(inspection$chart_type_appropriate)
  expect_false(inspection$overplotting)
  expect_equal(inspection$point_count, nrow(mtcars))
  expect_true(inspection$scale_truthful)
  expect_false(inspection$misleading_encoding)
  expect_false(inspection$outliers)
  expect_true(inspection$outliers_handled)
  expect_false(inspection$area_encoding)
  expect_true(inspection$areas_proportional)
  expect_true(inspection$uncertainty_needed)
  expect_true(inspection$uncertainty_shown)
  expect_false(inspection$cherry_picking_risk)
  expect_true(inspection$full_context)
  expect_true(inspection$granularity_respected)
  expect_true(inspection$framing_neutral)
})

test_that(".inspect_plot flags small text, loaded framing, and categorical lines", {
  skip_if_not_installed("ggplot2")

  p <- ggplot2::ggplot(
    data.frame(group = c("A", "B", "C"), value = c(1, 3, 2)),
    ggplot2::aes(group, value)
  ) +
    ggplot2::geom_line(group = 1, linewidth = 0.5) +
    ggplot2::labs(title = "Shocking collapse", x = "Group", y = "Value") +
    ggplot2::theme(axis.text = ggplot2::element_text(size = 6))

  inspection <- .inspect_plot(p)

  expect_lt(inspection$text_size, 8)
  expect_false(inspection$chart_type_appropriate)
  expect_false(inspection$granularity_respected)
  expect_false(inspection$framing_neutral)
})

test_that(".inspect_plot rejects non-ggplot objects", {
  expect_error(.inspect_plot(list()), "ggplot2 plot object")
})
