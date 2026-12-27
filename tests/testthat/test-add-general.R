test_that("bar and area baseline padding handles negative values", {
  df_pos <- tibble::tibble(x = c("A", "B"), y = c(10, 5))
  p_pos <- df_pos |> tidyplot(x = x, y = y) |> add_mean_bar()
  expect_equal(p_pos$tidyplot$padding_y, c(0, 0.05))
  expect_equal(
    ggplot2::ggplot_build(p_pos)$layout$panel_params[[1]]$y.range,
    c(0, 10.5)
  )

  df_mix <- tibble::tibble(x = c("A", "B", "C"), y = c(10, -5, 2))
  p_mix <- df_mix |> tidyplot(x = x, y = y) |> add_mean_bar()
  expect_equal(p_mix$tidyplot$padding_y, c(0.05, 0.05))
  expect_equal(
    ggplot2::ggplot_build(p_mix)$layout$panel_params[[1]]$y.range,
    c(-5.75, 10.75)
  )

  p_mix_flipped <- df_mix |> tidyplot(x = y, y = x) |> add_mean_bar()
  expect_equal(p_mix_flipped$tidyplot$padding_x, c(0.05, 0.05))
  expect_equal(
    ggplot2::ggplot_build(p_mix_flipped)$layout$panel_params[[1]]$x.range,
    c(-5.75, 10.75)
  )

  df_neg <- tibble::tibble(x = c("A", "B"), y = c(-10, -5))
  p_neg <- df_neg |> tidyplot(x = x, y = y) |> add_mean_bar()
  expect_equal(p_neg$tidyplot$padding_y, c(0.05, 0))
  expect_equal(
    ggplot2::ggplot_build(p_neg)$layout$panel_params[[1]]$y.range,
    c(-10.5, 0)
  )

  p_neg_flipped <- df_neg |> tidyplot(x = y, y = x) |> add_mean_bar()
  expect_equal(p_neg_flipped$tidyplot$padding_x, c(0.05, 0))
  expect_equal(
    ggplot2::ggplot_build(p_neg_flipped)$layout$panel_params[[1]]$x.range,
    c(-10.5, 0)
  )

  df_stack <- tibble::tibble(
    x = c("A", "A", "B", "B"),
    y = c(10, -5, 2, 4),
    g = c("g1", "g2", "g1", "g2")
  )
  p_stack <- df_stack |>
    tidyplot(x = x, y = y, color = g) |>
    add_barstack_absolute()
  expect_equal(p_stack$tidyplot$padding_y, c(0.05, 0.05))

  df_area <- tibble::tibble(x = 1:3, y = c(10, -5, 2))
  p_area <- df_area |> tidyplot(x = x, y = y) |> add_mean_area()
  expect_equal(p_area$tidyplot$padding_y, c(0.05, 0.05))
  p_area_raw <- df_area |> tidyplot(x = x, y = y) |> add_area()
  expect_equal(p_area_raw$tidyplot$padding_y, c(0.05, 0.05))

  df_pts <- tibble::tibble(
    x = c("A", "A", "B", "B"),
    y = c(-2, 4, 5, 7)
  )
  p_pts <- df_pts |>
    tidyplot(x = x, y = y) |>
    add_data_points() |>
    add_mean_bar()
  expect_equal(p_pts$tidyplot$padding_y, c(0.05, 0.05))
})

if (Sys.getenv("CI") == "true") {
  testthat::skip("Skipping vdiffr tests on CI")
}
# Snapshots are not compared on CRAN
testthat::skip_on_cran()

test_that("ungrouped plots work", {
  study |>
    tidyplot(treatment, score, color = treatment) |>
    add_sem_errorbar() |>
    add_sd_errorbar() |>
    add_range_errorbar() |>
    #add_ci95_errorbar() |>
    add_data_points() |>
    vdiffr::expect_doppelganger("Add error bars xy", fig = _)

  study |>
    tidyplot(score, treatment, color = treatment) |>
    add_sem_errorbar() |>
    add_sd_errorbar() |>
    add_range_errorbar() |>
    #add_ci95_errorbar() |>
    add_data_points() |>
    vdiffr::expect_doppelganger("Add error bars yx", fig = _)

  study |>
    tidyplot(treatment, score) |>
    add_sem_ribbon() |>
    add_sd_ribbon() |>
    add_range_ribbon() |>
    #add_ci95_ribbon() |>
    add_data_points() |>
    vdiffr::expect_doppelganger("Add error ribbon xy", fig = _)

  study |>
    tidyplot(score, treatment) |>
    add_sem_ribbon() |>
    add_sd_ribbon() |>
    add_range_ribbon() |>
    #add_ci95_ribbon() |>
    add_data_points() |>
    vdiffr::expect_doppelganger("Add error ribbon yx", fig = _)

  study |>
    tidyplot(treatment, score) |>
    add_mean_bar(alpha = 0.4) |>
    add_mean_dash() |>
    add_mean_dot() |>
    add_mean_value() |>
    add_mean_line() |>
    add_mean_area(alpha = 0.2, fill = "green") |>
    add_data_points() |>
    vdiffr::expect_doppelganger("Add mean xy", fig = _)

  study |>
    tidyplot(score, treatment) |>
    add_mean_bar(alpha = 0.4) |>
    add_mean_dash() |>
    add_mean_dot() |>
    add_mean_value() |>
    add_mean_line() |>
    add_mean_area(alpha = 0.2, fill = "green") |>
    add_data_points() |>
    vdiffr::expect_doppelganger("Add mean yx", fig = _)

  study |>
    tidyplot(treatment, score) |>
    add_median_bar(alpha = 0.4) |>
    add_median_dash() |>
    add_median_dot() |>
    add_median_value() |>
    add_median_line() |>
    add_median_area(alpha = 0.2, fill = "green") |>
    add_data_points() |>
    vdiffr::expect_doppelganger("Add median xy", fig = _)

  study |>
    tidyplot(score, treatment) |>
    add_median_bar(alpha = 0.4) |>
    add_median_dash() |>
    add_median_dot() |>
    add_median_value() |>
    add_median_line() |>
    add_median_area(alpha = 0.2, fill = "green") |>
    vdiffr::expect_doppelganger("Add median yx", fig = _)

  study |>
    tidyplot(treatment, score) |>
    add_sum_bar(alpha = 0.4) |>
    add_sum_dash() |>
    add_sum_dot() |>
    add_sum_value() |>
    add_sum_line() |>
    add_sum_area(alpha = 0.2, fill = "green") |>
    vdiffr::expect_doppelganger("Add sum xy", fig = _)

  study |>
    tidyplot(score, treatment) |>
    add_sum_bar(alpha = 0.4) |>
    add_sum_dash() |>
    add_sum_dot() |>
    add_sum_value(extra_padding = 0.3) |>
    add_sum_line() |>
    add_sum_area(alpha = 0.2, fill = "green") |>
    vdiffr::expect_doppelganger("Add sum yx", fig = _)

  study |>
    tidyplot(treatment) |>
    add_count_bar(alpha = 0.4) |>
    add_count_dash() |>
    add_count_dot() |>
    add_count_value() |>
    add_count_line() |>
    add_count_area(alpha = 0.2, fill = "green") |>
    vdiffr::expect_doppelganger("Add count x", fig = _)
})

test_that("grouped plots work", {
  study |>
    tidyplot(group, score, color = dose) |>
    add_sem_errorbar() |>
    add_sd_errorbar() |>
    add_range_errorbar() |>
    #add_ci95_errorbar() |>
    add_data_points() |>
    vdiffr::expect_doppelganger("Add grouped error bar xy", fig = _)

  study |>
    tidyplot(group, score, color = dose) |>
    add_sem_ribbon() |>
    add_sd_ribbon() |>
    add_range_ribbon() |>
    #add_ci95_ribbon() |>
    add_data_points() |>
    vdiffr::expect_doppelganger("Add grouped error ribbon xy", fig = _)

  study |>
    tidyplot(group, score, color = dose) |>
    add_mean_bar(alpha = 0.4) |>
    add_mean_dash() |>
    add_mean_dot() |>
    add_mean_value() |>
    add_mean_line() |>
    add_mean_area(alpha = 0.5) |>
    add_data_points() |>
    vdiffr::expect_doppelganger("Add grouped mean xy", fig = _)

  study |>
    tidyplot(group, score, color = dose) |>
    add_median_bar(alpha = 0.4) |>
    add_median_dash() |>
    add_median_dot() |>
    add_median_value() |>
    add_median_line() |>
    add_median_area(alpha = 0.5) |>
    add_data_points() |>
    vdiffr::expect_doppelganger("Add grouped median xy", fig = _)

  study |>
    tidyplot(group, score, color = dose) |>
    add_sum_bar(alpha = 0.4) |>
    add_sum_dash() |>
    add_sum_dot() |>
    add_sum_value() |>
    add_sum_line() |>
    add_sum_area(alpha = 0.5) |>
    add_data_points() |>
    vdiffr::expect_doppelganger("Add grouped sum xy", fig = _)

  study |>
    tidyplot(group, color = dose) |>
    add_count_bar(alpha = 0.4) |>
    add_count_dash() |>
    add_count_dot() |>
    add_count_value() |>
    add_count_line() |>
    add_count_area(alpha = 0.5) |>
    vdiffr::expect_doppelganger("Add grouped count x", fig = _)

  study |>
    tidyplot(treatment, score) |>
    add_mean_bar(alpha = 0.4) |>
    add_sem_errorbar() |>
    add_data_points() |>
    add_line(group = participant) |>
    vdiffr::expect_doppelganger("Add grouped line", fig = _)

  study |>
    tidyplot(group, color = dose, dodge_width = 0.6) |>
    add_count_bar(alpha = 0.4) |>
    add_count_dash() |>
    add_count_dot() |>
    add_count_value() |>
    add_count_line() |>
    vdiffr::expect_doppelganger("change dodge width", fig = _)

  study |>
    tidyplot(group, color = dose, dodge_width = 1.0) |>
    add_count_bar(alpha = 0.4, width = 0.2) |>
    add_count_dash() |>
    add_count_dot() |>
    add_count_value() |>
    add_count_line() |>
    vdiffr::expect_doppelganger("change dodge width and bar width", fig = _)
})

test_that("dodge_width heuristic works", {
  time_course |>
    dplyr::filter(!is.na(score)) |>
    tidyplot(x = day, y = score, color = treatment) |>
    add_mean_line() |>
    add_mean_dot() |>
    add_sem_ribbon() |>
    vdiffr::expect_doppelganger(
      "no discrete axis, no provided dodge_width",
      fig = _
    )

  time_course |>
    dplyr::filter(!is.na(score)) |>
    tidyplot(x = day, y = score, color = treatment, dodge_width = 0) |>
    add_mean_line() |>
    add_mean_dot() |>
    add_sem_ribbon() |>
    vdiffr::expect_doppelganger("no discrete axis, dodge_width = 0", fig = _)

  time_course |>
    dplyr::filter(!is.na(score)) |>
    tidyplot(x = day, y = score, color = treatment, dodge_width = 0.8) |>
    add_mean_line() |>
    add_mean_dot() |>
    add_sem_ribbon() |>
    vdiffr::expect_doppelganger("no discrete axis, dodge_width = 0.8", fig = _)

  study |>
    tidyplot(x = group, y = score, color = dose, dodge_width = 0) |>
    add_mean_bar(alpha = 0.4) |>
    add_mean_dash() |>
    add_mean_value() |>
    vdiffr::expect_doppelganger(
      "ONE discrete axis, no provided dodge_width",
      fig = _
    )

  study |>
    tidyplot(x = group, y = score, color = dose, dodge_width = 0.8) |>
    add_mean_bar(alpha = 0.4) |>
    add_mean_dash() |>
    add_mean_value() |>
    vdiffr::expect_doppelganger("ONE discrete axis, dodge_width = 0", fig = _)

  study |>
    tidyplot(x = group, y = score, color = dose) |>
    add_mean_bar(alpha = 0.4) |>
    add_mean_dash() |>
    add_mean_value() |>
    vdiffr::expect_doppelganger("ONE discrete axis, dodge_width = 0.8", fig = _)

  animals |>
    tidyplot(x = number_of_legs, y = speed, color = activity) |>
    add_mean_dot() |>
    add_sem_errorbar() |>
    vdiffr::expect_doppelganger("ONE discrete axis", fig = _)

  animals |>
    tidyplot(
      x = number_of_legs,
      y = speed,
      color = activity,
      dodge_width = 0.4
    ) |>
    add_mean_dot() |>
    add_sem_errorbar() |>
    vdiffr::expect_doppelganger("ONE discrete axis, override", fig = _)

  animals |>
    dplyr::mutate(number_of_legs = as.numeric(number_of_legs)) |>
    tidyplot(x = number_of_legs, y = speed, color = activity) |>
    add_mean_dot() |>
    add_sem_errorbar() |>
    vdiffr::expect_doppelganger("NO discrete axis", fig = _)

  animals |>
    dplyr::mutate(number_of_legs = as.numeric(number_of_legs)) |>
    tidyplot(
      x = number_of_legs,
      y = speed,
      color = activity,
      dodge_width = 0.4
    ) |>
    add_mean_dot() |>
    add_sem_errorbar() |>
    vdiffr::expect_doppelganger("NO discrete axis, override", fig = _)
})

# causes spurious warnings
# test_that("add curve fit works", {
#   time_course |>
#     tidyplot(x = day, y = score) |>
#     add_curve_fit() |>
#     vdiffr::expect_doppelganger("curve fit x", fig = _)
#
#   time_course |>
#     tidyplot(x = score, y = day) |>
#     add_curve_fit(orientation = "y") |>
#     vdiffr::expect_doppelganger("curve fit y", fig = _)
#
#   time_course |>
#     tidyplot(x = day, y = score, color = treatment) |>
#     add_curve_fit() |>
#     vdiffr::expect_doppelganger("curve fit grouped", fig = _)
# })

# Rounded bars -----------------------------------------------------------------

test_that("rounded bars work", {
  study |>
    tidyplot(x = treatment, y = score, color = treatment) |>
    add_mean_bar(radius = 1) |>
    vdiffr::expect_doppelganger("rounded mean bar", fig = _)
  study |>
    tidyplot(x = score, y = group, color = dose) |>
    add_median_bar(radius = 1, alpha = 0.4) |>
    add_data_points() |>
    vdiffr::expect_doppelganger("rounded median bar horizontal", fig = _)
  data.frame(x = rep(c("a", "b", "c"), each = 2), y = c(4, 6, -3, -5, 0.1, 0.2)) |>
    tidyplot(x = x, y = y, color = x) |>
    add_sum_bar(radius = 2) |>
    vdiffr::expect_doppelganger("rounded sum bar negative and short", fig = _)
  energy |>
    tidyplot(x = energy_type, color = energy_type) |>
    add_count_bar(radius = 1) |>
    vdiffr::expect_doppelganger("rounded count bar", fig = _)
})

test_that("rounded bars have the same data as other bars", {
  p <- study |> tidyplot(x = treatment, y = score, color = group)
  plain <- p |> add_mean_bar()
  rounded <- p |> add_mean_bar(radius = 1)
  expect_equal(ggplot2::layer_data(rounded), ggplot2::layer_data(plain))
  expect_equal(rounded$tidyplot$padding_y, plain$tidyplot$padding_y)
  # without rounding, bars are drawn by ggplot2
  expect_false(inherits(plain$layers[[1]]$geom, "GeomBarRounded"))
  expect_error(p |> add_mean_bar(radius = -1), "radius")
  expect_error(p |> add_mean_bar(radius = "1"), "radius")
  expect_error(p |> add_mean_bar(radius = c(1, 2)), "radius")
  expect_error(p |> add_count_bar(radius = NA), "radius")
})

test_that("outlines of rounded bars are flat at the base and limited in radius", {
  outline <- function(...) rounded_bar_outline(xmin = 0, xmax = 6, ...)
  up <- outline(base = 0, end = 10, radius = 1)
  expect_equal(range(up$x), c(0, 6))
  expect_equal(range(up$y), c(0, 10))
  expect_equal(up$x[up$y == 0], c(0, 6))
  # flat between the corners, which are circles with the radius
  expect_equal(range(up$x[up$y == 10]), c(1, 5))
  corner <- up[up$x < 1 & up$y > 9, ]
  expect_equal((corner$x - 1)^2 + (corner$y - 9)^2, rep(1, nrow(corner)))
  # below the baseline
  down <- outline(base = 0, end = -10, radius = 1)
  expect_equal(down$y, -up$y)
  # limited to half of the width, and to the length
  expect_equal(outline(base = 0, end = 10, radius = 100), outline(base = 0, end = 10, radius = 3))
  short <- outline(base = 0, end = 0.5, radius = 1)
  expect_equal(range(short$y), c(0, 0.5))
  expect_equal(outline(base = 0, end = 0, radius = 1)$y, rep(0, nrow(up)))
})

# Areas with a gradient --------------------------------------------------------

scores <- time_course[!is.na(time_course$score), ]

test_that("areas with a gradient have the same data as other areas", {
  p <- scores |> tidyplot(x = day, y = score, color = treatment)
  plain <- p |> add_mean_area()
  gradient <- p |> add_mean_area(gradient_alpha = 0.5)
  columns <- c("x", "y", "ymin", "ymax", "group", "fill", "colour")
  expect_equal(
    ggplot2::layer_data(gradient)[columns],
    ggplot2::layer_data(plain)[columns]
  )
  expect_equal(gradient$tidyplot$padding_y, plain$tidyplot$padding_y)
  # areas have no line by default, unless they have a gradient
  linewidth <- function(p) unique(ggplot2::layer_data(p)$linewidth)
  expect_equal(linewidth(plain), 0)
  expect_equal(linewidth(gradient), 0.25)
  expect_equal(linewidth(p |> add_mean_area(linewidth = 1)), 1)
  expect_equal(linewidth(p |> add_mean_area(gradient_alpha = 0.5, linewidth = 0)), 0)
  # without a gradient, areas are drawn by ggplot2
  expect_false(inherits(plain$layers[[1]]$geom, "GeomAreaGradient"))
})

test_that("gradient_alpha is checked", {
  p <- scores |> tidyplot(x = day, y = score)
  for (wrong in list(2, -0.5, "0.5", TRUE, NA_real_, c(0.5, 0.1, 0), c(0.5, -2), numeric())) {
    expect_error(p |> add_mean_area(gradient_alpha = wrong), "gradient_alpha")
  }
  expect_error(p |> add_mean_area(gradient_alpha = 0.5, alpha = 0.5), "not both")
})

test_that("gradients fade towards the baseline", {
  # fades out at the axis
  expect_equal(
    area_gradient_stops(c(0, 0), c(5, 10), 0.5, 0),
    data.frame(stop = c(0, 1), alpha = c(0, 0.5))
  )
  # tint at the axis
  expect_equal(area_gradient_stops(0, 10, 0.5, 0.1)$alpha, c(0.1, 0.5))
  # negative values lift the gradient off the axis (not documented for users)
  expect_equal(
    area_gradient_stops(0, 10, 0.5, -0.125),
    data.frame(stop = c(0, 0.2, 1), alpha = c(0, 0, 0.5))
  )
  # negative data
  expect_equal(
    area_gradient_stops(0, -10, 0.5, 0),
    data.frame(stop = c(0, 1), alpha = c(0.5, 0))
  )
  # above and below the baseline, relative to the value furthest away
  expect_equal(
    area_gradient_stops(0, c(-5, 10), 0.5, 0),
    data.frame(stop = c(0, 1 / 3, 1), alpha = c(0.25, 0, 0.5))
  )
  expect_equal(area_gradient_stops(0, c(-5, NA, 10), 1, -1)$alpha, c(0, 0, 0, 1))
  # no height
  expect_null(area_gradient_stops(0, c(0, 0), 0.5, 0))
  expect_null(area_gradient_stops(0, NA_real_, 0.5, 0))
})

test_that("areas with a gradient are drawn on devices with and without gradients", {
  p <- scores |>
    tidyplot(x = day, y = score, color = treatment) |>
    add_mean_area(gradient_alpha = 0.5)
  # the device of vdiffr does not support gradients
  p |> vdiffr::expect_doppelganger("gradient area without gradient support", fig = _)
  scores |>
    tidyplot(x = day, y = score, color = treatment) |>
    add_mean_area(linewidth = 0.5, alpha = 0.3) |>
    vdiffr::expect_doppelganger("area with line", fig = _)

  draw <- function(plot, device, ...) {
    file <- tempfile()
    on.exit(unlink(file))
    device(file, ...)
    print(plot)
    grDevices::dev.off()
    # PDF files contain bytes that are not valid text
    iconv(rawToChar(readBin(file, "raw", file.size(file))), "latin1", "ASCII", sub = "?")
  }
  # EPS supports neither gradients nor transparency
  expect_no_warning(eps <- draw(p, grDevices::postscript))
  expect_match(eps, "%!PS", fixed = TRUE)

  skip_if(getRversion() < "4.2.0")
  # pdf() fades everything after a gradient, until its state is reset by `Q q`
  for (plot in list(p, p |> remove_clipping(), p |> split_plot(by = treatment))) {
    expect_no_warning(pdf <- draw(plot, grDevices::pdf, compress = FALSE))
    after <- regmatches(pdf, gregexpr(" gs /Pattern cs[^S]*?f\n.{0,4}", pdf, perl = TRUE, useBytes = TRUE))[[1]]
    expect_length(after, 2)
    expect_match(after, "Q q", fixed = TRUE)
  }
})
