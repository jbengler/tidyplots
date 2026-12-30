test_that("groups keep their named colors when color levels are renamed", {
  colors <- c(A = "#FF0000", AB = "#0000FF", "C (+)" = "#00FF00")
  p <- data.frame(g = names(colors), value = 1:3) |>
    tidyplot(x = g, y = value, color = g) |>
    add_data_points() |>
    adjust_colors(colors)
  drawn <- function(p) ggplot2::ggplot_build(p)$data[[1]]$colour
  expect_equal(drawn(p |> rename_color_levels(c(A = "X"))), unname(colors))
  # two groups swap their names
  swapped <- p |> rename_color_levels(c(A = "AB", AB = "A"))
  expect_equal(drawn(swapped), unname(colors))
  # characters with a meaning in regular expressions
  special <- p |> rename_color_levels(c("C (+)" = "C"))
  expect_equal(drawn(special), unname(colors))
})

test_that("levels can be renamed with a function", {
  bars <- study |>
    tidyplot(x = treatment, y = score, color = dose) |>
    add_mean_bar()
  renamed <- function(plot, var) levels(plot$data[[var]])
  expect_equal(
    renamed(bars |> rename_x_axis_levels(tolower), "treatment"),
    c("a", "b", "c", "d")
  )
  expect_equal(
    renamed(bars |> rename_x_axis_levels(~ paste("Group", .x)), "treatment"),
    paste("Group", c("A", "B", "C", "D"))
  )
  expect_equal(
    renamed(bars |> rename_color_levels(toupper), "dose"),
    c("HIGH", "LOW")
  )
  horizontal <- study |>
    tidyplot(x = score, y = treatment) |>
    add_mean_bar()
  expect_equal(
    renamed(horizontal |> rename_y_axis_levels(tolower), "treatment"),
    c("a", "b", "c", "d")
  )
  # same result as with a named vector, also for the colors
  colored <- bars |> adjust_colors(c("high" = "#FF0000", "low" = "#0000FF"))
  expect_equal(
    (colored |> rename_color_levels(toupper))$tidyplot$named_colors,
    c("HIGH" = "#FF0000", "LOW" = "#0000FF")
  )
  # the order and missing values stay
  data <- data.frame(g = factor(c("b", "a", NA), c("b", "a")), v = 1:3)
  plot <- data |> tidyplot(x = g, y = v) |> add_data_points()
  expect_equal(
    (plot |> rename_x_axis_levels(toupper))$data$g,
    factor(c("B", "A", NA), c("B", "A"))
  )

  expect_error(
    bars |> rename_x_axis_levels(\(x) c("x", "y", "x", "z")),
    "\"A\" and \"C\" would all be named \"x\""
  )
  expect_error(bars |> rename_x_axis_levels(\(x) "x"), "each of the 4")
  expect_error(
    bars |> rename_x_axis_levels(\(x) c("x", NA, "y", "z")),
    "no name for \"B\""
  )
  expect_error(bars |> rename_x_axis_levels("x"), "or a function")
})

if (Sys.getenv("CI") == "true") {
  testthat::skip("Skipping vdiffr tests on CI")
}
# Snapshots are not compared on CRAN
testthat::skip_on_cran()

test_that("x levels work", {
  study |>
    tidyplot(treatment, score, color = treatment) |>
    add_data_points_beeswarm() |>
    reorder_x_axis_levels("D") |>
    vdiffr::expect_doppelganger("reorder x", fig = _)

  study |>
    tidyplot(treatment, score, color = treatment) |>
    add_data_points_beeswarm() |>
    rename_x_axis_levels(c("A" = "Hallo")) |>
    vdiffr::expect_doppelganger("rename x", fig = _)

  study |>
    tidyplot(treatment, score, color = treatment) |>
    add_data_points_beeswarm() |>
    sort_x_axis_levels() |>
    vdiffr::expect_doppelganger("sort x 1", fig = _)

  animals |>
    tidyplot(family, size, color = family) |>
    add_mean_bar() |>
    sort_x_axis_levels() |>
    vdiffr::expect_doppelganger("sort x 2", fig = _)

  spendings |>
    tidyplot(category, color = category) |>
    add_count_bar() |>
    sort_x_axis_levels() |>
    vdiffr::expect_doppelganger("sort x count", fig = _)

  spendings |>
    tidyplot(category, amount, color = category) |>
    add_sum_bar() |>
    sort_x_axis_levels() |>
    vdiffr::expect_doppelganger("sort x sum", fig = _)

  animals |>
    tidyplot(family, size, color = family) |>
    add_mean_bar() |>
    reverse_x_axis_levels() |>
    vdiffr::expect_doppelganger("reverse x", fig = _)

  study |>
    tidyplot(treatment, score, color = treatment) |>
    add_data_points_beeswarm() |>
    reorder_x_axis_levels("D") |>
    sort_x_axis_levels() |>
    reverse_x_axis_levels() |>
    rename_x_axis_levels(c("A" = "Hallo")) |>
    vdiffr::expect_doppelganger("combined x", fig = _)
})

test_that("y levels work", {
  study |>
    tidyplot(score, treatment, color = treatment) |>
    add_data_points_beeswarm() |>
    reorder_y_axis_levels("D") |>
    vdiffr::expect_doppelganger("reorder y", fig = _)

  study |>
    tidyplot(score, treatment, color = treatment) |>
    add_data_points_beeswarm() |>
    rename_y_axis_levels(c("A" = "Hallo")) |>
    vdiffr::expect_doppelganger("rename y", fig = _)

  study |>
    tidyplot(score, treatment, color = treatment) |>
    add_data_points_beeswarm() |>
    sort_y_axis_levels() |>
    vdiffr::expect_doppelganger("sort y 1", fig = _)

  animals |>
    tidyplot(size, family, color = family) |>
    add_mean_bar() |>
    sort_y_axis_levels() |>
    vdiffr::expect_doppelganger("sort y 2", fig = _)

  spendings |>
    tidyplot(y = category, color = category) |>
    add_count_bar() |>
    sort_y_axis_levels() |>
    vdiffr::expect_doppelganger("sort y count", fig = _)

  spendings |>
    tidyplot(y = category, x = amount, color = category) |>
    add_sum_bar() |>
    sort_y_axis_levels() |>
    vdiffr::expect_doppelganger("sort y sum", fig = _)

  animals |>
    tidyplot(size, family, color = family) |>
    add_mean_bar() |>
    reverse_y_axis_levels() |>
    vdiffr::expect_doppelganger("reverse y", fig = _)

  study |>
    tidyplot(score, treatment, color = treatment) |>
    add_data_points_beeswarm() |>
    reorder_y_axis_levels("D") |>
    sort_y_axis_levels() |>
    reverse_y_axis_levels() |>
    rename_y_axis_levels(c("A" = "Hallo")) |>
    vdiffr::expect_doppelganger("combined y", fig = _)
})

test_that("color levels work", {
  study |>
    tidyplot(group, score, color = treatment) |>
    add_data_points_beeswarm() |>
    reorder_color_levels("D") |>
    vdiffr::expect_doppelganger("reorder color", fig = _)

  study |>
    tidyplot(group, score, color = treatment) |>
    add_data_points_beeswarm() |>
    rename_color_levels(c("A" = "Hallo")) |>
    vdiffr::expect_doppelganger("rename color", fig = _)

  study |>
    tidyplot(group, score, color = treatment) |>
    add_data_points_beeswarm() |>
    sort_color_levels() |>
    vdiffr::expect_doppelganger("sort color 1", fig = _)

  animals |>
    tidyplot(family, size, color = family) |>
    add_mean_bar() |>
    sort_color_levels() |>
    vdiffr::expect_doppelganger("sort color 2", fig = _)

  spendings |>
    tidyplot(y = category, color = category) |>
    add_count_bar() |>
    sort_color_levels() |>
    vdiffr::expect_doppelganger("sort color count", fig = _)

  spendings |>
    tidyplot(y = category, x = amount, color = category) |>
    add_sum_bar() |>
    sort_color_levels() |>
    vdiffr::expect_doppelganger("sort color sum", fig = _)

  animals |>
    tidyplot(family, size, color = family) |>
    add_mean_bar() |>
    reverse_color_levels() |>
    vdiffr::expect_doppelganger("reverse color", fig = _)

  study |>
    tidyplot(group, score, color = treatment) |>
    add_data_points_beeswarm() |>
    reorder_color_levels("D") |>
    sort_color_levels() |>
    reverse_color_levels() |>
    rename_color_levels(c("A" = "Hallo")) |>
    vdiffr::expect_doppelganger("combined color", fig = _)
})

test_that("sorting uses the statistic of the most recent summary layer", {
  # mean sorts b before a, median sorts a before b
  df <- data.frame(
    group = rep(c("a", "b"), each = 3),
    value = c(1, 1, 10, 2, 2, 2)
  )
  sorted <- function(p) levels(sort_x_axis_levels(p)$data$group)
  p <- tidyplot(df, x = group, y = value)

  expect_equal(sorted(p), c("a", "b"))
  expect_equal(sorted(p |> add_sem_errorbar()), c("b", "a"))
  expect_equal(sorted(p |> add_mean_bar()), c("b", "a"))
  expect_equal(sorted(p |> add_median_bar()), c("a", "b"))
  expect_equal(sorted(p |> add_mean_bar() |> add_boxplot()), c("a", "b"))
  expect_equal(sorted(p |> add_boxplot() |> add_mean_dash()), c("b", "a"))
  expect_equal(sorted(p |> add_mean_bar() |> add_range_errorbar()), c("b", "a"))
  expect_equal(
    sorted(p |> add(ggplot2::stat_summary(fun = mean, geom = "point"))),
    c("b", "a")
  )

  # stacked bars sort by sum, i.e. the bar height
  df$stack <- rep(c("x", "y", "z"), 2)
  stacked <- tidyplot(df, x = group, y = value, color = stack) |>
    add_barstack_absolute()
  expect_equal(sorted(stacked), c("b", "a"))

  # unreadable layers fall back to the median
  broken <- p
  broken$layers <- list(function() NULL)
  expect_null(get_layer_statistic(broken))
})
