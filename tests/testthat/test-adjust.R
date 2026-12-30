test_that("adjust_legend_title() keeps the legend position", {
  position <- function(p) p$theme$legend.position
  p <- study |> tidyplot(x = treatment, y = score, color = treatment)
  expect_equal(position(p |> adjust_legend_title("Dose")), "right")
  bottom <- p |> adjust_legend_position("bottom")
  expect_equal(position(bottom |> adjust_legend_title("Dose")), "bottom")
  removed <- p |> remove_legend()
  expect_equal(position(removed |> adjust_legend_title("Dose")), "none")
  # without a color, the title shows the legend that the theme hides (#163)
  p <- study |> tidyplot(x = treatment, y = score, shape = treatment)
  expect_equal(position(p |> adjust_legend_title("Dose")), "right")
})

test_that("limits remove the padding only on their side", {
  p <- study |> tidyplot(x = treatment, y = score) |> add_data_points()
  y_range <- function(p) ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y.range
  top <- max(study$score)
  expect_equal(y_range(p |> adjust_y_axis(limits = c(0, NA))), c(0, top * 1.05))
  expect_equal(y_range(p |> adjust_y_axis(limits = c(NA, 60)))[2], 60)
  expect_lt(y_range(p |> adjust_y_axis(limits = c(NA, 60)))[1], min(study$score))
  expect_equal(y_range(p |> adjust_y_axis(limits = c(0, 60))), c(0, 60))
  # also after further changes, and in horizontal plots
  q <- p |> adjust_y_axis(limits = c(0, NA)) |> adjust_x_axis(title = "x") |> add_mean_bar()
  expect_equal(q$tidyplot$padding_y, c(0, 0.05))
  h <- study |> tidyplot(x = score, y = treatment) |> adjust_x_axis(limits = c(0, NA))
  expect_equal(h$tidyplot$padding_x, c(0, 0.05))
  # the padding for brackets is kept
  r <- p |> adjust_y_axis(limits = c(0, NA)) |> add_test_pvalue(hide_info = TRUE)
  expect_equal((r |> adjust_y_axis(title = "y"))$tidyplot$padding_y, r$tidyplot$padding_y)
})

test_that("axis breaks and number format persist like labels", {
  y_scale <- function(p) p$scales$get_scales("y")
  y_ticks <- function(p) {
    y <- ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y
    stats::setNames(y$get_breaks(), y$get_labels())
  }
  ticks <- c("0" = 0, "5" = 5, "10" = 10, "20" = 20, "30" = 30)
  p <- study |> tidyplot(x = treatment, y = score)
  b <- p |> adjust_y_axis(breaks = unname(ticks), labels = names(ticks))
  expect_equal(y_ticks(b |> add_mean_bar()), ticks)
  expect_equal(y_ticks(b |> adjust_y_axis(limits = c(0, 40))), ticks)
  n <- p |> adjust_y_axis(breaks = NULL) |> add_mean_bar()
  expect_null(y_scale(n)$breaks)
  k <- p |> adjust_y_axis(cut_short_scale = TRUE)
  expect_equal(y_scale(k |> add_mean_bar())$get_labels(2000), "2K")
  # explicitly resetting works
  b <- b |> adjust_y_axis(breaks = ggplot2::waiver())
  expect_true(is_waiver(y_scale(b)$breaks))
  k <- k |> adjust_y_axis(cut_short_scale = FALSE)
  expect_equal(y_scale(k)$get_labels(2000), "2000")
})

test_that("axis titles persist, and the last title is shown", {
  y_title <- function(p) ggplot2::get_labs(p)$y
  p <- study |>
    tidyplot(x = treatment, y = score) |>
    adjust_y_axis(title = "Points")
  expect_equal(y_title(p |> add_mean_bar()), "Points")
  expect_equal(y_title(p |> adjust_y_axis_title("Score")), "Score")
  # also on count axes
  p <- study |> tidyplot(x = treatment, color = dose)
  bars <- p |> add_count_bar() |> adjust_y_axis(title = "Number")
  expect_equal(y_title(bars), "Number")
  area <- p |>
    adjust_y_axis_title("Number") |>
    add_areastack_absolute(replace_na = TRUE)
  expect_equal(y_title(area), "Number")
})

if (Sys.getenv("CI") == "true") {
  testthat::skip("Skipping vdiffr tests on CI")
}
# Snapshots are not compared on CRAN
testthat::skip_on_cran()

test_that("adjust_color works", {
  p <-
    study |>
    tidyplot(x = treatment, y = score, color = treatment) |>
    add_mean_bar(alpha = 0.4) |>
    add_sem_errorbar() |>
    add_data_points_beeswarm()

  new_colors <-
    c("A" = "#B0B1B3", "B" = "#F18823", "C" = "#E23130", "D" = "#1D5D83")

  new_names <-
    c("A" = "Regime A", "B" = "Regime B", "C" = "Regime C", "D" = "Regime D")

  p |>
    adjust_colors(new_colors) |>
    vdiffr::expect_doppelganger("adjust_colors", fig = _)
  p |>
    reorder_x_axis_labels("C") |>
    adjust_colors(new_colors) |>
    vdiffr::expect_doppelganger("adjust_colors after reorder", fig = _)
  p |>
    adjust_colors(new_colors) |>
    reorder_x_axis_labels("C") |>
    vdiffr::expect_doppelganger("adjust_colors before reorder", fig = _)
  p |>
    adjust_colors(new_colors) |>
    rename_x_axis_labels(new_names) |>
    vdiffr::expect_doppelganger("adjust_colors before rename", fig = _)

  energy_week |>
    tidyplot(x = date, y = power, color = energy_source) |>
    add_mean_line() |>
    vdiffr::expect_doppelganger("adjust_colors with factor levels", fig = _)
  energy_week |>
    dplyr::filter(energy_source %in% c("Wind onshore", "Wind offshore")) |>
    tidyplot(x = date, y = power, color = energy_source) |>
    add_mean_line() |>
    vdiffr::expect_doppelganger(
      "adjust_colors with unused factor levels",
      fig = _
    )

  data <- tibble::tibble(
    x = factor(c('a', 'b', 'c', 'd', 'e', 'f', 'g', 'h')),
    y = c(10, 20, 30, 40, 50, 10, 20, 30),
    z = factor(c('C1', 'C2', 'C3', 'C4', 'C5', 'C6', 'C7', 'C8')),
  )

  data |>
    dplyr::filter(!z %in% c('C1')) |>
    tidyplot(x = x, y = y, color = z) |>
    add_boxplot() |>
    vdiffr::expect_doppelganger(
      "adjust_colors with unused factor levels 2",
      fig = _
    )
})

test_that("adjust axes works", {
  p <-
    study |>
    tidyplot(x = treatment, y = score, color = treatment) |>
    add_mean_bar(alpha = 0.4) |>
    add_sem_errorbar() |>
    add_data_points_beeswarm()

  demo_xy <-
    animals |>
    tidyplot(x = weight, y = size, color = number_of_legs) |>
    add_data_points()

  demo_xy |>
    adjust_y_axis(limits = c(-20, 60)) |>
    vdiffr::expect_doppelganger("adjust axes limits 1", fig = _)

  demo_xy |>
    adjust_y_axis(limits = c(0, 600)) |>
    adjust_x_axis(limits = c(0, 4000)) |>
    vdiffr::expect_doppelganger("adjust axes limits 2", fig = _)

  energy_week |>
    tidyplot(date, power, color = energy_type) |>
    add_mean_line() |>
    adjust_y_axis(limits = c(1000, 5000)) |>
    vdiffr::expect_doppelganger("adjust axes limits 3", fig = _)

  p |>
    adjust_x_axis("My X axis title") |>
    vdiffr::expect_doppelganger("adjust axes title x", fig = _)

  p |>
    adjust_y_axis("My Y axis title") |>
    vdiffr::expect_doppelganger("adjust axes title y", fig = _)
})

test_that("adjust legend works", {
  p <-
    study |>
    tidyplot(x = treatment, y = score, color = treatment) |>
    add_mean_bar(alpha = 0.4) |>
    add_sem_errorbar() |>
    add_data_points_beeswarm()

  p |>
    adjust_legend_title("My legend title") |>
    vdiffr::expect_doppelganger("adjust legend title", fig = _)
  p |>
    adjust_legend_title("My legend title") |>
    adjust_legend_position("top") |>
    vdiffr::expect_doppelganger("adjust legend title and position", fig = _)
})

test_that("plotmath expressions work", {
  p <-
    study |>
    tidyplot(x = treatment, y = score, color = treatment) |>
    add_mean_bar(alpha = 0.4) |>
    add_sem_errorbar() |>
    add_data_points_beeswarm()

  p |>
    add_title(title = "$E==m*c^{2}~H[2]*O$") |>
    vdiffr::expect_doppelganger("plotmath expression title", fig = _)
  p |>
    add_caption(caption = "$E==m*c^{2}~H[2]*O$") |>
    vdiffr::expect_doppelganger("plotmath expression caption", fig = _)
  p |>
    adjust_legend_title("$E==m*c^{2}~H[2]*O$") |>
    vdiffr::expect_doppelganger("plotmath expression legend title", fig = _)
  p |>
    adjust_x_axis_title("$Domino~E==m*c^{2}$") |>
    vdiffr::expect_doppelganger("plotmath expression x axis title", fig = _)
  p |>
    adjust_y_axis_title("$Domino~E==m*c^{2}$") |>
    vdiffr::expect_doppelganger("plotmath expression y axis title", fig = _)

  new_labels <-
    c(
      "A" = "$TNF*alpha$",
      "B" = "$IFN*gamma$",
      "C" = "plain text",
      "D" = "$H[2]*O$"
    )

  p |>
    rename_x_axis_labels(new_labels) |>
    vdiffr::expect_doppelganger("plotmath expression x axis labels", fig = _)

  study |>
    dplyr::mutate(
      group = c(
        "placebo" = "Control ($H[2]*O$)",
        "treatment" = "TNF$alpha$ treated"
      )[as.character(group)]
    ) |>
    tidyplot(x = dose, y = score, color = group) |>
    add_mean_bar(alpha = 0.4) |>
    add_x_axis_row(dose, title = "TNF$alpha$ (ng/ml)") |>
    adjust_title("Response to TNF$alpha$ in $italic(Bsn)$ mice") |>
    adjust_y_axis_title("$CD4^'+'$ T cells per $mm^2$") |>
    adjust_legend_title("Group ($n==5$)") |>
    add_caption("Price: $5 to $10") |>
    split_plot(by = group) |>
    vdiffr::expect_doppelganger("plotmath within plain text", fig = _)
})

test_that("adjust plot area size work", {
  study |>
    tidyplot(x = dose, y = score, color = group) |>
    add_boxplot() |>
    adjust_size() |>
    vdiffr::expect_doppelganger("plot area size nothing", fig = _)

  study |>
    tidyplot(x = dose, y = score, color = group) |>
    add_boxplot() |>
    adjust_size(width = 70) |>
    vdiffr::expect_doppelganger("plot area size width", fig = _)

  study |>
    tidyplot(x = dose, y = score, color = group) |>
    add_boxplot() |>
    adjust_size(height = 70) |>
    vdiffr::expect_doppelganger("plot area size height", fig = _)

  study |>
    tidyplot(x = dose, y = score, color = group) |>
    add_boxplot() |>
    adjust_size(width = 25, height = 25) |>
    vdiffr::expect_doppelganger("plot area size width and height", fig = _)

  study |>
    tidyplot(x = dose, y = score, color = group) |>
    add_boxplot() |>
    adjust_size(width = 25) |>
    adjust_size(height = 25) |>
    vdiffr::expect_doppelganger(
      "plot area size width and height sequentially",
      fig = _
    )

  study |>
    tidyplot(x = dose, y = score, color = group) |>
    add_boxplot() |>
    adjust_size(width = 25) |>
    adjust_size(height = NA) |>
    vdiffr::expect_doppelganger(
      "plot area size width NA and height sequentially",
      fig = _
    )

  study |>
    tidyplot(x = dose, y = score, color = group) |>
    add_boxplot() |>
    adjust_size(width = NA) |>
    adjust_size(height = 25) |>
    vdiffr::expect_doppelganger(
      "plot area size width and height NA sequentially",
      fig = _
    )

  study |>
    tidyplot(x = dose, y = score, color = group) |>
    add_boxplot() |>
    adjust_size(width = NA, height = NA) |>
    vdiffr::expect_doppelganger("plot area size NA", fig = _)

  study |>
    tidyplot(x = dose, y = score, color = group, width = 25) |>
    add_boxplot() |>
    adjust_size(height = 25) |>
    vdiffr::expect_doppelganger(
      "plot area size tidyplot width adjust height",
      fig = _
    )

  study |>
    tidyplot(x = dose, y = score, color = group, height = 25) |>
    add_boxplot() |>
    adjust_size(width = 25) |>
    vdiffr::expect_doppelganger(
      "plot area size tidyplot height adjust width",
      fig = _
    )

  study |>
    tidyplot(x = dose, y = score, color = group, height = 1) |>
    add_boxplot() |>
    adjust_size(width = 1, units = "inch") |>
    vdiffr::expect_doppelganger(
      "plot area size tidyplot height adjust width inch",
      fig = _
    )
})

test_that("adjust title font works", {
  study |>
    tidyplot(x = dose, y = score, color = group) |>
    add_title("hoppla") |>
    adjust_title(
      face = "bold",
      family = "courier",
      fontsize = 20,
      angle = 15
    ) |>
    vdiffr::expect_doppelganger("plot title font", fig = _)

  study |>
    tidyplot(x = dose, y = score, color = group) |>
    adjust_x_axis_title(
      title = "bla",
      face = "bold",
      family = "courier",
      fontsize = 20
    ) |>
    vdiffr::expect_doppelganger("x axis title font", fig = _)

  study |>
    tidyplot(x = dose, y = score, color = group) |>
    adjust_y_axis_title(
      title = "bla",
      face = "bold",
      family = "courier",
      fontsize = 20
    ) |>
    vdiffr::expect_doppelganger("y axis title font", fig = _)

  study |>
    tidyplot(x = dose, y = score, color = group) |>
    adjust_caption(
      caption = "bla",
      face = "bold",
      family = "courier",
      fontsize = 20
    ) |>
    vdiffr::expect_doppelganger("caption font", fig = _)

  study |>
    tidyplot(x = dose, y = score, color = group) |>
    add_mean_bar() |>
    adjust_legend_title(
      face = "bold",
      family = "courier",
      fontsize = 20,
      angle = -15
    ) |>
    vdiffr::expect_doppelganger("legend title font", fig = _)
})

test_that("axis transformations persist when layers are added or axes adjusted", {
  y_transform <- function(p) p$scales$get_scales("y")$get_transformation()$name
  p <- study |>
    tidyplot(x = treatment, y = score) |>
    adjust_y_axis(transform = "log10")
  expect_equal(y_transform(p), "log-10")
  expect_equal(y_transform(p |> add_mean_bar()), "log-10")
  expect_equal(y_transform(p |> adjust_y_axis(title = "Score")), "log-10")
  expect_equal(y_transform(p |> remove_padding()), "log-10")
  # explicitly resetting works
  expect_equal(y_transform(p |> adjust_y_axis(transform = "identity")), "identity")
})
