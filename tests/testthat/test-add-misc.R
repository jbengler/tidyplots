if (Sys.getenv("CI") == "true") {
  testthat::skip("Skipping vdiffr tests on CI")
}
# Snapshots are not compared on CRAN
testthat::skip_on_cran()

test_that("add boxplot and violin works", {
  study |>
    tidyplot(x = treatment, y = score, color = treatment) |>
    add_boxplot() |>
    vdiffr::expect_doppelganger("boxplot", fig = _)

  study |>
    tidyplot(x = dose, y = score, color = group) |>
    add_boxplot() |>
    add_data_points_beeswarm() |>
    vdiffr::expect_doppelganger("boxplot grouped", fig = _)

  # violin plots fail on ci platforms
  # study |>
  #   tidyplot(x = treatment, y = score, color = treatment) |>
  #   add_violin() |>
  #   add_data_points_beeswarm() |>
  #   vdiffr::expect_doppelganger("violin", fig = _)
  #
  # study |>
  #   tidyplot(x = dose, y = score, color = group) |>
  #   add_violin() |>
  #   add_data_points_beeswarm() |>
  #   vdiffr::expect_doppelganger("violin grouped", fig = _)
})

test_that("histograms work", {
  energy |>
    tidyplot(x = energy) |>
    add_histogram() |>
    vdiffr::expect_doppelganger("histogram", fig = _)

  energy |>
    tidyplot(x = energy) |>
    add_histogram(color = "purple") |>
    vdiffr::expect_doppelganger("histogram custom color", fig = _)
})

test_that("add_line() follows the discrete axis in horizontal plots", {
  df <- data.frame(day = c("d1", "d2", "d3"), value = c(2, 9, 5))
  plot <- df |> tidyplot(x = value, y = day)

  d <- ggplot2::ggplot_build(add_line(plot, group = 1))$data[[1]]
  expect_equal(as.numeric(d$x), c(2, 9, 5))
  expect_equal(as.numeric(d$y), 1:3)

  # an explicit orientation is still passed on
  p <- add_line(plot, group = 1, orientation = "x")
  d <- ggplot2::ggplot_build(p)$data[[1]]
  expect_equal(as.numeric(d$x), c(2, 5, 9))
})
