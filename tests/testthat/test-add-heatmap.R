test_that("z scores ignore missing values", {
  m <- matrix(c(1, 4, 2, 5, NA, 9, 3, 6, 8), nrow = 3)
  d <- data.frame(row = c(row(m)), col = c(col(m)), value = c(m))
  p <- d |> tidyplot(x = col, y = row, color = value)
  # base::scale() omits missing values and scales columns
  by_row <- p |> add_heatmap(scale = "row")
  by_column <- p |> add_heatmap(scale = "column")
  expect_equal(by_row$data$row_zscore, c(t(scale(t(m)))))
  expect_equal(by_column$data$col_zscore, c(scale(m)))
})

if (Sys.getenv("CI") == "true") {
  testthat::skip("Skipping vdiffr tests on CI")
}
# Snapshots are not compared on CRAN
testthat::skip_on_cran()

test_that("add_heatmap works", {
  gene_expression |>
    tidyplot(x = sample, y = external_gene_name, color = expression) |>
    add_heatmap(scale = "row") |>
    adjust_size(height = 90) |>
    vdiffr::expect_doppelganger("heatmap with scale row", fig = _)

  gene_expression |>
    tidyplot(x = sample, y = external_gene_name, color = expression) |>
    add_heatmap(scale = "column") |>
    adjust_size(height = 90) |>
    vdiffr::expect_doppelganger("heatmap with scale column", fig = _)

  gene_expression |>
    tidyplot(x = sample, y = external_gene_name, color = expression) |>
    add_heatmap() |>
    adjust_size(height = 90) |>
    vdiffr::expect_doppelganger("heatmap without scaling", fig = _)

  hm <-
    gene_expression |>
    tidyplot(x = sample, y = external_gene_name, color = expression) |>
    add_heatmap(scale = "row") |>
    adjust_size(height = 90)

  hm |>
    reorder_y_axis_labels("Bsn") |>
    vdiffr::expect_doppelganger("heatmap reorder y axis 1", fig = _)
  hm |>
    reorder_y_axis_labels(c("Bsn", "Apol6")) |>
    vdiffr::expect_doppelganger("heatmap reorder y axis 2", fig = _)
  hm |>
    reorder_x_axis_labels("Hin_3") |>
    vdiffr::expect_doppelganger("heatmap reorder x axis 1", fig = _)

  hm |>
    sort_y_axis_labels(direction) |>
    vdiffr::expect_doppelganger("heatmap sort y 1", fig = _)
  hm |>
    sort_y_axis_labels(direction, -padj) |>
    vdiffr::expect_doppelganger("heatmap sort y 2", fig = _)
  hm |>
    sort_y_axis_labels(expression) |>
    vdiffr::expect_doppelganger("heatmap sort y 3", fig = _)
  hm |>
    sort_x_axis_labels(group) |>
    vdiffr::expect_doppelganger("heatmap sort x 1", fig = _)
  hm |>
    sort_x_axis_labels(sample_type) |>
    vdiffr::expect_doppelganger("heatmap sort x 2", fig = _)
  hm |>
    sort_x_axis_labels(desc(sample_type)) |>
    vdiffr::expect_doppelganger("heatmap sort x 3", fig = _)
  hm |>
    sort_x_axis_labels(condition) |>
    vdiffr::expect_doppelganger("heatmap sort x 4", fig = _)

  hm |>
    reverse_x_axis_labels() |>
    vdiffr::expect_doppelganger("heatmap reverse x", fig = _)
  hm |>
    reverse_y_axis_labels() |>
    vdiffr::expect_doppelganger("heatmap reverse y", fig = _)

  hm |>
    rename_x_axis_labels(new_names = c("Ein_1" = "Hallo")) |>
    vdiffr::expect_doppelganger("heatmap rename x", fig = _)
  hm |>
    rename_y_axis_labels(
      new_names = c(
        "Bsn" = "Juhooooooooooooooo!",
        "Aip" = "Rabbithoooooooooooole"
      )
    ) |>
    vdiffr::expect_doppelganger("heatmap rename y", fig = _)
})

test_that("rasterize works", {
  gene_expression |>
    tidyplot(x = sample, y = external_gene_name, color = expression) |>
    add_heatmap(scale = "row", rasterize = TRUE, rasterize_dpi = 20) |>
    adjust_size(height = 90) |>
    vdiffr::expect_doppelganger("rasterize heatmap", fig = _)
})

test_that("scaled heatmaps center the colors at 0", {
  # z scores per row are asymmetric and include exactly 0
  df <- data.frame(
    x = rep(c("a", "b", "c", "d", "e"), 2),
    y = rep(c("r1", "r2"), each = 5),
    value = c(0, 0, 0, 2, 8, 0, 0, 0, 20, 80)
  )
  fill_at <- function(plot, z) {
    scale <- ggplot2::ggplot_build(plot)$plot$scales$get_scales("fill")
    toupper(scale$map(z))
  }
  is_near_white <- function(color) all(grDevices::col2rgb(color) >= 250)

  p <- df |> tidyplot(x = x, y = y, color = value)
  p_col <- df |> tidyplot(x = y, y = x, color = value)

  expect_true(is_near_white(fill_at(add_heatmap(p, scale = "row"), 0)))
  expect_true(is_near_white(fill_at(add_heatmap(p_col, scale = "column"), 0)))

  # Midpoint is kept by later adjust_colors() calls
  later <- p |>
    add_heatmap(scale = "row") |>
    adjust_colors(c("blue", "white", "red")) |>
    adjust_colors(colors_diverging_blue2red)
  expect_true(is_near_white(fill_at(later, 0)))
  asymmetric_limits <- p |>
    add_heatmap(scale = "row") |>
    adjust_colors(colors_diverging_blue2red, limits = c(-1, 3))
  expect_true(is_near_white(fill_at(asymmetric_limits, 0)))

  # A rescaler provided by the user takes precedence
  spread <- p |>
    add_heatmap(scale = "row") |>
    adjust_colors(colors_diverging_blue2red, rescaler = scales::rescale)
  expect_false(is_near_white(fill_at(spread, 0)))

  # Unscaled heatmaps are not centered
  unscaled <- p |>
    add_heatmap() |>
    adjust_colors(colors_diverging_blue2red)
  expect_equal(fill_at(unscaled, 0), "#0000FF")
})
