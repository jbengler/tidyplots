test_that("points are jittered without dodging on a discrete axis", {
  built <- function(p) ggplot2::ggplot_build(p)$data[[1]][c("x", "y")]
  # same as with a very small dodge_width, also in horizontal plots
  for (p in list(
    study |> tidyplot(x = treatment, y = score),
    study |> tidyplot(x = score, y = treatment)
  )) {
    jittered <- built(p |> add_data_points_jitter(dodge_width = 0))
    reference <- built(p |> add_data_points_jitter(dodge_width = 1e-9))
    expect_equal(jittered, reference)
    exact <- built(p |> add_data_points())
    expect_false(isTRUE(all.equal(jittered, exact)))
  }
})

test_that("points on two continuous axes are only jittered on request", {
  built <- function(p) ggplot2::ggplot_build(p)$data[[1]]
  # a small range, in which the default jitter would be larger than the values
  d <- data.frame(x = rep(c(0.01, 0.02, 0.03), each = 4), y = 1:12)
  p <- d |> tidyplot(x = x, y = y)
  for (default in list(
    p |> add_data_points(),
    p |> add_data_points_jitter(),
    p |> add_data_points_jitter(dodge_width = 0)
  )) {
    expect_equal(built(default)$x, d$x)
    expect_equal(built(default)$y, d$y)
  }
  # also if the given value is the default
  for (width in c(0.01, 0.2)) {
    wide <- built(p |> add_data_points_jitter(jitter_width = width))
    expect_false(any(wide$x == d$x))
    expect_equal(wide$y, d$y)
  }
  high <- built(p |> add_data_points_jitter(jitter_height = 0.2))
  expect_equal(high$x, d$x)
  expect_false(any(high$y == d$y))
})

if (Sys.getenv("CI") == "true") {
  testthat::skip("Skipping vdiffr tests on CI")
}
# Snapshots are not compared on CRAN
testthat::skip_on_cran()

test_that("add points works", {
  study |>
    tidyplot(x = treatment, y = score, color = treatment) |>
    add_data_points() |>
    vdiffr::expect_doppelganger("Add data points", fig = _)

  study |>
    tidyplot(x = treatment, y = score, color = treatment) |>
    add_data_points_jitter() |>
    vdiffr::expect_doppelganger("Add data points jitter", fig = _)

  study |>
    tidyplot(x = treatment, y = score, color = treatment) |>
    add_data_points_beeswarm() |>
    vdiffr::expect_doppelganger("Add data points beaswarm", fig = _)

  study |>
    tidyplot(x = treatment, y = score, color = treatment) |>
    add_data_points(white_border = TRUE) |>
    vdiffr::expect_doppelganger("Add white_border data points", fig = _)

  study |>
    tidyplot(x = treatment, y = score, color = treatment) |>
    add_data_points_jitter(white_border = TRUE) |>
    vdiffr::expect_doppelganger("Add white_border data points jitter", fig = _)

  study |>
    tidyplot(x = treatment, y = score, color = treatment) |>
    add_data_points_beeswarm(white_border = TRUE) |>
    vdiffr::expect_doppelganger(
      "Add white_border data points beaswarm",
      fig = _
    )

  animals |>
    tidyplot(x = weight, y = size) |>
    add_data_points() |>
    vdiffr::expect_doppelganger("no white_border", fig = _)

  animals |>
    tidyplot(x = weight, y = size) |>
    add_data_points(white_border = TRUE) |>
    vdiffr::expect_doppelganger("white_border color from scale", fig = _)

  animals |>
    tidyplot(x = weight, y = size) |>
    add_data_points(color = "red") |>
    vdiffr::expect_doppelganger("no white_border fixed color", fig = _)

  animals |>
    tidyplot(x = weight, y = size) |>
    add_data_points(color = "red", white_border = TRUE) |>
    vdiffr::expect_doppelganger("white_border fixed color", fig = _)
})

test_that("rasterize works", {
  study |>
    tidyplot(x = treatment, y = score, color = treatment) |>
    add_data_points(rasterize = TRUE, rasterize_dpi = 50) |>
    vdiffr::expect_doppelganger("Rasterize data points", fig = _)

  study |>
    tidyplot(x = treatment, y = score, color = treatment) |>
    add_data_points_jitter(rasterize = TRUE, rasterize_dpi = 50) |>
    vdiffr::expect_doppelganger("Rasterize data points jitter", fig = _)

  study |>
    tidyplot(x = treatment, y = score, color = treatment) |>
    add_data_points_beeswarm(rasterize = TRUE, rasterize_dpi = 50) |>
    vdiffr::expect_doppelganger("Rasterize data points beaswarm", fig = _)

  study |>
    tidyplot(x = treatment, y = score, color = treatment) |>
    add_data_points(
      white_border = TRUE,
      rasterize = TRUE,
      rasterize_dpi = 50
    ) |>
    vdiffr::expect_doppelganger("Rasterize white_border data points", fig = _)

  study |>
    tidyplot(x = treatment, y = score, color = treatment) |>
    add_data_points_jitter(
      white_border = TRUE,
      rasterize = TRUE,
      rasterize_dpi = 50
    ) |>
    vdiffr::expect_doppelganger(
      "Rasterize white_border data points jitter",
      fig = _
    )

  study |>
    tidyplot(x = treatment, y = score, color = treatment) |>
    add_data_points_beeswarm(
      white_border = TRUE,
      rasterize = TRUE,
      rasterize_dpi = 50
    ) |>
    vdiffr::expect_doppelganger(
      "Rasterize white_border data points beaswarm",
      fig = _
    )
})
