test_that("points are jittered without dodging", {
  built <- function(p) ggplot2::ggplot_build(p)$data[[1]]
  d <- data.frame(x = rep(1:3, each = 4), y = 1:12)
  p <- d |> tidyplot(x = x, y = y)
  expect_equal(built(p |> add_data_points())$x, d$x)
  jittered <- built(p |> add_data_points_jitter())
  expect_false(any(jittered$x == d$x))
  expect_equal(jittered$y, d$y)
  # same as with a very small dodge_width, also in horizontal plots
  reference <- built(p |> add_data_points_jitter(dodge_width = 1e-9))
  expect_equal(jittered$x, reference$x)
  h <- study |> tidyplot(x = score, y = treatment)
  jittered <- built(h |> add_data_points_jitter(dodge_width = 0))
  reference <- built(h |> add_data_points_jitter(dodge_width = 1e-9))
  expect_equal(jittered[c("x", "y")], reference[c("x", "y")])
  exact <- built(h |> add_data_points())
  expect_false(isTRUE(all.equal(jittered[c("x", "y")], exact[c("x", "y")])))
})

if (Sys.getenv("CI") == "true") {
  testthat::skip("Skipping vdiffr tests on CI")
}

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
