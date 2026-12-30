test_that("bootstrap confidence intervals match Hmisc", {
  # set.seed(42); Hmisc::smean.cl.boot(x)
  x <- c(2, 4, 5, 4, 6, 9, 8, 12, 15, NA, 1.5)
  set.seed(42)
  expect_equal(mean_cl_boot(x), data.frame(y = 6.65, ymin = 4.2, ymax = 9.2))
  # no interval for a single value
  expect_equal(mean_cl_boot(c(3, NA)), data.frame(y = 3, ymin = NA_real_, ymax = NA_real_))
})

test_that("plotmath expressions are parsed", {
  expect_equal(tidyplot_parser(c("a", "$5", NA)), c("a", "$5", NA))
  expect_equal(
    tidyplot_parser(c("$TNF*alpha$", "a")),
    expression(TNF * alpha, "a")
  )
  # missing values next to an expression
  expect_equal(
    tidyplot_parser(c(NA, "$H[2]*O$")),
    expression(NA_character_, H[2] * O)
  )
  expect_error(tidyplot_parser("$H[2$"), "Invalid plotmath")
  expect_error(tidyplot_parser("$a;b$"), "2 expressions")
  # the error shows the text of expressions with braces
  expect_error(tidyplot_parser("$H[2]^{2$"), "H[2]^{2", fixed = TRUE)
})

test_that("plotmath expressions within plain text are parsed", {
  expect_equal(
    tidyplot_parser(c("Water $H[2]*O$ level", "a", NA)),
    expression(paste("Water ", H[2] * O, " ", "level"), "a", NA_character_)
  )
  expect_equal(
    tidyplot_parser("$alpha$ and TNF$beta$"),
    expression(paste(alpha, " ", "and TNF", beta))
  )
  expect_error(tidyplot_parser("TNF $a b$ level"), "Invalid plotmath")
  expect_error(tidyplot_parser("TNF$alpha$\n(ng/ml)"), "line breaks")
})

test_that("plain dollar signs are not parsed", {
  plain <- c("$5", "$5 to $10", "$5-$10", "Cost ($)", "a$b", "$$", "$", "a\n$5")
  expect_equal(tidyplot_parser(plain), plain)
  # "\\$" is always a dollar sign
  expect_equal(tidyplot_parser("\\$5\\$"), "$5$")
  expect_equal(
    tidyplot_parser(c("\\$5 for $H[2]*O$", "\\$x\\$")),
    expression(paste("$5 for ", H[2] * O), "$x$")
  )
  expect_equal(tidyplot_parser("$'\\$'*alpha$"), expression("$" * alpha))
})

test_that("plots with expressions and missing labels are drawn", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  data <- study |>
    dplyr::mutate(
      label = c(A = "$TNF*alpha$", B = NA, C = "C", D = "D")[treatment]
    )
  plot <- data |>
    tidyplot(x = label, y = score, color = label) |>
    add_mean_bar()
  expect_no_error(ggplot2::ggplotGrob(plot))
  expect_no_error(ggplot2::ggplotGrob(plot |> split_plot(by = label)))
})

test_that("titles of subplots support expressions", {
  labels <- data.frame(a = factor(c("$TNF*alpha$", "b")), b = 1:2)
  expect_equal(
    label_tidyplot(labels),
    list(a = list(expression(TNF * alpha), expression("b")), b = c("1", "2"))
  )
  # plain text is the same as in ggplot2
  plain <- data.frame(a = c("x", NA))
  expect_equal(label_tidyplot(plain), ggplot2::label_value(plain))
})

test_that("is_hex_vector works", {
  expect_equal(is_hex_vector(c(2, 3, 3)), FALSE)
  expect_equal(is_hex_vector(c("jdj", "koi", "klk")), FALSE)
  expect_equal(is_hex_vector(c("#jdj", "#koi", "klk")), FALSE)
  expect_equal(is_hex_vector(c("abc", "094", "aff")), FALSE)
  expect_equal(is_hex_vector(c("#jdj", "#koi", "#klk")), FALSE)
  expect_equal(is_hex_vector(c("#889098", "#89f987", "0099ff")), FALSE)
  expect_equal(is_hex_vector(c("#889098", "#89f987", "#ff99ff")), TRUE)
  expect_equal(is_hex_vector(c("#889098", "#89f987", "#ff99ffff")), TRUE)
  expect_equal(is_hex_vector(c("#889098", "#89f987", "#ff99ffff0")), FALSE)
  expect_equal(is_hex_vector(c("#889098", "#89f987", "#fff")), TRUE)
  expect_equal(is_hex_vector(c("#889098", "#89f987", "#fff", NA)), TRUE)
})

test_that("argument `unit` is deprecated but works", {
  op <- options(lifecycle_verbosity = "warning")
  on.exit({
    tidyplots_options()
    options(op)
  })

  expect_no_warning(new <- study |> tidyplot(x = dose, y = score, units = "cm"))
  expect_warning(old <- study |> tidyplot(x = dose, y = score, unit = "cm"), "units")
  expect_equal(old$tidyplot$unit, "cm")
  expect_equal(old$tidyplot, new$tidyplot)
  expect_named(old$mapping, names(new$mapping))

  p <- study |> tidyplot(x = dose, y = score)
  expect_no_warning(new <- p |> adjust_size(width = 1, units = "inch"))
  expect_warning(old <- p |> adjust_size(width = 1, unit = "inch"), "units")
  expect_equal(old$tidyplot$unit, "inch")
  expect_equal(old$theme$panel.widths, new$theme$panel.widths)

  expect_no_warning(tidyplots_options(units = "cm"))
  expect_equal(getOption("tidyplots.unit"), "cm")
  expect_warning(tidyplots_options(unit = "inch"), "units")
  expect_equal(getOption("tidyplots.unit"), "inch")
})

test_that("check_input works", {
  p1 <-
    study |>
    ggplot2::ggplot(ggplot2::aes(treatment, score, color = treatment)) +
    ggplot2::geom_point()
  tp <-
    study |>
    tidyplot(treatment, score, color = treatment) |>
    add_data_points_beeswarm()
  gg_list <- list(p1, p1)
  tp_list <- list(tp, tp)
  expect_equal(check_input(p1), "gg")
  expect_equal(check_input(tp), "tp")
  expect_equal(check_input(gg_list), "gg_list")
  expect_equal(check_input(tp_list), "tp_list")
  expect_equal(check_input(c("hello")), "none")
})

if (Sys.getenv("CI") == "true") {
  testthat::skip("Skipping vdiffr tests on CI")
}
# Snapshots are not compared on CRAN
testthat::skip_on_cran()

test_that("*_rows() functions work", {
  animals |>
    tidyplot(x = weight, y = size) |>
    add_data_points() |>
    add_data_points(data = all_rows(), color = "red", shape = 1, size = 3) |>
    vdiffr::expect_doppelganger("All rows", fig = _)

  animals |>
    tidyplot(x = weight, y = size) |>
    add_data_points() |>
    add_data_points(
      data = max_rows(weight, n = 3),
      color = "red",
      shape = 1,
      size = 3
    ) |>
    vdiffr::expect_doppelganger(
      "Highlight 3 animals with the highest weight",
      fig = _
    )

  animals |>
    tidyplot(x = weight, y = size) |>
    add_data_points() |>
    add_data_points(
      data = min_rows(weight, n = 3),
      color = "red",
      shape = 1,
      size = 3
    ) |>
    vdiffr::expect_doppelganger(
      "Highlight 3 animals with the lowest weight",
      fig = _
    )

  animals |>
    tidyplot(x = weight, y = size) |>
    add_data_points() |>
    add_data_points(
      data = first_rows(n = 3),
      color = "red",
      shape = 1,
      size = 3
    ) |>
    vdiffr::expect_doppelganger(
      "Highlight the first 3 animals in the dataset",
      fig = _
    )

  animals |>
    tidyplot(x = weight, y = size) |>
    add_data_points() |>
    add_data_points(
      data = last_rows(n = 3),
      color = "red",
      shape = 1,
      size = 3
    ) |>
    vdiffr::expect_doppelganger(
      "Highlight the last 3 animals in the dataset",
      fig = _
    )

  set.seed(42)

  animals |>
    tidyplot(x = weight, y = size) |>
    add_data_points() |>
    add_data_points(
      data = sample_rows(n = 3),
      color = "red",
      shape = 1,
      size = 3
    ) |>
    vdiffr::expect_doppelganger("Highlight 3 random animals", fig = _)
})

test_that("tidyplots functions can be called via do.call()", {
  p <- do.call(tidyplot, list(study, x = quote(treatment), y = quote(score)))
  p <- do.call(add_mean_bar, list(p))
  p <- do.call(add_sem_errorbar, list(p))
  p <- do.call(sort_x_axis_levels, list(p))
  expect_s3_class(p, "tidyplot")
})

test_that("color schemes can be returned as HTML", {
  html <- print(colors_diverging_blue2red, return_html = TRUE)
  expect_s3_class(html, "html")
  expect_true(attr(html, "html"))
  expect_match(html, "^<div .*colors_diverging_blue2red.*</div>$")
  # shown as HTML by knitr, also when htmltools is not loaded
  skip_if_not_installed("knitr")
  shown <- knitr::knit_print(html)
  expect_s3_class(shown, "knit_asis")
  expect_match(shown, "^<!--html_preserve--><div ")
})

test_that("missing annotations next to an expression stay empty", {
  plot <- study |>
    tidyplot(x = dose, y = score) |>
    add_annotation_text(c("$alpha$", NA, "b"), x = 1:3, y = 10)
  label <- ggplot2::layer_data(plot)$label
  expect_equal(as.list(label), list(quote(alpha), "", "b"))
})
