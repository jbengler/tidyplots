treated <- study |>
  dplyr::mutate(
    stimulation = treatment %in% c("B", "D"),
    amount = c(A = NA, B = 0.5, C = NA, D = 0.7)[treatment]
  )
bars <- treated |> tidyplot(x = treatment, y = score) |> add_mean_bar()
row_values <- function(plot, i = 1) {
  x_axis_row_values(plot, plot$tidyplot$x_axis_rows[[i]])
}

test_that("rows below the x axis work", {
  testthat::skip_on_cran()
  both <- bars |>
    add_x_axis_row(stimulation, title = "Stimulation") |>
    add_x_axis_row(amount, title = "Dose (mg)")
  both |> vdiffr::expect_doppelganger("x axis rows", fig = _)
  both |>
    add_x_axis_row(group, title = "A long title that needs space") |>
    remove_x_axis_labels() |>
    remove_x_axis_title() |>
    vdiffr::expect_doppelganger("x axis rows without labels", fig = _)
  both |>
    adjust_font(fontsize = 10) |>
    split_plot(by = sex) |>
    vdiffr::expect_doppelganger("x axis rows in facets", fig = _)
  both |>
    remove_x_axis() |>
    vdiffr::expect_doppelganger("x axis rows without axis", fig = _)
  both |>
    split_plot(by = group) |>
    vdiffr::expect_doppelganger("x axis rows with free scales", fig = _)
})

test_that("rows with plotmath expressions work", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  plot <- bars |>
    add_x_axis_row(stimulation, title = "$TNF*alpha~(ng/ml)$") |>
    add_x_axis_row(
      group,
      title = "$Drug[g]$",
      labels = c("placebo" = "$H[2]*O$")
    ) |>
    add_x_axis_row(amount, title = "Dose (mg)")
  expect_no_error(ggplot2::ggplotGrob(plot))

  # The position of subscripts differs slightly between versions of R
  testthat::skip_on_ci()
  testthat::skip_on_cran()
  vdiffr::expect_doppelganger("x axis rows with expressions", plot)
})

test_that("values of rows are taken from the data", {
  expect_equal(
    row_values(bars |> add_x_axis_row(stimulation)),
    c(A = "-", B = "+", C = "-", D = "+")
  )
  # missing values are empty
  expect_equal(
    row_values(bars |> add_x_axis_row("amount")),
    c(A = "", B = "0.5", C = "", D = "0.7")
  )
  # labels change only the text, and only of the given values
  labelled <- bars |> add_x_axis_row(group, labels = c("placebo" = "none"))
  expect_equal(
    row_values(labelled),
    c(A = "none", B = "none", C = "treatment", D = "treatment")
  )
  expect_equal(labelled$data, bars$data)
  expect_equal(
    row_values(bars |> add_x_axis_row(stimulation, labels = c("FALSE" = "no"))),
    c(A = "no", B = "+", C = "no", D = "+")
  )
  # functions get the original values, without missing values
  expect_equal(
    row_values(bars |> add_x_axis_row(amount, labels = \(x) x * 1000)),
    c(A = "", B = "500", C = "", D = "700")
  )
  expect_equal(
    row_values(bars |> add_x_axis_row(group, labels = ~ substr(.x, 1, 1))),
    c(A = "p", B = "p", C = "t", D = "t")
  )
  expect_equal(
    row_values(
      bars |> add_x_axis_row(stimulation, labels = \(x) ifelse(x, "yes", NA))
    ),
    c(A = "", B = "yes", C = "", D = "yes")
  )
  # the title is the name of the variable by default
  expect_equal(labelled$tidyplot$x_axis_rows[[1]]$title, "group")
  # rows follow later changes of the axis
  renamed <- bars |>
    add_x_axis_row(amount) |>
    rename_x_axis_levels(c("D" = "new")) |>
    reorder_x_axis_levels("new")
  expect_equal(row_values(renamed)[["new"]], "0.7")
})

test_that("rows can be computed by a condition", {
  signs <- c(A = "-", B = "-", C = "+", D = "+")
  treated_row <- bars |> add_x_axis_row(group == "treatment")
  expect_equal(row_values(treated_row), signs)
  expect_equal(
    treated_row$tidyplot$x_axis_rows[[1]]$title,
    "group == \"treatment\""
  )
  expect_equal(
    row_values(bars |> add_x_axis_row(stringr::str_detect(group, "treat"))),
    signs
  )
  # other values than TRUE and FALSE, labels, missing values
  expect_equal(
    row_values(bars |> add_x_axis_row(amount * 1000)),
    c(A = "", B = "500", C = "", D = "700")
  )
  expect_equal(
    row_values(
      bars |> add_x_axis_row(amount > 0.6, labels = c("TRUE" = "yes"))
    ),
    c(A = "", B = "-", C = "", D = "yes")
  )
  # variables from outside of the data, also in functions
  wanted <- "treatment"
  expect_equal(row_values(bars |> add_x_axis_row(group == wanted)), signs)
  add_row <- function(plot, var, value) {
    plot |> add_x_axis_row({{ var }} == value)
  }
  expect_equal(row_values(bars |> add_row(group, "treatment")), signs)
  # a `$` in the condition is not an expression
  pronoun <- bars |> add_x_axis_row(.data$group == .env$wanted)
  expect_equal(row_values(pronoun), signs)
  expect_equal(
    tidyplot_parser(pronoun$tidyplot$x_axis_rows[[1]]$title),
    ".data$group == .env$wanted"
  )

  # several rows do not overwrite each other, and stay correct after renaming
  # the values used in the condition
  renamed <- bars |>
    add_x_axis_row(treatment == "D") |>
    add_x_axis_row(group) |>
    add_x_axis_row(treatment == "A") |>
    rename_x_axis_levels(c("D" = "new", "A" = "D")) |>
    reorder_x_axis_levels("new")
  expect_equal(
    row_values(renamed, 1)[c("new", "D", "B")],
    c(new = "+", D = "-", B = "-")
  )
  expect_equal(row_values(renamed, 2)[["new"]], "treatment")
  expect_equal(
    row_values(renamed, 3)[c("new", "D", "B")],
    c(new = "-", D = "+", B = "-")
  )
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_no_error(ggplot2::ggplotGrob(renamed |> split_plot(by = sex)))
})

test_that("wrong input of add_x_axis_row() is reported", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_error(bars |> add_x_axis_row(age), "one value for each position")
  expect_error(bars |> add_x_axis_row(nothing), "no variable")
  expect_error(bars |> add_x_axis_row(), "missing")
  expect_error(bars |> add_x_axis_row(\(x) group == x), "not a function")
  expect_error(bars |> add_x_axis_row(~ .x == "A"), "not a function")
  expect_error(bars |> add_x_axis_row(c("-", "+")), "at least one variable")
  expect_error(bars |> add_x_axis_row(TRUE), "at least one variable")
  expect_error(bars |> add_x_axis_row(group == nothing), "Cannot compute")
  expect_error(
    bars |> add_x_axis_row(any(group == "a")),
    "each row of the data"
  )
  expect_error(bars |> add_x_axis_row(score > 10), "score > 10.*one value")
  expect_error(bars |> add_x_axis_row(group, title = 1), "title")
  expect_error(bars |> add_x_axis_row(group, title = "$a b$"), "plotmath")
  expect_error(bars |> add_x_axis_row(group, labels = c("-", "+")), "named")
  expect_error(
    bars |> add_x_axis_row(group, labels = \(x) "x"),
    "each of the 2"
  )
  expect_warning(
    bars |> add_x_axis_row(group, labels = c("plcebo" = "-")),
    "plcebo"
  )
  expect_error(
    treated |> tidyplot(x = score, y = treatment) |> add_x_axis_row(group),
    "discrete"
  )
  expect_warning(
    ggplot2::ggplotGrob(bars |> add_x_axis_row(group) |> flip_plot()),
    "flip_plot"
  )
})

# These tests fail if ggplot2 changes the layout that the rows depend on
test_that("the layout makes space for rows and keeps the size of the panel", {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  layout_of <- function(plot) {
    gtable <- ggplot2::ggplotGrob(plot)
    panel <- gtable$layout[grepl("^panel", gtable$layout$name), ][1, ]
    axes <- grepl("^axis-b", gtable$layout$name)
    mm <- function(x) grid::convertUnit(x, "mm", valueOnly = TRUE)
    title <- function(grob) {
      if (inherits(grob, "tidyplots_x_axis_row")) {
        return("title" %in% names(grob$children))
      }
      unlist(lapply(c(grob$grobs, grob$children), title))
    }
    list(
      panel = c(mm(gtable$widths[panel$l]), mm(gtable$heights[panel$t])),
      left = sum(grid::convertWidth(
        gtable$widths[seq_len(panel$l - 1)],
        "mm",
        valueOnly = TRUE
      )),
      titles = lapply(gtable$grobs[axes], function(x) unname(title(x)))
    )
  }
  plain <- layout_of(bars)
  short <- layout_of(bars |> add_x_axis_row(group, title = "a"))
  long <- layout_of(bars |> add_x_axis_row(group, title = strrep("long ", 10)))
  expect_equal(short$panel, plain$panel)
  expect_equal(long$panel, plain$panel)
  expect_equal(short$left, plain$left)
  expect_gt(long$left, 40)
  # titles only on the left of the first panel
  facets <- bars |> add_x_axis_row(group) |> split_plot(by = sex)
  expect_equal(layout_of(facets)$titles, list(TRUE, FALSE))

  # the user is warned if the rows are not found
  built <- ggplot2::ggplot_build(bars |> add_x_axis_row(group))
  local_mocked_bindings(has_x_axis_row = function(grob) FALSE)
  expect_warning(ggplot2::ggplot_gtable(built), "Cannot find the rows")
})

test_that("signs are drawn without warnings in PDF files", {
  file <- tempfile(fileext = ".pdf")
  on.exit(unlink(file))
  plot <- bars |>
    add_x_axis_row(stimulation) |>
    add_x_axis_row(group, labels = c("placebo" = "\u2013", "treatment" = "+"))
  expect_no_warning(suppressMessages(
    save_plot(plot, file, view_plot = FALSE)
  ))
})
