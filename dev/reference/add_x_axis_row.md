# Add rows below the x axis

Adds a row with additional information below the x axis, such as `+` and
`-` for a treatment, or its dose. Use it several times to stack rows.

## Usage

``` r
add_x_axis_row(plot, variable, title = NULL, labels = NULL)
```

## Arguments

- plot:

  A `tidyplot` generated with the function
  [`tidyplot()`](https://jbengler.github.io/tidyplots/dev/reference/tidyplot.md).

- variable:

  Variable to show in the row, or a condition such as
  `group == "treatment"`. It must have one value for each position on
  the x axis. `TRUE` and `FALSE` are shown as `+` and `-`, missing
  values are left empty.

- title:

  Title on the left of the row. Defaults to `NULL`, the name of the
  variable or the text of the condition.

- labels:

  Named character vector in the format `c("old" = "new")` to change the
  text in the row. Values that are not included stay the same.
  Alternatively, a function that takes the values and returns the text.
  In contrast to
  [`rename_x_axis_levels()`](https://jbengler.github.io/tidyplots/dev/reference/rename_x_axis_levels.md),
  this does not change the data or the legend.

## Value

A `tidyplot` object.

## Details

- The rows follow later changes of the x axis, e.g. by
  [`reorder_x_axis_levels()`](https://jbengler.github.io/tidyplots/dev/reference/reorder_x_axis_levels.md).

- To show the rows instead of the labels of the x axis, use
  [`remove_x_axis_labels()`](https://jbengler.github.io/tidyplots/dev/reference/remove_x_axis.md).

- `add_x_axis_row()` requires a discrete x axis and does not support
  [`flip_plot()`](https://jbengler.github.io/tidyplots/dev/reference/flip_plot.md).

- The title and the text in the row support [plotmath
  expressions](https://www.rdocumentation.org/packages/grDevices/versions/3.6.2/topics/plotmath)
  to include special characters. Put them between two `$`, alone or
  within plain text, e.g. `"TNF$alpha$ level"`. See examples and
  [Advanced
  plotting](https://jbengler.github.io/tidyplots/articles/Advanced-plotting.html#special-characters).

## Examples

``` r
study |>
  tidyplot(x = treatment, y = score) |>
  add_mean_bar() |>
  add_x_axis_row(group) |>
  add_x_axis_row(dose, title = "Dose")


# Change the text and remove the labels of the x axis
study |>
  tidyplot(x = treatment, y = score) |>
  add_mean_bar() |>
  add_x_axis_row(group,
                 title = "Treatment",
                 labels = c("placebo" = "-", "treatment" = "+")) |>
  add_x_axis_row(dose,
                 title = "Dose (mg)",
                 labels = c("high" = "2.5", "low" = "0.5")) |>
  remove_x_axis_labels() |>
  remove_x_axis_title()


# Show + and - depending on a condition
study |>
  tidyplot(x = treatment, y = score) |>
  add_mean_bar() |>
  add_x_axis_row(group == "treatment", title = "Treated") |>
  add_x_axis_row(treatment %in% c("B", "D"), title = "Stimulation")


# Change the text with a function
study |>
  tidyplot(x = treatment, y = score) |>
  add_mean_bar() |>
  add_x_axis_row(dose, title = "Dose", labels = toupper)


# Title with a plotmath expression
study |>
  tidyplot(x = treatment, y = score) |>
  add_mean_bar() |>
  add_x_axis_row(treatment %in% c("B", "D"), title = "TNF$alpha$")

```
