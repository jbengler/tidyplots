# Add pre-computed statistics

**\[experimental\]**

Add brackets with p values or asterisks from statistics computed
elsewhere.

These functions are new in tidyplots 0.5.0. Please
[report](https://github.com/jbengler/tidyplots/issues) anything
unexpected.

## Usage

``` r
add_test_pvalue_manual(
  plot,
  data,
  padding_top = 0.15,
  label,
  accuracy = 1e-04,
  fontsize = 7,
  bracket_position = "y.position",
  bracket_start = "group1",
  bracket_end = "group2",
  step_increase = 0.15,
  vjust = -0.25,
  bracket_nudge = 0.1,
  linewidth = 0.3,
  tip_length = 0.03,
  hide_ns = FALSE,
  hide_brackets = FALSE,
  orientation = NA,
  color = plot$tidyplot$ink,
  ...
)

add_test_asterisks_manual(
  plot,
  data,
  padding_top = 0.1,
  label,
  fontsize = 10,
  bracket_position = "y.position",
  bracket_start = "group1",
  bracket_end = "group2",
  step_increase = 0.2,
  vjust = 0.3,
  bracket_nudge = 0.15,
  linewidth = 0.3,
  tip_length = 0.03,
  hide_ns = TRUE,
  hide_brackets = FALSE,
  orientation = NA,
  color = plot$tidyplot$ink,
  ...
)
```

## Arguments

- plot:

  A `tidyplot` generated with the function
  [`tidyplot()`](https://jbengler.github.io/tidyplots/dev/reference/tidyplot.md).

- data:

  A data frame with the pre-computed statistics, one row per comparison.
  It needs columns with the two groups (see `bracket_start` and
  `bracket_end`), the position of the bracket (see `bracket_position`),
  and the label (see `label`), e.g. `p` or `p.signif`.

- padding_top:

  Extra padding above the data points to accommodate the statistical
  comparisons.

- label:

  Name of the column in `data` with the labels, e.g. `"p"`, `"p.adj"`,
  or `"p.signif"`. Required, so that it is a deliberate choice which
  column is shown, e.g. adjusted or unadjusted p values. Numeric columns
  are formatted with `accuracy`, other columns are shown as they are.
  For custom labels, add a column with the labels to `data`.

- accuracy:

  Precision of numeric labels, e.g. `0.001` for three decimal places.
  Smaller values are shown as `"< 0.001"`.

- fontsize:

  Font size of the labels in points.

- bracket_position:

  Name of the column in `data` with the positions of the brackets on the
  continuous axis, i.e. the y axis, or the x axis in horizontal plots.

- bracket_start, bracket_end:

  Names of the columns in `data` with the two groups to compare.

- step_increase:

  Distance between stacked brackets, as a fraction of the axis range.

- vjust:

  Justification of the label towards or away from the bracket.

- bracket_nudge:

  Shift of all brackets, as a fraction of the axis range.

- linewidth:

  Line width of the brackets.

- tip_length:

  Length of the bracket tips, as a fraction of the axis range.

- hide_ns:

  Whether to hide non-significant comparisons, i.e. rows that are `"ns"`
  in the label. If the label has no `"ns"`, e.g. for p values, the
  column `p.signif` is used for `label = "p"`, and `p.adj.signif` for
  `"p.adj"` and other labels. If only one of these columns is present,
  it is used for all labels.

- hide_brackets:

  Whether to show only the labels without brackets.

- orientation:

  `NA` (default) detects the orientation from the plot: horizontal
  brackets for a discrete y axis and a continuous x axis, vertical
  brackets otherwise. Use `"x"` for vertical brackets that compare
  groups on the x axis, or `"y"` for horizontal brackets that compare
  groups on the y axis.

- color:

  Color of the brackets and labels.

- ...:

  Other arguments passed on to
  [`ggplot2::layer()`](https://ggplot2.tidyverse.org/reference/layer.html),
  e.g. the drawing arguments `linetype`, `alpha`, `family`, and
  `fontface`.

## Value

A `tidyplot` object.

## Details

- These functions take pre-computed statistics as input via the `data`
  parameter. tidyplots does not verify these statistics.

- Facets: if `data` contains a column with the same name as the variable
  used in
  [`split_plot()`](https://jbengler.github.io/tidyplots/dev/reference/split_plot.md),
  each row is shown in the matching panel only.

- In horizontal plots, the brackets are placed to the right of the data
  and the labels are rotated, see `orientation`.

## Statistics from rstatix

Results of the rstatix package can be used directly, after adding the
bracket positions with
[`rstatix::add_xy_position()`](https://rpkgs.datanovia.com/rstatix/reference/get_pvalue_position.html).
These positions are already stacked, so a small `step_increase` is
enough.

    stat_df <- study |>
      rstatix::tukey_hsd(score ~ treatment) |>
      rstatix::add_xy_position(x = "treatment")

    study |>
      tidyplot(x = treatment, y = score, color = treatment) |>
      add_mean_dash() |>
      add_data_points() |>
      add_test_pvalue_manual(data = stat_df, label = "p.adj", step_increase = 0.05)

To compare color groups within each group of the x axis, the positions
of the brackets are in the columns `xmin` and `xmax`. With one bracket
per group, no stacking is needed.

    stat_df <- study |>
      dplyr::group_by(dose) |>
      rstatix::t_test(score ~ group) |>
      rstatix::add_xy_position(x = "dose")

    study |>
      tidyplot(x = dose, y = score, color = group) |>
      add_mean_dash() |>
      add_data_points() |>
      add_test_pvalue_manual(
        data = stat_df, label = "p", step_increase = 0,
        bracket_start = "xmin", bracket_end = "xmax"
      )

## Examples

``` r
# Add manual p-values from pre-computed statistics
stat_df <- data.frame(
  group1 = "A", group2 = "B",
  p = 0.025, p.signif = "*",
  y.position = 50
)
study |>
  tidyplot(x = treatment, y = score, color = treatment) |>
  add_mean_dash() |>
  add_sem_errorbar() |>
  add_data_points() |>
  add_test_pvalue_manual(data = stat_df, label = "p")


# Custom labels from a column
stat_df$my_label <- "p = 0.025"
study |>
  tidyplot(x = treatment, y = score, color = treatment) |>
  add_mean_dash() |>
  add_sem_errorbar() |>
  add_data_points() |>
  add_test_pvalue_manual(data = stat_df, label = "my_label")


# Add manual asterisks
study |>
  tidyplot(x = treatment, y = score, color = treatment) |>
  add_mean_dash() |>
  add_sem_errorbar() |>
  add_data_points() |>
  add_test_asterisks_manual(data = stat_df, label = "p.signif")


# Horizontal plot
study |>
  tidyplot(x = score, y = treatment, color = treatment) |>
  add_mean_dash() |>
  add_sem_errorbar() |>
  add_data_points() |>
  add_test_pvalue_manual(data = stat_df, label = "p")

```
