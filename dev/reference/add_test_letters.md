# Add compact letters

**\[experimental\]**

Add a compact letter display above each group: groups that share a
letter are not significantly different. The letters summarize all
pairwise comparisons of the groups, computed with base R when the plot
is built, separately for each panel.

The statistical tests were rewritten in tidyplots 0.5.0. The results are
verified against base R and the rstatix package, see [Validating
statistics](https://jbengler.github.io/tidyplots/articles/Validating-statistics.html).
Please [report](https://github.com/jbengler/tidyplots/issues) anything
unexpected.

## Usage

``` r
add_test_letters(
  plot,
  method = "games_howell",
  p_adjust_method = "none",
  alpha = 0.05,
  p_adjust_by = "panel",
  method_args = list(),
  fontsize = 7,
  nudge = 0.05,
  align_top = FALSE,
  vjust = 0,
  padding_top = 0.1,
  color = plot$tidyplot$ink,
  hide_info = FALSE,
  ...
)
```

## Arguments

- plot:

  A `tidyplot` generated with the function
  [`tidyplot()`](https://jbengler.github.io/tidyplots/dev/reference/tidyplot.md).

- method:

  The pairwise test, see
  [`add_test_pvalue()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md).
  Defaults to `"games_howell"`, the Games-Howell test, which does not
  assume equal variances. It needs at least two values per group. Use
  `"tukey_hsd"` for Tukey's HSD, which assumes equal variances.

- p_adjust_method:

  Method for adjusting p values for multiple comparisons, see
  [`stats::p.adjust()`](https://rdrr.io/r/stats/p.adjust.html). One of
  `"none"` (default), `"holm"`, `"hochberg"`, `"hommel"`,
  `"bonferroni"`, `"BH"`, `"BY"`, or `"fdr"`. The p values of
  `"tukey_hsd"` and `"games_howell"` are already adjusted for all pairs
  of groups compared together, so `p_adjust_method` must be `"none"` for
  them.

- alpha:

  Significance level. Two groups are significantly different if their
  adjusted p value is at most `alpha`, as for the significance symbols
  of
  [`add_test_asterisks()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md).
  Defaults to `0.05`.

- p_adjust_by:

  For comparisons within color groups, whether p values are adjusted
  across all comparisons in the panel (`"panel"`, default) or separately
  within each group of the discrete axis (`"group"`). p values are never
  adjusted across panels of
  [`split_plot()`](https://jbengler.github.io/tidyplots/dev/reference/split_plot.md)
  or across several calls of
  [`add_test_pvalue()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md).

- method_args:

  A named list of additional arguments passed on to the test function,
  e.g. `list(var.equal = TRUE)` or `list(alternative = "less")`. Unknown
  arguments are an error.

- fontsize:

  Font size of the letters in points.

- nudge:

  Distance between the highest value of a group and its letters, as a
  fraction of the data range.

- align_top:

  Whether to align all letters of a panel at the height of the topmost
  one, instead of placing them right above each group. In horizontal
  plots, the letters are aligned on the right. Defaults to `FALSE`.

- vjust:

  Vertical justification of the letters.

- padding_top:

  Extra padding above the data points to accommodate the letters. In
  horizontal plots, the padding is added to the right of the data
  points.

- color:

  Color of the letters.

- hide_info:

  Whether to hide details about the statistical testing as caption.
  Defaults to `FALSE`.

- ...:

  Other arguments passed on to
  [`ggplot2::layer()`](https://ggplot2.tidyverse.org/reference/layer.html),
  e.g. `family` or `fontface`.

## Value

A `tidyplot` object.

## Details

- Groups that share a letter are not significantly different at `alpha`.
  This does not mean that they are equal: a shared letter only shows
  that a difference could not be detected, e.g. due to small groups.
  Groups with different letters are significantly different.

- All pairs of groups that are compared together are compared, i.e. all
  groups in a panel, or all color groups within a group of the discrete
  axis. Letters are only comparable within these groups: with color
  groups, the letters restart for each group of the discrete axis.

- The letters are computed with the insert-absorb algorithm (Piepho
  2004), so that the first group gets `"a"`. Comparisons that could not
  be computed count as not significantly different. Groups without
  values get no letters.

- Letters and brackets of
  [`add_test_pvalue()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md)
  are alternatives. They are not placed to avoid each other.

- The pairwise results and the letters are returned by
  [`get_stats()`](https://jbengler.github.io/tidyplots/dev/reference/get_stats.md)
  and `get_stats(table = "groups")`.

## References

Piepho, H.-P. (2004). An algorithm for a letter-based representation of
all-pairwise comparisons. Journal of Computational and Graphical
Statistics, 13(2), 456-466.

## Examples

``` r
# Games-Howell test
study |>
  tidyplot(x = treatment, y = score, color = treatment) |>
  add_mean_bar(alpha = 0.4) |>
  add_sem_errorbar() |>
  add_data_points() |>
  add_test_letters()


# Tukey's HSD, assuming equal variances
study |>
  tidyplot(x = treatment, y = score, color = treatment) |>
  add_mean_bar(alpha = 0.4) |>
  add_sem_errorbar() |>
  add_data_points() |>
  add_test_letters(method = "tukey_hsd")


# Align letters at the top
study |>
  tidyplot(x = treatment, y = score, color = treatment) |>
  add_boxplot() |>
  add_test_letters(align_top = TRUE)


# Dunn's test with Holm adjustment
study |>
  tidyplot(x = treatment, y = score, color = treatment) |>
  add_boxplot() |>
  add_test_letters(method = "dunn_test", p_adjust_method = "holm")


# Within color groups
study |>
  tidyplot(x = dose, y = score, color = group) |>
  add_mean_bar(alpha = 0.4) |>
  add_data_points() |>
  add_test_letters(method = "t_test")

```
