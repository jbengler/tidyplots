# Add omnibus test

**\[experimental\]**

Add an omnibus test, i.e. an overall test of all groups compared
together, e.g. Welch's ANOVA, shown at the top of each panel. The test
is computed with base R when the plot is built, separately for each
panel.

The statistical tests were rewritten in tidyplots 0.5.0. The results are
verified against base R and the rstatix package, see [Validating
statistics](https://jbengler.github.io/tidyplots/articles/Validating-statistics.html).
Please [report](https://github.com/jbengler/tidyplots/issues) anything
unexpected.

## Usage

``` r
add_test_omnibus(
  plot,
  method = "welch_anova",
  fontsize = 7,
  padding_top = NULL,
  color = plot$tidyplot$ink,
  ...
)
```

## Arguments

- plot:

  A `tidyplot` generated with the function
  [`tidyplot()`](https://jbengler.github.io/tidyplots/dev/reference/tidyplot.md).

- method:

  The omnibus test:

  - `"welch_anova"` (default): Welch's ANOVA, not assuming equal
    variances. Computed with
    [`stats::oneway.test()`](https://rdrr.io/r/stats/oneway.test.html).
    Every group needs at least two values that are not all the same.

  - `"anova"`: classic one-way ANOVA, assuming equal variances. Computed
    with `stats::oneway.test(var.equal = TRUE)`.

  - `"kruskal_wallis"`: Kruskal-Wallis rank sum test. Computed with
    [`stats::kruskal.test()`](https://rdrr.io/r/stats/kruskal.test.html).

- fontsize:

  Font size of the label in points.

- padding_top:

  Extra padding added above the data points, in addition to the padding
  of brackets or letters, to accommodate the label. Defaults to `0.1`,
  or `0.2` for labels above each group of the discrete axis, which take
  two lines. In horizontal plots, the padding is added above the top
  group, or to the right of the data points for labels of each group,
  where it defaults to `0.6`.

- color:

  Color of the label.

- ...:

  Other arguments passed on to
  [`ggplot2::layer()`](https://ggplot2.tidyverse.org/reference/layer.html),
  e.g. `family` or `fontface`.

## Value

A `tidyplot` object.

## Details

- All groups that are compared together are tested, i.e. all groups in a
  panel, or all color groups within each group of the discrete axis.

- Omnibus tests are meant for three or more groups. To compare two
  groups, use
  [`add_test_pvalue()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md)
  or
  [`add_test_asterisks()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md).

- The omnibus test is independent of pairwise comparisons added with
  [`add_test_pvalue()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md),
  [`add_test_asterisks()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md),
  or
  [`add_test_letters()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_letters.md).
  Pick a post-hoc test that fits it: `"games_howell"` after
  `"welch_anova"`, `"tukey_hsd"` after `"anova"`, and `"dunn_test"`
  after `"kruskal_wallis"`. The pairwise comparisons are shown
  regardless of the result of the omnibus test.

- Paired or repeated measures designs are not supported.

- Unlike the other `add_test_*()` functions, no caption is added: the
  label names the test, and the caption of pairwise comparisons is kept.

- The results are returned by `get_stats(table = "omnibus")`.

## Examples

``` r
# Welch's ANOVA
study |>
  tidyplot(x = treatment, y = score, color = treatment) |>
  add_mean_dash() |>
  add_sem_errorbar() |>
  add_data_points() |>
  add_test_omnibus()


# Classic one-way ANOVA, assuming equal variances
study |>
  tidyplot(x = treatment, y = score, color = treatment) |>
  add_mean_dash() |>
  add_sem_errorbar() |>
  add_data_points() |>
  add_test_omnibus(method = "anova")


# With post-hoc test
study |>
  tidyplot(x = treatment, y = score, color = treatment) |>
  add_mean_dash() |>
  add_sem_errorbar() |>
  add_data_points() |>
  add_test_omnibus(method = "kruskal_wallis") |>
  add_test_pvalue(method = "dunn_test", p_adjust_method = "holm")


# Within color groups
gene_expression |>
  dplyr::filter(external_gene_name %in% c("Apol6", "Bsn")) |>
  tidyplot(x = external_gene_name, y = expression, color = group) |>
  add_mean_dash() |>
  add_sem_errorbar() |>
  add_data_points() |>
  add_test_omnibus()

```
