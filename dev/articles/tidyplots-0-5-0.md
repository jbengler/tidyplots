# tidyplots 0.5.0

tidyplots 0.5.0 is a big update. The statistical tests have been
rewritten from the ground up, plots can show the experimental design
below the x axis, and there are new ways to normalize your data and to
style bars and areas. This article shows the highlights. For the full
list of changes, see the
[changelog](https://jbengler.github.io/tidyplots/news/index.html).

tidyplots 0.5.0 will be released on CRAN in January 2027. Until then,
you can install the development version from GitHub:

``` r

# install.packages("pak")
pak::pak("jbengler/tidyplots")
```

Here is a plot that uses several of the new features at once:

``` r

library(tidyplots)

study |>
  tidyplot(x = treatment, y = score, color = treatment) |>
  add_mean_bar(alpha = 0.4, radius = 1) |>
  add_sem_errorbar() |>
  add_data_points() |>
  add_test_letters(hide_info = TRUE) |>
  add_x_axis_row(group,
                 title = "Treatment",
                 labels = c("placebo" = "-", "treatment" = "+")) |>
  add_x_axis_row(dose,
                 title = "Dose (mg)",
                 labels = c("high" = "2.5", "low" = "0.5")) |>
  normalize_y(one = treatment == "A") |>
  adjust_y_axis_title("Fold change of score") |>
  remove_x_axis_labels() |>
  remove_x_axis_title() |>
  remove_legend()
```

![](tidyplots-0-5-0_files/figure-html/unnamed-chunk-3-1.png)

## Statistics, rewritten

Until now, tidyplots relied on another package to compute and draw
statistical tests. In 0.5.0, it does both itself. The new article
[Validating
statistics](https://jbengler.github.io/tidyplots/articles/Validating-statistics.html)
compares the p values with independent references.

As this code is new, all `add_test_*()` functions and
[`get_stats()`](https://jbengler.github.io/tidyplots/dev/reference/get_stats.md)
are marked as experimental in this release. Please
[report](https://github.com/jbengler/tidyplots/issues) anything that
looks wrong.

### Omnibus and post-hoc tests

[`add_test_omnibus()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_omnibus.md)
tests whether there is any difference between the groups. By default, it
uses a Welch ANOVA, which does not assume that all groups have the same
variance.

To find out which groups differ,
[`add_test_pvalue()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md)
and
[`add_test_asterisks()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md)
now support three post-hoc tests: Games-Howell (`"games_howell"`),
Tukey’s HSD (`"tukey_hsd"`), and Dunn’s test (`"dunn_test"`).

``` r

study |>
  tidyplot(x = treatment, y = score, color = treatment) |>
  add_mean_dash() |>
  add_sem_errorbar() |>
  add_data_points() |>
  add_test_omnibus() |>
  add_test_pvalue(method = "games_howell", hide_ns = TRUE)
```

![](tidyplots-0-5-0_files/figure-html/unnamed-chunk-4-1.png)

### Letters instead of brackets

With many groups, brackets can take up a lot of space.
[`add_test_letters()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_letters.md)
adds letters instead. Groups that share a letter are not significantly
different.

``` r

study |>
  tidyplot(x = treatment, y = score, color = treatment) |>
  add_mean_bar(alpha = 0.4) |>
  add_sem_errorbar() |>
  add_data_points() |>
  add_test_letters()
```

![](tidyplots-0-5-0_files/figure-html/unnamed-chunk-5-1.png)

### Get the full results

[`get_stats()`](https://jbengler.github.io/tidyplots/dev/reference/get_stats.md)
returns the results of all tests in a plot, for example for the
supplement of a paper.

``` r

study |>
  tidyplot(x = treatment, y = score, color = treatment) |>
  add_mean_bar(alpha = 0.4) |>
  add_test_pvalue(method = "games_howell") |>
  get_stats() |>
  dplyr::select(group1, group2, n1, n2, statistic, df, p.adj)
#> # A tibble: 6 × 7
#>   group1 group2    n1    n2 statistic    df       p.adj
#>   <chr>  <chr>  <int> <int>     <dbl> <dbl>       <dbl>
#> 1 A      B          5     5     -4.55  5.37 0.0193     
#> 2 A      C          5     5     -6.13  4.11 0.0113     
#> 3 A      D          5     5    -19.8   8    0.000000175
#> 4 B      C          5     5     -4.58  4.65 0.0252     
#> 5 B      D          5     5     -6.30  5.37 0.00445    
#> 6 C      D          5     5      2.80  4.11 0.147
```

And if you need a test that tidyplots does not offer, compute the p
values yourself and add them with
[`add_test_pvalue_manual()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue_manual.md)
or
[`add_test_asterisks_manual()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue_manual.md).

## What changes for your code

Most code keeps working. If you use
[`add_test_pvalue()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md)
or
[`add_test_asterisks()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md),
please check these points:

- **Tests always use the original values.** Before, a logarithmic axis
  could change the p values. If you used a test together with an axis
  transformation, your p values may change.
- **Groups are given by name.** Positions such as `ref.group = 1` now
  give an error that shows the name to use.
- **Arguments use underscores.** The old names still work, but give a
  warning.
- **Fewer methods.** Next to the post-hoc tests, `method` supports
  `"t_test"` and `"wilcox_test"`.

``` r

# Before
add_test_pvalue(ref.group = 1, p.adjust.method = "holm", hide.ns = TRUE)

# Now
add_test_pvalue(ref_group = "A", p_adjust_method = "holm", hide_ns = TRUE)
```

Outside of statistics,
[`add_heatmap()`](https://jbengler.github.io/tidyplots/dev/reference/add_heatmap.md)
with `scale = "row"` or `scale = "column"` now places the middle color
at a z score of 0, so your heatmaps may look slightly different. The
argument `unit` is now called `units`.

## Rows below the x axis

Many experiments combine several treatments.
[`add_x_axis_row()`](https://jbengler.github.io/tidyplots/dev/reference/add_x_axis_row.md)
shows them below the x axis, one row for each variable. `TRUE` and
`FALSE` are shown as `+` and `-`.

``` r

study |>
  dplyr::mutate(
    treated = group == "treatment",
    high_dose = dose == "high"
  ) |>
  tidyplot(x = treatment, y = score) |>
  add_mean_bar(alpha = 0.4) |>
  add_sem_errorbar() |>
  add_data_points() |>
  add_x_axis_row(treated, title = "Treated") |>
  add_x_axis_row(high_dose, title = "High dose") |>
  remove_x_axis_labels() |>
  remove_x_axis_title()
```

![](tidyplots-0-5-0_files/figure-html/unnamed-chunk-8-1.png)

The rows come from your data. So they stay correct when you reorder or
sort the x axis.

## Normalize within the plot

[`normalize_y()`](https://jbengler.github.io/tidyplots/dev/reference/normalize_y.md)
turns values into a fold change, a difference from baseline, or a scale
between two references. You choose the reference with a condition. Here,
the mean of treatment A becomes 1:

``` r

study |>
  tidyplot(x = treatment, y = score, color = treatment) |>
  add_mean_bar(alpha = 0.4) |>
  add_sem_errorbar() |>
  add_data_points() |>
  normalize_y(one = treatment == "A") |>
  adjust_y_axis_title("Fold change")
```

![](tidyplots-0-5-0_files/figure-html/unnamed-chunk-9-1.png)

With `zero`, the reference is subtracted. This plot shows how much each
year differs from the average of 1961 to 1990, computed separately for
each month:

``` r

climate |>
  tidyplot(x = year, y = avg_temperature) |>
  add_mean_line() |>
  add_reference_lines(y = 0) |>
  normalize_y(zero = year >= 1961 & year <= 1990, by = month) |>
  adjust_y_axis_title("Temperature anomaly (°C)")
```

![](tidyplots-0-5-0_files/figure-html/unnamed-chunk-10-1.png)

[`normalize_x()`](https://jbengler.github.io/tidyplots/dev/reference/normalize_y.md)
and
[`normalize_color()`](https://jbengler.github.io/tidyplots/dev/reference/normalize_y.md)
do the same for the x axis and for colors.

## Special characters within text

Greek letters, subscript, and superscript can now be used within plain
text. Put them between two `$` characters. Before, the whole text had to
be one expression.

``` r

study |>
  tidyplot(x = group, y = score, color = dose) |>
  add_mean_bar(alpha = 0.4) |>
  add_sem_errorbar() |>
  add_data_points() |>
  adjust_title("Response to TNF$alpha$") |>
  adjust_y_axis_title("$CD4^'+'$ T cells per $mm^2$")
```

![](tidyplots-0-5-0_files/figure-html/unnamed-chunk-11-1.png)

This also works for the names of groups on axes, in legends, and as
titles of subplots. You can find more details in [Advanced
plotting](https://jbengler.github.io/tidyplots/articles/Advanced-plotting.html#special-characters).

## Rounded bars and color gradients

Bars can have rounded corners. The `radius` is given in mm.

``` r

study |>
  tidyplot(x = treatment, y = score, color = treatment) |>
  add_mean_bar(radius = 1.5) |>
  add_sem_errorbar()
```

![](tidyplots-0-5-0_files/figure-html/unnamed-chunk-12-1.png)

Areas can fade towards the axis with `gradient_alpha`:

``` r

time_course |>
  dplyr::filter(treatment == "untreated") |>
  tidyplot(x = day, y = score) |>
  add_mean_area(gradient_alpha = 0.5)
```

![](tidyplots-0-5-0_files/figure-html/unnamed-chunk-13-1.png)

## And more

- tidyplots needs about 30 fewer packages, which makes it faster to
  install.
- [`rename_x_axis_levels()`](https://jbengler.github.io/tidyplots/dev/reference/rename_x_axis_levels.md)
  and friends accept a function, e.g. `rename_x_axis_levels(toupper)`.
- [`remove_clipping()`](https://jbengler.github.io/tidyplots/dev/reference/remove_clipping.md)
  lets data points extend beyond the plot area.
- Titles, breaks, and transformations of axes no longer get lost when
  you add more layers.

## Thank you

A big thank you to everyone who reported issues, asked questions, and
contributed code. Special thanks to
[@M-Colley](https://github.com/M-Colley), who found and fixed bugs in
many places, and to [@lhdjung](https://github.com/lhdjung), who made
tidyplots much lighter to install.
