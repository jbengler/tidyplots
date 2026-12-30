# Get statistical results

**\[experimental\]**

Get the results of all statistical tests added with
[`add_test_pvalue()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md),
[`add_test_asterisks()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md),
[`add_test_letters()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_letters.md),
or
[`add_test_omnibus()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_omnibus.md),
as computed for the plot.

The statistical tests were rewritten in tidyplots 0.5.0. The results are
verified against base R and the rstatix package, see [Validating
statistics](https://jbengler.github.io/tidyplots/articles/Validating-statistics.html).
Please [report](https://github.com/jbengler/tidyplots/issues) anything
unexpected.

## Usage

``` r
get_stats(plot, table = c("comparisons", "groups", "omnibus"))
```

## Arguments

- plot:

  A `tidyplot` with statistical comparisons.

- table:

  Which results to return: `"comparisons"` (default), one row per
  comparison of two groups, `"groups"`, one row per group that was
  compared, or `"omnibus"`, one row per omnibus test of
  [`add_test_omnibus()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_omnibus.md).

## Value

A tibble. All tables start with the columns:

- `test`: the number of the test, in the order they were added.

- `facet`: the panel of
  [`split_plot()`](https://jbengler.github.io/tidyplots/dev/reference/split_plot.md),
  e.g. `"group = placebo"`, or `NA` without
  [`split_plot()`](https://jbengler.github.io/tidyplots/dev/reference/split_plot.md).

- `axis_group`: the group of the discrete axis, if color groups are
  compared within each of its groups, otherwise `NA`.

`table = "comparisons"` includes comparisons that are hidden by
`hide_ns` or could not be computed, and the columns:

- `group1`, `group2`: the groups compared.

- `n1`, `n2`: the number of values tested in each group.

- `method`: the test as reported by R, e.g. `"Welch Two Sample t-test"`.

- `statistic_name`, `statistic`, `df`: the test statistic and its
  degrees of freedom.

- `p`, `p.adj`, `p.adjust.method`: the exact and adjusted p values, and
  the adjustment method.

- `p.signif`, `p.adj.signif`: the significance symbols.

- `status`: `"computed"`, `"failed"` if the test gave an error, or
  `"skipped"` if a group given in `ref_group` or `comparisons` is not
  present in the panel.

- `notes`: the reason for `"failed"` or `"skipped"`, warnings of the
  test function, and other notes, e.g. values without a complete pair in
  paired tests.

`table = "groups"` has the columns:

- `group`: the group.

- `n`: the number of values in the group.

- `letters`: the compact letters of
  [`add_test_letters()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_letters.md),
  otherwise `NA`.

`table = "omnibus"` has the columns:

- `method`: the test as reported by R, e.g.
  `"One-way analysis of means"`.

- `statistic_name`, `statistic`, `df1`, `df2`: the test statistic and
  its degrees of freedom. `df2` is `NA` for the Kruskal-Wallis test.

- `p`: the p value.

- `status`: `"computed"`, `"failed"`, or `"skipped"` if fewer than two
  groups have values.

- `notes`: the reason for `"failed"` or `"skipped"`, and warnings of the
  test function.

If there are no results, the tibble has these columns and no rows.

## Details

After
[`split_plot()`](https://jbengler.github.io/tidyplots/dev/reference/split_plot.md)
splits a plot across several pages, `get_stats()` is not available. Use
it on the plot before
[`split_plot()`](https://jbengler.github.io/tidyplots/dev/reference/split_plot.md),
or reduce the number of panels so that they fit on one page.

## Examples

``` r
p <- study |>
  tidyplot(x = dose, y = score, color = group) |>
  add_mean_dash() |>
  add_test_pvalue(p_adjust_method = "holm")

get_stats(p)
#> # A tibble: 2 × 18
#>    test facet axis_group group1  group2       n1    n2 method     statistic_name
#>   <int> <chr> <chr>      <chr>   <chr>     <int> <int> <chr>      <chr>         
#> 1     1 NA    high       placebo treatment     5     5 Welch Two… t             
#> 2     1 NA    low        placebo treatment     5     5 Welch Two… t             
#> # ℹ 9 more variables: statistic <dbl>, df <dbl>, p <dbl>, p.adj <dbl>,
#> #   p.adjust.method <chr>, p.signif <chr>, p.adj.signif <chr>, status <chr>,
#> #   notes <chr>
get_stats(p, table = "groups")
#> # A tibble: 4 × 6
#>    test facet axis_group group         n letters
#>   <int> <chr> <chr>      <chr>     <int> <chr>  
#> 1     1 NA    high       placebo       5 NA     
#> 2     1 NA    high       treatment     5 NA     
#> 3     1 NA    low        placebo       5 NA     
#> 4     1 NA    low        treatment     5 NA     
```
