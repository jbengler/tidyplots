# Validating statistics

tidyplots computes statistical tests itself and draws the results into
the plot. This article lets you check both: first, that the p values are
correct, and second, that they appear at the right place in the plot.
All results are computed when this page is built. If a p value differed
from its reference, the page could not be published.

## Are the p values correct?

Every test is compared with an independent reference: the corresponding
function in base R, or the rstatix package for tests that base R does
not offer.

To make it a realistic challenge, we use the `study` dataset with one
missing value, so that the groups differ in size, and with tied values.

``` r

library(tidyplots)

messy_study <- study
messy_study$score[3] <- NA
messy_study$score[7] <- messy_study$score[8]
```

The table shows the first p value of each test, side by side with its
reference. The last column gives the number of p values that were
compared, all of which agree.

| Test | Groups | tidyplots | Reference | Computed with | p values compared |
|:---|:---|---:|---:|:---|---:|
| Welch’s t test | A vs. B | 0.0007403 | 0.0007403 | [`t.test()`](https://rdrr.io/r/stats/t.test.html) | 6 |
| Student’s t test | A vs. B | 0.0008403 | 0.0008403 | [`t.test()`](https://rdrr.io/r/stats/t.test.html) | 6 |
| Paired t test | A vs. C | 0.003974 | 0.003974 | [`t.test()`](https://rdrr.io/r/stats/t.test.html) | 2 |
| Wilcoxon rank-sum test | A vs. B | 0.01587 | 0.01587 | [`wilcox.test()`](https://rdrr.io/r/stats/wilcox.test.html) | 6 |
| Wilcoxon signed-rank test | A vs. C | 0.125 | 0.125 | [`wilcox.test()`](https://rdrr.io/r/stats/wilcox.test.html) | 2 |
| Welch’s t test, Holm-adjusted | A vs. B | 0.002961 | 0.002961 | [`p.adjust()`](https://rdrr.io/r/stats/p.adjust.html) | 6 |
| Welch’s t test, Benjamini-Hochberg-adjusted | A vs. B | 0.001481 | 0.001481 | [`p.adjust()`](https://rdrr.io/r/stats/p.adjust.html) | 6 |
| Tukey’s HSD | A vs. B | 0.2399 | 0.2399 | [`TukeyHSD()`](https://rdrr.io/r/stats/TukeyHSD.html) | 6 |
| Games-Howell test | A vs. B | 0.003103 | 0.003103 | [`rstatix::games_howell_test()`](https://rpkgs.datanovia.com/rstatix/reference/games_howell_test.html) | 6 |
| Dunn’s test | A vs. B | 0.2326 | 0.2326 | [`rstatix::dunn_test()`](https://rpkgs.datanovia.com/rstatix/reference/dunn_test.html) | 6 |
| One-way ANOVA | all groups | 7.676e-06 | 7.676e-06 | [`anova()`](https://rdrr.io/r/stats/anova.html) | 1 |
| Welch ANOVA | all groups | 1.468e-06 | 1.468e-06 | [`oneway.test()`](https://rdrr.io/r/stats/oneway.test.html) | 1 |
| Kruskal-Wallis test | all groups | 0.0008399 | 0.0008399 | [`kruskal.test()`](https://rdrr.io/r/stats/kruskal.test.html) | 1 |

## Are they shown at the right place?

A correct p value above the wrong groups would be misleading. Each plot
below comes with a table that was computed **without tidyplots**,
directly from the data. The column *Expected* says what you should find
in the plot.

### Comparisons with a control group

``` r

control <-
  study |>
  tidyplot(x = treatment, y = score) |>
  add_mean_dash() |>
  add_data_points() |>
  add_test_pvalue(ref_group = "A", hide_info = TRUE)
```

![](Validating-statistics_files/figure-html/unnamed-chunk-7-1.png)

| Groups  | p value   | Expected  |
|:--------|:----------|:----------|
| A vs. B | 0.005144  | 0.0051    |
| A vs. C | 0.003265  | 0.0033    |
| A vs. D | 4.361e-08 | \< 0.0001 |

### Horizontal plots

The same comparisons, with the groups on the y axis.

``` r

horizontal <-
  study |>
  tidyplot(x = score, y = treatment) |>
  add_mean_dash() |>
  add_data_points() |>
  add_test_pvalue(ref_group = "A", hide_info = TRUE)
```

![](Validating-statistics_files/figure-html/unnamed-chunk-10-1.png)

| Groups  | p value   | Expected  |
|:--------|:----------|:----------|
| A vs. B | 0.005144  | 0.0051    |
| A vs. C | 0.003265  | 0.0033    |
| A vs. D | 4.361e-08 | \< 0.0001 |

### Hiding non-significant comparisons

Here, we use Tukey’s HSD, and hide what is not significant.

``` r

hidden <-
  study |>
  tidyplot(x = treatment, y = score) |>
  add_mean_dash() |>
  add_data_points() |>
  add_test_pvalue(method = "tukey_hsd", hide_ns = TRUE, hide_info = TRUE)
```

![](Validating-statistics_files/figure-html/unnamed-chunk-13-1.png)

| Groups  | p value   | Expected  |
|:--------|:----------|:----------|
| A vs. B | 0.2706    | not shown |
| A vs. C | 1.917e-06 | \< 0.0001 |
| A vs. D | 0.001824  | 0.0018    |
| B vs. C | 4.745e-05 | \< 0.0001 |
| B vs. D | 0.07905   | not shown |
| C vs. D | 0.007996  | 0.0080    |

### Color groups with a missing group

Missing groups are where brackets could most easily end up in the wrong
place. In this dataset, the *low* dose was not measured on *day 1*.

``` r

set.seed(1)
response <- expand.grid(
  replicate = 1:5,
  day = c("day 1", "day 2"),
  dose = c("high", "low", "none"),
  sex = c("female", "male")
)
response$value <- 10 +
  c(high = 3, low = 1.5, none = 0)[as.character(response$dose)] +
  rnorm(nrow(response))
response <- subset(response, !(day == "day 1" & dose == "low"))
```

``` r

females <- subset(response, sex == "female")
color_groups <-
  females |>
  tidyplot(x = day, y = value, color = dose) |>
  add_mean_dash() |>
  add_data_points() |>
  add_test_asterisks(p_adjust_method = "holm", hide_ns = FALSE, hide_info = TRUE)
```

![](Validating-statistics_files/figure-html/unnamed-chunk-17-1.png)

| Within | Groups        | p value   | Expected |
|:-------|:--------------|:----------|:---------|
| day 1  | high vs. none | 0.004924  | \*\*     |
| day 2  | high vs. low  | 0.01414   | \*       |
| day 2  | high vs. none | 0.0001745 | \*\*\*   |
| day 2  | low vs. none  | 0.001514  | \*\*     |

### Multiple panels

In plots with multiple panels, each panel is tested and adjusted on its
own.

``` r

panels <-
  response |>
  tidyplot(x = dose, y = value) |>
  add_mean_dash() |>
  add_data_points() |>
  add_test_pvalue(p_adjust_method = "holm", step_increase = 0.2, hide_info = TRUE) |>
  adjust_size(width = 35, height = 40) |>
  split_plot(rows = sex, cols = day)
```

![](Validating-statistics_files/figure-html/unnamed-chunk-20-1.png)

| Within        | Groups        | p value   | Expected |
|:--------------|:--------------|:----------|:---------|
| female, day 1 | high vs. none | 0.002462  | 0.0025   |
| female, day 2 | high vs. low  | 0.01414   | 0.0141   |
| female, day 2 | high vs. none | 0.0001309 | 0.0001   |
| female, day 2 | low vs. none  | 0.001009  | 0.0010   |
| male, day 1   | high vs. none | 0.001498  | 0.0015   |
| male, day 2   | high vs. low  | 0.01836   | 0.0184   |
| male, day 2   | high vs. none | 0.005698  | 0.0057   |
| male, day 2   | low vs. none  | 0.03872   | 0.0387   |

### Compact letters

Groups that share a letter are not significantly different. The table
lists all comparisons with the Games-Howell test. The label at the top
is a Welch ANOVA.

``` r

letters_plot <-
  study |>
  tidyplot(x = treatment, y = score) |>
  add_mean_dash() |>
  add_data_points() |>
  add_test_letters(hide_info = TRUE) |>
  add_test_omnibus()
```

![](Validating-statistics_files/figure-html/unnamed-chunk-23-1.png)

| Groups  | p value   | Expected         |
|:--------|:----------|:-----------------|
| A vs. B | 0.01934   | no shared letter |
| A vs. C | 0.01131   | no shared letter |
| A vs. D | 1.755e-07 | no shared letter |
| B vs. C | 0.02516   | no shared letter |
| B vs. D | 0.004449  | no shared letter |
| C vs. D | 0.1468    | share a letter   |

Expected Welch ANOVA: p \< 0.0001

## Good to know

- **Wilcoxon test with ties:** For small samples with tied values, R
  computes exact p values since version 4.6.0, and approximate ones
  before. The results of tidyplots therefore depend on your version of
  R.
- **Automatic tests:** Beyond this page, the tests of the tidyplots
  package check these and many more combinations of plots and tests
  whenever the code changes.
- **Your own data:** Use
  [`get_stats()`](https://jbengler.github.io/tidyplots/dev/reference/get_stats.md)
  to get the full results behind the statistics in any tidyplot,
  including group sizes, test statistics, and the exact p values.

This page was built with R version 4.6.2 (2026-10-29), tidyplots
0.4.0.9000, and rstatix 1.1.0.
