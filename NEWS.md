# tidyplots (development version)

tidyplots now computes statistical tests itself instead of using ggpubr. This brings post-hoc tests, omnibus tests, letters, and access to the full results. The new article "Validating statistics" shows how the results are verified.

## Breaking changes

### Statistical tests

These changes affect `add_test_pvalue()` and `add_test_asterisks()`:

* Tests now always use the original values. Before, axis transformations such as `log10` could affect the p values.
* `method` now supports `"t_test"`, `"wilcox_test"`, `"tukey_hsd"`, `"games_howell"`, and `"dunn_test"`. For other tests, compute the p values yourself and add them with the new `add_test_pvalue_manual()`.
* `ref_group` and `comparisons` take group names, e.g. `ref_group = "A"`. Positions such as `ref_group = 1` give an error that shows the name to use.
* `label` was removed. Use `accuracy` to set the precision of p values, or `add_test_pvalue_manual()` for custom labels.
* Wrong settings, such as unknown groups or misspelled arguments in `method_args`, are now errors.
* Argument names use underscores, e.g. `p_adjust_method` and `hide_ns`. Three have new names: `label.size` (in mm) is now `fontsize` (in points), `symnum.args` is now `signif_symbols`, a named vector such as `c("*" = 0.05, "ns" = 1)`, and `bracket.nudge.y` is now `bracket_nudge`. The old names still work with a warning.

All `add_test_*()` functions and `get_stats()` are marked as experimental in this release, as the code behind them is new. Their arguments may still change.

### Other changes

* `add_heatmap()` with `scale = "row"` or `scale = "column"` now centers the colors at a z score of 0, also after `adjust_colors()`. Before, the middle color was at the middle of the data range. To restore this, add `adjust_colors(c("blue", "white", "red"), rescaler = scales::rescale)`.
* The argument `unit` of `tidyplot()`, `adjust_size()`, and `tidyplots_options()` is now `units`, as in `save_plot()`. The old name still works with a warning.

## Improvements

### Statistical tests

* `add_test_pvalue()` and `add_test_asterisks()` support three post-hoc tests: Tukey's HSD (`"tukey_hsd"`), Games-Howell (`"games_howell"`), and Dunn's test (`"dunn_test"`).
* New `add_test_omnibus()` adds the result of a Welch ANOVA (default), classic ANOVA, or Kruskal-Wallis test (#53).
* New `add_test_letters()` adds letters above the groups. Groups that share a letter are not significantly different. The default is the Games-Howell test (#76).
* New `get_stats()` returns the full results of all tests in a plot.
* New `add_test_pvalue_manual()` and `add_test_asterisks_manual()` add p values that you computed yourself.
* Tests now work in horizontal plots, and follow later changes such as reordered groups.
* Paired tests match values by the ID in `paired_by` and leave out incomplete pairs.
* Comparisons that cannot be computed now give a warning instead of silently removing all brackets.

### Other improvements

* New `normalize_x()`, `normalize_y()`, and `normalize_color()` for normalizing continuous values relative to reference rows, e.g. as fold change, baseline subtraction, or scaling between two references.
* New `add_x_axis_row()` adds rows with additional information below the x axis, such as `+` and `-` for a treatment, or its dose. The rows show a variable, or a condition such as `group == "treatment"`.
* Plotmath expressions can now be used within plain text, e.g. `"TNF$alpha$ level"`. Before, the whole text had to be one expression, e.g. `"$TNF*alpha~level$"`, which still works. Dollar signs as in `"$5 to $10"` stay as they are, and `"\\$"` is always a plain dollar sign.
* The titles of the subplots in `split_plot()` now support plotmath expressions, as axes and legends do. Before, the text was shown with the `$` signs.
* `rename_x_axis_levels()`, `rename_y_axis_levels()`, and `rename_color_levels()` now also accept a function, e.g. `rename_x_axis_levels(toupper)`.
* New `remove_clipping()` for disabling plot area clipping.
* `add_mean_bar()`, `add_median_bar()`, `add_sum_bar()`, and `add_count_bar()` gain a `radius` argument for rounded corners, in mm.
* `add_mean_area()`, `add_median_area()`, `add_sum_area()`, and `add_count_area()` gain a `gradient_alpha` argument for a color gradient that fades towards the axis. Areas with a gradient get a `linewidth` of `0.25`.
* tidyplots no longer depends on Hmisc, so that about 30 fewer packages need to be installed. The results of `add_ci95_errorbar()` and `add_ci95_ribbon()` do not change (@lhdjung, #173).
* tidyplots no longer depends on htmltools.
* `add_data_points_jitter()`, `add_data_labels()` and `add_data_labels_repel()` now expose the `seed` parameter.
* Loading tidyplots now shows how to cite it in publications.

## Bug fixes

* Setting only one axis limit, e.g. `limits = c(0, NA)`, no longer removes the padding on the other side (#19).
* Negative bars and areas no longer touch the edge of the plot (@M-Colley, #178, #180).
* Color saturation now persists across multiple `adjust_colors()` calls (#171).
* `adjust_legend_title()` now works across all mapped aesthetics (#163).
* Axis transformations set via `adjust_x_axis()` and `adjust_y_axis()` now persist when layers are added or axes are adjusted again.
* Axis titles, `breaks`, and `cut_short_scale` set via `adjust_x_axis()` and `adjust_y_axis()` now persist in the same way. Before, layers added later could reset the breaks but keep the `labels`, which were then shown at the wrong values (@M-Colley, #181).
* `save_plot()` no longer opens a stray graphics device (or writes `Rplots.pdf`) when measuring the plot size.
* `sort_x_axis_levels()` and friends now sort by the statistic of the most recent summary layer, e.g. by mean after `add_sem_errorbar()` and by sum for stacked bars and areas. Before, the statistic was guessed from function names and often fell back to the median.
* `add_heatmap()` with `scale = "row"` or `scale = "column"` now ignores missing values. Before, a single missing value removed the colors of the whole row or column (@M-Colley, #182).
* `rename_color_levels()` and friends now keep the named colors of all groups. Before, renaming `"A"` also affected the color of `"AB"` (@M-Colley, #183).
* `adjust_legend_title()` no longer moves the legend back to the right or shows a removed legend again (@M-Colley, #184).
* `add_data_points_jitter()` no longer ignores `jitter_width` and `jitter_height` when `dodge_width` is `0`. On two continuous axes, points are only jittered if one of the two is given (@M-Colley, #185).
* Plotmath expressions no longer cause an error if another label is missing. Text with several expressions, e.g. `"$a;b$"`, now gives an error instead of showing only the first one.
* tidyplots functions can now be called via `do.call()`.
* `add_line()` now connects the points along the discrete axis in horizontal plots, as `add_area()` does. Before, they were connected in the order of their values (@M-Colley, #186).
* `add_test_pvalue()` now also works without `library(tidyplots)`, e.g. as `tidyplots::add_test_pvalue()` (#160).

# tidyplots 0.4.0

## Breaking changes

* `split_plot()` is now powered by the ggplot2 faceting functions `ggplot2::facet_wrap()` and `ggplot2::facet_grid()`, 
thereby replacing `patchwork::wrap_plots()`. While this improves consistency and solves glitches in figure legends, 
it will eventually break code that relies on patchwork syntax (#95, #141).
* In `add_violin()`, `trim = TRUE` is now the default. This improves accuracy when plotting small sample sizes and 
aligns the behavior with `ggplot2::geom_violin()` (#151).

## Bug fixes

* Avoid rounding errors of _p_ values in `add_test_pvalue()` (#142).

## Improvements

* `split_plot()` gains the parameters `rows` and `cols` allowing to split the plot by two variables. 
This functionality is powered by `ggplot2::facet_grid()`.
* `split_plot()` gains the parameter `axis.titles` allowing to draw a `"single"` axis title, `"all"` axis titles, or just those on the layout `"margins"`.
* `adjust_size()` gains the parameters `overall_width` and `overall_height` to set the dimensions of the entire multiplot layout generated with `split_plot()`. 
In contrast, the existing `width` and `height` parameters determine the size of each individual plot within the layout.
* `tidyplot()` gains the parameters `paper` and `ink` allowing to choose a color for the background (`paper`) and the 
foreground elements like text and lines (`ink`). This allows for global color customization, such as enabling dark-mode plots.
* `tidyplots_options()` gains the parameters `paper` and `ink` allowing to set these parameters once for all tidyplots in the active R session.
* The `labels` parameter of `adjust_*_axis()` now survives repeated calls changing the same scale (#136).
* Fixed `add_data_points()` does now respect constant `color` when `white_border = TRUE` (#115).
* Prepare for deprecation of `%+%` and `geom_label(label.size = NA)`.

# tidyplots 0.3.1

## Breaking changes

* Removed the parameters `widths` and `heights` from `split_plot()`. Use 
`adjust_size()` before `split_plot()` instead.
* Removed the function `format_number()`, which is available from the scales packages.
* Functions to rename, reorder, sort and reverse the levels of variables mapped to x, y, and color 
now have the suffix `_levels()` instead of `_lables()`. For example, `rename_x_axis_levels()` (#113).

## Improvements

* New parameter `paired_by` in `add_test_pvalue()` and `add_test_asterisks()` 
enables paired comparisons.
* New parameter `comparisons` in `add_test_pvalue()` and `add_test_asterisks()` 
enables selected comparisons (#82).
* New parameter `my_style` in `tidyplot()` for providing a styling function (#85).
* Support for global `tidyplots_options()` affecting all tidyplots in the current session. 
Supported options include `width`, `height`, `unit`, `dodge_width`, and `my_style` (#84, #85).
* `add_annotation_text()` now supports colored text (#86).
* Support for axis `limits` when the axis is of type `date`, `time`, or `datetime` (#97, #99).
* A default jitter seed in `add_data_points_jitter()`, `add_data_labels()` and `add_data_labels_repel()` 
now facilitates the alignment of jittered labels and points (#104).
* Fixed `add_histogram()` now respects the `color` parameter (#106).
* New dataset `pca` containing a principle component analysis.
* New `add_ellipse()` function (#52).

# tidyplots 0.2.2

This is a patch release mainly focusing on preparing tidyplots for the upcoming release of ggplot2 3.6.0.

## Breaking changes

* Hard deprecation of `as_tidyplot()`. Converting a ggplot to a tidyplot probably never was a good idea.

## Improvements

* Support ordered factors provided to color (#75)
* Prepare tidyplots for upcoming ggplot2 3.6.0 release (#60)
* Switch from the magrittr pipe `%>%` to the base R pipe `|>` in both the documentation and code (#55, #56)
* More meaningful error for invalid plotmath expressions.
* Update documentation (@mthulin, #62)

# tidyplots 0.2.1

## Breaking changes

* The `energy` dataset has been updated to contain the correct energy values in TWh. The variable `power` has been renamed to `energy`. This change will affect all code that uses the `energy` dataset.

## Bug fixes

* The `limits` parameter of `adjust_x_axis()` and `adjust_y_axis()` had no effect when combined with `add_count_*()` (#41).

## Improvements

* New color scheme `colors_discrete_rainbow` (@electrolars, #35).
* `save_plot()` gains `view_plot` argument to control whether to view the plot on screen after saving (#40).
* New `add_annotation_text()`, `add_annotation_rectangle()`, `add_annotation_segment()` for including annotation at specific coordinates (#38).

# tidyplots 0.2.0

## Bug fixes

* The standard deviation (SD) in `add_sd_errorbar()` and `add_sd_ribbon()` is now shown as
one time SD, not 2 times SD as before. Thanks to @awata25 for spotting this (#25).

## Improvements

* Improved documentation (#6).
* The default `dodge_width` is now determined by a heuristic (#13).
* Tidyplots now requires ggplot2 (>= 3.5.0) (#16).
* The minimal themes `theme_minimal_*()` now have axis ticks.
* New color scheme `colors_discrete_alger` suggested by @loukesio (#18).
* New function `adjust_theme_details()` (#23)
* New arguments `fontsize`, `family`, `face`, and `color` in 
`adjust_title()`, `adjust_caption()`, `adjust_x_axis_title()`,  `adjust_y_axis_title()`, 
and `adjust_legend_title()` for more detailed control over fonts (#24).

# tidyplots 0.1.2

* Initial CRAN release
* New S3 class `tidycolor` for color schemes. The print method of `tidycolor` sends a html preview of the color scheme to the RStudio viewer panel.
* New `new_color_scheme()` to create custom color schemes.
* New build-in color schemes using the prefix `colors_discrete_`, `colors_continuous_` and `colors_diverging_`. 
* `adjust_colors()` now also works with too few or too many provided colors.
* New function factory behind `adjust_x_axis()` and `adjust_y_axis()`
* Updated README and documentation.

# tidyplots 0.0.2

* The package is still in early development. Expect user-facing and breaking changes.
* Renaming functions to improve consistency.

# tidyplots 0.0.1

* The package is still in early development. Expect user-facing and breaking changes.
* Initial release.
