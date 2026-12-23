# tidyplots (development version)

## Breaking changes

* The arguments of the `add_test_*()` functions use underscores instead of dots, as other tidyplots functions: `p_adjust_method`, `p_adjust_by`, `ref_group`, `hide_ns`, `method_args`, `step_increase`, `bracket_nudge` (was `bracket.nudge.y`), and `tip_length`. `label.size` is now `fontsize`, in points as in `add_mean_value()`, and `symnum.args` is now `signif_symbols`, a named vector such as `c("***" = 0.001, "**" = 0.01, "*" = 0.05, "ns" = 1)`, so that symbols and limits cannot get out of sync. The names of tidyplots 0.4.0 still work with a deprecation warning. `linewidth` and `tip_length` of the brackets are now explicit arguments.
* The argument `unit` of `tidyplot()`, `adjust_size()`, and `tidyplots_options()` is now `units`, as in `save_plot()`. The old name still works with a deprecation warning.
* `add_test_pvalue()`, `add_test_asterisks()`, `add_test_letters()`, `add_test_omnibus()`, `get_stats()`, `add_test_pvalue_manual()`, and `add_test_asterisks_manual()` are experimental: they use the new statistics engine of tidyplots described below, and their arguments and results may still change.
* tidyplots no longer depends on ggpubr. `add_test_pvalue()` and `add_test_asterisks()` now compute the tests themselves with `stats::t.test()` and `stats::wilcox.test()`. Supported methods are `"t_test"`, `"wilcox_test"`, and the post-hoc tests `"tukey_hsd"`, `"games_howell"`, and `"dunn_test"`, see below. Other methods, such as `"sign_test"` or `"emmeans_test"`, give an error; compute these statistics yourself and add them with `add_test_pvalue_manual()`.
* Arguments in `...` of the `add_test_*()` functions are passed on to `ggplot2::layer()` instead of ggpubr, e.g. the drawing arguments `linetype`, `alpha`, `family`, and `fontface`. Unknown arguments are ignored with a warning. Use `fontsize` for the size of the labels and `linewidth` for the brackets.
* The settings of `add_test_pvalue()` and `add_test_asterisks()` are checked when the test is added. Unknown `method_args` (e.g. a misspelled `var.equal`), groups in `ref_group` or `comparisons` that are not in the data, and invalid `hide_ns`, `signif_symbols`, or `label` are errors. `ref_group` and `comparisons` can no longer be combined.
* `ref_group` and `comparisons` of `add_test_pvalue()` and `add_test_asterisks()` take group names only, e.g. `ref_group = "A"` or `comparisons = list(c("A", "C"))`. Group positions such as `ref_group = 1` are no longer supported, because they silently referred to other groups after the levels were reordered or sorted. They give an error that shows the names to use instead. Numbers are read as group names, e.g. for a variable with the levels 1, 2, and 5. Names follow later reordering; after renaming levels, use the new names.
* The `label` argument of `add_test_pvalue()` and `add_test_asterisks()` with glue templates was removed. `add_test_pvalue()` shows the adjusted p values, with the precision set by the new argument `accuracy`, e.g. `accuracy = 0.001`. `add_test_asterisks()` shows their significance symbols. For other labels, get the results with `get_stats()`, add a column with the labels, and use `add_test_pvalue_manual()`.
* `add_test_pvalue()` and `add_test_asterisks()` test the values as they are in the data. Axis transformations (e.g. `log10`) and axis limits change only what is shown, not what is tested.
* `add_ellipse()` with the default `type = "t"` requires the MASS package, which is now listed in Suggests. Previously, it was installed as a dependency of ggpubr.

## Improvements

* `add_test_pvalue()` and `add_test_asterisks()` support the post-hoc tests `"tukey_hsd"` (Tukey's HSD), `"games_howell"` (Games-Howell test), and `"dunn_test"` (Dunn's test). They use all groups compared together, i.e. all groups of a panel, or all color groups within a group of the discrete axis, and are verified against `stats::TukeyHSD()` and rstatix. The p values of Tukey's HSD and Games-Howell are adjusted by the test itself, so `p_adjust_method` must be `"none"` for them.
* New `add_test_letters()` adds a compact letter display above each group: groups that share a letter are not significantly different. The letters summarize all pairwise comparisons of the groups compared together, by default with Tukey's HSD, and are computed with the insert-absorb algorithm (Piepho 2004). They are returned by `get_stats(table = "groups")`. A shared letter means that a difference could not be shown, not that the groups are equal.
* New `add_test_omnibus()` adds an overall test of all groups compared together: a one-way ANOVA (`"anova"`), Welch ANOVA (`"welch_anova"`), or Kruskal-Wallis test (`"kruskal_wallis"`). Its result is shown at the top of each panel, or above each group of the discrete axis when color groups are compared, and returned by `get_stats(table = "omnibus")`. It can be combined with the pairwise comparisons of `add_test_pvalue()`, `add_test_asterisks()`, or `add_test_letters()`, regardless of the order in which they are added.
* New `get_stats()` returns the full results of all statistical comparisons in a plot: groups, n, the test as reported by R, test statistic, degrees of freedom, exact and adjusted p values, and significance, per panel. Comparisons that are hidden by `hide_ns`, failed, or were skipped because a requested group is not present in a panel are included, with the reason. `get_stats(table = "groups")` returns the number of values of each group compared. Without results, `get_stats()` returns a tibble with all columns and no rows.
* Statistical comparisons are computed separately for each panel on the final plot data, so they reflect later changes such as renaming or reordering levels. Comparisons that cannot be computed give a warning instead of silently dropping all brackets, and so do plots where no comparison is possible.
* `add_test_pvalue()`, `add_test_asterisks()`, and their `_manual()` variants now also work in horizontal plots with a discrete y axis and a continuous x axis, e.g. `tidyplot(x = score, y = treatment)`. The `_manual()` variants gain the argument `orientation`.
* New `normalize_x()`, `normalize_y()`, and `normalize_color()` for normalizing continuous values relative to reference rows, e.g. as fold change, baseline subtraction, or scaling between two references.
* New `remove_clipping()` for disabling plot area clipping.
* New `add_test_pvalue_manual()` and `add_test_asterisks_manual()` for adding pre-computed statistical comparisons. `label` is the name of a column of `data` and has no default, so that the column shown, e.g. `"p"` or `"p.adj"`, is a deliberate choice; numeric columns are formatted with the argument `accuracy`.
* tidyplots no longer depends on Hmisc, so that about 30 fewer packages need to be installed. The results of `add_ci95_errorbar()` and `add_ci95_ribbon()` do not change (@lhdjung, #173).
* `add_data_points_jitter()`, `add_data_labels()` and `add_data_labels_repel()` now expose the `seed` parameter.

## Bug fixes

* Setting only one axis limit, e.g. `limits = c(0, NA)`, no longer removes the padding on the other side (#19).
* Negative bars and areas no longer touch the edge of the plot (@M-Colley, #178, #180).
* Color saturation now persists across multiple `adjust_colors()` calls (#171).
* `adjust_legend_title()` now works across all mapped aesthetics (#163).
* Axis transformations set via `adjust_x_axis()` and `adjust_y_axis()` now persist when layers are added or axes are adjusted again.
* `save_plot()` no longer opens a stray graphics device (or writes `Rplots.pdf`) when measuring the plot size.
* `sort_x_axis_levels()` and friends now sort by the statistic of the most recent summary layer, e.g. by mean after `add_sem_errorbar()` and by sum for stacked bars and areas. Before, the statistic was guessed from function names and often fell back to the median.
* tidyplots functions can now be called via `do.call()`.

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
