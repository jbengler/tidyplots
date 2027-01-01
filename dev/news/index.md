# Changelog

## tidyplots (development version)

tidyplots now computes statistical tests itself instead of using ggpubr.
This brings post-hoc tests, omnibus tests, letters, and access to the
full results. The new article “Validating statistics” shows how the
results are verified.

### Breaking changes

#### Statistical tests

These changes affect
[`add_test_pvalue()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md)
and
[`add_test_asterisks()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md):

- Tests now always use the original values. Before, axis transformations
  such as `log10` could affect the p values.
- `method` now supports `"t_test"`, `"wilcox_test"`, `"tukey_hsd"`,
  `"games_howell"`, and `"dunn_test"`. For other tests, compute the p
  values yourself and add them with the new
  [`add_test_pvalue_manual()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue_manual.md).
- `ref_group` and `comparisons` take group names,
  e.g. `ref_group = "A"`. Positions such as `ref_group = 1` give an
  error that shows the name to use.
- `label` was removed. Use `accuracy` to set the precision of p values,
  or
  [`add_test_pvalue_manual()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue_manual.md)
  for custom labels.
- Wrong settings, such as unknown groups or misspelled arguments in
  `method_args`, are now errors.
- Argument names use underscores, e.g. `p_adjust_method` and `hide_ns`.
  Three have new names: `label.size` (in mm) is now `fontsize` (in
  points), `symnum.args` is now `signif_symbols`, a named vector such as
  `c("*" = 0.05, "ns" = 1)`, and `bracket.nudge.y` is now
  `bracket_nudge`. The old names still work with a warning.

All `add_test_*()` functions and
[`get_stats()`](https://jbengler.github.io/tidyplots/dev/reference/get_stats.md)
are marked as experimental in this release, as the code behind them is
new. Their arguments may still change.

#### Other changes

- [`add_heatmap()`](https://jbengler.github.io/tidyplots/dev/reference/add_heatmap.md)
  with `scale = "row"` or `scale = "column"` now centers the colors at a
  z score of 0, also after
  [`adjust_colors()`](https://jbengler.github.io/tidyplots/dev/reference/adjust_colors.md).
  Before, the middle color was at the middle of the data range. To
  restore this, add
  `adjust_colors(c("blue", "white", "red"), rescaler = scales::rescale)`.
- The argument `unit` of
  [`tidyplot()`](https://jbengler.github.io/tidyplots/dev/reference/tidyplot.md),
  [`adjust_size()`](https://jbengler.github.io/tidyplots/dev/reference/adjust_size.md),
  and
  [`tidyplots_options()`](https://jbengler.github.io/tidyplots/dev/reference/tidyplots_options.md)
  is now `units`, as in
  [`save_plot()`](https://jbengler.github.io/tidyplots/dev/reference/save_plot.md).
  The old name still works with a warning.

### Improvements

#### Statistical tests

- [`add_test_pvalue()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md)
  and
  [`add_test_asterisks()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md)
  support three post-hoc tests: Tukey’s HSD (`"tukey_hsd"`),
  Games-Howell (`"games_howell"`), and Dunn’s test (`"dunn_test"`).
- New
  [`add_test_omnibus()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_omnibus.md)
  adds the result of a Welch ANOVA (default), classic ANOVA, or
  Kruskal-Wallis test
  ([\#53](https://github.com/jbengler/tidyplots/issues/53)).
- New
  [`add_test_letters()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_letters.md)
  adds letters above the groups. Groups that share a letter are not
  significantly different. The default is the Games-Howell test
  ([\#76](https://github.com/jbengler/tidyplots/issues/76)).
- New
  [`get_stats()`](https://jbengler.github.io/tidyplots/dev/reference/get_stats.md)
  returns the full results of all tests in a plot.
- New
  [`add_test_pvalue_manual()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue_manual.md)
  and
  [`add_test_asterisks_manual()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue_manual.md)
  add p values that you computed yourself.
- Tests now work in horizontal plots, and follow later changes such as
  reordered groups.
- Paired tests match values by the ID in `paired_by` and leave out
  incomplete pairs.
- Comparisons that cannot be computed now give a warning instead of
  silently removing all brackets.

#### Other improvements

- New
  [`normalize_x()`](https://jbengler.github.io/tidyplots/dev/reference/normalize_y.md),
  [`normalize_y()`](https://jbengler.github.io/tidyplots/dev/reference/normalize_y.md),
  and
  [`normalize_color()`](https://jbengler.github.io/tidyplots/dev/reference/normalize_y.md)
  for normalizing continuous values relative to reference rows, e.g. as
  fold change, baseline subtraction, or scaling between two references.
- New
  [`add_x_axis_row()`](https://jbengler.github.io/tidyplots/dev/reference/add_x_axis_row.md)
  adds rows with additional information below the x axis, such as `+`
  and `-` for a treatment, or its dose. The rows show a variable, or a
  condition such as `group == "treatment"`.
- Plotmath expressions can now be used within plain text,
  e.g. `"TNF$alpha$ level"`. Before, the whole text had to be one
  expression, e.g. `"$TNF*alpha~level$"`, which still works. Dollar
  signs as in `"$5 to $10"` stay as they are, and `"\\$"` is always a
  plain dollar sign.
- The titles of the subplots in
  [`split_plot()`](https://jbengler.github.io/tidyplots/dev/reference/split_plot.md)
  now support plotmath expressions, as axes and legends do. Before, the
  text was shown with the `$` signs.
- [`rename_x_axis_levels()`](https://jbengler.github.io/tidyplots/dev/reference/rename_x_axis_levels.md),
  [`rename_y_axis_levels()`](https://jbengler.github.io/tidyplots/dev/reference/rename_x_axis_levels.md),
  and
  [`rename_color_levels()`](https://jbengler.github.io/tidyplots/dev/reference/rename_x_axis_levels.md)
  now also accept a function, e.g. `rename_x_axis_levels(toupper)`.
- New
  [`remove_clipping()`](https://jbengler.github.io/tidyplots/dev/reference/remove_clipping.md)
  for disabling plot area clipping.
- [`add_mean_bar()`](https://jbengler.github.io/tidyplots/dev/reference/add_mean_bar.md),
  [`add_median_bar()`](https://jbengler.github.io/tidyplots/dev/reference/add_median_bar.md),
  [`add_sum_bar()`](https://jbengler.github.io/tidyplots/dev/reference/add_sum_bar.md),
  and
  [`add_count_bar()`](https://jbengler.github.io/tidyplots/dev/reference/add_count_bar.md)
  gain a `radius` argument for rounded corners, in mm.
- [`add_mean_area()`](https://jbengler.github.io/tidyplots/dev/reference/add_mean_bar.md),
  [`add_median_area()`](https://jbengler.github.io/tidyplots/dev/reference/add_median_bar.md),
  [`add_sum_area()`](https://jbengler.github.io/tidyplots/dev/reference/add_sum_bar.md),
  and
  [`add_count_area()`](https://jbengler.github.io/tidyplots/dev/reference/add_count_bar.md)
  gain a `gradient_alpha` argument for a color gradient that fades
  towards the axis. Areas with a gradient get a `linewidth` of `0.25`.
- tidyplots no longer depends on Hmisc, so that about 30 fewer packages
  need to be installed. The results of
  [`add_ci95_errorbar()`](https://jbengler.github.io/tidyplots/dev/reference/add_sem_errorbar.md)
  and
  [`add_ci95_ribbon()`](https://jbengler.github.io/tidyplots/dev/reference/add_sem_ribbon.md)
  do not change ([@lhdjung](https://github.com/lhdjung),
  [\#173](https://github.com/jbengler/tidyplots/issues/173)).
- tidyplots no longer depends on htmltools.
- [`add_data_points_jitter()`](https://jbengler.github.io/tidyplots/dev/reference/add_data_points.md),
  [`add_data_labels()`](https://jbengler.github.io/tidyplots/dev/reference/add_data_labels.md)
  and
  [`add_data_labels_repel()`](https://jbengler.github.io/tidyplots/dev/reference/add_data_labels.md)
  now expose the `seed` parameter.
- Loading tidyplots now shows how to cite it in publications.

### Bug fixes

- Setting only one axis limit, e.g. `limits = c(0, NA)`, no longer
  removes the padding on the other side
  ([\#19](https://github.com/jbengler/tidyplots/issues/19)).
- Negative bars and areas no longer touch the edge of the plot
  ([@M-Colley](https://github.com/M-Colley),
  [\#178](https://github.com/jbengler/tidyplots/issues/178),
  [\#180](https://github.com/jbengler/tidyplots/issues/180)).
- Color saturation now persists across multiple
  [`adjust_colors()`](https://jbengler.github.io/tidyplots/dev/reference/adjust_colors.md)
  calls ([\#171](https://github.com/jbengler/tidyplots/issues/171)).
- [`adjust_legend_title()`](https://jbengler.github.io/tidyplots/dev/reference/adjust_legend_title.md)
  now works across all mapped aesthetics
  ([\#163](https://github.com/jbengler/tidyplots/issues/163)).
- Axis transformations set via
  [`adjust_x_axis()`](https://jbengler.github.io/tidyplots/dev/reference/adjust_x_axis.md)
  and
  [`adjust_y_axis()`](https://jbengler.github.io/tidyplots/dev/reference/adjust_x_axis.md)
  now persist when layers are added or axes are adjusted again.
- Axis titles, `breaks`, and `cut_short_scale` set via
  [`adjust_x_axis()`](https://jbengler.github.io/tidyplots/dev/reference/adjust_x_axis.md)
  and
  [`adjust_y_axis()`](https://jbengler.github.io/tidyplots/dev/reference/adjust_x_axis.md)
  now persist in the same way. Before, layers added later could reset
  the breaks but keep the `labels`, which were then shown at the wrong
  values ([@M-Colley](https://github.com/M-Colley),
  [\#181](https://github.com/jbengler/tidyplots/issues/181)).
- [`save_plot()`](https://jbengler.github.io/tidyplots/dev/reference/save_plot.md)
  no longer opens a stray graphics device (or writes `Rplots.pdf`) when
  measuring the plot size.
- [`sort_x_axis_levels()`](https://jbengler.github.io/tidyplots/dev/reference/sort_x_axis_levels.md)
  and friends now sort by the statistic of the most recent summary
  layer, e.g. by mean after
  [`add_sem_errorbar()`](https://jbengler.github.io/tidyplots/dev/reference/add_sem_errorbar.md)
  and by sum for stacked bars and areas. Before, the statistic was
  guessed from function names and often fell back to the median.
- [`add_heatmap()`](https://jbengler.github.io/tidyplots/dev/reference/add_heatmap.md)
  with `scale = "row"` or `scale = "column"` now ignores missing values.
  Before, a single missing value removed the colors of the whole row or
  column ([@M-Colley](https://github.com/M-Colley),
  [\#182](https://github.com/jbengler/tidyplots/issues/182)).
- [`rename_color_levels()`](https://jbengler.github.io/tidyplots/dev/reference/rename_x_axis_levels.md)
  and friends now keep the named colors of all groups. Before, renaming
  `"A"` also affected the color of `"AB"`
  ([@M-Colley](https://github.com/M-Colley),
  [\#183](https://github.com/jbengler/tidyplots/issues/183)).
- [`adjust_legend_title()`](https://jbengler.github.io/tidyplots/dev/reference/adjust_legend_title.md)
  no longer moves the legend back to the right or shows a removed legend
  again ([@M-Colley](https://github.com/M-Colley),
  [\#184](https://github.com/jbengler/tidyplots/issues/184)).
- [`add_data_points_jitter()`](https://jbengler.github.io/tidyplots/dev/reference/add_data_points.md)
  no longer ignores `jitter_width` and `jitter_height` when
  `dodge_width` is `0`. On two continuous axes, points are only jittered
  if one of the two is given ([@M-Colley](https://github.com/M-Colley),
  [\#185](https://github.com/jbengler/tidyplots/issues/185)).
- Plotmath expressions no longer cause an error if another label is
  missing. Text with several expressions, e.g. `"$a;b$"`, now gives an
  error instead of showing only the first one.
- tidyplots functions can now be called via
  [`do.call()`](https://rdrr.io/r/base/do.call.html).
- [`add_line()`](https://jbengler.github.io/tidyplots/dev/reference/add_line.md)
  now connects the points along the discrete axis in horizontal plots,
  as
  [`add_area()`](https://jbengler.github.io/tidyplots/dev/reference/add_line.md)
  does. Before, they were connected in the order of their values
  ([@M-Colley](https://github.com/M-Colley),
  [\#186](https://github.com/jbengler/tidyplots/issues/186)).
- [`add_test_pvalue()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md)
  now also works without
  [`library(tidyplots)`](https://github.com/jbengler/tidyplots), e.g. as
  [`tidyplots::add_test_pvalue()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md)
  ([\#160](https://github.com/jbengler/tidyplots/issues/160)).

## tidyplots 0.4.0

CRAN release: 2026-01-08

### Breaking changes

- [`split_plot()`](https://jbengler.github.io/tidyplots/dev/reference/split_plot.md)
  is now powered by the ggplot2 faceting functions
  [`ggplot2::facet_wrap()`](https://ggplot2.tidyverse.org/reference/facet_wrap.html)
  and
  [`ggplot2::facet_grid()`](https://ggplot2.tidyverse.org/reference/facet_grid.html),
  thereby replacing `patchwork::wrap_plots()`. While this improves
  consistency and solves glitches in figure legends, it will eventually
  break code that relies on patchwork syntax
  ([\#95](https://github.com/jbengler/tidyplots/issues/95),
  [\#141](https://github.com/jbengler/tidyplots/issues/141)).
- In
  [`add_violin()`](https://jbengler.github.io/tidyplots/dev/reference/add_violin.md),
  `trim = TRUE` is now the default. This improves accuracy when plotting
  small sample sizes and aligns the behavior with
  [`ggplot2::geom_violin()`](https://ggplot2.tidyverse.org/reference/geom_violin.html)
  ([\#151](https://github.com/jbengler/tidyplots/issues/151)).

### Bug fixes

- Avoid rounding errors of *p* values in
  [`add_test_pvalue()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md)
  ([\#142](https://github.com/jbengler/tidyplots/issues/142)).

### Improvements

- [`split_plot()`](https://jbengler.github.io/tidyplots/dev/reference/split_plot.md)
  gains the parameters `rows` and `cols` allowing to split the plot by
  two variables. This functionality is powered by
  [`ggplot2::facet_grid()`](https://ggplot2.tidyverse.org/reference/facet_grid.html).
- [`split_plot()`](https://jbengler.github.io/tidyplots/dev/reference/split_plot.md)
  gains the parameter `axis.titles` allowing to draw a `"single"` axis
  title, `"all"` axis titles, or just those on the layout `"margins"`.
- [`adjust_size()`](https://jbengler.github.io/tidyplots/dev/reference/adjust_size.md)
  gains the parameters `overall_width` and `overall_height` to set the
  dimensions of the entire multiplot layout generated with
  [`split_plot()`](https://jbengler.github.io/tidyplots/dev/reference/split_plot.md).
  In contrast, the existing `width` and `height` parameters determine
  the size of each individual plot within the layout.
- [`tidyplot()`](https://jbengler.github.io/tidyplots/dev/reference/tidyplot.md)
  gains the parameters `paper` and `ink` allowing to choose a color for
  the background (`paper`) and the foreground elements like text and
  lines (`ink`). This allows for global color customization, such as
  enabling dark-mode plots.
- [`tidyplots_options()`](https://jbengler.github.io/tidyplots/dev/reference/tidyplots_options.md)
  gains the parameters `paper` and `ink` allowing to set these
  parameters once for all tidyplots in the active R session.
- The `labels` parameter of `adjust_*_axis()` now survives repeated
  calls changing the same scale
  ([\#136](https://github.com/jbengler/tidyplots/issues/136)).
- Fixed
  [`add_data_points()`](https://jbengler.github.io/tidyplots/dev/reference/add_data_points.md)
  does now respect constant `color` when `white_border = TRUE`
  ([\#115](https://github.com/jbengler/tidyplots/issues/115)).
- Prepare for deprecation of `%+%` and `geom_label(label.size = NA)`.

## tidyplots 0.3.1

CRAN release: 2025-07-02

### Breaking changes

- Removed the parameters `widths` and `heights` from
  [`split_plot()`](https://jbengler.github.io/tidyplots/dev/reference/split_plot.md).
  Use
  [`adjust_size()`](https://jbengler.github.io/tidyplots/dev/reference/adjust_size.md)
  before
  [`split_plot()`](https://jbengler.github.io/tidyplots/dev/reference/split_plot.md)
  instead.
- Removed the function `format_number()`, which is available from the
  scales packages.
- Functions to rename, reorder, sort and reverse the levels of variables
  mapped to x, y, and color now have the suffix `_levels()` instead of
  `_lables()`. For example,
  [`rename_x_axis_levels()`](https://jbengler.github.io/tidyplots/dev/reference/rename_x_axis_levels.md)
  ([\#113](https://github.com/jbengler/tidyplots/issues/113)).

### Improvements

- New parameter `paired_by` in
  [`add_test_pvalue()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md)
  and
  [`add_test_asterisks()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md)
  enables paired comparisons.
- New parameter `comparisons` in
  [`add_test_pvalue()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md)
  and
  [`add_test_asterisks()`](https://jbengler.github.io/tidyplots/dev/reference/add_test_pvalue.md)
  enables selected comparisons
  ([\#82](https://github.com/jbengler/tidyplots/issues/82)).
- New parameter `my_style` in
  [`tidyplot()`](https://jbengler.github.io/tidyplots/dev/reference/tidyplot.md)
  for providing a styling function
  ([\#85](https://github.com/jbengler/tidyplots/issues/85)).
- Support for global
  [`tidyplots_options()`](https://jbengler.github.io/tidyplots/dev/reference/tidyplots_options.md)
  affecting all tidyplots in the current session. Supported options
  include `width`, `height`, `unit`, `dodge_width`, and `my_style`
  ([\#84](https://github.com/jbengler/tidyplots/issues/84),
  [\#85](https://github.com/jbengler/tidyplots/issues/85)).
- [`add_annotation_text()`](https://jbengler.github.io/tidyplots/dev/reference/add_annotation_text.md)
  now supports colored text
  ([\#86](https://github.com/jbengler/tidyplots/issues/86)).
- Support for axis `limits` when the axis is of type `date`, `time`, or
  `datetime` ([\#97](https://github.com/jbengler/tidyplots/issues/97),
  [\#99](https://github.com/jbengler/tidyplots/issues/99)).
- A default jitter seed in
  [`add_data_points_jitter()`](https://jbengler.github.io/tidyplots/dev/reference/add_data_points.md),
  [`add_data_labels()`](https://jbengler.github.io/tidyplots/dev/reference/add_data_labels.md)
  and
  [`add_data_labels_repel()`](https://jbengler.github.io/tidyplots/dev/reference/add_data_labels.md)
  now facilitates the alignment of jittered labels and points
  ([\#104](https://github.com/jbengler/tidyplots/issues/104)).
- Fixed
  [`add_histogram()`](https://jbengler.github.io/tidyplots/dev/reference/add_histogram.md)
  now respects the `color` parameter
  ([\#106](https://github.com/jbengler/tidyplots/issues/106)).
- New dataset `pca` containing a principle component analysis.
- New
  [`add_ellipse()`](https://jbengler.github.io/tidyplots/dev/reference/add_ellipse.md)
  function ([\#52](https://github.com/jbengler/tidyplots/issues/52)).

## tidyplots 0.2.2

CRAN release: 2025-03-07

This is a patch release mainly focusing on preparing tidyplots for the
upcoming release of ggplot2 3.6.0.

### Breaking changes

- Hard deprecation of `as_tidyplot()`. Converting a ggplot to a tidyplot
  probably never was a good idea.

### Improvements

- Support ordered factors provided to color
  ([\#75](https://github.com/jbengler/tidyplots/issues/75))
- Prepare tidyplots for upcoming ggplot2 3.6.0 release
  ([\#60](https://github.com/jbengler/tidyplots/issues/60))
- Switch from the magrittr pipe `%>%` to the base R pipe `|>` in both
  the documentation and code
  ([\#55](https://github.com/jbengler/tidyplots/issues/55),
  [\#56](https://github.com/jbengler/tidyplots/issues/56))
- More meaningful error for invalid plotmath expressions.
- Update documentation ([@mthulin](https://github.com/mthulin),
  [\#62](https://github.com/jbengler/tidyplots/issues/62))

## tidyplots 0.2.1

CRAN release: 2025-01-19

### Breaking changes

- The `energy` dataset has been updated to contain the correct energy
  values in TWh. The variable `power` has been renamed to `energy`. This
  change will affect all code that uses the `energy` dataset.

### Bug fixes

- The `limits` parameter of
  [`adjust_x_axis()`](https://jbengler.github.io/tidyplots/dev/reference/adjust_x_axis.md)
  and
  [`adjust_y_axis()`](https://jbengler.github.io/tidyplots/dev/reference/adjust_x_axis.md)
  had no effect when combined with `add_count_*()`
  ([\#41](https://github.com/jbengler/tidyplots/issues/41)).

### Improvements

- New color scheme `colors_discrete_rainbow`
  ([@electrolars](https://github.com/electrolars),
  [\#35](https://github.com/jbengler/tidyplots/issues/35)).
- [`save_plot()`](https://jbengler.github.io/tidyplots/dev/reference/save_plot.md)
  gains `view_plot` argument to control whether to view the plot on
  screen after saving
  ([\#40](https://github.com/jbengler/tidyplots/issues/40)).
- New
  [`add_annotation_text()`](https://jbengler.github.io/tidyplots/dev/reference/add_annotation_text.md),
  [`add_annotation_rectangle()`](https://jbengler.github.io/tidyplots/dev/reference/add_annotation_text.md),
  `add_annotation_segment()` for including annotation at specific
  coordinates ([\#38](https://github.com/jbengler/tidyplots/issues/38)).

## tidyplots 0.2.0

CRAN release: 2024-12-16

### Bug fixes

- The standard deviation (SD) in
  [`add_sd_errorbar()`](https://jbengler.github.io/tidyplots/dev/reference/add_sem_errorbar.md)
  and
  [`add_sd_ribbon()`](https://jbengler.github.io/tidyplots/dev/reference/add_sem_ribbon.md)
  is now shown as one time SD, not 2 times SD as before. Thanks to
  [@awata25](https://github.com/awata25) for spotting this
  ([\#25](https://github.com/jbengler/tidyplots/issues/25)).

### Improvements

- Improved documentation
  ([\#6](https://github.com/jbengler/tidyplots/issues/6)).
- The default `dodge_width` is now determined by a heuristic
  ([\#13](https://github.com/jbengler/tidyplots/issues/13)).
- Tidyplots now requires ggplot2 (\>= 3.5.0)
  ([\#16](https://github.com/jbengler/tidyplots/issues/16)).
- The minimal themes `theme_minimal_*()` now have axis ticks.
- New color scheme `colors_discrete_alger` suggested by
  [@loukesio](https://github.com/loukesio)
  ([\#18](https://github.com/jbengler/tidyplots/issues/18)).
- New function
  [`adjust_theme_details()`](https://jbengler.github.io/tidyplots/dev/reference/adjust_theme_details.md)
  ([\#23](https://github.com/jbengler/tidyplots/issues/23))
- New arguments `fontsize`, `family`, `face`, and `color` in
  [`adjust_title()`](https://jbengler.github.io/tidyplots/dev/reference/adjust_title.md),
  [`adjust_caption()`](https://jbengler.github.io/tidyplots/dev/reference/adjust_title.md),
  [`adjust_x_axis_title()`](https://jbengler.github.io/tidyplots/dev/reference/adjust_title.md),
  [`adjust_y_axis_title()`](https://jbengler.github.io/tidyplots/dev/reference/adjust_title.md),
  and
  [`adjust_legend_title()`](https://jbengler.github.io/tidyplots/dev/reference/adjust_legend_title.md)
  for more detailed control over fonts
  ([\#24](https://github.com/jbengler/tidyplots/issues/24)).

## tidyplots 0.1.2

CRAN release: 2024-11-08

- Initial CRAN release
- New S3 class `tidycolor` for color schemes. The print method of
  `tidycolor` sends a html preview of the color scheme to the RStudio
  viewer panel.
- New
  [`new_color_scheme()`](https://jbengler.github.io/tidyplots/dev/reference/new_color_scheme.md)
  to create custom color schemes.
- New build-in color schemes using the prefix `colors_discrete_`,
  `colors_continuous_` and `colors_diverging_`.
- [`adjust_colors()`](https://jbengler.github.io/tidyplots/dev/reference/adjust_colors.md)
  now also works with too few or too many provided colors.
- New function factory behind
  [`adjust_x_axis()`](https://jbengler.github.io/tidyplots/dev/reference/adjust_x_axis.md)
  and
  [`adjust_y_axis()`](https://jbengler.github.io/tidyplots/dev/reference/adjust_x_axis.md)
- Updated README and documentation.

## tidyplots 0.0.2

- The package is still in early development. Expect user-facing and
  breaking changes.
- Renaming functions to improve consistency.

## tidyplots 0.0.1

- The package is still in early development. Expect user-facing and
  breaking changes.
- Initial release.
