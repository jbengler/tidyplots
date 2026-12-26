#' Add statistical test
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Add pairwise statistical comparisons with brackets and p values or
#' asterisks. The tests are computed with base R when the plot is built,
#' separately for each panel, so they always reflect the final plot data.
#' Use `get_stats()` to get the full results.
#'
#' The statistical tests were rewritten in tidyplots 0.5.0. The results are
#' verified against base R and the rstatix package, see
#' [Validating statistics](https://jbengler.github.io/tidyplots/articles/Validating-statistics.html).
#' Please [report](https://github.com/jbengler/tidyplots/issues) anything unexpected.
#'
#' @param method The test to use:
#'  * `"t_test"` (default): Welch's t-test, or Student's t-test with
#'    `method_args = list(var.equal = TRUE)`. With `paired_by`, the paired
#'    t-test. Computed with `stats::t.test()`.
#'  * `"wilcox_test"`: Wilcoxon rank-sum test (Mann-Whitney U test). With
#'    `paired_by`, the Wilcoxon signed-rank test. Computed with
#'    `stats::wilcox.test()`. For small samples with tied values, the p value
#'    depends on the R version: it is exact since R 4.6.0, and approximate
#'    before.
#'  * `"tukey_hsd"`: Tukey's HSD, the usual post-hoc test after a one-way
#'    ANOVA. Uses the variance pooled over all groups, with the Tukey-Kramer
#'    correction for unequal group sizes, as `stats::TukeyHSD()`.
#'  * `"games_howell"`: Games-Howell test, like Tukey's HSD but without
#'    assuming equal variances. The usual post-hoc test after a Welch ANOVA.
#'  * `"dunn_test"`: Dunn's test, the usual post-hoc test after a
#'    Kruskal-Wallis test. Uses the ranks over all groups, corrected for ties.
#'    Its p values are not adjusted, see `p_adjust_method`.
#'
#'  The post-hoc tests `"tukey_hsd"`, `"games_howell"`, and `"dunn_test"` use
#'  all groups that are compared together, i.e. all groups in a panel, or all
#'  color groups within a group of the discrete axis, also when only some
#'  comparisons are shown with `ref_group` or `comparisons`. They do not
#'  support `paired_by` or `method_args`.
#'
#'  For other tests, compute the statistics yourself and add them with
#'  `add_test_pvalue_manual()`.
#' @param p_adjust_method Method for adjusting p values for multiple
#'  comparisons, see `stats::p.adjust()`. One of `"none"` (default), `"holm"`,
#'  `"hochberg"`, `"hommel"`, `"bonferroni"`, `"BH"`, `"BY"`, or `"fdr"`.
#'  The p values of `"tukey_hsd"` and `"games_howell"` are already adjusted
#'  for all pairs of groups compared together, so `p_adjust_method` must be
#'  `"none"` for them.
#' @param ref_group A reference group to compare all other groups against.
#'  The name of the group as shown in the plot, e.g. `ref_group = "A"`.
#'  If `NULL` (default), all pairs of groups are compared.
#' @param comparisons A list of length-2 vectors with the names of the groups
#'  to compare, as shown in the plot, e.g. `list(c("A", "B"), c("A", "C"))`.
#' @param paired_by Variable that identifies the pairs for a paired analysis,
#'  e.g. a subject or batch id. Values are paired by this variable, not by
#'  their order in the data.
#' @param accuracy Precision of the p values shown, e.g. `0.001` for three
#'  decimal places. Smaller p values are shown as `"< 0.001"`. The adjusted p
#'  value is shown, which equals the p value if `p_adjust_method = "none"`.
#'  For other labels, see the details.
#' @param fontsize Font size of the labels in points.
#' @param step_increase Distance between stacked brackets, as a fraction of
#'  the data range.
#' @param vjust Justification of the label towards or away from the bracket.
#' @param bracket_nudge Distance between the data and the first bracket, as
#'  a fraction of the data range.
#' @param linewidth Line width of the brackets.
#' @param tip_length Length of the bracket tips, as a fraction of the data
#'  range.
#' @param hide_ns Whether to hide non-significant comparisons, i.e. those in
#'  the last interval of `signif_symbols`. `TRUE` or `"p.adj"` hides them
#'  based on the adjusted p value, `"p"` based on the unadjusted p value. Hidden comparisons are still computed and returned by
#'  `get_stats()`.
#' @param p_adjust_by For comparisons within color groups, whether p values
#'  are adjusted across all comparisons in the panel (`"panel"`, default) or
#'  separately within each group of the discrete axis (`"group"`). p values
#'  are never adjusted across panels of `split_plot()` or across several
#'  calls of `add_test_pvalue()`.
#' @param signif_symbols The significance symbols, as a named vector of the
#'  upper limits of their p values, e.g.
#'  `c("***" = 0.001, "**" = 0.01, "*" = 0.05, "ns" = 1)`. As in
#'  `stats::symnum()`, the limits are included, e.g. p = 0.05 is shown as
#'  `"*"` with the defaults. The last limit must be 1.
#' @param method_args A named list of additional arguments passed on to the
#'  test function, e.g. `list(var.equal = TRUE)` or `list(alternative = "less")`.
#'  Unknown arguments are an error.
#' @param color Color of the brackets and labels.
#' @param padding_top Extra padding above the data points to accommodate the
#'  statistical comparisons. In horizontal plots, the padding is added to the
#'  right of the data points.
#' @param hide_info Whether to hide details about the statistical testing as caption. Defaults to `FALSE`.
#' @param ... Other arguments passed on to `ggplot2::layer()`, e.g. the
#'  drawing arguments `linetype`, `alpha`, `family`, and `fontface`.
#' @inherit common_arguments
#'
#' @details
#' * Comparisons are made between the groups on the discrete axis. If a
#'  different variable is mapped to color, comparisons are made between the
#'  color groups within each group of the discrete axis.
#' * Works with a discrete x axis and a continuous y axis, or, for horizontal
#'  plots, with a discrete y axis and a continuous x axis. In horizontal plots,
#'  the brackets are placed to the right of the data and the labels are
#'  rotated.
#' * Tests use the values as they are in the data. Axis transformations (e.g.
#'  `log10`) and axis limits change only what is shown, not what is tested.
#' * `add_test_pvalue()` shows adjusted p values, see `accuracy`.
#'  `add_test_asterisks()` shows the significance symbols of the adjusted p
#'  values, see `signif_symbols`. For other labels, get the results with
#'  `get_stats()`, add a column with the labels, and show them with
#'  `add_test_pvalue_manual()`.
#' * If a comparison cannot be computed, e.g. because a group has too few
#'  values, or a group given in `ref_group` or `comparisons` is not present in
#'  a panel, a warning is shown and no bracket is drawn. The reason is
#'  reported by `get_stats()`.
#' * The argument names of tidyplots 0.4.0 with dots, e.g. `p.adjust.method`,
#'  `ref.group`, or `hide.ns`, are deprecated. Use the names with
#'  underscores, e.g. `p_adjust_method`, `ref_group`, or `hide_ns`.
#'
#' @examples
#' # Add p value
#' study |>
#'   tidyplot(x = dose, y = score, color = group) |>
#'   add_mean_dash() |>
#'   add_sem_errorbar() |>
#'   add_data_points() |>
#'   add_test_pvalue()
#'
#' # Add asterisks
#' study |>
#'   tidyplot(x = dose, y = score, color = group) |>
#'   add_mean_dash() |>
#'   add_sem_errorbar() |>
#'   add_data_points() |>
#'   add_test_asterisks()
#'
#' # Change stat method
#' study |>
#'   tidyplot(x = dose, y = score, color = group) |>
#'   add_mean_dash() |>
#'   add_sem_errorbar() |>
#'   add_data_points() |>
#'   add_test_pvalue(method = "wilcox_test")
#'
#' # Post-hoc test after an omnibus test, see add_test_omnibus()
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_mean_dash() |>
#'   add_sem_errorbar() |>
#'   add_data_points() |>
#'   add_test_omnibus() |>
#'   add_test_pvalue(method = "games_howell")
#'
#' # Dunn's test with Holm adjustment
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_mean_dash() |>
#'   add_sem_errorbar() |>
#'   add_data_points() |>
#'   add_test_asterisks(method = "dunn_test", p_adjust_method = "holm")
#'
#' # Change p.adjust method
#' study |>
#'   tidyplot(x = dose, y = score, color = group) |>
#'   add_mean_dash() |>
#'   add_sem_errorbar() |>
#'   add_data_points() |>
#'   add_test_pvalue(p_adjust_method = "bonferroni")
#'
#' # Define reference group to test against
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_mean_dash() |>
#'   add_sem_errorbar() |>
#'   add_data_points() |>
#'   add_test_asterisks(ref_group = "A")
#'
#' # Define selected comparisons
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_mean_dash() |>
#'   add_sem_errorbar() |>
#'   add_data_points() |>
#'   add_test_pvalue(comparisons = list(c("A", "C"), c("B", "D")))
#'
#' # Paired analysis
#' x <- c(2.3, 4.5, 6.3, 3.4, 7.8, 6.7)
#' df <- data.frame(
#'   x = c(x, x + c(0.8, 0.75)),
#'   group = paste0("g", rep(c(1, 2), each = 6)),
#'   batch = paste0("b", c(1:6, 1:6)),
#'   shuffle = paste0("c", c(1:6, 6:1))
#' )
#'
#' df |>
#'   tidyplot(group, x, color = group) |>
#'   add_boxplot() |>
#'   add_data_points() |>
#'   add_test_pvalue(paired_by = shuffle) |>
#'   add_line(group = shuffle, color = "black")
#'
#' df |>
#'   tidyplot(group, x, color = group) |>
#'   add_boxplot() |>
#'   add_data_points() |>
#'   add_test_pvalue(paired_by = batch) |>
#'   add_line(group = batch, color = "black")
#'
#' # hide non-significant p values
#' gene_expression |>
#'   # filter to one gene
#'   dplyr::filter(external_gene_name == "Apol6") |>
#'   # start plotting
#'   tidyplot(x = condition, y = expression, color = sample_type) |>
#'   add_mean_dash() |>
#'   add_sem_errorbar() |>
#'   add_data_points() |>
#'   add_test_pvalue(hide_ns = TRUE)
#'
#' # Adjust top padding for statistical comparisons
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_mean_dash() |>
#'   add_sem_errorbar() |>
#'   add_data_points() |>
#'   add_test_pvalue(padding_top = 0.08)
#'
#' # Hide stats information
#' study |>
#'   tidyplot(x = dose, y = score, color = group) |>
#'   add_mean_dash() |>
#'   add_sem_errorbar() |>
#'   add_data_points() |>
#'   add_test_pvalue(hide_info = TRUE)
#'
#' # Horizontal plot
#' study |>
#'   tidyplot(x = score, y = treatment, color = treatment) |>
#'   add_mean_dash() |>
#'   add_sem_errorbar() |>
#'   add_data_points() |>
#'   add_test_pvalue(ref_group = "A")
#'
#' @export
add_test_pvalue <- function(
  plot,
  padding_top = 0.15,
  method = "t_test",
  p_adjust_method = "none",
  ref_group = NULL,
  comparisons = NULL,
  paired_by = NULL,
  accuracy = 0.0001,
  fontsize = 7,
  step_increase = 0.15,
  vjust = -0.25,
  bracket_nudge = 0.1,
  linewidth = 0.3,
  tip_length = 0.02,
  hide_ns = FALSE,
  p_adjust_by = "panel",
  signif_symbols = c("***" = 0.001, "**" = 0.01, "*" = 0.05, "ns" = 1),
  method_args = list(),
  color = plot$tidyplot$ink,
  hide_info = FALSE,
  ...
) {
  plot <- check_tidyplot(plot)
  dots <- test_deprecated_args(list(...), "add_test_pvalue", names(formals()), environment())
  add_test_brackets(
    plot,
    signif = FALSE,
    accuracy = accuracy,
    padding_top = padding_top,
    method = method,
    p_adjust_method = p_adjust_method,
    ref_group = ref_group,
    comparisons = comparisons,
    paired_quo = rlang::enquo(paired_by),
    fontsize = fontsize,
    step_increase = step_increase,
    vjust = vjust,
    bracket_nudge = bracket_nudge,
    linewidth = linewidth,
    tip_length = tip_length,
    hide_ns = hide_ns,
    p_adjust_by = p_adjust_by,
    signif_symbols = signif_symbols,
    method_args = method_args,
    color = color,
    hide_info = hide_info,
    dots = dots,
    call = rlang::current_env()
  )
}
#' @rdname add_test_pvalue
#' @export
add_test_asterisks <- function(
  plot,
  padding_top = 0.1,
  method = "t_test",
  p_adjust_method = "none",
  ref_group = NULL,
  comparisons = NULL,
  paired_by = NULL,
  fontsize = 10,
  step_increase = 0.2,
  vjust = 0.3,
  bracket_nudge = 0.15,
  linewidth = 0.3,
  tip_length = 0.02,
  hide_ns = TRUE,
  p_adjust_by = "panel",
  signif_symbols = c("***" = 0.001, "**" = 0.01, "*" = 0.05, "ns" = 1),
  method_args = list(),
  color = plot$tidyplot$ink,
  hide_info = FALSE,
  ...
) {
  plot <- check_tidyplot(plot)
  dots <- test_deprecated_args(list(...), "add_test_asterisks", names(formals()), environment())
  add_test_brackets(
    plot,
    signif = TRUE,
    accuracy = NULL,
    padding_top = padding_top,
    method = method,
    p_adjust_method = p_adjust_method,
    ref_group = ref_group,
    comparisons = comparisons,
    paired_quo = rlang::enquo(paired_by),
    fontsize = fontsize,
    step_increase = step_increase,
    vjust = vjust,
    bracket_nudge = bracket_nudge,
    linewidth = linewidth,
    tip_length = tip_length,
    hide_ns = hide_ns,
    p_adjust_by = p_adjust_by,
    signif_symbols = signif_symbols,
    method_args = method_args,
    color = color,
    hide_info = hide_info,
    dots = dots,
    call = rlang::current_env()
  )
}

# Shared by add_test_pvalue() and add_test_asterisks(), which show p values
# or significance symbols (`signif`). `call` is the function the user called.
add_test_brackets <- function(
  plot,
  signif,
  accuracy,
  padding_top,
  method,
  p_adjust_method,
  ref_group,
  comparisons,
  paired_quo,
  fontsize,
  step_increase,
  vjust,
  bracket_nudge,
  linewidth,
  tip_length,
  hide_ns,
  p_adjust_by,
  signif_symbols,
  method_args,
  color,
  hide_info,
  dots,
  call
) {
  check_test_no_label(dots, signif, call = call)
  flipped <- check_test_axes(plot, call = call)
  method <- check_test_method(method, call = call)
  method_args <- check_test_method_args(method, method_args, call = call)
  p_adjust_method <- rlang::arg_match(p_adjust_method, stats::p.adjust.methods, error_call = call)
  p_adjust_by <- rlang::arg_match(p_adjust_by, c("panel", "group"), error_call = call)
  check_test_hide_ns(hide_ns, call = call)
  symnum <- check_signif_symbols(signif_symbols, call = call)
  if (!signif) check_test_fraction(accuracy, "accuracy", call = call)
  paired <- !rlang::quo_is_null(paired_quo)
  check_test_settings(method, paired, p_adjust_method, call = call)

  grouping <- test_grouping(plot, flipped)
  groups <- check_test_comparisons(
    ref_group,
    comparisons,
    test_levels(plot$data[[grouping$group_var]]),
    grouping$group_var,
    call = call
  )
  ref_group <- groups$ref.group
  comparisons <- groups$comparisons

  spec <- list(
    display = "brackets",
    method = method,
    method_args = method_args,
    paired = paired,
    ref.group = ref_group,
    comparisons = comparisons,
    p.adjust.method = p_adjust_method,
    p.adjust.by = p_adjust_by,
    x_var = grouping$x_var,
    within_colour = grouping$within_colour,
    signif = signif,
    accuracy = accuracy,
    symnum.args = symnum,
    hide.ns = hide_ns
  )

  plot <- test_set_padding(plot, flipped, "compare", padding_top)

  if (!hide_info) {
    comparisons_text <- if (!is.null(comparisons)) {
      paste0("list(", paste(comparisons, collapse = ", "), ")")
    }
    plot <- plot |>
      add_caption(
        caption = glue::glue(
          "method = {method}
    paired_by = {if (paired) rlang::as_label(paired_quo)}
    p_adjust_method = {p_adjust_method}
    ref_group = {ref_group}
    comparisons = {comparisons_text}
    hide_ns = {hide_ns}",
          .null = "NULL"
        )
      )
  }

  test_layer(
    plot,
    spec,
    flipped,
    paired_quo,
    params = utils::modifyList(
      list(
        step.increase = step_increase,
        bracket.nudge.y = bracket_nudge,
        colour = color,
        size = fontsize / ggplot2::.pt,
        vjust = vjust,
        linewidth = linewidth,
        tip.length = tip_length
      ),
      dots
    )
  )
}


#' Add compact letters
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Add a compact letter display above each group: groups that share a letter
#' are not significantly different. The letters summarize all pairwise
#' comparisons of the groups, computed with base R when the plot is built,
#' separately for each panel.
#'
#' The statistical tests were rewritten in tidyplots 0.5.0. The results are
#' verified against base R and the rstatix package, see
#' [Validating statistics](https://jbengler.github.io/tidyplots/articles/Validating-statistics.html).
#' Please [report](https://github.com/jbengler/tidyplots/issues) anything unexpected.
#'
#' @param method The pairwise test, see `add_test_pvalue()`. Defaults to
#'  `"games_howell"`, the Games-Howell test, which does not assume equal
#'  variances. It needs at least two values per group. Use `"tukey_hsd"` for
#'  Tukey's HSD, which assumes equal variances.
#' @param alpha Significance level. Two groups are significantly different if
#'  their adjusted p value is at most `alpha`, as for the significance
#'  symbols of `add_test_asterisks()`. Defaults to `0.05`.
#' @param fontsize Font size of the letters in points.
#' @param nudge Distance between the highest value of a group and its
#'  letters, as a fraction of the data range.
#' @param align_top Whether to align all letters of a panel at the height of
#'  the topmost one, instead of placing them right above each group. In
#'  horizontal plots, the letters are aligned on the right. Defaults to
#'  `FALSE`.
#' @param vjust Vertical justification of the letters.
#' @param padding_top Extra padding above the data points to accommodate the
#'  letters. In horizontal plots, the padding is added to the right of the
#'  data points.
#' @param color Color of the letters.
#' @param ... Other arguments passed on to `ggplot2::layer()`, e.g. `family`
#'  or `fontface`.
#' @inheritParams add_test_pvalue
#' @inherit common_arguments
#'
#' @details
#' * Groups that share a letter are not significantly different at `alpha`.
#'  This does not mean that they are equal: a shared letter only shows that a
#'  difference could not be detected, e.g. due to small groups. Groups with
#'  different letters are significantly different.
#' * All pairs of groups that are compared together are compared, i.e. all
#'  groups in a panel, or all color groups within a group of the discrete
#'  axis. Letters are only comparable within these groups: with color groups,
#'  the letters restart for each group of the discrete axis.
#' * The letters are computed with the insert-absorb algorithm (Piepho 2004),
#'  so that the first group gets `"a"`. Comparisons that could not be
#'  computed count as not significantly different. Groups without values get
#'  no letters.
#' * Letters and brackets of `add_test_pvalue()` are alternatives. They are
#'  not placed to avoid each other.
#' * The pairwise results and the letters are returned by `get_stats()` and
#'  `get_stats(table = "groups")`.
#'
#' @references Piepho, H.-P. (2004). An algorithm for a letter-based
#'  representation of all-pairwise comparisons. Journal of Computational and
#'  Graphical Statistics, 13(2), 456-466.
#'
#' @examples
#' # Games-Howell test
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   add_data_points() |>
#'   add_test_letters()
#'
#' # Tukey's HSD, assuming equal variances
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   add_data_points() |>
#'   add_test_letters(method = "tukey_hsd")
#'
#' # Align letters at the top
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_boxplot() |>
#'   add_test_letters(align_top = TRUE)
#'
#' # Dunn's test with Holm adjustment
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_boxplot() |>
#'   add_test_letters(method = "dunn_test", p_adjust_method = "holm")
#'
#' # Within color groups
#' study |>
#'   tidyplot(x = dose, y = score, color = group) |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_data_points() |>
#'   add_test_letters(method = "t_test")
#'
#' @export
add_test_letters <- function(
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
) {
  plot <- check_tidyplot(plot)
  dots <- test_deprecated_args(list(...), "add_test_letters", names(formals()), environment())
  flipped <- check_test_axes(plot)
  method <- check_test_method(method)
  method_args <- check_test_method_args(method, method_args)
  p_adjust_method <- rlang::arg_match(p_adjust_method, stats::p.adjust.methods)
  p_adjust_by <- rlang::arg_match(p_adjust_by, c("panel", "group"))
  check_test_settings(method, paired = FALSE, p_adjust_method)
  check_test_fraction(alpha, "alpha")
  if (!rlang::is_bool(align_top)) {
    cli::cli_abort("{.arg align_top} must be `TRUE` or `FALSE`.")
  }
  grouping <- test_grouping(plot, flipped)

  spec <- list(
    display = "letters",
    alpha = alpha,
    align_top = align_top,
    method = method,
    method_args = method_args,
    paired = FALSE,
    ref.group = NULL,
    comparisons = NULL,
    p.adjust.method = p_adjust_method,
    p.adjust.by = p_adjust_by,
    x_var = grouping$x_var,
    within_colour = grouping$within_colour,
    symnum.args = test_symnum_args
  )

  plot <- test_set_padding(plot, flipped, "compare", padding_top)
  if (!hide_info) {
    plot <- plot |>
      add_caption(caption = glue::glue(
        "method = {method}
    p_adjust_method = {p_adjust_method}
    alpha = {alpha}"
      ))
  }

  test_layer(
    plot,
    spec,
    flipped,
    paired_quo = rlang::quo(NULL),
    params = utils::modifyList(
      list(
        bracket.nudge.y = nudge,
        colour = color,
        size = fontsize / ggplot2::.pt,
        vjust = vjust
      ),
      dots
    )
  )
}


#' Add omnibus test
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Add an omnibus test, i.e. an overall test of all groups compared together, e.g.
#' Welch's ANOVA, shown at the top of each panel. The test is computed with base R when the
#' plot is built, separately for each panel.
#'
#' The statistical tests were rewritten in tidyplots 0.5.0. The results are
#' verified against base R and the rstatix package, see
#' [Validating statistics](https://jbengler.github.io/tidyplots/articles/Validating-statistics.html).
#' Please [report](https://github.com/jbengler/tidyplots/issues) anything unexpected.
#'
#' @param method The omnibus test:
#'  * `"welch_anova"` (default): Welch's ANOVA, not assuming equal variances.
#'    Computed with `stats::oneway.test()`. Every group needs at least two
#'    values that are not all the same.
#'  * `"anova"`: classic one-way ANOVA, assuming equal variances. Computed
#'    with `stats::oneway.test(var.equal = TRUE)`.
#'  * `"kruskal_wallis"`: Kruskal-Wallis rank sum test. Computed with
#'    `stats::kruskal.test()`.
#' @param fontsize Font size of the label in points.
#' @param padding_top Extra padding added above the data points, in addition
#'  to the padding of brackets or letters, to accommodate the label. Defaults
#'  to `0.1`, or `0.2` for labels above each group of the discrete axis, which
#'  take two lines. In horizontal plots, the padding is added above the top
#'  group, or to the right of the data points for labels of each group, where
#'  it defaults to `0.6`.
#' @param color Color of the label.
#' @param ... Other arguments passed on to `ggplot2::layer()`, e.g. `family`
#'  or `fontface`.
#' @inheritParams add_test_pvalue
#' @inherit common_arguments
#'
#' @details
#' * All groups that are compared together are tested, i.e. all groups in a
#'  panel, or all color groups within each group of the discrete axis.
#' * Omnibus tests are meant for three or more groups. To compare two groups,
#'  use `add_test_pvalue()` or `add_test_asterisks()`.
#' * The omnibus test is independent of pairwise comparisons added with
#'  `add_test_pvalue()`, `add_test_asterisks()`, or `add_test_letters()`.
#'  Pick a post-hoc test that fits it: `"games_howell"` after
#'  `"welch_anova"`, `"tukey_hsd"` after `"anova"`, and `"dunn_test"` after
#'  `"kruskal_wallis"`. The pairwise comparisons are shown regardless of the
#'  result of the omnibus test.
#' * Paired or repeated measures designs are not supported.
#' * Unlike the other `add_test_*()` functions, no caption is added: the
#'  label names the test, and the caption of pairwise comparisons is kept.
#' * The results are returned by `get_stats(table = "omnibus")`.
#'
#' @examples
#' # Welch's ANOVA
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_mean_dash() |>
#'   add_sem_errorbar() |>
#'   add_data_points() |>
#'   add_test_omnibus()
#'
#' # Classic one-way ANOVA, assuming equal variances
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_mean_dash() |>
#'   add_sem_errorbar() |>
#'   add_data_points() |>
#'   add_test_omnibus(method = "anova")
#'
#' # With post-hoc test
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_mean_dash() |>
#'   add_sem_errorbar() |>
#'   add_data_points() |>
#'   add_test_omnibus(method = "kruskal_wallis") |>
#'   add_test_pvalue(method = "dunn_test", p_adjust_method = "holm")
#'
#' # Within color groups
#' gene_expression |>
#'   dplyr::filter(external_gene_name %in% c("Apol6", "Bsn")) |>
#'   tidyplot(x = external_gene_name, y = expression, color = group) |>
#'   add_mean_dash() |>
#'   add_sem_errorbar() |>
#'   add_data_points() |>
#'   add_test_omnibus()
#'
#' @export
add_test_omnibus <- function(
  plot,
  method = "welch_anova",
  fontsize = 7,
  padding_top = NULL,
  color = plot$tidyplot$ink,
  ...
) {
  plot <- check_tidyplot(plot)
  dots <- test_deprecated_args(list(...), "add_test_omnibus", names(formals()), environment())
  flipped <- check_test_axes(plot)
  method <- rlang::arg_match(method, names(test_omnibus_methods))
  grouping <- test_grouping(plot, flipped)

  # Labels of each group of the discrete axis take two lines above the group,
  # or the width of the label to the right of it
  padding_top <- padding_top %||%
    if (!grouping$within_colour) 0.1 else if (flipped) 0.6 else 0.2

  spec <- list(
    display = "omnibus",
    omnibus = method,
    paired = FALSE,
    x_var = grouping$x_var,
    within_colour = grouping$within_colour,
    padding_top = padding_top
  )

  # In horizontal plots, the label of a panel is above the top group and makes
  # its own space, see `test_finish_omnibus()`
  if (!flipped || grouping$within_colour) {
    plot <- test_set_padding(plot, flipped, "omnibus", padding_top)
  }

  test_layer(
    plot,
    spec,
    flipped,
    paired_quo = rlang::quo(NULL),
    params = utils::modifyList(
      list(colour = color, size = fontsize / ggplot2::.pt),
      dots
    )
  )
}


#' Add pre-computed statistics
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Add brackets with p values or asterisks from statistics computed elsewhere.
#'
#' These functions are new in tidyplots 0.5.0. Please
#' [report](https://github.com/jbengler/tidyplots/issues) anything unexpected.
#'
#' @param data A data frame with the pre-computed statistics, one row per
#'  comparison. It needs columns with the two groups (see `bracket_start` and
#'  `bracket_end`), the position of the bracket (see `bracket_position`), and
#'  the label (see `label`), e.g. `p` or `p.signif`.
#' @param padding_top Extra padding above the data points to accommodate the statistical comparisons.
#' @param label Name of the column in `data` with the labels, e.g. `"p"`,
#'  `"p.adj"`, or `"p.signif"`. Required, so that it is a deliberate choice
#'  which column is shown, e.g. adjusted or unadjusted p values. Numeric
#'  columns are formatted with `accuracy`, other columns are shown as they
#'  are. For custom labels, add a column with the labels to `data`.
#' @param accuracy Precision of numeric labels, e.g. `0.001` for three
#'  decimal places. Smaller values are shown as `"< 0.001"`.
#' @param fontsize Font size of the labels in points.
#' @param bracket_position Name of the column in `data` with the positions of
#'  the brackets on the continuous axis, i.e. the y axis, or the x axis in
#'  horizontal plots.
#' @param bracket_start,bracket_end Names of the columns in `data` with the
#'  two groups to compare.
#' @param step_increase Distance between stacked brackets, as a fraction of
#'  the axis range.
#' @param vjust Justification of the label towards or away from the bracket.
#' @param bracket_nudge Shift of all brackets, as a fraction of the axis
#'  range.
#' @param linewidth Line width of the brackets.
#' @param tip_length Length of the bracket tips, as a fraction of the axis
#'  range.
#' @param hide_ns Whether to hide non-significant comparisons, i.e. rows that
#'  are `"ns"` in the label. If the label has no `"ns"`, e.g. for p values, the
#'  column `p.signif` is used for `label = "p"`, and `p.adj.signif` for
#'  `"p.adj"` and other labels. If only one of these columns is present, it is
#'  used for all labels.
#' @param hide_brackets Whether to show only the labels without brackets.
#' @param orientation `NA` (default) detects the orientation from the plot:
#'  horizontal brackets for a discrete y axis and a continuous x axis,
#'  vertical brackets otherwise. Use `"x"` for vertical brackets that compare
#'  groups on the x axis, or `"y"` for horizontal brackets that compare
#'  groups on the y axis.
#' @param color Color of the brackets and labels.
#' @param ... Other arguments passed on to `ggplot2::layer()`, e.g. the
#'  drawing arguments `linetype`, `alpha`, `family`, and `fontface`.
#' @inherit common_arguments
#'
#' @details
#' * These functions take pre-computed statistics as input via the `data`
#' parameter. tidyplots does not verify these statistics.
#' * Facets: if `data` contains a column with the same name as the variable
#' used in `split_plot()`, each row is shown in the matching panel only.
#' * In horizontal plots, the brackets are placed to the right of the data
#' and the labels are rotated, see `orientation`.
#'
#' @section Statistics from rstatix:
#' Results of the rstatix package can be used directly, after adding the
#' bracket positions with `rstatix::add_xy_position()`. These positions are
#' already stacked, so a small `step_increase` is enough.
#'
#' ```r
#' stat_df <- study |>
#'   rstatix::tukey_hsd(score ~ treatment) |>
#'   rstatix::add_xy_position(x = "treatment")
#'
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_mean_dash() |>
#'   add_data_points() |>
#'   add_test_pvalue_manual(data = stat_df, label = "p.adj", step_increase = 0.05)
#' ```
#'
#' To compare color groups within each group of the x axis, the positions of
#' the brackets are in the columns `xmin` and `xmax`. With one bracket per
#' group, no stacking is needed.
#'
#' ```r
#' stat_df <- study |>
#'   dplyr::group_by(dose) |>
#'   rstatix::t_test(score ~ group) |>
#'   rstatix::add_xy_position(x = "dose")
#'
#' study |>
#'   tidyplot(x = dose, y = score, color = group) |>
#'   add_mean_dash() |>
#'   add_data_points() |>
#'   add_test_pvalue_manual(
#'     data = stat_df, label = "p", step_increase = 0,
#'     bracket_start = "xmin", bracket_end = "xmax"
#'   )
#' ```
#'
#' @examples
#' # Add manual p-values from pre-computed statistics
#' stat_df <- data.frame(
#'   group1 = "A", group2 = "B",
#'   p = 0.025, p.signif = "*",
#'   y.position = 50
#' )
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_mean_dash() |>
#'   add_sem_errorbar() |>
#'   add_data_points() |>
#'   add_test_pvalue_manual(data = stat_df, label = "p")
#'
#' # Custom labels from a column
#' stat_df$my_label <- "p = 0.025"
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_mean_dash() |>
#'   add_sem_errorbar() |>
#'   add_data_points() |>
#'   add_test_pvalue_manual(data = stat_df, label = "my_label")
#'
#' # Add manual asterisks
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_mean_dash() |>
#'   add_sem_errorbar() |>
#'   add_data_points() |>
#'   add_test_asterisks_manual(data = stat_df, label = "p.signif")
#'
#' # Horizontal plot
#' study |>
#'   tidyplot(x = score, y = treatment, color = treatment) |>
#'   add_mean_dash() |>
#'   add_sem_errorbar() |>
#'   add_data_points() |>
#'   add_test_pvalue_manual(data = stat_df, label = "p")
#'
#' @export
add_test_pvalue_manual <- function(
  plot,
  data,
  padding_top = 0.15,
  label,
  accuracy = 0.0001,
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
) {
  plot <- check_tidyplot(plot)
  dots <- test_deprecated_args(list(...), "add_test_pvalue_manual", names(formals()), environment())
  if (missing(label)) test_abort_missing_label(data)
  add_test_manual_brackets(
    plot,
    data = data,
    padding_top = padding_top,
    label = label,
    accuracy = accuracy,
    fontsize = fontsize,
    bracket_position = bracket_position,
    bracket_start = bracket_start,
    bracket_end = bracket_end,
    step_increase = step_increase,
    vjust = vjust,
    bracket_nudge = bracket_nudge,
    linewidth = linewidth,
    tip_length = tip_length,
    hide_ns = hide_ns,
    hide_brackets = hide_brackets,
    orientation = orientation,
    color = color,
    dots = dots,
    call = rlang::current_env()
  )
}
#' @rdname add_test_pvalue_manual
#' @export
add_test_asterisks_manual <- function(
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
) {
  plot <- check_tidyplot(plot)
  dots <- test_deprecated_args(list(...), "add_test_asterisks_manual", names(formals()), environment())
  if (missing(label)) test_abort_missing_label(data)
  add_test_manual_brackets(
    plot,
    data = data,
    padding_top = padding_top,
    label = label,
    accuracy = 0.0001,
    fontsize = fontsize,
    bracket_position = bracket_position,
    bracket_start = bracket_start,
    bracket_end = bracket_end,
    step_increase = step_increase,
    vjust = vjust,
    bracket_nudge = bracket_nudge,
    linewidth = linewidth,
    tip_length = tip_length,
    hide_ns = hide_ns,
    hide_brackets = hide_brackets,
    orientation = orientation,
    color = color,
    dots = dots,
    call = rlang::current_env()
  )
}

# Shared by add_test_pvalue_manual() and add_test_asterisks_manual(). `call`
# is the function the user called.
add_test_manual_brackets <- function(
  plot,
  data,
  padding_top,
  label,
  accuracy,
  fontsize,
  bracket_position,
  bracket_start,
  bracket_end,
  step_increase,
  vjust,
  bracket_nudge,
  linewidth,
  tip_length,
  hide_ns,
  hide_brackets,
  orientation,
  color,
  dots,
  call
) {
  check_manual_label(label, data, call = call)
  check_test_fraction(accuracy, "accuracy", call = call)
  if (!rlang::is_bool(hide_ns)) {
    cli::cli_abort("{.arg hide_ns} must be {.code TRUE} or {.code FALSE}.", call = call)
  }
  if (length(orientation) != 1 || !(is.na(orientation) || orientation %in% c("x", "y"))) {
    cli::cli_abort("{.arg orientation} must be {.code NA}, {.val x}, or {.val y}.", call = call)
  }
  flipped <- if (is.na(orientation)) {
    test_is_flipped(plot)
  } else {
    orientation == "y"
  }
  missing_cols <- setdiff(c(bracket_start, bracket_end, bracket_position), names(data))
  if (length(missing_cols) > 0) {
    cli::cli_abort("{.arg data} must contain the column{?s} {.val {missing_cols}}.", call = call)
  }

  data <- as.data.frame(data)
  data$.label <- test_format_labels(data[[label]], accuracy)
  data$.hidden <- hide_ns & test_manual_ns(data, label)

  plot <- test_set_padding(plot, flipped, "compare", padding_top)

  positions <- if (flipped) c("ymin", "ymax", "x") else c("xmin", "xmax", "y")
  mapping <- ggplot2::aes(label = .data$.label, hidden = .data$.hidden)
  mapping[[positions[1]]] <- rlang::quo(.data[[!!bracket_start]])
  mapping[[positions[2]]] <- rlang::quo(.data[[!!bracket_end]])
  mapping[[positions[3]]] <- rlang::quo(.data[[!!bracket_position]])

  plot +
    ggplot2::layer(
      stat = StatTidyplotsBracket,
      geom = GeomTidyplotsBracket,
      mapping = mapping,
      data = data,
      position = "identity",
      inherit.aes = FALSE,
      show.legend = FALSE,
      params = utils::modifyList(
        list(
          step.increase = step_increase,
          bracket.nudge.y = bracket_nudge,
          remove.bracket = hide_brackets,
          flipped_aes = flipped,
          tip.length = tip_length,
          colour = color,
          size = fontsize / ggplot2::.pt,
          linewidth = linewidth,
          vjust = vjust
        ),
        dots
      )
    )
}


#' Get statistical results
#'
#' @description
#' `r lifecycle::badge("experimental")`
#'
#' Get the results of all statistical tests added with `add_test_pvalue()`,
#' `add_test_asterisks()`, `add_test_letters()`, or `add_test_omnibus()`, as
#' computed for the plot.
#'
#' The statistical tests were rewritten in tidyplots 0.5.0. The results are
#' verified against base R and the rstatix package, see
#' [Validating statistics](https://jbengler.github.io/tidyplots/articles/Validating-statistics.html).
#' Please [report](https://github.com/jbengler/tidyplots/issues) anything unexpected.
#'
#' @param plot A `tidyplot` with statistical comparisons.
#' @param table Which results to return: `"comparisons"` (default), one row
#'  per comparison of two groups, `"groups"`, one row per group that was
#'  compared, or `"omnibus"`, one row per omnibus test of
#'  `add_test_omnibus()`.
#'
#' @returns A tibble. All tables start with the columns:
#'  * `test`: the number of the test, in the order they were added.
#'  * `facet`: the panel of `split_plot()`, e.g. `"group = placebo"`, or `NA`
#'    without `split_plot()`.
#'  * `axis_group`: the group of the discrete axis, if color groups are
#'    compared within each of its groups, otherwise `NA`.
#'
#'  `table = "comparisons"` includes comparisons that are hidden by `hide_ns`
#'  or could not be computed, and the columns:
#'  * `group1`, `group2`: the groups compared.
#'  * `n1`, `n2`: the number of values tested in each group.
#'  * `method`: the test as reported by R, e.g. `"Welch Two Sample t-test"`.
#'  * `statistic_name`, `statistic`, `df`: the test statistic and its
#'    degrees of freedom.
#'  * `p`, `p.adj`, `p.adjust.method`: the exact and adjusted p values, and
#'    the adjustment method.
#'  * `p.signif`, `p.adj.signif`: the significance symbols.
#'  * `status`: `"computed"`, `"failed"` if the test gave an error, or
#'    `"skipped"` if a group given in `ref_group` or `comparisons` is not
#'    present in the panel.
#'  * `notes`: the reason for `"failed"` or `"skipped"`, warnings of the test
#'    function, and other notes, e.g. values without a complete pair in
#'    paired tests.
#'
#'  `table = "groups"` has the columns:
#'  * `group`: the group.
#'  * `n`: the number of values in the group.
#'  * `letters`: the compact letters of `add_test_letters()`, otherwise `NA`.
#'
#'  `table = "omnibus"` has the columns:
#'  * `method`: the test as reported by R, e.g.
#'    `"One-way analysis of means"`.
#'  * `statistic_name`, `statistic`, `df1`, `df2`: the test statistic and its
#'    degrees of freedom. `df2` is `NA` for the Kruskal-Wallis test.
#'  * `p`: the p value.
#'  * `status`: `"computed"`, `"failed"`, or `"skipped"` if fewer than two
#'    groups have values.
#'  * `notes`: the reason for `"failed"` or `"skipped"`, and warnings of the
#'    test function.
#'
#'  If there are no results, the tibble has these columns and no rows.
#'
#' @details
#' After `split_plot()` splits a plot across several pages, `get_stats()` is
#' not available. Use it on the plot before `split_plot()`, or reduce the
#' number of panels so that they fit on one page.
#'
#' @examples
#' p <- study |>
#'   tidyplot(x = dose, y = score, color = group) |>
#'   add_mean_dash() |>
#'   add_test_pvalue(p_adjust_method = "holm")
#'
#' get_stats(p)
#' get_stats(p, table = "groups")
#'
#' @export
get_stats <- function(plot, table = c("comparisons", "groups", "omnibus")) {
  plot <- check_tidyplot(plot)
  table <- rlang::arg_match(table)
  is_test <- vapply(plot$layers, function(l) inherits(l$stat, "StatTidyplotsTest"), logical(1))
  if (!any(is_test)) {
    cli::cli_abort(
      "{.arg plot} has no statistical tests. Use {.fn add_test_pvalue}, {.fn add_test_asterisks}, {.fn add_test_letters}, or {.fn add_test_omnibus}."
    )
  }
  built <- ggplot2::ggplot_build(plot)
  layout <- built$layout$layout
  facet_vars <- built$plot$facet$vars()
  facet <- if (length(facet_vars) > 0) {
    labels <- lapply(facet_vars, function(v) paste(v, "=", layout[[v]]))
    do.call(paste, c(labels, sep = ", "))
  }
  template <- stats_table_template(table)
  row_type <- c(comparisons = "comparison", groups = "group", omnibus = "omnibus")[[table]]
  columns <- setdiff(names(template), c("test", "facet"))
  out <- Map(function(i, layer) {
    d <- built$data[[layer]]
    d <- d[d$row_type %in% row_type, , drop = FALSE]
    if (nrow(d) == 0) {
      return(NULL)
    }
    tibble::tibble(
      test = i,
      facet = if (is.null(facet)) NA_character_ else facet[match(d$PANEL, layout$PANEL)],
      d[intersect(columns, names(d))]
    )
  }, seq_len(sum(is_test)), which(is_test))
  dplyr::bind_rows(template, out)
}

# Columns and types of the tables of `get_stats()`
stats_table_template <- function(table) {
  common <- tibble::tibble(test = integer(), facet = character(), axis_group = character())
  switch(
    table,
    comparisons = tibble::tibble(
      common,
      group1 = character(),
      group2 = character(),
      n1 = integer(),
      n2 = integer(),
      method = character(),
      statistic_name = character(),
      statistic = double(),
      df = double(),
      p = double(),
      p.adj = double(),
      p.adjust.method = character(),
      p.signif = character(),
      p.adj.signif = character(),
      status = character(),
      notes = character()
    ),
    groups = tibble::tibble(common, group = character(), n = integer(), letters = character()),
    omnibus = tibble::tibble(
      common,
      method = character(),
      statistic_name = character(),
      statistic = double(),
      df1 = double(),
      df2 = double(),
      p = double(),
      status = character(),
      notes = character()
    )
  )
}
