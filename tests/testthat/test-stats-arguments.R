# Are wrong inputs caught? Checks of arguments and old argument names.

# Tests and groups --------------------------------------------------------------

test_that("unsupported methods are errors", {
  p <- study |> tidyplot(x = treatment, y = score)
  expect_error(add_test_pvalue(p, method = "sign_test"), "add_test_pvalue_manual")
  expect_no_error(add_test_pvalue(p, method = "wilcoxon"))
})

test_that("tests need one discrete and one continuous axis", {
  expect_error(
    study |> tidyplot(x = score, y = age) |> add_test_pvalue(),
    "one discrete and one continuous axis"
  )
})

test_that("method.args are checked against the test function", {
  p <- study |> tidyplot(x = treatment, y = score)
  expect_error(add_test_pvalue(p, method_args = list(var.eqaul = TRUE)), "var.eqaul")
  expect_error(add_test_pvalue(p, method_args = list(TRUE)), "named list")
  expect_error(add_test_pvalue(p, method_args = list(paired = TRUE)), "paired_by")
  expect_error(add_test_pvalue(p, method_args = list(comparisons = list(c("A", "B")))), "comparisons")
  expect_error(add_test_pvalue(p, method = "wilcox_test", method_args = list(var.equal = TRUE)), "var.equal")
  expect_no_error(add_test_pvalue(p, method = "wilcox_test", method_args = list(exact = FALSE)))
})

test_that("unsupported settings of post-hoc tests are errors", {
  p <- study |> tidyplot(x = treatment, y = score)
  expect_error(add_test_pvalue(p, method = "tukey_hsd", p_adjust_method = "holm"), "already adjusted")
  expect_error(add_test_pvalue(p, method = "games_howell", p_adjust_method = "BH"), "already adjusted")
  expect_no_error(add_test_pvalue(p, method = "dunn_test", p_adjust_method = "holm"))
  expect_error(add_test_pvalue(p, method = "tukey_hsd", paired_by = participant), "paired")
  expect_error(add_test_pvalue(p, method = "dunn_test", method_args = list(exact = TRUE)), "not supported")
  expect_no_error(add_test_pvalue(p, method = "games_howell_test"))
})

test_that("ref.group and comparisons are checked", {
  p <- study |> tidyplot(x = treatment, y = score)
  expect_error(add_test_pvalue(p, comparisons = list(c("A", "B", "C"))), "pairs of groups")
  expect_error(add_test_pvalue(p, comparisons = c(1, 2)), "pairs of groups")
  expect_error(add_test_pvalue(p, comparisons = list(c(1, 9))), "not in")
  expect_error(add_test_pvalue(p, comparisons = list(c("A", "E"))), "\"E\"")
  expect_error(add_test_pvalue(p, ref_group = c("A", "B")), "single group")
  expect_error(add_test_pvalue(p, ref_group = 1.5), "not in")
  expect_error(add_test_pvalue(p, ref_group = TRUE), "group names")
  expect_error(add_test_pvalue(p, ref_group = "A", comparisons = list(c("A", "B"))), "not both")
  # groups of the color variable when comparing within color groups
  q <- study |> tidyplot(x = dose, y = score, color = group)
  expect_error(add_test_pvalue(q, ref_group = "A"), "group")
  expect_no_error(add_test_pvalue(q, ref_group = "placebo"))
})

test_that("numbers are group names, not positions", {
  d <- data.frame(dose = factor(rep(c(1, 2, 5), each = 4)), y = c(1:4, 3:6, 8:11))
  p <- d |> tidyplot(x = dose, y = y)
  # dose 5 is not the fifth group
  r <- test_results(p |> add_test_pvalue(ref_group = 5, hide_info = TRUE))
  expect_equal(unique(r$group1), "5")
  expect_equal(r$group2, c("1", "2"))
  # positions give an error with the names to use instead
  q <- study |> tidyplot(x = treatment, y = score)
  expect_error(add_test_pvalue(q, ref_group = 1), "ref_group = \"A\"", fixed = TRUE)
  expect_error(
    add_test_pvalue(q, comparisons = list(c(1, 3), c(2, 4))),
    'comparisons = list(c("A", "C"), c("B", "D"))',
    fixed = TRUE
  )
  expect_error(add_test_pvalue(q, ref_group = 1), "no longer supported")
})

# Display -----------------------------------------------------------------------

test_that("display arguments are checked", {
  p <- study |> tidyplot(x = treatment, y = score)
  expect_error(add_test_pvalue(p, hide_ns = "foo"), "hide_ns")
  expect_error(add_test_pvalue(p, signif_symbols = c("*" = 0.05)), "ending with 1")
  expect_error(add_test_pvalue(p, signif_symbols = c(0.05, 1)), "signif_symbols")
  expect_error(add_test_pvalue(p, signif_symbols = c("*" = 0.05, "**" = 0.01, "ns" = 1)), "increasing")
  expect_error(add_test_pvalue(p, accuracy = 1), "accuracy")
  expect_error(add_test_pvalue(p, accuracy = "0.01"), "accuracy")
})

test_that("label is no longer supported for computed tests", {
  p <- study |> tidyplot(x = treatment, y = score)
  # caught by name, not passed on to ggplot2 as the text of all labels
  expect_error(add_test_pvalue(p, label = "{p.adj}"), "accuracy")
  expect_error(p |> add_test_asterisks(label = "p.signif"), "no longer supported")
  expect_error(do.call(add_test_pvalue, list(p, label = "p")), "no longer supported")
  expect_no_error(add_test_pvalue(p, fontsize = 9))
})

test_that("label is caught when forwarded by a wrapper function", {
  my_test <- function(plot, ...) add_test_pvalue(plot, ...)
  p <- study |> tidyplot(x = treatment, y = score)
  expect_error(my_test(p, ref_group = "A", label = "custom"), "no longer supported")
})

test_that("unknown arguments give a warning, known ones are used", {
  p <- study |> tidyplot(x = treatment, y = score)
  expect_warning(
    add_test_pvalue(p, bracket.shorten = 0.1, hide_info = TRUE),
    "bracket.shorten"
  )
  expect_no_warning(
    add_test_pvalue(p, tip_length = 0.05, linewidth = 0.5, hide_info = TRUE)
  )
  q <- p |> add_test_pvalue(tip_length = 0.05, linewidth = 0.5, hide_info = TRUE)
  expect_equal(q$layers[[1]]$geom_params$tip.length, 0.05)
  expect_equal(q$layers[[1]]$aes_params$linewidth, 0.5)
})

test_that("arguments of add_test_letters() are checked", {
  p <- study |> tidyplot(x = treatment, y = score)
  expect_error(add_test_letters(p, alpha = 1), "alpha")
  expect_error(add_test_letters(p, align_top = "yes"), "align_top")
  expect_error(add_test_letters(p, align_top = NA), "align_top")
  expect_error(add_test_letters(p, alpha = c(0.01, 0.05)), "alpha")
  expect_error(add_test_letters(p, p_adjust_method = "holm"), "already adjusted")
  expect_error(add_test_letters(p, method = "sign_test"), "add_test_pvalue_manual")
  expect_error(add_test_letters(study |> tidyplot(x = score, y = age)), "discrete")
})

test_that("hide_ns of pre-computed statistics is TRUE or FALSE", {
  p <- study |> tidyplot(x = treatment, y = score)
  stat_df <- data.frame(group1 = "A", group2 = "B", p = 0.5, p.signif = "ns", y.position = 50)
  expect_error(add_test_pvalue_manual(p, data = stat_df, label = "p", hide_ns = "p"), "TRUE")
  r <- test_results(p |> add_test_pvalue_manual(data = stat_df, label = "p", hide_ns = TRUE))
  expect_false(r$shown)
})

# Argument names of tidyplots 0.4.0 ---------------------------------------------

test_that("argument names of tidyplots 0.4.0 are deprecated but work", {
  op <- options(lifecycle_verbosity = "warning")
  on.exit(options(op))
  p <- study |> tidyplot(x = treatment, y = score)
  w <- capture_warnings(
    old <- add_test_pvalue(p, p.adjust.method = "holm", ref.group = "A", hide_info = TRUE)
  )
  expect_length(w, 2)
  expect_match(w[1], "p_adjust_method")
  expect_match(w[2], "ref_group")
  new <- add_test_pvalue(p, p_adjust_method = "holm", ref_group = "A", hide_info = TRUE)
  expect_equal(test_results(old)$p.adj, test_results(new)$p.adj)
  expect_equal(test_results(old)$group1, rep("A", 3))

  # converted values
  q <- suppressWarnings(add_test_asterisks(
    p,
    label.size = 3,
    symnum.args = list(cutpoints = c(0, 0.01, 0.05, Inf), symbols = c("**", "*", "ns")),
    hide.ns = FALSE,
    method.args = list(var.equal = TRUE),
    step.increase = 0.3,
    bracket.nudge.y = 0.2,
    tip.length = 0.05,
    hide_info = TRUE
  ))
  layer <- q$layers[[1]]
  expect_equal(layer$aes_params$size, 3)
  expect_equal(layer$stat_params$spec$symnum.args$symbols, c("**", "*", "ns"))
  expect_equal(layer$stat_params$spec$symnum.args$cutpoints, c(0, 0.01, 0.05, 1))
  expect_false(layer$stat_params$spec$hide.ns)
  expect_equal(layer$stat_params$spec$method_args, list(var.equal = TRUE))
  expect_equal(layer$stat_params$step.increase, 0.3)
  expect_equal(layer$stat_params$bracket.nudge.y, 0.2)
  expect_equal(layer$geom_params$tip.length, 0.05)

  # old and new name together
  expect_error(
    suppressWarnings(add_test_pvalue(p, p.adjust.method = "holm", p_adjust_method = "BH")),
    "not both"
  )
})

test_that("old and new names together are caught through wrappers", {
  op <- options(lifecycle_verbosity = "quiet")
  on.exit(options(op))
  my_test <- function(plot, ...) add_test_pvalue(plot, ...)
  p <- study |> tidyplot(x = treatment, y = score)
  expect_error(my_test(p, p.adjust.method = "holm", p_adjust_method = "BH"), "not both")
  expect_equal(
    unique(get_stats(my_test(p, p.adjust.method = "holm", hide_info = TRUE))$p.adjust.method),
    "holm"
  )
})

test_that("old argument names are errors in the functions new in 0.5.0", {
  p <- study |> tidyplot(x = treatment, y = score)
  expect_error(add_test_letters(p, p.adjust.method = "holm"), "p_adjust_method")
  expect_error(add_test_letters(p, ref.group = "A"), "not an argument")
  expect_error(add_test_letters(p, nudge.y = 0.1), "nudge")
  expect_error(add_test_omnibus(p, label.size = 3), "fontsize")
  stat_df <- data.frame(group1 = "A", group2 = "B", p = 0.01, y.position = 50)
  expect_error(add_test_pvalue_manual(p, data = stat_df, label = "p", xmin = "group1"), "bracket_start")
  expect_error(add_test_asterisks_manual(p, data = stat_df, label = "p", remove.bracket = TRUE), "hide_brackets")
  # names of the manual functions are no deprecated aliases of the computed ones
  expect_error(add_test_pvalue(p, y.position = "y"), "not an argument")
})
