# Layer data of the (first) statistics layer
test_results <- function(plot) {
  built <- suppressWarnings(ggplot2::ggplot_build(plot))
  is_test <- vapply(
    plot$layers,
    function(l) {
      inherits(l$stat, "StatTidyplotsTest") ||
        inherits(l$stat, "StatTidyplotsBracket")
    },
    logical(1)
  )
  d <- built$data[[which(is_test)[1]]]
  # rows of the comparisons table only, see `row_type`
  if (!is.null(d$row_type)) {
    d <- d[d$row_type == "comparison", , drop = FALSE]
  }
  d
}

test_that("comparisons along x use level names and exact p values", {
  p <- study |>
    tidyplot(x = treatment, y = score) |>
    add_test_pvalue(ref_group = "A", p_adjust_method = "holm", hide_info = TRUE)
  r <- test_results(p)
  expect_equal(r$group1, c("A", "A", "A"))
  expect_equal(r$group2, c("B", "C", "D"))
  raw <- vapply(
    c("B", "C", "D"),
    function(g) {
      stats::t.test(
        study$score[study$treatment == "A"],
        study$score[study$treatment == g]
      )$p.value
    },
    numeric(1)
  )
  expect_equal(r$p, unname(raw))
  # adjusted from exact, not rounded p values
  expect_equal(r$p.adj, unname(stats::p.adjust(raw, "holm")))
  expect_equal(r$label[1], format_p_value(r$p.adj[1], 0.0001))
})

test_that("ref.group and comparisons take group names", {
  p <- study |> tidyplot(x = treatment, y = score)
  r <- test_results(p |> add_test_pvalue(ref_group = "B", hide_info = TRUE))
  expect_equal(unique(r$group1), "B")
  r <- test_results(
    p |> add_test_pvalue(comparisons = list(c("A", "D"), c("B", "C")), hide_info = TRUE)
  )
  expect_equal(paste(r$group1, r$group2), c("A D", "B C"))
  # comparisons follow later reordering of the levels
  q <- p |>
    add_test_pvalue(ref_group = "B", hide_info = TRUE) |>
    reorder_x_axis_levels("D", "C")
  expect_equal(unique(test_results(q)$group1), "B")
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

test_that("comparisons within color groups are made per x group", {
  p <- study |>
    tidyplot(x = dose, y = score, color = group) |>
    add_test_pvalue(hide_info = TRUE)
  r <- test_results(p)
  expect_equal(r$axis_group, c("high", "low"))
  expect_equal(r$group1, c("placebo", "placebo"))
  expect_equal(r$group2, c("treatment", "treatment"))
  expect_equal(r$xmin, c(0.8, 1.8))
  expect_equal(r$xmax, c(1.2, 2.2))
})

test_that("p_adjust_by = 'group' adjusts within each x group", {
  d <- data.frame(
    x = rep(c("a", "b"), each = 12),
    g = rep(rep(c("u", "v", "w"), each = 4), 2),
    y = c(1, 2, 3, 4, 3, 4, 5, 6, 6, 7, 8, 9, 2, 3, 4, 5, 2, 3, 5, 6, 8, 9, 7, 9)
  )
  p <- d |> tidyplot(x = x, y = y, color = g)
  panel <- test_results(
    p |> add_test_pvalue(p_adjust_method = "bonferroni", hide_info = TRUE)
  )
  group <- test_results(
    p |>
      add_test_pvalue(
        p_adjust_method = "bonferroni",
        p_adjust_by = "group",
        hide_info = TRUE
      )
  )
  expect_equal(panel$p.adj, pmin(1, panel$p * 6))
  expect_equal(group$p.adj, pmin(1, group$p * 3))
})

test_that("pairing is by id, not by row order", {
  d <- data.frame(
    id = rep(1:8, 2),
    g = rep(c("A", "B"), each = 8),
    v = c(5.1, 4.8, 6.2, 5.5, 4.9, 5.8, 6.0, 5.3, 6.4, 5.9, 7.8, 6.1, 6.6, 7.2, 6.8, 7.5)
  )
  expected <- stats::t.test(d$v[1:8], d$v[9:16], paired = TRUE)$p.value
  shuffled <- d[c(16:9, 1:8), ]
  r <- test_results(
    shuffled |> tidyplot(x = g, y = v) |> add_test_pvalue(paired_by = id, hide_info = TRUE)
  )
  expect_equal(r$p, expected)
  expect_equal(r$statistic_name, "t")
})

test_that("values without a complete pair are excluded and noted", {
  d <- data.frame(
    id = c(1:8, 1:7),
    g = rep(c("A", "B"), c(8, 7)),
    v = c(5.1, 4.8, 6.2, 5.5, 4.9, 5.8, 6.0, 5.3, 6.4, 5.9, 7.8, 6.1, 6.6, 7.2, 6.8)
  )
  r <- test_results(
    d |> tidyplot(x = g, y = v) |> add_test_pvalue(paired_by = id, hide_info = TRUE)
  )
  expect_equal(c(r$n1, r$n2), c(7, 7))
  expect_equal(r$p, stats::t.test(d$v[1:7], d$v[9:15], paired = TRUE)$p.value)
  expect_equal(r$notes, "1 value without a complete pair excluded")
})

test_that("values without a paired_by id are excluded, not paired", {
  d <- data.frame(
    g = rep(c("A", "B"), each = 4),
    v = c(1, 2, 3, 4, 2, 4, 6, 9),
    id = c(1, 2, NA, NA, 1, 2, NA, NA)
  )
  s <- suppressWarnings(
    d |> tidyplot(g, v) |> add_test_pvalue(paired_by = id, hide_info = TRUE) |> get_stats()
  )
  expect_equal(c(s$n1, s$n2), c(2, 2))
  expect_equal(s$notes, "4 values without a complete pair excluded")
  expect_equal(s$p, stats::t.test(c(1, 2), c(2, 4), paired = TRUE)$p.value)
})

test_that("duplicated paired_by ids within a group fail", {
  d <- data.frame(
    g = rep(c("A", "B"), each = 4),
    v = c(1, 2, 3, 4, 2, 4, 6, 9),
    id = c(1, 1, 2, 2, 1, 1, 2, 2)
  )
  p <- d |> tidyplot(g, v) |> add_test_pvalue(paired_by = id, hide_info = TRUE)
  expect_warning(ggplot2::ggplot_build(p), "not unique")
  s <- suppressWarnings(get_stats(p))
  expect_equal(s$status, "failed")
  expect_equal(s$notes, "paired_by ids are not unique within a group")
  expect_true(is.na(s$p))
})

test_that("hidden comparisons are computed but not shown", {
  d <- study
  d$score <- c(1, 2, 3, 4, 5, 1.5, 2.5, 3.5, 4.5, 5.5, 20, 21, 22, 23, 24, 1, 2, 3, 4, 5)
  r <- test_results(
    d |> tidyplot(x = treatment, y = score) |> add_test_asterisks(hide_info = TRUE)
  )
  expect_equal(nrow(r), 6)
  expect_true(all(r$status == "computed"))
  expect_equal(r$shown, r$p.adj.signif != "ns")
  expect_true(any(!r$shown))
})

test_that("failed comparisons give a warning and are recorded", {
  d <- study
  d$score[d$treatment == "B"][-1] <- NA
  p <- d |>
    tidyplot(x = treatment, y = score) |>
    add_test_pvalue(ref_group = "A", hide_info = TRUE)
  expect_warning(ggplot2::ggplot_build(p), "not computed: 1 of 3")
  r <- test_results(p)
  failed <- r[r$group2 == "B", ]
  expect_equal(failed$status, "failed")
  expect_true(nzchar(failed$notes))
  expect_false(failed$shown)
  expect_true(all(r$status[r$group2 != "B"] == "computed"))
})

test_that("groups without values are reported as failed, not dropped", {
  d <- study
  d$score[d$dose == "high" & d$group == "placebo"] <- NA
  p <- d |>
    tidyplot(x = dose, y = score, color = group) |>
    add_test_pvalue(hide_info = TRUE)
  s <- suppressWarnings(get_stats(p))
  expect_equal(s$axis_group, c("high", "low"))
  expect_equal(s$status, c("failed", "computed"))
  expect_equal(s$n1, c(0, 5))
})

test_that("requested comparisons of absent groups are reported as skipped", {
  p <- study |>
    tidyplot(x = treatment, y = score) |>
    add_test_pvalue(ref_group = "A", hide_info = TRUE) |>
    split_plot(by = group)
  expect_warning(ggplot2::ggplot_build(p), "not computed: 2 of 3")
  s <- suppressWarnings(get_stats(p))
  skipped <- s[s$status == "skipped", ]
  expect_equal(skipped$facet, c("group = treatment", "group = treatment"))
  expect_equal(paste(skipped$group1, skipped$group2), c("A C", "A D"))
  expect_equal(skipped$notes, c("not present: A", "not present: A"))
  expect_true(all(is.na(skipped$p)))
  # skipped comparisons do not count for the adjustment
  q <- study |>
    tidyplot(x = treatment, y = score) |>
    add_test_pvalue(comparisons = list(c("A", "B"), c("A", "C")), p_adjust_method = "bonferroni", hide_info = TRUE) |>
    split_plot(by = group)
  s <- suppressWarnings(get_stats(q))
  computed <- s[s$status == "computed", ]
  expect_equal(computed$p.adj, computed$p)
})

test_that("a warning is given when no comparisons are possible", {
  # each treatment has only one group
  p <- study |>
    tidyplot(x = treatment, y = score, color = group) |>
    add_test_pvalue(hide_info = TRUE)
  expect_warning(ggplot2::ggplot_build(p), "No statistical comparisons possible")
  expect_equal(nrow(get_stats(p) |> suppressWarnings()), 0)
  # a panel without comparisons is fine if another panel has some
  p <- study |>
    tidyplot(x = treatment, y = score) |>
    add_test_pvalue(hide_info = TRUE) |>
    split_plot(by = group)
  expect_no_warning(ggplot2::ggplot_build(p), message = "statistical comparisons")
})

test_that("tests are computed per facet panel", {
  p <- study |>
    tidyplot(x = treatment, y = score) |>
    add_test_pvalue(hide_info = TRUE) |>
    split_plot(by = group)
  r <- test_results(p)
  expect_equal(paste(r$PANEL, r$group1, r$group2), c("1 A B", "2 C D"))
})

test_that("tests follow later changes of the data", {
  p <- study |>
    tidyplot(x = treatment, y = score) |>
    add_test_pvalue(ref_group = "A", hide_info = TRUE) |>
    reorder_x_axis_levels("D")
  r <- test_results(p)
  expect_equal(r$group1, c("A", "A", "A"))
  expect_equal(r$group2, c("D", "B", "C"))
  # after renaming, the reference group is not present
  q <- study |>
    tidyplot(x = treatment, y = score) |>
    add_test_pvalue(ref_group = "A", hide_info = TRUE) |>
    rename_x_axis_levels(new_names = c("A" = "a"))
  w <- capture_warnings(ggplot2::ggplot_build(q))
  expect_true(any(grepl("renamed levels after adding the test", w)))
  expect_equal(unique(suppressWarnings(get_stats(q))$status), "skipped")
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

test_that("method.args are checked against the test function", {
  p <- study |> tidyplot(x = treatment, y = score)
  expect_error(add_test_pvalue(p, method_args = list(var.eqaul = TRUE)), "var.eqaul")
  expect_error(add_test_pvalue(p, method_args = list(TRUE)), "named list")
  expect_error(add_test_pvalue(p, method_args = list(paired = TRUE)), "paired_by")
  expect_error(add_test_pvalue(p, method_args = list(comparisons = list(c("A", "B")))), "comparisons")
  expect_error(add_test_pvalue(p, method = "wilcox_test", method_args = list(var.equal = TRUE)), "var.equal")
  expect_no_error(add_test_pvalue(p, method = "wilcox_test", method_args = list(exact = FALSE)))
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

test_that("display arguments are checked", {
  p <- study |> tidyplot(x = treatment, y = score)
  expect_error(add_test_pvalue(p, hide_ns = "foo"), "hide_ns")
  expect_error(add_test_pvalue(p, signif_symbols = c("*" = 0.05)), "ending with 1")
  expect_error(add_test_pvalue(p, signif_symbols = c(0.05, 1)), "signif_symbols")
  expect_error(add_test_pvalue(p, signif_symbols = c("*" = 0.05, "**" = 0.01, "ns" = 1)), "increasing")
  expect_error(add_test_pvalue(p, accuracy = 1), "accuracy")
  expect_error(add_test_pvalue(p, accuracy = "0.01"), "accuracy")
})

test_that("p values are shown with the given accuracy", {
  p <- study |> tidyplot(x = treatment, y = score)
  r <- test_results(p |> add_test_pvalue(ref_group = "A", accuracy = 0.001, hide_info = TRUE))
  expect_equal(r$label, format_p_value(r$p.adj, 0.001))
  r <- test_results(
    p |> add_test_pvalue(ref_group = "A", p_adjust_method = "holm", accuracy = 0.01, hide_info = TRUE)
  )
  expect_equal(r$label, format_p_value(stats::p.adjust(r$p, "holm"), 0.01))
  r <- test_results(p |> add_test_asterisks(ref_group = "A", hide_ns = FALSE, hide_info = TRUE))
  expect_equal(r$label, r$p.adj.signif)
})

test_that("label is no longer supported for computed tests", {
  p <- study |> tidyplot(x = treatment, y = score)
  # caught by name, not passed on to ggplot2 as the text of all labels
  expect_error(add_test_pvalue(p, label = "{p.adj}"), "accuracy")
  expect_error(p |> add_test_asterisks(label = "p.signif"), "no longer supported")
  expect_error(do.call(add_test_pvalue, list(p, label = "p")), "no longer supported")
  expect_no_error(add_test_pvalue(p, fontsize = 9))
})

test_that("labels of pre-computed statistics come from a column", {
  stat_df <- data.frame(
    group1 = c("A", "A"), group2 = c("B", "C"),
    p = c(0.0123, 0.00001), text = c("p = 0.01", "p < 0.001"),
    y.position = c(48, 52)
  )
  p <- study |> tidyplot(x = treatment, y = score)
  expect_equal(
    test_results(p |> add_test_pvalue_manual(data = stat_df, label = "p", accuracy = 0.001))$label,
    c("0.012", "< 0.001")
  )
  expect_equal(
    test_results(p |> add_test_pvalue_manual(data = stat_df, label = "text"))$label,
    c("p = 0.01", "p < 0.001")
  )
  # label has no default
  expect_error(add_test_pvalue_manual(p, data = stat_df), "label = \"p.adj\"", fixed = TRUE)
  expect_error(add_test_asterisks_manual(p, data = stat_df), "Columns of")
  expect_error(add_test_pvalue_manual(p, data = stat_df, label = 1), "name of a column")
  expect_error(add_test_pvalue_manual(p, data = stat_df, label = "q"), "name of a column")
  expect_error(
    add_test_pvalue_manual(p, data = stat_df, label = "{format_p_value(p, 0.01)}"),
    "Glue templates are no longer supported"
  )
})

test_that("significance symbols include the upper cutpoint, as stats::symnum()", {
  args <- list(cutpoints = c(0, 0.001, 0.01, 0.05, Inf), symbols = c("***", "**", "*", "ns"))
  p <- c(0, 0.001, 0.0011, 0.01, 0.05, 0.0501, 1, NA)
  expected <- as.character(stats::symnum(
    p, corr = FALSE, na = FALSE, cutpoints = args$cutpoints, symbols = args$symbols
  ))
  expected[is.na(p)] <- NA
  expect_equal(test_signif(p, args), expected)
})

test_that("Wilcoxon warnings are recorded in the notes", {
  r <- test_results(
    study |>
      tidyplot(x = treatment, y = score) |>
      add_test_pvalue(method = "wilcox_test", comparisons = list(c("A", "C")), hide_info = TRUE)
  )
  expect_match(r$notes, "exact")
})

test_that("unsupported methods are errors", {
  p <- study |> tidyplot(x = treatment, y = score)
  expect_error(add_test_pvalue(p, method = "sign_test"), "add_test_pvalue_manual")
  expect_no_error(add_test_pvalue(p, method = "wilcoxon"))
})

test_that("tests use untransformed values on a transformed axis", {
  p <- study |>
    tidyplot(x = treatment, y = score) |>
    add_test_pvalue(comparisons = list(c("A", "C")), hide_info = TRUE) |>
    adjust_y_axis(transform = "log10")
  expect_equal(
    test_results(p)$p,
    stats::t.test(
      study$score[study$treatment == "A"],
      study$score[study$treatment == "C"]
    )$p.value
  )
})

test_that("tests include values outside the scale limits", {
  p <- suppressMessages(
    study |>
      tidyplot(x = treatment, y = score) |>
      add_test_pvalue(comparisons = list(c("A", "C")), hide_info = TRUE) |>
      add(ggplot2::scale_y_continuous(limits = c(30, 60)))
  )
  r <- test_results(p)
  expect_equal(c(r$n1, r$n2), c(5, 5))
  expect_equal(
    r$p,
    stats::t.test(
      study$score[study$treatment == "A"],
      study$score[study$treatment == "C"]
    )$p.value
  )
})

test_that("the name of the test is taken from the result", {
  p <- study |> tidyplot(x = treatment, y = score)
  r <- test_results(
    p |> add_test_pvalue(comparisons = list(c("A", "C")), hide_info = TRUE)
  )
  expect_equal(r$method, "Welch Two Sample t-test")
  r <- test_results(
    p |>
      add_test_pvalue(
        comparisons = list(c("A", "C")),
        method = "wilcox_test",
        hide_info = TRUE
      )
  )
  expected <- suppressWarnings(stats::wilcox.test(
    study$score[study$treatment == "A"],
    study$score[study$treatment == "C"]
  ))
  expect_equal(r$method, expected$method)
  expect_equal(r$statistic_name, "W")
  expect_equal(r$p, expected$p.value)
})

test_that("horizontal plots give the same results as vertical plots", {
  v <- study |>
    tidyplot(x = dose, y = score, color = group) |>
    add_test_pvalue(hide_info = TRUE)
  h <- study |>
    tidyplot(x = score, y = dose, color = group) |>
    add_test_pvalue(hide_info = TRUE)
  rv <- test_results(v)
  rh <- test_results(h)
  expect_equal(rh$p, rv$p)
  expect_equal(rh$ymin, rv$xmin)
  expect_equal(rh$ymax, rv$xmax)
  expect_equal(rh$x, rv$y)
  expect_true(all(rh$flipped_aes))
})

test_that("tests need one discrete and one continuous axis", {
  expect_error(
    study |> tidyplot(x = score, y = age) |> add_test_pvalue(),
    "one discrete and one continuous axis"
  )
})

test_that("pre-computed statistics are drawn with labels and hiding", {
  stat_df <- data.frame(
    group1 = c("A", "A", "B"),
    group2 = c("B", "C", "C"),
    p = c(0.03, 0.001, 0.4),
    p.signif = c("*", "***", "ns"),
    y.position = c(48, 52, 56)
  )
  p <- study |> tidyplot(x = treatment, y = score)
  r <- test_results(p |> add_test_pvalue_manual(data = stat_df, label = "p"))
  expect_equal(r$label, c("0.0300", "0.0010", "0.4000"))
  expect_equal(r$xmin, c(1, 1, 2))
  expect_true(all(r$shown))
  r <- test_results(p |> add_test_asterisks_manual(data = stat_df, label = "p.signif"))
  expect_equal(r$label, c("*", "***", "ns"))
  expect_equal(r$shown, c(TRUE, TRUE, FALSE))
  expect_error(
    add_test_pvalue_manual(p, data = stat_df[c("group1", "p")], label = "p"),
    "group2"
  )
})

test_that("pre-computed statistics work in horizontal plots", {
  stat_df <- data.frame(
    group1 = c("A", "A"), group2 = c("B", "C"),
    p = c(0.025, 0.001), y.position = 50
  )
  rv <- test_results(
    study |> tidyplot(x = treatment, y = score) |> add_test_pvalue_manual(data = stat_df, label = "p")
  )
  rh <- test_results(
    study |> tidyplot(x = score, y = treatment) |> add_test_pvalue_manual(data = stat_df, label = "p")
  )
  expect_equal(rh$ymin, rv$xmin)
  expect_equal(rh$ymax, rv$xmax)
  expect_equal(rh$x, rv$y)
  expect_true(all(rh$flipped_aes))
  # explicit orientation gives the same result as detection
  rh2 <- test_results(
    study |>
      tidyplot(x = score, y = treatment) |>
      add_test_pvalue_manual(data = stat_df, label = "p", orientation = "y")
  )
  expect_equal(rh2$x, rh$x)
  expect_error(
    study |>
      tidyplot(x = treatment, y = score) |>
      add_test_pvalue_manual(data = stat_df, label = "p", orientation = "z"),
    "must be"
  )
})

test_that("plots with tests can be built and drawn", {
  p <- study |>
    tidyplot(x = dose, y = score, color = group) |>
    add_mean_bar(alpha = 0.4) |>
    add_test_asterisks(hide_info = TRUE)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(ggplot2::ggplotGrob(p))
})

test_that("get_stats() returns one row per comparison of all test layers", {
  p <- study |>
    tidyplot(x = dose, y = score, color = group) |>
    add_test_pvalue(p_adjust_method = "holm", hide_info = TRUE) |>
    add_test_asterisks(hide_info = TRUE)
  s <- get_stats(p)
  expect_s3_class(s, "tbl_df")
  expect_equal(s$test, c(1, 1, 2, 2))
  expect_equal(s$axis_group, c("high", "low", "high", "low"))
  expect_true(all(is.na(s$facet)))
  expect_false("shown" %in% names(s))
  expect_equal(s$p.adjust.method, c("holm", "holm", "none", "none"))
  expect_equal(s$p.adj[1:2], stats::p.adjust(s$p[1:2], "holm"))
  expect_true(all(c("n1", "n2", "statistic", "df", "status", "notes") %in% names(s)))
})

test_that("get_stats() reports facet variables", {
  s <- study |>
    tidyplot(x = treatment, y = score) |>
    add_test_pvalue(hide_info = TRUE) |>
    split_plot(by = group) |>
    get_stats()
  expect_equal(s$facet, c("group = placebo", "group = treatment"))
  expect_equal(paste(s$group1, s$group2), c("A B", "C D"))
  d <- data.frame(
    x = rep(c("a", "b"), 16),
    r = rep(c("u", "v"), each = 16),
    c = rep(rep(c("m", "n"), each = 8), 2),
    y = c(1:32) + rep(c(0, 3), 16)
  )
  s <- d |>
    tidyplot(x = x, y = y) |>
    add_test_pvalue(hide_info = TRUE) |>
    split_plot(rows = r, cols = c) |>
    get_stats()
  expect_equal(
    unique(s$facet),
    c("r = u, c = m", "r = u, c = n", "r = v, c = m", "r = v, c = n")
  )
})

test_that("get_stats() columns do not depend on variable names", {
  s <- study |>
    dplyr::rename(method = dose, p = group) |>
    tidyplot(x = method, y = score, color = p) |>
    add_test_pvalue(hide_info = TRUE) |>
    get_stats()
  expect_equal(anyDuplicated(names(s)), 0)
  expect_equal(s$axis_group, c("high", "low"))
  expect_equal(s$method, rep("Welch Two Sample t-test", 2))
})

test_that("get_stats() matches the labels drawn", {
  p <- study |>
    tidyplot(x = treatment, y = score) |>
    add_test_pvalue(p_adjust_method = "holm", hide_info = TRUE)
  expect_equal(
    test_results(p)$label,
    format_p_value(get_stats(p)$p.adj, 0.0001)
  )
})

test_that("get_stats() returns the groups table", {
  d <- study
  d$score[d$dose == "high" & d$group == "placebo"] <- NA
  p <- d |>
    tidyplot(x = dose, y = score, color = group) |>
    add_test_pvalue(hide_info = TRUE)
  g <- suppressWarnings(get_stats(p, table = "groups"))
  expect_equal(names(g), c("test", "facet", "axis_group", "group", "n", "letters"))
  expect_equal(g$axis_group, c("high", "high", "low", "low"))
  expect_equal(g$group, c("placebo", "treatment", "placebo", "treatment"))
  expect_equal(g$n, c(0, 5, 5, 5))
  # per panel of split_plot()
  g <- study |>
    tidyplot(x = treatment, y = score) |>
    add_test_pvalue(hide_info = TRUE) |>
    split_plot(by = group) |>
    get_stats(table = "groups")
  expect_equal(g$facet, rep(c("group = placebo", "group = treatment"), each = 2))
  expect_equal(g$group, c("A", "B", "C", "D"))
  expect_error(get_stats(p, table = "pairs"), "table")
})

test_that("get_stats() keeps its columns when there are no results", {
  p <- study |>
    tidyplot(x = treatment, y = score, color = group) |>
    add_test_pvalue(hide_info = TRUE)
  s <- suppressWarnings(get_stats(p))
  expect_equal(nrow(s), 0)
  expect_equal(names(s), names(stats_table_template("comparisons")))
  # groups are still reported
  expect_equal(nrow(suppressWarnings(get_stats(p, table = "groups"))), 4)
})

test_that("get_stats() needs a plot with tests", {
  p <- study |> tidyplot(x = treatment, y = score)
  expect_error(get_stats(p), "no statistical tests")
})

# Post-hoc and overall tests ---------------------------------------------------

# Unequal group sizes and ties
multi_group_data <- function() {
  d <- study
  d$score[3] <- NA
  d$score[7] <- d$score[8]
  d
}

multi_group_stats <- function(method, ...) {
  p <- multi_group_data() |>
    tidyplot(x = treatment, y = score) |>
    add_test_pvalue(method = method, hide_info = TRUE, ...)
  suppressWarnings(get_stats(p))
}

test_that("Tukey's HSD matches stats::TukeyHSD()", {
  s <- multi_group_stats("tukey_hsd")
  d <- multi_group_data()
  tk <- stats::TukeyHSD(stats::aov(score ~ treatment, data = d))$treatment
  expected <- tk[paste(s$group2, s$group1, sep = "-"), "p adj"]
  expect_equal(s$p, unname(expected))
  expect_equal(s$p.adj, s$p)
  expect_equal(c(s$n1[1], s$n2[1]), c(4, 5))
  expect_equal(s$method[1], "Tukey's HSD (Tukey-Kramer)")
  # adjusted for all pairs of groups, also when only some are shown
  r <- multi_group_stats("tukey_hsd", ref_group = "A")
  expect_equal(r$p, s$p[s$group1 == "A"])
})

test_that("Games-Howell test matches rstatix", {
  s <- multi_group_stats("games_howell")
  # rstatix::games_howell_test(score ~ treatment) on multi_group_data()
  expected <- c(
    3.10314445156190e-03, 1.07733231819449e-02, 5.28108419439732e-06,
    2.97641186025970e-02, 1.48565809320289e-03, 1.46794484543036e-01
  )
  expect_equal(paste(s$group1, s$group2), c("A B", "A C", "A D", "B C", "B D", "C D"))
  expect_equal(s$p, expected, tolerance = 1e-9)
})

test_that("Dunn's test matches rstatix", {
  s <- multi_group_stats("dunn_test")
  # rstatix::dunn_test(score ~ treatment, p_adjust_method = "none"), which
  # reports group2 - group1
  expected_z <- c(
    1.19365074909621, 3.79315682490573, 2.57298050360738,
    2.75719256091082, 1.46300013436084, -1.29419242654998
  )
  expected_p <- c(
    0.232614613518001973, 0.000148744149241648, 0.010082688733384483,
    0.005830000790212463, 0.143467342183492913, 0.195598962110269642
  )
  expect_equal(s$statistic, -expected_z, tolerance = 1e-9)
  expect_equal(s$p, expected_p, tolerance = 1e-9)
  h <- multi_group_stats("dunn_test", p_adjust_method = "holm")
  expect_equal(h$p.adj, stats::p.adjust(expected_p, "holm"), tolerance = 1e-9)
})

test_that("post-hoc tests work within color groups", {
  s <- suppressWarnings(
    study |>
      tidyplot(x = dose, y = score, color = group) |>
      add_test_pvalue(method = "tukey_hsd", hide_info = TRUE) |>
      get_stats()
  )
  expect_equal(s$axis_group, c("high", "low"))
  expect_true(all(s$status == "computed"))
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

test_that("groups without variation fail instead of giving p = 0", {
  # 0.1 + 0.2 and 0.3 differ by a rounding error only
  constant <- list(
    data.frame(x = rep(c("a", "b", "c"), each = 3), y = rep(1:3, each = 3)),
    data.frame(x = rep(c("a", "b"), each = 3), y = c(0.1 + 0.2, 0.3, 0.3, 1, 1, 1)),
    data.frame(x = rep(c("a", "b"), each = 3), y = 0)
  )
  for (d in constant) {
    p <- d |> tidyplot(x = x, y = y)
    for (method in c("tukey_hsd", "games_howell")) {
      expect_warning(
        res <- get_stats(p |> add_test_pvalue(method = method)),
        "no variation within the groups"
      )
      expect_true(all(res$status == "failed"))
      expect_true(all(is.na(res$p)))
    }
    for (method in c("anova", "welch_anova")) {
      expect_warning(
        res <- get_stats(p |> add_test_omnibus(method = method), "omnibus"),
        "no variation within the groups"
      )
      expect_equal(res$status, "failed")
      expect_true(is.na(res$p))
    }
  }

  # a single group with variation is enough, also with small values
  d <- data.frame(x = rep(c("a", "b"), each = 3), y = c(1, 1, 1, 2, 3, 4) * 1e-12)
  p <- d |> tidyplot(x = x, y = y)
  expect_equal(
    get_stats(p |> add_test_pvalue(method = "tukey_hsd"))$p,
    stats::TukeyHSD(stats::aov(y ~ x, d))$x[, "p adj"],
    ignore_attr = TRUE
  )
  expect_equal(
    get_stats(p |> add_test_omnibus(), "omnibus")$p,
    stats::oneway.test(y ~ x, d, var.equal = TRUE)$p.value
  )
})

test_that("add_test_omnibus() matches base R", {
  d <- multi_group_data()
  omnibus <- function(method) {
    p <- d |>
      tidyplot(x = treatment, y = score) |>
      add_test_omnibus(method = method)
    get_stats(p, table = "omnibus")
  }
  anova <- stats::oneway.test(score ~ treatment, data = d, var.equal = TRUE)
  o <- omnibus("anova")
  expect_equal(o$p, anova$p.value)
  expect_equal(c(o$df1, o$df2), unname(anova$parameter))
  expect_equal(o$statistic_name, "F")
  expect_equal(o$method, anova$method)
  welch <- stats::oneway.test(score ~ treatment, data = d)
  expect_equal(omnibus("welch_anova")$p, welch$p.value)
  kruskal <- stats::kruskal.test(score ~ treatment, data = d)
  o <- omnibus("kruskal_wallis")
  expect_equal(o$p, kruskal$p.value)
  expect_true(is.na(o$df2))
  # no pairwise comparisons, no warning about them
  p <- d |> tidyplot(x = treatment, y = score) |> add_test_omnibus()
  expect_no_warning(ggplot2::ggplot_build(p))
  expect_equal(nrow(get_stats(p)), 0)
  # brackets alone have no overall test
  q <- d |> tidyplot(x = treatment, y = score) |> add_test_pvalue(hide_info = TRUE)
  expect_equal(nrow(suppressWarnings(get_stats(q, table = "omnibus"))), 0)
  expect_error(add_test_omnibus(p, method = "tukey"), "method")
})

test_that("overall tests are made per block and labeled at the top", {
  p <- study |>
    tidyplot(x = dose, y = score, color = group) |>
    add_test_omnibus()
  o <- get_stats(p, table = "omnibus")
  expect_equal(o$axis_group, c("high", "low"))
  expected <- stats::oneway.test(
    score ~ group,
    data = study[study$dose == "high", ],
    var.equal = TRUE
  )$p.value
  expect_equal(o$p[1], expected)
  built <- ggplot2::ggplot_build(p)$data[[1]]
  omnibus <- built[built$row_type == "omnibus", ]
  expect_equal(omnibus$label[1], paste0("ANOVA\np = ", format_p_value(expected, 0.0001)))
  expect_equal(omnibus$x, c(1, 2))
  expect_equal(omnibus$y, c(Inf, Inf))
  # one label per panel, at the start of the discrete axis
  q <- study |>
    tidyplot(x = treatment, y = score) |>
    add_test_omnibus() |>
    split_plot(by = group)
  built <- ggplot2::ggplot_build(q)$data[[1]]
  omnibus <- built[built$row_type == "omnibus", ]
  expect_equal(omnibus$label, rep("ANOVA, p = ", 2) |> paste0(format_p_value(get_stats(q, table = "omnibus")$p, 0.0001)))
  expect_equal(omnibus$x, c(0.5, 0.5))
})

test_that("the padding of overall tests does not depend on the order of layers", {
  b <- study |> tidyplot(x = treatment, y = score)
  first <- b |> add_test_omnibus() |> add_test_pvalue()
  second <- b |> add_test_pvalue() |> add_test_omnibus()
  expect_equal(first$tidyplot$padding_y, second$tidyplot$padding_y)
  expect_equal(second$tidyplot$padding_y[[2]], 0.15 + 0.1)
  # adding the overall test twice does not add its padding twice
  twice <- b |> add_test_omnibus() |> add_test_omnibus(method = "kruskal_wallis")
  expect_equal(twice$tidyplot$padding_y, (b |> add_test_omnibus())$tidyplot$padding_y)
  # horizontal plots and labels above groups
  h <- study |> tidyplot(x = score, y = treatment) |> add_test_omnibus()
  expect_equal(h$tidyplot$padding_x[[2]], b$tidyplot$padding_y[[2]] + 0.1)
  g <- study |> tidyplot(x = dose, y = score, color = group) |> add_test_omnibus()
  expect_equal(g$tidyplot$padding_y[[2]], b$tidyplot$padding_y[[2]] + 0.2)
})

test_that("overall tests add no caption and keep the caption of comparisons", {
  b <- study |> tidyplot(x = treatment, y = score)
  expect_null((b |> add_test_omnibus())$labels$caption)
  pairwise <- (b |> add_test_pvalue(method = "tukey_hsd"))$labels$caption
  expect_equal((b |> add_test_omnibus() |> add_test_pvalue(method = "tukey_hsd"))$labels$caption, pairwise)
  expect_equal((b |> add_test_pvalue(method = "tukey_hsd") |> add_test_omnibus())$labels$caption, pairwise)
  expect_warning(add_test_omnibus(b, hide_info = TRUE), "hide_info")
})

test_that("overall tests need two groups with values", {
  p <- study |>
    tidyplot(x = treatment, y = score, color = group) |>
    add_test_omnibus()
  expect_warning(ggplot2::ggplot_build(p), "Overall tests not computed: 4 of 4")
  o <- suppressWarnings(get_stats(p, table = "omnibus"))
  expect_equal(o$status, rep("skipped", 4))
  expect_equal(names(o), names(stats_table_template("omnibus")))
})

# Compact letters --------------------------------------------------------------

test_that("compact letters follow the insert-absorb algorithm", {
  g <- c("1", "2", "3", "4")
  expect_equal(test_cld(g, list()), rep("a", 4))
  expect_equal(test_cld(g[1:3], list(c("1", "3"))), c("a", "ab", "b"))
  # example of Piepho (2004)-type overlap, as multcompView::multcompLetters()
  expect_equal(
    test_cld(g, list(c("1", "3"), c("1", "4"), c("2", "4"))),
    c("a", "ab", "bc", "c")
  )
  all_pairs <- asplit(utils::combn(g, 2), 2)
  expect_equal(test_cld(g, all_pairs), c("a", "b", "c", "d"))
  expect_equal(test_cld(character(), list()), character())
})

test_that("groups share a letter exactly if they are not different", {
  set.seed(42)
  share <- function(a, b) length(intersect(strsplit(a, "")[[1]], strsplit(b, "")[[1]])) > 0
  for (i in 1:200) {
    k <- sample(2:9, 1)
    g <- as.character(seq_len(k))
    pairs <- asplit(utils::combn(g, 2), 2)
    different <- stats::runif(length(pairs)) < stats::runif(1)
    l <- stats::setNames(test_cld(g, pairs[different]), g)
    shared <- vapply(pairs, function(p) share(l[[p[1]]], l[[p[2]]]), logical(1))
    expect_equal(shared, !different)
  }
})

test_that("add_test_letters() shows letters from all pairwise comparisons", {
  p <- study |>
    tidyplot(x = treatment, y = score) |>
    add_test_letters(hide_info = TRUE)
  s <- get_stats(p)
  expect_equal(nrow(s), 6)
  expect_equal(s$method[1], "Tukey's HSD (Tukey-Kramer)")
  g <- get_stats(p, table = "groups")
  # A-B and B-D are not significant
  expect_equal(g$letters, c("a", "ab", "c", "b"))
  built <- ggplot2::ggplot_build(p)$data[[1]]
  expect_false(any(built$shown[built$row_type == "comparison"]))
  labels <- built[built$row_type == "group", ]
  expect_equal(labels$label, g$letters)
  expect_true(all(labels$shown))
  # letters above the highest value of each group
  top <- tapply(study$score, study$treatment, max)
  expect_true(all(labels$y > top[labels$group]))
  # the axis is not extended by hidden brackets
  expect_lt(max(built$y, na.rm = TRUE), max(study$score) * 1.2)
})

test_that("add_test_letters() uses alpha and p.adjust.method", {
  p <- study |> tidyplot(x = treatment, y = score)
  letters_of <- function(...) {
    get_stats(p |> add_test_letters(hide_info = TRUE, ...), table = "groups")$letters
  }
  # with a stricter alpha, fewer pairs count as different
  s <- get_stats(p |> add_test_letters(hide_info = TRUE))
  strict <- letters_of(alpha = 0.001)
  expected <- test_cld(c("A", "B", "C", "D"), unname(Map(c, s$group1, s$group2))[s$p.adj <= 0.001])
  expect_equal(strict, expected)
  t_holm <- get_stats(p |> add_test_letters(method = "t_test", p_adjust_method = "holm", hide_info = TRUE))
  expect_equal(t_holm$p.adj, stats::p.adjust(t_holm$p, "holm"))
})

test_that("letters are computed per group of the discrete axis and per panel", {
  g <- study |>
    tidyplot(x = dose, y = score, color = group) |>
    add_test_letters(method = "t_test", hide_info = TRUE) |>
    get_stats(table = "groups")
  expect_equal(g$axis_group, c("high", "high", "low", "low"))
  expect_equal(g$letters, c("a", "b", "a", "b"))
  g <- study |>
    tidyplot(x = treatment, y = score) |>
    add_test_letters(hide_info = TRUE) |>
    split_plot(by = group) |>
    get_stats(table = "groups")
  expect_equal(g$facet, rep(c("group = placebo", "group = treatment"), each = 2))
  expect_equal(g$letters[g$facet == "group = treatment"], c("a", "b"))
})

test_that("groups without values get no letters", {
  d <- study
  d$score[d$treatment == "D"] <- NA
  g <- suppressWarnings(
    d |>
      tidyplot(x = treatment, y = score) |>
      add_test_letters(hide_info = TRUE) |>
      get_stats(table = "groups")
  )
  expect_true(is.na(g$letters[g$group == "D"]))
  expect_false(anyNA(g$letters[g$group != "D"]))
})

test_that("arguments of add_test_letters() are checked", {
  p <- study |> tidyplot(x = treatment, y = score)
  expect_error(add_test_letters(p, alpha = 1), "alpha")
  expect_error(add_test_letters(p, alpha = c(0.01, 0.05)), "alpha")
  expect_error(add_test_letters(p, p_adjust_method = "holm"), "already adjusted")
  expect_error(add_test_letters(p, method = "sign_test"), "add_test_pvalue_manual")
  expect_error(add_test_letters(study |> tidyplot(x = score, y = age)), "discrete")
})

# Deprecated argument names --------------------------------------------------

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

# Regression tests of the code review ------------------------------------------

test_that("label is caught when forwarded by a wrapper function", {
  my_test <- function(plot, ...) add_test_pvalue(plot, ...)
  p <- study |> tidyplot(x = treatment, y = score)
  expect_error(my_test(p, ref_group = "A", label = "custom"), "no longer supported")
})

test_that("hide_ns hides the last interval, whatever its symbol", {
  d <- data.frame(
    g = rep(c("A", "B", "C"), each = 5),
    y = c(1:5, c(1.2, 2.1, 3.3, 4, 5.2), 11:15)
  )
  shown <- function(...) {
    test_results(d |> tidyplot(x = g, y = y) |> add_test_asterisks(hide_info = TRUE, ...))$shown
  }
  default <- shown()
  expect_equal(shown(signif_symbols = c("*" = 0.05, "n.s." = 1)), default)
  expect_equal(shown(signif_symbols = c("*" = 0.05, " " = 1)), default)
  expect_false(all(default))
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

test_that("letters and asterisks agree at p.adj equal to alpha", {
  p <- study |> tidyplot(x = treatment, y = score)
  s <- get_stats(p |> add_test_letters(hide_info = TRUE))
  # alpha exactly at a p value: that pair counts as different, as "*" would
  alpha <- s$p.adj[s$group1 == "B" & s$group2 == "D"]
  g <- get_stats(p |> add_test_letters(alpha = alpha, hide_info = TRUE), table = "groups")
  shares <- function(a, b) length(intersect(strsplit(a, "")[[1]], strsplit(b, "")[[1]])) > 0
  expect_false(shares(g$letters[g$group == "B"], g$letters[g$group == "D"]))
})

test_that("a failed computation gives no misleading second warning", {
  local_mocked_bindings(test_block = function(...) stop("bug"))
  p <- study |> tidyplot(x = treatment, y = score) |> add_test_pvalue(hide_info = TRUE)
  w <- capture_warnings(ggplot2::ggplot_build(p))
  expect_length(w, 1)
  expect_match(w, "Computation failed")
})

test_that("brackets of color groups line up with groups that have values", {
  d <- data.frame(x = "a", g = rep(c("u", "v", "w"), each = 4), y = c(1:4, 3:6, NA, NA, NA, NA))
  b <- suppressWarnings(ggplot2::ggplot_build(
    d |> tidyplot(x = x, y = y, color = g) |> add_mean_dash() |> add_test_pvalue(hide_info = TRUE)
  ))
  dash <- sort(unique(b$data[[1]]$x))
  r <- b$data[[2]]
  uv <- r[r$row_type == "comparison" & r$group1 == "u" & r$group2 == "v", ]
  expect_equal(c(uv$xmin, uv$xmax), dash)
})

test_that("hide_ns of pre-computed statistics follows the label shown", {
  stat_df <- data.frame(
    group1 = "A", group2 = c("B", "C", "D"), y.position = 50,
    p = c(0.2, 0.03, 0.001), p.adj = c(0.2, 0.06, 0.003),
    p.signif = c("ns", "*", "**"), p.adj.signif = c("ns", "ns", "**"),
    custom = c("x", "y", "z"), custom_ns = c("a", "ns", "b")
  )
  p <- study |> tidyplot(x = treatment, y = score)
  shown <- function(data, label) {
    d <- ggplot2::layer_data(p |> add_test_pvalue_manual(data, label = label, hide_ns = TRUE))
    d$shown
  }
  unadjusted <- c(FALSE, TRUE, TRUE)
  adjusted <- c(FALSE, FALSE, TRUE)
  expect_equal(shown(stat_df, "p"), unadjusted)
  expect_equal(shown(stat_df, "p.signif"), unadjusted)
  expect_equal(shown(stat_df, "p.adj"), adjusted)
  expect_equal(shown(stat_df, "p.adj.signif"), adjusted)
  expect_equal(shown(stat_df, "custom"), adjusted)
  expect_equal(shown(stat_df, "custom_ns"), c(TRUE, FALSE, TRUE))

  # only one of the columns, as returned by rstatix
  only_adj <- stat_df[names(stat_df) != "p.signif"]
  expect_equal(shown(only_adj, "p.adj"), adjusted)
  expect_equal(shown(only_adj, "p"), adjusted)
  only_p <- stat_df[names(stat_df) != "p.adj.signif"]
  expect_equal(shown(only_p, "p.adj"), unadjusted)
  # none of them: nothing is hidden
  expect_equal(shown(stat_df[c("group1", "group2", "y.position", "p")], "p"), rep(TRUE, 3))
})

test_that("hide_ns of pre-computed statistics is TRUE or FALSE", {
  p <- study |> tidyplot(x = treatment, y = score)
  stat_df <- data.frame(group1 = "A", group2 = "B", p = 0.5, p.signif = "ns", y.position = 50)
  expect_error(add_test_pvalue_manual(p, data = stat_df, label = "p", hide_ns = "p"), "TRUE")
  r <- test_results(p |> add_test_pvalue_manual(data = stat_df, label = "p", hide_ns = TRUE))
  expect_false(r$shown)
})
