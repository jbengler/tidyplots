# Does the plot show the results correctly? Positions of brackets, labels, and
# letters, and hiding. The appearance is checked with images in
# test-add-stats.R, and drawing in all plot layouts in test-stat-smoke.R.

# Brackets ----------------------------------------------------------------------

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

test_that("plots with tests can be built and drawn", {
  p <- study |>
    tidyplot(x = dose, y = score, color = group) |>
    add_mean_bar(alpha = 0.4) |>
    add_test_asterisks(hide_info = TRUE)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  expect_no_error(ggplot2::ggplotGrob(p))
})

# Labels and hiding -------------------------------------------------------------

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

# Letters and overall tests -----------------------------------------------------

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

# Pre-computed statistics -------------------------------------------------------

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
