# Are the results reported properly? Tables of get_stats(), and comparisons that
# could not be computed.

# Tables of get_stats() ---------------------------------------------------------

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

# Comparisons that are not computed ---------------------------------------------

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

test_that("overall tests need two groups with values", {
  p <- study |>
    tidyplot(x = treatment, y = score, color = group) |>
    add_test_omnibus()
  expect_warning(ggplot2::ggplot_build(p), "Overall tests not computed: 4 of 4")
  o <- suppressWarnings(get_stats(p, table = "omnibus"))
  expect_equal(o$status, rep("skipped", 4))
  expect_equal(names(o), names(stats_table_template("omnibus")))
})

test_that("a failed computation gives no misleading second warning", {
  local_mocked_bindings(test_block = function(...) stop("bug"))
  p <- study |> tidyplot(x = treatment, y = score) |> add_test_pvalue(hide_info = TRUE)
  w <- capture_warnings(ggplot2::ggplot_build(p))
  expect_length(w, 1)
  expect_match(w, "Computation failed")
})

test_that("warnings of a test are recorded in the notes, not raised", {
  # a test that always warns: which tests of base R warn depends on the R
  # version, e.g. `wilcox.test()` with ties only before R 4.6.0
  local_mocked_bindings(test_function = function(method) {
    function(x, y, paired, ...) {
      warning("p value is approximate")
      stats::t.test(x, y)
    }
  })
  p <- study |>
    tidyplot(x = treatment, y = score) |>
    add_test_pvalue(comparisons = list(c("A", "C")), hide_info = TRUE)
  expect_no_warning(s <- get_stats(p))
  expect_equal(s$status, "computed")
  expect_equal(s$notes, "p value is approximate")
})
