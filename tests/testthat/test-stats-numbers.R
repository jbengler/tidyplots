# Are the right groups compared, and are the numbers right? Results are checked
# against base R and rstatix.

# Pairs of groups compared ------------------------------------------------------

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

# t test and Wilcoxon test ------------------------------------------------------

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

# Paired tests ------------------------------------------------------------------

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

# Adjusted p values and significance symbols ------------------------------------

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

test_that("significance symbols include the upper cutpoint, as stats::symnum()", {
  args <- list(cutpoints = c(0, 0.001, 0.01, 0.05, Inf), symbols = c("***", "**", "*", "ns"))
  p <- c(0, 0.001, 0.0011, 0.01, 0.05, 0.0501, 1, NA)
  expected <- as.character(stats::symnum(
    p, corr = FALSE, na = FALSE, cutpoints = args$cutpoints, symbols = args$symbols
  ))
  expected[is.na(p)] <- NA
  expect_equal(test_signif(p, args), expected)
})

# Post-hoc tests ----------------------------------------------------------------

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

# Overall tests -----------------------------------------------------------------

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

# Compact letters ---------------------------------------------------------------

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

test_that("letters and asterisks agree at p.adj equal to alpha", {
  p <- study |> tidyplot(x = treatment, y = score)
  s <- get_stats(p |> add_test_letters(hide_info = TRUE))
  # alpha exactly at a p value: that pair counts as different, as "*" would
  alpha <- s$p.adj[s$group1 == "B" & s$group2 == "D"]
  g <- get_stats(p |> add_test_letters(alpha = alpha, hide_info = TRUE), table = "groups")
  shares <- function(a, b) length(intersect(strsplit(a, "")[[1]], strsplit(b, "")[[1]])) > 0
  expect_false(shares(g$letters[g$group == "B"], g$letters[g$group == "D"]))
})
