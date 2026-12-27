if (Sys.getenv("CI") == "true") {
  testthat::skip("Skipping vdiffr tests on CI")
}
# Snapshots are not compared on CRAN
testthat::skip_on_cran()

test_that("stats work", {
  p2 <-
    study |>
    tidyplot(treatment, score, color = treatment) |>
    add_mean_bar(alpha = 0.4) |>
    add_sem_errorbar()

  p2 |>
    add_test_pvalue() |>
    vdiffr::expect_doppelganger("add stats pvalue no ref.group", fig = _)
  p2 |>
    add_test_pvalue(ref_group = "A") |>
    vdiffr::expect_doppelganger("add stats pvalue ref.group", fig = _)
  p2 |>
    add_test_pvalue(comparisons = list(c("A", "D"), c("B", "C"))) |>
    vdiffr::expect_doppelganger("add stats pvalue comparisons", fig = _)
  p2 |>
    add_test_pvalue(ref_group = "A", p_adjust_method = "bonferroni") |>
    vdiffr::expect_doppelganger(
      "add stats pvalue ref.group bonferroni",
      fig = _
    )
  p2 |>
    add_test_asterisks(ref_group = "A", p_adjust_method = "bonferroni") |>
    vdiffr::expect_doppelganger(
      "add stats asterisks ref.group bonferroni",
      fig = _
    )
  p2 |>
    add_test_asterisks(comparisons = list(c("A", "D"), c("B", "C"))) |>
    vdiffr::expect_doppelganger("add stats asterisks comparisons", fig = _)

  p3 <-
    study |>
    tidyplot(x = dose, y = score, color = group) |>
    add_mean_bar(alpha = 0.4) |>
    add_sem_errorbar() |>
    add_data_points_beeswarm()

  p3 |>
    add_test_pvalue() |>
    vdiffr::expect_doppelganger("add grouped stats pvalue", fig = _)
  p3 |>
    add_test_pvalue(p_adjust_method = "bonferroni") |>
    vdiffr::expect_doppelganger("add grouped stats pvalue bonferroni", fig = _)
  p3 |>
    add_test_asterisks(p_adjust_method = "bonferroni") |>
    vdiffr::expect_doppelganger(
      "add grouped stats asterisks bonferroni",
      fig = _
    )
})


test_that("paired stats work", {
  x <- c(2.3, 4.5, 6.3, 3.4, 7.8, 6.7)
  df <- data.frame(
    x = c(x, x + c(0.8, 0.75)),
    group = paste0("g", rep(c(1, 2), each = 6)),
    batch = paste0("b", c(1:6, 1:6)),
    control = paste0("c", c(1:6, 6:1))
  )

  df |>
    tidyplot(group, x, color = group) |>
    add_boxplot() |>
    add_data_points_beeswarm() |>
    add_test_pvalue(paired_by = control) |>
    add_line(group = control, color = "black") |>
    vdiffr::expect_doppelganger("add paired stats pvalue", fig = _)

  df |>
    tidyplot(group, x, color = group) |>
    add_boxplot() |>
    add_data_points_beeswarm() |>
    add_test_pvalue(paired_by = batch) |>
    add_line(group = batch, color = "black") |>
    vdiffr::expect_doppelganger("add paired stats pvalue control", fig = _)

  df |>
    tidyplot(group, x, color = group) |>
    add_boxplot() |>
    add_data_points_beeswarm() |>
    add_test_asterisks(paired_by = control) |>
    add_line(group = control, color = "black") |>
    vdiffr::expect_doppelganger("add paired stats asterisks", fig = _)

  df |>
    tidyplot(group, x, color = group) |>
    add_boxplot() |>
    add_data_points_beeswarm() |>
    add_test_asterisks(paired_by = batch) |>
    add_line(group = batch, color = "black") |>
    vdiffr::expect_doppelganger("add paired stats asterisks control", fig = _)
})


test_that("manual stats work", {
  stat_df <- data.frame(
    group1 = c("A", "A"),
    group2 = c("B", "C"),
    p = c(0.03, 0.001),
    p.signif = c("*", "***"),
    y.position = c(48, 52)
  )

  p <- study |>
    tidyplot(treatment, score, color = treatment) |>
    add_mean_bar(alpha = 0.4) |>
    add_sem_errorbar()

  p |>
    add_test_pvalue_manual(data = stat_df, label = "p") |>
    vdiffr::expect_doppelganger("add manual stats pvalue", fig = _)

  p |>
    add_test_asterisks_manual(data = stat_df, label = "p.signif") |>
    vdiffr::expect_doppelganger("add manual stats asterisks", fig = _)
})

test_that("method.args are passed on to the test", {
  first_p <- function(p) {
    d <- ggplot2::layer_data(p, 2)
    d$p[1]
  }
  ab <- study[study$treatment %in% c("A", "B"), ]
  welch <- stats::t.test(score ~ treatment, data = ab)$p.value
  student <- stats::t.test(score ~ treatment, data = ab, var.equal = TRUE)$p.value

  p <- study |>
    tidyplot(x = treatment, y = score) |>
    add_data_points()

  expect_equal(first_p(p |> add_test_pvalue()), welch)
  expect_equal(
    first_p(p |> add_test_pvalue(method_args = list(var.equal = TRUE))),
    student
  )
  expect_equal(
    first_p(p |> add_test_asterisks(method_args = list(var.equal = TRUE))),
    student
  )
})

test_that("stats in horizontal plots work", {
  study |>
    tidyplot(x = score, y = treatment, color = treatment) |>
    add_mean_dash() |>
    add_sem_errorbar() |>
    add_data_points() |>
    add_test_pvalue(ref_group = "A") |>
    vdiffr::expect_doppelganger("add stats pvalue horizontal", fig = _)
  study |>
    tidyplot(x = score, y = dose, color = group) |>
    add_mean_dash() |>
    add_data_points() |>
    add_test_asterisks(hide_ns = FALSE) |>
    vdiffr::expect_doppelganger("add grouped stats asterisks horizontal", fig = _)
})

test_that("manual stats in horizontal plots work", {
  stat_df <- data.frame(
    group1 = c("A", "A"), group2 = c("B", "C"),
    p = c(0.025, 0.001), p.signif = c("*", "**"), y.position = 50
  )
  study |>
    tidyplot(x = score, y = treatment, color = treatment) |>
    add_mean_dash() |>
    add_data_points() |>
    add_test_asterisks_manual(data = stat_df, label = "p.signif") |>
    vdiffr::expect_doppelganger("add manual stats asterisks horizontal", fig = _)
})

test_that("post-hoc and omnibus tests work", {
  study |>
    tidyplot(x = treatment, y = score, color = treatment) |>
    add_mean_dash() |>
    add_data_points() |>
    add_test_omnibus(method = "anova") |>
    add_test_pvalue(method = "tukey_hsd") |>
    vdiffr::expect_doppelganger("add stats tukey omnibus", fig = _)
  study |>
    tidyplot(x = dose, y = score, color = group) |>
    add_mean_dash() |>
    add_data_points() |>
    add_test_omnibus(method = "welch_anova") |>
    add_test_asterisks(method = "games_howell", hide_ns = FALSE) |>
    vdiffr::expect_doppelganger("add grouped stats asterisks omnibus", fig = _)
  study |>
    tidyplot(x = score, y = treatment, color = treatment) |>
    add_mean_dash() |>
    add_data_points() |>
    add_test_omnibus(method = "kruskal_wallis") |>
    add_test_pvalue(method = "dunn_test", p_adjust_method = "holm", ref_group = "A") |>
    vdiffr::expect_doppelganger("add stats dunn omnibus horizontal", fig = _)
  study |>
    tidyplot(x = score, y = dose, color = group) |>
    add_mean_bar(alpha = 0.4) |>
    add_data_points() |>
    add_test_omnibus() |>
    add_test_letters() |>
    vdiffr::expect_doppelganger("add grouped omnibus letters horizontal", fig = _)
})

test_that("compact letters work", {
  study |>
    tidyplot(x = treatment, y = score, color = treatment) |>
    add_mean_bar(alpha = 0.4) |>
    add_sem_errorbar() |>
    add_data_points() |>
    add_test_letters() |>
    vdiffr::expect_doppelganger("add test letters", fig = _)
  study |>
    tidyplot(x = dose, y = score, color = group) |>
    add_mean_bar(alpha = 0.4) |>
    add_data_points() |>
    add_test_letters(method = "t_test") |>
    vdiffr::expect_doppelganger("add grouped test letters", fig = _)
  study |>
    tidyplot(x = treatment, y = score, color = treatment) |>
    add_boxplot() |>
    add_test_letters(align_top = TRUE) |>
    vdiffr::expect_doppelganger("add test letters align top", fig = _)
  study |>
    tidyplot(x = score, y = treatment, color = treatment) |>
    add_boxplot() |>
    add_test_letters(method = "dunn_test", p_adjust_method = "holm") |>
    vdiffr::expect_doppelganger("add test letters horizontal", fig = _)
})

test_that("omnibus tests alone and with letters work", {
  study |>
    tidyplot(x = treatment, y = score, color = treatment) |>
    add_mean_dash() |>
    add_data_points() |>
    add_test_omnibus() |>
    vdiffr::expect_doppelganger("add test omnibus", fig = _)
  study |>
    tidyplot(x = treatment, y = score, color = treatment) |>
    add_mean_dash() |>
    add_data_points() |>
    add_test_omnibus() |>
    add_test_letters() |>
    vdiffr::expect_doppelganger("add test omnibus letters", fig = _)
})
