# Smoke tests: every display of the statistical tests is drawn in different
# plot layouts. Unlike the visual snapshot tests, these also run on CI and in
# the reverse dependency checks of ggplot2, so that changes in ggplot2
# internals that break drawing are caught (see the custom stat and geom in
# R/stat-test.R).

# Builds and draws a plot without opening a graphics device
smoke_draw <- function(plot) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  ggplot2::ggplotGrob(plot)
}

# Plot layouts: a base plot, changes after the test layers (e.g. facets), and
# two groups of the discrete axis for pre-computed statistics
smoke_layouts <- list(
  vertical = list(
    base = function() {
      study |> tidyplot(x = treatment, y = score, color = treatment) |> add_mean_dash()
    },
    after = identity,
    groups = c("A", "B")
  ),
  horizontal = list(
    base = function() {
      study |> tidyplot(x = score, y = treatment, color = treatment) |> add_mean_dash()
    },
    after = identity,
    groups = c("A", "B")
  ),
  color_groups = list(
    base = function() {
      study |> tidyplot(x = dose, y = score, color = group) |> add_mean_dash()
    },
    after = identity,
    groups = c("high", "low")
  ),
  facets = list(
    base = function() {
      study |> tidyplot(x = treatment, y = score, color = treatment) |> add_mean_dash()
    },
    after = function(p) split_plot(p, by = group),
    groups = c("A", "B")
  ),
  log_axis = list(
    base = function() {
      study |> tidyplot(x = treatment, y = score, color = treatment) |> add_mean_dash()
    },
    after = function(p) adjust_y_axis(p, transform = "log10"),
    groups = c("A", "B")
  )
)

# Displays: each adds one or more test layers
smoke_displays <- list(
  pvalue = function(p, groups) add_test_pvalue(p, method = "tukey_hsd"),
  asterisks = function(p, groups) add_test_asterisks(p, hide_ns = FALSE),
  letters = function(p, groups) add_test_letters(p),
  omnibus = function(p, groups) add_test_omnibus(p),
  omnibus_and_pvalue = function(p, groups) {
    p |> add_test_omnibus(method = "kruskal_wallis") |> add_test_pvalue(method = "dunn_test")
  },
  manual = function(p, groups) {
    stat_df <- data.frame(
      group1 = groups[1], group2 = groups[2],
      p = 0.012, p.signif = "*", y.position = 50
    )
    p |>
      add_test_pvalue_manual(data = stat_df, label = "p") |>
      add_test_asterisks_manual(data = stat_df, label = "p.signif", bracket_nudge = 0.3)
  }
)

for (layout_name in names(smoke_layouts)) {
  for (display_name in names(smoke_displays)) {
    test_that(paste("smoke:", display_name, "in", layout_name, "plots"), {
      layout <- smoke_layouts[[layout_name]]
      # The facets layout shows two treatments per panel. Pre-computed
      # statistics for A and B are shown in the first panel only.
      if (layout_name == "facets" && display_name == "manual") {
        skip("pre-computed statistics are tested without facets")
      }
      expect_no_warning({
        plot <- layout$base() |>
          smoke_displays[[display_name]](groups = layout$groups) |>
          layout$after()
        grob <- smoke_draw(plot)
      })
      expect_s3_class(grob, "gtable")
      if (display_name != "manual") {
        tables <- c("comparisons", "groups", "omnibus")
        for (table in tables) {
          expect_no_warning(stats <- get_stats(plot, table = table))
          expect_s3_class(stats, "tbl_df")
        }
      }
    })
  }
}

test_that("smoke: pre-computed statistics in facets", {
  stat_df <- data.frame(
    group = "placebo", group1 = "A", group2 = "B",
    p = 0.012, y.position = 50
  )
  expect_no_warning({
    plot <- study |>
      tidyplot(x = treatment, y = score, color = treatment) |>
      add_mean_dash() |>
      add_test_pvalue_manual(data = stat_df, label = "p") |>
      split_plot(by = group)
    grob <- smoke_draw(plot)
  })
  expect_s3_class(grob, "gtable")
})

# Text of all text grobs in a grob tree
smoke_text <- function(g) {
  own <- if (inherits(g, "text")) as.character(g$label)
  children <- if (inherits(g, "gTree")) g$children else if (inherits(g, "gList")) g
  c(own, unlist(lapply(children, smoke_text)))
}

test_that("smoke: the drawn labels are the computed ones", {
  plot <- study |>
    tidyplot(x = treatment, y = score) |>
    add_test_pvalue(ref_group = "A", hide_info = TRUE)
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  text <- smoke_text(ggplot2::layer_grob(plot, 1)[[1]])
  expect_setequal(text, format_p_value(get_stats(plot)$p.adj, 0.0001))
  # letters and the label of the overall test
  plot <- study |>
    tidyplot(x = treatment, y = score) |>
    add_test_omnibus() |>
    add_test_letters(hide_info = TRUE)
  omnibus <- smoke_text(ggplot2::layer_grob(plot, 1)[[1]])
  letters <- smoke_text(ggplot2::layer_grob(plot, 2)[[1]])
  expect_match(omnibus, "^ANOVA, p")
  groups <- get_stats(plot, table = "groups")
  expect_equal(letters, groups$letters[groups$test == 2])
})
