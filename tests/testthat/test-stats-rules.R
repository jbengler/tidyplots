# Rules that hold for every plot layout: whatever the layout, brackets, letters,
# and labels belong to the right groups. Each rule runs on all layouts in
# `layouts`, so a new layout or method needs one more entry in a list.
#
# The expected values are computed from the data, only with base R. The
# position of a group is taken from the mean dash drawn for it, which is
# identified by its value.

# These tests are slow, and run locally and on GitHub
testthat::skip_on_cran()

# Layouts ----------------------------------------------------------------------

# Four x groups, three color groups, and two panels. Some groups are missing:
# "b" in panel P, and single color groups.
rule_data <- function() {
  set.seed(1)
  d <- expand.grid(
    rep = 1:4, x = c("a", "b", "c", "d"), color = c("u", "v", "w"), panel = c("P", "Q"),
    stringsAsFactors = FALSE
  )
  shift <- c(a = 0, b = 0.6, c = 2, d = 2.6)[d$x] + c(u = 0, v = 0.8, w = 2.6)[d$color]
  d$y <- 10 + unname(shift) + stats::rnorm(nrow(d))
  d[!(d$x == "b" & d$panel == "P") &
      !(d$x == "a" & d$color == "u") &
      !(d$x == "d" & d$color == "v" & d$panel == "Q"), ]
}

# `after` changes the plot after the tests were added. `shown` is the
# transformation of the values shown on the axis.
layout <- function(color = FALSE, horizontal = FALSE, facets = FALSE, after = identity, shown = identity) {
  list(color = color, horizontal = horizontal, facets = facets, after = after, shown = shown)
}
layouts <- list(
  "vertical" = layout(),
  "horizontal" = layout(horizontal = TRUE),
  "reordered" = layout(after = function(p) reorder_x_axis_levels(p, "c", "a")),
  "log axis" = layout(after = function(p) adjust_y_axis(p, transform = "log10"), shown = log10),
  "facets" = layout(facets = TRUE, after = function(p) split_plot(p, by = panel)),
  "facets with fixed axes" = layout(
    facets = TRUE, after = function(p) split_plot(p, by = panel, scales = "fixed")
  ),
  "color groups" = layout(color = TRUE),
  "horizontal color groups" = layout(color = TRUE, horizontal = TRUE),
  "reversed color groups" = layout(color = TRUE, after = reverse_color_levels),
  "color groups in facets with fixed axes" = layout(
    color = TRUE, facets = TRUE, after = function(p) split_plot(p, by = panel, scales = "fixed")
  )
)

# Plot of a layout with a mean dash (layer 1) and the tests added by `add_test`
# (layer 2). Returns the plot and what ggplot2 computes for it.
rule_plot <- function(layout, add_test, data = rule_data()) {
  p <- if (layout$color && layout$horizontal) {
    tidyplot(data, x = y, y = x, color = color)
  } else if (layout$color) {
    tidyplot(data, x = x, y = y, color = color)
  } else if (layout$horizontal) {
    tidyplot(data, x = y, y = x)
  } else {
    tidyplot(data, x = x, y = y)
  }
  p <- p |> add_mean_dash() |> add_test() |> layout$after()
  list(plot = p, built = suppressWarnings(ggplot2::ggplot_build(p)), layout = layout)
}

# What the plot shows ----------------------------------------------------------

# Data of a layer, in the orientation of a vertical plot, with the panel
rule_layer <- function(p, i) {
  d <- ggplot2::flip_data(p$built$data[[i]], p$layout$horizontal)
  d$panel <- if (p$layout$facets) as.character(p$built$layout$layout$panel)[d$PANEL] else "all"
  d
}

# Rows of the test layer: "comparison", "group", or "omnibus"
rule_rows <- function(p, type) {
  d <- rule_layer(p, 2)
  d[d$row_type == type, ]
}

# Position of a group on the discrete axis: that of the dash at its mean
rule_position <- function(p, panel, values) {
  dash <- rule_layer(p, 1)
  i <- which(dash$panel == panel & abs(dash$ymin - mean(p$layout$shown(values))) < 1e-8)
  stopifnot(length(i) == 1)
  as.numeric(dash$x[i])
}

# Labels and bracket ends as drawn, for each panel, from the graphical objects.
# Positions are fractions of the panel along the discrete axis.
rule_drawn <- function(p) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off(), add = TRUE)
  collect <- function(g, class) {
    if (inherits(g, class)) return(list(g))
    children <- if (inherits(g, "gList")) g else g$children
    unlist(unname(lapply(children, collect, class)), recursive = FALSE)
  }
  axis <- if (p$layout$horizontal) "y" else "x"
  lapply(suppressWarnings(ggplot2::layer_grob(p$plot, 2)), function(g) {
    text <- collect(g, "text")
    # the first third of the segments are the brackets, the others their tips
    ends <- function(end) {
      unlist(lapply(collect(g, "segments"), function(s) {
        x <- as.numeric(s[[paste0(axis, end)]])
        x[seq_len(length(x) / 3)]
      }))
    }
    list(
      label = unlist(lapply(text, function(t) as.character(t$label))),
      position = unlist(lapply(text, function(t) as.numeric(t[[axis]]))),
      start = ends("0"),
      end = ends("1")
    )
  })
}

# Positions on the discrete axis as fractions of panel `i`, to compare with
# `rule_drawn()`
rule_fraction <- function(p, i, x) {
  params <- p$built$layout$panel_params[[i]]
  as.numeric(params[[if (p$layout$horizontal) "y" else "x"]]$rescale(x))
}

# What the plot should show ----------------------------------------------------

# Values of all groups that are compared together with the row `r`: a named list
rule_values <- function(layout, r, data = rule_data()) {
  if (layout$facets) data <- data[data$panel == r$panel, ]
  if (layout$color) data <- data[data$x == r$axis_group, ]
  split(data$y, if (layout$color) data$color else data$x)
}

# p value of two groups, given the values of all groups compared together
rule_p <- list(
  "t test" = function(v, a, b) stats::t.test(v[[a]], v[[b]])$p.value,
  "one-sided t test" = function(v, a, b) stats::t.test(v[[a]], v[[b]], alternative = "less")$p.value,
  "Wilcoxon test" = function(v, a, b) stats::wilcox.test(v[[a]], v[[b]])$p.value,
  "Tukey's HSD" = function(v, a, b) {
    d <- utils::stack(v)
    tukey <- stats::TukeyHSD(stats::aov(values ~ ind, d))$ind
    tukey[rownames(tukey) %in% paste(c(a, b), c(b, a), sep = "-"), "p adj"]
  }
)
rule_tests <- list(
  "t test" = function(p, ...) add_test_pvalue(p, ...),
  "one-sided t test" = function(p, ...) add_test_pvalue(p, method_args = list(alternative = "less"), ...),
  "Wilcoxon test" = function(p, ...) add_test_pvalue(p, method = "wilcox_test", ...),
  "Tukey's HSD" = function(p, ...) add_test_pvalue(p, method = "tukey_hsd", ...)
)

# Rules ------------------------------------------------------------------------

for (name in names(layouts)) {
  layout_i <- layouts[[name]]

  test_that(paste("rule: brackets end at the groups they compare -", name), {
    p <- rule_plot(layout_i, add_test_pvalue)
    r <- rule_rows(p, "comparison")
    expect_gt(nrow(r), 1)
    for (i in seq_len(nrow(r))) {
      v <- rule_values(layout_i, r[i, ])
      expect_equal(as.numeric(r$xmin[i]), rule_position(p, r$panel[i], v[[r$group1[i]]]))
      expect_equal(as.numeric(r$xmax[i]), rule_position(p, r$panel[i], v[[r$group2[i]]]))
    }
  })

  test_that(paste("rule: labels show the p values of the groups compared -", name), {
    for (test in names(rule_tests)) {
      r <- rule_rows(rule_plot(layout_i, rule_tests[[test]]), "comparison")
      expected <- vapply(seq_len(nrow(r)), function(i) {
        rule_p[[test]](rule_values(layout_i, r[i, ]), r$group1[i], r$group2[i])
      }, numeric(1))
      expect_equal(r$p, expected, tolerance = 1e-7, info = test)
      expect_equal(r$label, format_p_value(expected, 0.0001), info = test)
    }
    # adjusted for the comparisons of the panel
    r <- rule_rows(
      rule_plot(layout_i, function(p) add_test_pvalue(p, p_adjust_method = "holm")),
      "comparison"
    )
    adjusted <- stats::ave(r$p, r$panel, FUN = function(p) stats::p.adjust(p, "holm"))
    expect_equal(r$label, format_p_value(adjusted, 0.0001))
    expect_false(identical(r$label, format_p_value(r$p, 0.0001)))
  })

  test_that(paste("rule: brackets and labels are drawn where they belong -", name), {
    p <- rule_plot(layout_i, add_test_pvalue)
    r <- rule_rows(p, "comparison")
    drawn <- rule_drawn(p)
    for (i in seq_along(drawn)) {
      ri <- r[as.integer(r$PANEL) == i, ]
      expect_equal(drawn[[i]]$label, ri$label)
      expect_equal(drawn[[i]]$start, rule_fraction(p, i, ri$xmin))
      expect_equal(drawn[[i]]$end, rule_fraction(p, i, ri$xmax))
      expect_equal(drawn[[i]]$position, (drawn[[i]]$start + drawn[[i]]$end) / 2)
    }
  })

  test_that(paste("rule: each comparison is shown, or not for a stated reason -", name), {
    # one group has a single value wherever it is compared, so its tests fail
    d <- rule_data()
    one <- if (layout_i$color) d$color == "w" else d$x == "a"
    compared <- c("x", if (layout_i$color) "color", if (layout_i$facets) "panel")
    single <- one & duplicated(d[compared])
    d$y[single] <- NA
    add <- function(hide_ns) function(p) add_test_asterisks(p, hide_ns = hide_ns, p_adjust_method = "holm")
    r <- rule_rows(rule_plot(layout_i, add(TRUE), d), "comparison")
    all <- rule_rows(rule_plot(layout_i, add(FALSE), d), "comparison")
    computed <- r$status == "computed"
    expect_true(any(computed) && any(!computed))
    expect_equal(r$shown, computed & r$p.adj <= 0.05)
    expect_equal(all$shown, computed)
    # asterisks show the adjusted p values
    symbols <- as.character(stats::symnum(
      all$p.adj[computed], corr = FALSE,
      cutpoints = c(0, 0.001, 0.01, 0.05, 1), symbols = c("***", "**", "*", "ns")
    ))
    expect_equal(all$label[computed], symbols)
    expect_true(all(nzchar(r$notes[!computed])))
    expect_true(all(is.na(r$p[!computed])))
    # hidden brackets leave no gaps: those shown take the lowest positions
    block <- paste(r$panel, r$axis_group)
    for (b in unique(block)) {
      y <- sort(r$y[block == b & r$shown])
      expect_equal(y, sort(all$y[block == b & all$shown])[seq_along(y)])
    }
  })

  test_that(paste("rule: groups share a letter only if they are not different -", name), {
    letters_tests <- list(
      function(p) add_test_letters(p),
      function(p) add_test_letters(p, method = "t_test", p_adjust_method = "bonferroni"),
      function(p) add_test_letters(p, method = "dunn_test", p_adjust_method = "bonferroni")
    )
    for (add in letters_tests) {
      p <- rule_plot(layout_i, add)
      r <- rule_rows(p, "comparison")
      g <- rule_rows(p, "group")
      letters_of <- function(i, group) {
        same <- g$panel == r$panel[i] & g$axis_group %in% r$axis_group[i] & g$group == r[[group]][i]
        strsplit(g$label[same], "")[[1]]
      }
      shared <- vapply(seq_len(nrow(r)), function(i) {
        length(intersect(letters_of(i, "group1"), letters_of(i, "group2"))) > 0
      }, logical(1))
      expect_equal(shared, r$p.adj > 0.05)
    }
  })

  test_that(paste("rule: letters are drawn above their group -", name), {
    p <- rule_plot(layout_i, add_test_letters)
    g <- rule_rows(p, "group")
    # the distance to the highest value is the same for all groups of a panel
    distance <- numeric()
    for (i in seq_len(nrow(g))) {
      v <- rule_values(layout_i, g[i, ])[[g$group[i]]]
      expect_equal(as.numeric(g$x[i]), rule_position(p, g$panel[i], v))
      distance[i] <- g$y[i] - max(layout_i$shown(v))
    }
    expect_true(all(distance > 0))
    expect_equal(distance, stats::ave(distance, g$panel))
    drawn <- rule_drawn(p)
    for (i in seq_along(drawn)) {
      gi <- g[as.integer(g$PANEL) == i, ]
      expect_equal(drawn[[i]]$label, gi$label)
      expect_equal(drawn[[i]]$position, rule_fraction(p, i, gi$x))
    }
  })

  test_that(paste("rule: aligned letters are above all values of the panel -", name), {
    p <- rule_plot(layout_i, function(p) add_test_letters(p, align_top = TRUE))
    g <- rule_rows(p, "group")
    each <- rule_rows(rule_plot(layout_i, add_test_letters), "group")
    # at the height of the topmost letter, otherwise nothing changes
    expect_equal(g$y, stats::ave(each$y, each$panel, FUN = max))
    expect_equal(g[c("x", "label", "panel")], each[c("x", "label", "panel")])
    expect_gt(length(unique(each$y)), length(unique(g$y)))
  })

  test_that(paste("rule: omnibus tests are of the groups below them -", name), {
    p <- rule_plot(layout_i, add_test_omnibus)
    o <- rule_rows(p, "omnibus")
    for (i in seq_len(nrow(o))) {
      v <- rule_values(layout_i, o[i, ])
      expected <- stats::oneway.test(values ~ ind, utils::stack(v))$p.value
      expect_equal(o$p[i], expected)
      # above the group of the discrete axis when color groups are compared
      if (layout_i$color) {
        expect_equal(as.numeric(o$x[i]), round(rule_position(p, o$panel[i], v[[1]])))
      }
    }
    expect_match(o$label, "^Welch ANOVA")
    drawn <- unlist(unname(lapply(rule_drawn(p), `[[`, "label")))
    expect_equal(drawn, o$label)
  })
}

test_that("rule: horizontal plots and reordering change no results", {
  results <- function(name, test) {
    s <- get_stats(rule_plot(layouts[[name]], rule_tests[[test]])$plot)
    # the order of the groups may differ
    s$pair <- paste(s$axis_group, pmin(s$group1, s$group2), pmax(s$group1, s$group2))
    s <- s[order(s$pair), ]
    list(pair = s$pair, p = s$p)
  }
  for (test in c("t test", "Wilcoxon test", "Tukey's HSD")) {
    expect_equal(results("horizontal", test), results("vertical", test))
    expect_equal(results("reordered", test), results("vertical", test))
    expect_equal(results("horizontal color groups", test), results("color groups", test))
    expect_equal(results("reversed color groups", test), results("color groups", test))
  }
  # brackets have the same distance to the values
  heights <- function(name) rule_rows(rule_plot(layouts[[name]], add_test_pvalue), "comparison")$y
  expect_equal(heights("horizontal"), heights("vertical"))
  expect_equal(heights("horizontal color groups"), heights("color groups"))
})
