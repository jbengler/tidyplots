# Shared by the test-stats-*.R files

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
