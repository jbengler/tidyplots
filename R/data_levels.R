ff_rename_axis_levels <- function(axis) {
  function(plot, new_names) {
    plot <- check_tidyplot(plot)
    scale_type <- get_scale_type(plot, axis)
    if (scale_type != "discrete") {
      cli::cli_abort("Axis must be discrete not {scale_type}!")
    }
    var <- get_variable(plot, axis)
    if (is_label_function(new_names)) {
      old <- levels(as.factor(plot$data[[var]]))
      new_names <- apply_label_function(new_names, old)
      if (anyNA(new_names)) {
        cli::cli_abort(
          "The function returned no name for {.val {old[is.na(new_names)]}}."
        )
      }
      # merged groups would change the plot, e.g. the means
      same <- new_names == new_names[duplicated(new_names)][1]
      if (any(same, na.rm = TRUE)) {
        cli::cli_abort(c(
          "The function must return a different name for each group.",
          "x" = "{.val {old[same]}} would all be named {.val {new_names[same][[1]]}}.",
          "i" = "To merge groups, use a named character vector."
        ))
      }
    }
    if (is.null(names(new_names))) {
      cli::cli_abort(
        "{.arg new_names} must be a named character vector or a function!"
      )
    }

    new_factors <- setNames(names(new_names), new_names)
    new_data <-
      plot$data |>
      dplyr::mutate(
        "{var}" := forcats::fct_recode(.data[[var]], !!!new_factors)
      )

    # if named color vector needs to be updated
    if (
      var == get_variable(plot, "colour") &&
        !is.null(plot$tidyplot$named_colors)
    ) {
      new_named_colors <- plot$tidyplot$named_colors

      # match whole names, e.g. renaming "A" must not change "AB"
      i <- match(names(new_named_colors), names(new_names))
      names(new_named_colors)[!is.na(i)] <- new_names[i[!is.na(i)]]

      #print(new_named_colors)
      plot$tidyplot$named_colors <- new_named_colors
      plot <- plot |> adjust_colors(new_named_colors)
    }
    update_data(plot, new_data)
  }
}
#' Rename axis or color levels
#'
#' @param new_names Named character vector in the format `c("old1" = "new1", "old2" = "new2")`.
#'  Alternatively, a function that takes the names and returns the new ones, e.g. `toupper`.
#' @inherit common_arguments
#'
#' @examples
#' # Before adjustments
#' study |>
#'   tidyplot(x = treatment, y = score) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar()
#'
#' # Rename x-axis levels
#' study |>
#'   tidyplot(x = treatment, y = score) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   rename_x_axis_levels(new_names = c(
#'     "A" = "This",
#'     "B" = "is",
#'     "C" = "totally",
#'     "D" = "new"))
#'
#' # Rename x-axis levels with a function
#' study |>
#'   tidyplot(x = treatment, y = score) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   rename_x_axis_levels(\(x) paste("Group", x))
#'
#' # Before adjustments
#' study |>
#'   tidyplot(x = score, y = treatment) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar()
#'
#' # Rename y-axis levels
#' study |>
#'   tidyplot(x = score, y = treatment) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   rename_y_axis_levels(new_names = c(
#'     "A" = "This",
#'     "B" = "is",
#'     "C" = "totally",
#'     "D" = "new"))
#'
#' # Before adjustment
#' study |>
#'   tidyplot(x = group, y = score, color = dose) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar()
#'
#' # Rename color levels
#' study |>
#'   tidyplot(x = group, y = score, color = dose) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   rename_color_levels(new_names = c(
#'     "high" = "Sky high",
#'     "low" = "Deep low"))
#'
#' @export
rename_x_axis_levels <- ff_rename_axis_levels(axis = "x")
#' @rdname rename_x_axis_levels
#' @export
rename_y_axis_levels <- ff_rename_axis_levels(axis = "y")
#' @rdname rename_x_axis_levels
#' @export
rename_color_levels <- ff_rename_axis_levels(axis = "colour")

#' @export
#' @rdname rename_x_axis_levels
#' @usage NULL
rename_x_axis_labels <- rename_x_axis_levels

#' @export
#' @rdname rename_x_axis_levels
#' @usage NULL
rename_y_axis_labels <- rename_y_axis_levels

#' @export
#' @rdname rename_x_axis_levels
#' @usage NULL
rename_color_labels <- rename_color_levels


ff_reorder_axis_levels <- function(axis) {
  function(plot, ...) {
    plot <- check_tidyplot(plot)
    scale_type <- get_scale_type(plot, axis)
    if (scale_type != "discrete") {
      cli::cli_abort("Axis must be discrete not {scale_type}!")
    }
    var <- get_variable(plot, axis)

    new_data <-
      plot$data |>
      dplyr::mutate("{var}" := forcats::fct_relevel(.data[[var]], ...))
    update_data(plot, new_data)
  }
}
#' Reorder axis or color levels
#'
#' @inherit common_arguments
#' @param ... Arguments passed on to `forcats::fct_relevel()`.
#'
#' @examples
#' # Before adjustments
#' study |>
#'   tidyplot(x = treatment, y = score) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar()
#'
#' # Reorder x-axis levels
#' study |>
#'   tidyplot(x = treatment, y = score) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   reorder_x_axis_levels("D", "B", "A")
#'
#' # Before adjustments
#' study |>
#'   tidyplot(x = score, y = treatment) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar()
#'
#' # Reorder y-axis levels
#' study |>
#'   tidyplot(x = score, y = treatment) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   reorder_y_axis_levels("D", "B", "A")
#'
#' # Before adjustment
#' study |>
#'   tidyplot(x = group, y = score, color = dose) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar()
#'
#' # Reorder color levels
#' study |>
#'   tidyplot(x = group, y = score, color = dose) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   reorder_color_levels("low")
#'
#' @export
reorder_x_axis_levels <- ff_reorder_axis_levels(axis = "x")
#' @rdname reorder_x_axis_levels
#' @export
reorder_y_axis_levels <- ff_reorder_axis_levels(axis = "y")
#' @rdname reorder_x_axis_levels
#' @export
reorder_color_levels <- ff_reorder_axis_levels(axis = "colour")

#' @export
#' @rdname reorder_x_axis_levels
#' @usage NULL
reorder_x_axis_labels <- reorder_x_axis_levels

#' @export
#' @rdname reorder_x_axis_levels
#' @usage NULL
reorder_y_axis_labels <- reorder_y_axis_levels

#' @export
#' @rdname reorder_x_axis_levels
#' @usage NULL
reorder_color_labels <- reorder_color_levels


# Statistic (mean, median, sum, count) shown by the most recent summary layer,
# or NULL if no layer shows one of these. Reads ggplot2 layer internals, so
# any error falls back to NULL instead of breaking the sorting.
get_layer_statistic <- function(plot) {
  tryCatch(find_layer_statistic(plot), error = function(e) NULL)
}

find_layer_statistic <- function(plot) {
  for (layer in rev(plot$layers)) {
    if (inherits(layer$stat, "StatCount")) {
      return("count")
    }
    if (inherits(layer$stat, "StatBoxplot")) {
      return("median")
    }
    if (inherits(layer$stat, "StatSummary")) {
      params <- layer$stat_params
      f <- params$fun %||% params$fun.data %||% params$fun.max
      if (identical(f, mean)) return("mean")
      if (identical(f, median)) return("median")
      if (identical(f, sum)) return("sum")
      for (g in list(mean_se, mean_sd, mean_cl_boot)) {
        if (identical(f, g)) return("mean")
      }
    }
  }
  NULL
}

ff_sort_levels <- function(axis) {
  function(plot, ..., .fun = NULL, .reverse = FALSE) {
    plot <- check_tidyplot(plot)
    scale_type <- get_scale_type(plot, axis)
    if (scale_type != "discrete") {
      cli::cli_abort("Axis must be discrete not {scale_type}!")
    }

    var_a <- get_variable(plot, axis)

    if (!missing(..1)) {
      # sort by variables passed into '...'
      new_data <-
        plot$data |>
        dplyr::arrange(...) |>
        dplyr::mutate(
          "{var_a}" := forcats::fct_reorder(
            .f = .data[[var_a]],
            .x = dplyr::row_number(),
            .desc = .reverse
          )
        )
    } else {
      # sort by the statistic of the most recent summary layer
      auto_fun <- switch(
        get_layer_statistic(plot) %||% "median",
        count = length,
        mean = mean,
        sum = sum,
        median = median
      )

      .fun <- .fun %||% auto_fun

      if (is_continuous(plot, "y")) {
        var_b <- get_variable(plot, "y")
      } else if (is_continuous(plot, "x")) {
        var_b <- get_variable(plot, "x")
      } else if (is_continuous(plot, "colour")) {
        var_b <- get_variable(plot, "colour")
      } else {
        var_b <- get_variable(plot, axis)
      }

      new_data <-
        plot$data |>
        dplyr::mutate(
          "{var_a}" := forcats::fct_reorder(
            .f = .data[[var_a]],
            .x = .data[[var_b]],
            .fun = .fun,
            .desc = .reverse
          )
        )
    }
    update_data(plot, new_data)
  }
}
#' Sort axis or color levels
#'
#' @examples
#' # Before adjustments
#' study |>
#'   tidyplot(x = treatment, y = score) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar()
#'
#' # Sort x-axis levels by score
#' study |>
#'   tidyplot(x = treatment, y = score) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   sort_x_axis_levels()
#'
#' # Before adjustments
#' study |>
#'   tidyplot(x = score, y = treatment) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar()
#'
#' # Sort y-axis levels by score
#' study |>
#'   tidyplot(x = score, y = treatment) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   sort_y_axis_levels()
#'
#' # Before adjustment
#' study |>
#'   tidyplot(x = group, y = score, color = treatment) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar()
#'
#' # Sort color levels by score
#' study |>
#'   tidyplot(x = group, y = score, color = treatment) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   sort_color_levels()
#'
#' @inherit common_arguments
#' @param ... Optional variables to use for sorting.
#' @param .fun Override the function used for sorting. Is automatically determined from the plot.
#' @export
sort_x_axis_levels <- ff_sort_levels(axis = "x")
#' @rdname sort_x_axis_levels
#' @export
sort_y_axis_levels <- ff_sort_levels(axis = "y")
#' @rdname sort_x_axis_levels
#' @export
sort_color_levels <- ff_sort_levels(axis = "colour")

#' @export
#' @rdname sort_x_axis_levels
#' @usage NULL
sort_x_axis_labels <- sort_x_axis_levels

#' @export
#' @rdname sort_x_axis_levels
#' @usage NULL
sort_y_axis_labels <- sort_y_axis_levels

#' @export
#' @rdname sort_x_axis_levels
#' @usage NULL
sort_color_labels <- sort_color_levels


ff_reverse_axis_levels <- function(axis) {
  function(plot) {
    plot <- check_tidyplot(plot)
    scale_type <- get_scale_type(plot, axis)
    if (scale_type != "discrete") {
      cli::cli_abort("Axis must be discrete not {scale_type}!")
    }
    var <- get_variable(plot, axis)
    new_data <-
      plot$data |>
      dplyr::mutate("{var}" := forcats::fct_rev(.data[[var]]))
    update_data(plot, new_data)
  }
}
#' Reverse axis or color levels
#'
#' @examples
#' # Before adjustments
#' study |>
#'   tidyplot(x = treatment, y = score) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar()
#'
#' # Reverse x-axis levels
#' study |>
#'   tidyplot(x = treatment, y = score) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   reverse_x_axis_levels()
#'
#' # Before adjustments
#' study |>
#'   tidyplot(x = score, y = treatment) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar()
#'
#' # Reverse y-axis levels
#' study |>
#'   tidyplot(x = score, y = treatment) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   reverse_y_axis_levels()
#'
#' # Before adjustment
#' study |>
#'   tidyplot(x = group, y = score, color = dose) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar()
#'
#' # Reverse color levels
#' study |>
#'   tidyplot(x = group, y = score, color = dose) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   reverse_color_levels()
#'
#' @inherit common_arguments
#' @export
reverse_x_axis_levels <- ff_reverse_axis_levels(axis = "x")
#' @rdname reverse_x_axis_levels
#' @export
reverse_y_axis_levels <- ff_reverse_axis_levels(axis = "y")
#' @rdname reverse_x_axis_levels
#' @export
reverse_color_levels <- ff_reverse_axis_levels(axis = "colour")

#' @export
#' @rdname reverse_x_axis_levels
#' @usage NULL
reverse_x_axis_labels <- reverse_x_axis_levels

#' @export
#' @rdname reverse_x_axis_levels
#' @usage NULL
reverse_y_axis_labels <- reverse_y_axis_levels

#' @export
#' @rdname reverse_x_axis_levels
#' @usage NULL
reverse_color_labels <- reverse_color_levels
