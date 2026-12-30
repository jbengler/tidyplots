ff_adjust_axis <- function(axis) {
  function(
    plot,
    title = ggplot2::waiver(),
    breaks = ggplot2::waiver(),
    labels = NULL,
    limits = NULL,
    padding = c(NA, NA),
    rotate_labels = FALSE,
    transform = NULL,
    cut_short_scale = FALSE,
    force_continuous = FALSE,
    ...
  ) {
    plot <- check_tidyplot(plot)
    # Adjust transformation. Keep the current one unless a new one is given.
    transform_field <- paste0("transform_", axis)
    if (!is.null(transform)) {
      plot$tidyplot[[transform_field]] <- transform
    }
    transform <- plot$tidyplot[[transform_field]] %||% "identity"
    # Set the title as a label, so that it persists when the scale is replaced
    if (!is_waiver(title)) {
      labs_args <- stats::setNames(
        list(tidyplot_parser(as.character(title))),
        axis
      )
      plot <- plot + do.call(ggplot2::labs, labs_args)
      title <- ggplot2::waiver()
    }
    # Keep the current breaks and number format unless new ones are given.
    # The breaks are stored in a list, because `breaks = NULL` removes them.
    breaks_field <- paste0("breaks_", axis)
    if (!missing(breaks)) {
      plot$tidyplot[[breaks_field]] <- list(breaks)
    }
    if (!is.null(plot$tidyplot[[breaks_field]])) {
      breaks <- plot$tidyplot[[breaks_field]][[1]]
    }
    cut_field <- paste0("cut_short_scale_", axis)
    if (!missing(cut_short_scale)) {
      plot$tidyplot[[cut_field]] <- cut_short_scale
    }
    cut_short_scale <- plot$tidyplot[[cut_field]] %||% FALSE

    # Rotate labels
    if (rotate_labels == TRUE) {
      rotate_labels <- 45
    }
    if (is.numeric(rotate_labels) && rotate_labels != 0) {
      if (rotate_labels >= 90) {
        vjust <- 0.5
      } else {
        vjust <- 1
      }
      if (axis == "x") {
        plot <- plot +
          ggplot2::theme(
            axis.text.x = ggplot2::element_text(
              angle = rotate_labels,
              hjust = 1,
              vjust = vjust
            )
          )
      }
      if (axis == "y") {
        plot <- plot +
          ggplot2::theme(
            axis.text.y = ggplot2::element_text(
              angle = rotate_labels,
              hjust = vjust,
              vjust = 1
            )
          )
      }
    }

    # Adjust labels
    if (axis == "x") {
      plot$tidyplot$labels_x <- labels %||% plot$tidyplot$labels_x
    }
    if (axis == "y") {
      plot$tidyplot$labels_y <- labels %||% plot$tidyplot$labels_y
    }
    labels_x <- plot$tidyplot$labels_x
    labels_y <- plot$tidyplot$labels_y

    # Adjust limits
    if (axis == "x") {
      plot$tidyplot$limits_x <- limits %||% plot$tidyplot$limits_x
    }
    if (axis == "y") {
      plot$tidyplot$limits_y <- limits %||% plot$tidyplot$limits_y
    }
    # Remove padding on the sides with a limit
    if (!is.null(plot$tidyplot$limits_x)) {
      plot$tidyplot$padding_x[!is.na(plot$tidyplot$limits_x)] <- 0
    }
    if (!is.null(plot$tidyplot$limits_y)) {
      plot$tidyplot$padding_y[!is.na(plot$tidyplot$limits_y)] <- 0
    }

    # Set limits via coord_cartesian
    if (!is.null(plot$tidyplot$limits_x) || !is.null(plot$tidyplot$limits_y)) {
      suppressMessages(
        plot <- plot +
          ggplot2::coord_cartesian(
            xlim = plot$tidyplot$limits_x,
            ylim = plot$tidyplot$limits_y,
            clip = plot$tidyplot$clipping
          )
      )
    }

    # Adjust padding (aka expansion)
    if (axis == "x") {
      if (!is.na(padding[[1]])) {
        plot$tidyplot$padding_x[[1]] <- padding[[1]]
      }
      if (!is.na(padding[[2]])) plot$tidyplot$padding_x[[2]] <- padding[[2]]
    }
    if (axis == "y") {
      if (!is.na(padding[[1]])) {
        plot$tidyplot$padding_y[[1]] <- padding[[1]]
      }
      if (!is.na(padding[[2]])) plot$tidyplot$padding_y[[2]] <- padding[[2]]
    }
    expand_x <- ggplot2::expansion(mult = plot$tidyplot$padding_x)
    expand_y <- ggplot2::expansion(mult = plot$tidyplot$padding_y)

    # Datetime
    if (is_datetime(plot, axis)) {
      # cli::cli_alert_success("adjust_{axis}_axis: {.pkg datetime}")
      suppressMessages(
        if (axis == "x") {
          plot <- plot +
            ggplot2::scale_x_datetime(
              name = title,
              breaks = breaks,
              labels = labels_x,
              expand = expand_x,
              ...
            )
        } else {
          plot <- plot +
            ggplot2::scale_y_datetime(
              name = title,
              breaks = breaks,
              labels = labels_y,
              expand = expand_y,
              ...
            )
        }
      )
      return(plot)
    }

    # Date
    if (is_date(plot, axis)) {
      # cli::cli_alert_success("adjust_{axis}_axis: {.pkg date}")
      suppressMessages(
        if (axis == "x") {
          plot <- plot +
            ggplot2::scale_x_date(
              name = title,
              breaks = breaks,
              labels = labels_x,
              expand = expand_x,
              ...
            )
        } else {
          plot <- plot +
            ggplot2::scale_y_date(
              name = title,
              breaks = breaks,
              labels = labels_y,
              expand = expand_y,
              ...
            )
        }
      )
      return(plot)
    }

    # Time
    if (is_time(plot, axis)) {
      # cli::cli_alert_success("adjust_{axis}_axis: {.pkg time}")
      suppressMessages(
        if (axis == "x") {
          plot <- plot +
            ggplot2::scale_x_time(
              name = title,
              breaks = breaks,
              labels = labels_x,
              expand = expand_x,
              ...
            )
        } else {
          plot <- plot +
            ggplot2::scale_y_time(
              name = title,
              breaks = breaks,
              labels = labels_y,
              expand = expand_y,
              ...
            )
        }
      )
      return(plot)
    }

    # Continuous
    if (is_continuous(plot, axis) || force_continuous) {
      suppressMessages({
        if (axis == "x") {
          if (!is_discrete(plot, "x")) {
            if (is_waiver(labels_x) && cut_short_scale) {
              labels_x <- scales::label_number(
                scale_cut = scales::cut_short_scale()
              )
            }
            plot <- plot +
              ggplot2::scale_x_continuous(
                name = title,
                breaks = breaks,
                labels = labels_x,
                limits = NULL,
                expand = expand_x,
                transform = transform,
                ...
              )
          }
        } else {
          if (!is_discrete(plot, "y")) {
            if (is_waiver(labels_y) && cut_short_scale) {
              labels_y <- scales::label_number(
                scale_cut = scales::cut_short_scale()
              )
            }
            plot <- plot +
              ggplot2::scale_y_continuous(
                name = title,
                breaks = breaks,
                labels = labels_y,
                limits = NULL,
                expand = expand_y,
                transform = transform,
                ...
              )
          }
        }
      })
      return(plot)
    }

    # Discrete
    if (is_discrete(plot, axis)) {
      suppressMessages(
        if (axis == "x") {
          if (is_waiver(labels_x)) {
            labels_x <- tidyplot_parse_labels()
          }
          plot <- plot +
            ggplot2::scale_x_discrete(
              name = title,
              breaks = breaks,
              labels = labels_x,
              expand = ggplot2::waiver(),
              ...
            )
        } else {
          if (is_waiver(labels_y)) {
            labels_y <- tidyplot_parse_labels()
          }
          plot <- plot +
            ggplot2::scale_y_discrete(
              name = title,
              breaks = breaks,
              labels = labels_y,
              expand = ggplot2::waiver(),
              ...
            )
        }
      )
      return(plot)
    }

    # Catch the rest
    # cli::cli_alert_warning("adjust_{axis}_axis: {.pkg x-axis} was not changed.")
    return(plot)
  }
}
#' Adjust axes
#' @param title Axis title.
#' @param limits Axis limits. For example, with `limits = c(20, 90)` the axis starts at 20 and ends at 90.
#'  The limits zoom into the plot and do not remove data points, see Details.
#' @param rotate_labels Whether to rotate axis labels. If `TRUE` is set to 45 degrees. You can also provide custom degree values, for example, `rotate_labels = 90`. Defaults to `FALSE`.
#' @param cut_short_scale Whether to shorten axis labels using `K` for thousand, `M` for million, and so on. Defaults to `FALSE`.
#' @param padding Extra space between the data points and the axes. Defaults to `c(NA, NA)`, which does not change the padding.
#' @param ... Arguments passed on to ggplot2 `scale` function.
#' @inherit common_arguments
#' @inheritParams ggplot2::scale_x_continuous
#'
#' @details
#' * The `title` argument of `adjust_x_axis()` and `adjust_y_axis()` supports [plotmath expressions](https://www.rdocumentation.org/packages/grDevices/versions/3.6.2/topics/plotmath) to include special characters.
#' Put them between two `$`, alone or within plain text, e.g. `"TNF$alpha$ level"`.
#' See examples and [Advanced plotting](https://jbengler.github.io/tidyplots/articles/Advanced-plotting.html#special-characters).
#' * `limits` zoom into the plot, like `ggplot2::coord_cartesian()`. Data points
#' outside the limits are cut off at the edge of the plot, but they are not removed
#' from the data. Summaries such as means, error bars, and boxplots, as well as
#' statistical tests, still use all data points.
#'
#' @examples
#' # Plot without adjustments
#' animals |>
#'   tidyplot(x = weight, y = size, color = family) |>
#'   add_data_points()
#'
#' # New titles
#' animals |>
#'   tidyplot(x = weight, y = size, color = family) |>
#'   add_data_points() |>
#'   adjust_x_axis(title = "My new x-axis title") |>
#'   adjust_y_axis(title = "My new y-axis title")
#'
#' # New titles with plotmath expressions
#' animals |>
#'   tidyplot(x = weight, y = size, color = family) |>
#'   add_data_points() |>
#'   adjust_x_axis(title = "Uptake of $H[2]*O$ (ml)") |>
#'   adjust_y_axis(title = "$E==m*c^{2}$")
#'
#' # Axes limits
#' animals |>
#'   tidyplot(x = weight, y = size, color = family) |>
#'   add_data_points() |>
#'   adjust_x_axis(limits = c(-1000, 4000)) |>
#'   adjust_y_axis(limits = c(-200, 600))
#'
#' # Rotate labels
#' animals |>
#'   tidyplot(x = weight, y = size, color = family) |>
#'   add_data_points() |>
#'   adjust_x_axis(rotate_labels = 90) |>
#'   adjust_y_axis(rotate_labels = 90)
#'
#' # Increase plot area padding
#' animals |>
#'   tidyplot(x = weight, y = size, color = family) |>
#'   add_data_points() |>
#'   adjust_x_axis(padding = c(0.2, 0.2)) |>
#'   adjust_y_axis(padding = c(0.2, 0.2))
#'
#' # Scale transformation
#' animals |>
#'   tidyplot(x = weight, y = size, color = family) |>
#'   add_data_points() |>
#'   adjust_x_axis(transform = "log10") |>
#'   adjust_y_axis(transform = "log2")
#'
#' @export
adjust_x_axis <- ff_adjust_axis("x")
#' @rdname adjust_x_axis
#' @export
adjust_y_axis <- ff_adjust_axis("y")


#' Adjust plot area size
#' @param overall_width,overall_height The overall dimensions of a multiplot layout generated with `split_plot()`.
#' @inheritParams tidyplot
#' @inherit common_arguments
#'
#' @examples
#' # Plot without adjustments
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_data_points_beeswarm(shape = 1) |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar()
#'
#' # Resize to 15 x 15 mm
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_data_points_beeswarm(shape = 1) |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   adjust_size(width = 15, height = 15)
#'
#' # Resize to 4 x 4 cm
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_data_points_beeswarm(shape = 1) |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   adjust_size(width = 4, height = 4, units = "cm")
#'
#' # Remove absolute dimensions and take all available space.
#' # This is the ggplot2 default.
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_data_points_beeswarm(shape = 1) |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   adjust_size(width = NA, height = NA)
#'
#' @export
adjust_size <- function(
  plot,
  width = NULL,
  height = NULL,
  units = NULL,
  overall_width = NULL,
  overall_height = NULL,
  unit = lifecycle::deprecated()
) {
  plot <- check_tidyplot(plot)

  if (lifecycle::is_present(unit)) {
    lifecycle::deprecate_warn("0.5.0", "adjust_size(unit)", "adjust_size(units)")
    units <- unit
  }

  if (!is.null(width) && !is.null(overall_width)) {
    cli::cli_alert_warning(
      "Argument {.arg overall_width} overrules {.arg width} if both are specified."
    )
  }
  if (!is.null(height) && !is.null(overall_height)) {
    cli::cli_alert_warning(
      "Argument {.arg overall_height} overrules {.arg height} if both are specified."
    )
  }

  plot$tidyplot$width <- width %||% plot$tidyplot$width
  plot$tidyplot$height <- height %||% plot$tidyplot$height
  plot$tidyplot$unit <- units %||% plot$tidyplot$unit

  width <- plot$tidyplot$width
  height <- plot$tidyplot$height
  unit <- plot$tidyplot$unit

  if (!is.null(overall_width)) {
    if (!is.na(overall_width)) {
      width <- ggplot2::unit(overall_width, unit)
    } else {
      width <- NULL
    }
  } else {
    if (!is.na(width)) {
      width <- ggplot2::unit(c(width, width), unit)
    } else {
      width <- NULL
    }
  }

  if (!is.null(overall_height)) {
    if (!is.na(overall_height)) {
      height <- ggplot2::unit(overall_height, unit)
    } else {
      height <- NULL
    }
  } else {
    if (!is.na(height)) {
      height <- ggplot2::unit(c(height, height), unit)
    } else {
      height <- NULL
    }
  }

  plot + ggplot2::theme(panel.widths = width, panel.heights = height)
}

#' Adjust theme details
#'
#' This function is a wrapper around `ggplot2::theme()`. To use the required theme
#' helper functions `ggplot2::element_blank()`, `ggplot2::element_rect()`,
#' `ggplot2::element_line()`, and `ggplot2::element_text()` you need to either load
#' the ggplot2 package via `library(ggplot2)` or use the `ggplot2::` prefix as shown above.
#'
#' @inherit common_arguments
#' @inheritParams ggplot2::theme
#'
#' @examples
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_data_points_beeswarm() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   adjust_theme_details(plot.background = ggplot2::element_rect(fill = "#FFEBFF"))
#'
#' @export
adjust_theme_details <- function(plot, ...) {
  plot +
    ggplot2::theme(...)
}


#' Adjust font
#' @inherit common_arguments
#' @inheritParams ggplot2::element_text
#'
#' @examples
#' # Plot without adjustments
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_data_points_beeswarm() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar()
#'
#' # Increase font size
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_data_points_beeswarm() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   adjust_font(fontsize = 16)
#'
#' # Change font family
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_data_points_beeswarm() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   adjust_font(family = "mono")
#'
#' # Change font face
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_data_points_beeswarm() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   adjust_font(face = "bold")
#'
#' @export
adjust_font <- function(plot, fontsize = 7, family = NULL, face = NULL) {
  plot <- check_tidyplot(plot)
  plot +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        size = fontsize,
        family = family,
        face = face,
        hjust = 0.5,
        vjust = 0.5
      ),
      plot.subtitle = ggplot2::element_text(
        size = fontsize,
        family = family,
        face = face,
        hjust = 0.5,
        vjust = 0.5
      ),
      text = ggplot2::element_text(
        size = fontsize,
        family = family,
        face = face
      ),
      axis.text = ggplot2::element_text(
        size = fontsize,
        family = family,
        face = face
      ),
      axis.title = ggplot2::element_text(
        size = fontsize,
        family = family,
        face = face
      ),
      legend.title = ggplot2::element_text(
        size = fontsize,
        family = family,
        face = face
      ),
      legend.text = ggplot2::element_text(
        size = fontsize,
        family = family,
        face = face
      ),
      strip.text = ggplot2::element_text(
        size = fontsize,
        family = family,
        face = face
      ),
      legend.key.size = ggplot2::unit(4, "mm")
    )
}


#' Adjust legend
#' @param title Legend title.
#' @param position The position of the legend. Can be one of
#' `c("right", "left", "bottom", "top", "none")`. Defaults to `"right"`.
#' @param ... Arguments passed on to `ggplot2::element_text()`.
#' @inherit common_arguments
#' @inheritParams ggplot2::element_text
#'
#' @details
#' * The `title` argument of `adjust_legend_title()` supports [plotmath expressions](https://www.rdocumentation.org/packages/grDevices/versions/3.6.2/topics/plotmath) to include special characters.
#' Put them between two `$`, alone or within plain text, e.g. `"TNF$alpha$ level"`.
#' See examples and [Advanced plotting](https://jbengler.github.io/tidyplots/articles/Advanced-plotting.html#special-characters).
#'
#' @examples
#' # Plot without adjustments
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_data_points_beeswarm() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar()
#'
#' # New title
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_data_points_beeswarm() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   adjust_legend_title("My new legend title")
#'
#' # New title with plotmath expression
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_data_points_beeswarm() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   adjust_legend_title("$E==m*c^{2}$")
#'
#' # Alternative legend positions
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_data_points_beeswarm() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   adjust_legend_position("left")
#'
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_data_points_beeswarm() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   adjust_legend_position("top")
#'
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_data_points_beeswarm() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   adjust_legend_position("bottom")
#'
#' # `position = "none"` hides the legend
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_data_points_beeswarm() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   adjust_legend_position("none")
#'
#' @export
adjust_legend_title <- function(
  plot,
  title = ggplot2::waiver(),
  fontsize = NULL,
  family = NULL,
  face = NULL,
  color = NULL,
  ...
) {
  plot <- check_tidyplot(plot)
  # Keep the legend position. The theme hides the legend of plots without a
  # color. There, adjusting the title shows it on the right.
  position <- plot$theme$legend.position
  if (
    identical(position, "none") &&
      get_variable(plot, "colour") == ".single_color"
  ) {
    position <- "right"
  }
  plot |>
    adjust_legend(title = title, position = position) +
    ggplot2::theme(
      legend.title = ggplot2::element_text(
        size = fontsize,
        family = family,
        face = face,
        colour = color,
        ...
      )
    )
}
#' @rdname adjust_legend_title
#' @export
adjust_legend_position <- function(plot, position = "right") {
  plot |> adjust_legend(position = position)
}

adjust_legend <- function(plot, title = ggplot2::waiver(), position = "right") {
  plot <- check_tidyplot(plot)
  # parse title
  if (!is_waiver(title)) {
    title <- tidyplot_parser(as.character(title))
  }
  # collect all mapped aesthetics from plot-level and layer-level mappings
  all_aes <- c(names(plot$mapping), unlist(lapply(plot$layers, function(l) names(l$mapping))))
  legend_aes <- c("colour", "fill", "size", "shape", "linetype", "alpha")
  used_aes <- intersect(legend_aes, all_aes)
  labs_args <- stats::setNames(rep(list(title), length(used_aes)), used_aes)
  plot +
    do.call(ggplot2::labs, labs_args) +
    ggplot2::theme(legend.position = position)
}


#' Adjust plot area padding
#' @param top Extra space between the data points and the top. Defaults to `NA`, which does not change the padding.
#' @param right Extra space between the data points and the right. Defaults to `NA`, which does not change the padding.
#' @param bottom Extra space between the data points and the bottom. Defaults to `NA`, which does not change the padding.
#' @param left Extra space between the data points and the left. Defaults to `NA`, which does not change the padding.
#' @param all Extra space around the data pointst. Overwrites `top`, `right`, `bottom`, `left` if set. Defaults to `NA`, which does not change the padding.
#' @inherit common_arguments
#'
#' @examples
#' # Plot without adjustments
#' animals |>
#'   tidyplot(x = weight, y = size, color = family) |>
#'   add_data_points() |>
#'   adjust_padding()
#'
#' # Increase plot area padding
#' animals |>
#'   tidyplot(x = weight, y = size, color = family) |>
#'   add_data_points() |>
#'   adjust_padding(all = 0.2)
#'
#' animals |>
#'   tidyplot(x = weight, y = size, color = family) |>
#'   add_data_points() |>
#'   adjust_padding(top = 0.8)
#'
#' animals |>
#'   tidyplot(x = weight, y = size, color = family) |>
#'   add_data_points() |>
#'   adjust_padding(bottom = 0.8)
#'
#' animals |>
#'   tidyplot(x = weight, y = size, color = family) |>
#'   add_data_points() |>
#'   adjust_padding(right = 0.8)
#'
#' animals |>
#'   tidyplot(x = weight, y = size, color = family) |>
#'   add_data_points() |>
#'   adjust_padding(left = 0.8)
#'
#' @export
adjust_padding <- function(
  plot,
  top = NA,
  right = NA,
  bottom = NA,
  left = NA,
  all = NA,
  force_continuous = FALSE,
  ...
) {
  plot <- check_tidyplot(plot)
  if (!is.na(all) && is.numeric(all)) {
    top <- right <- bottom <- left <- all
  }
  plot |>
    adjust_x_axis(
      padding = c(left, right),
      force_continuous = force_continuous,
      ...
    ) |>
    adjust_y_axis(
      padding = c(bottom, top),
      force_continuous = force_continuous,
      ...
    )
}


#' Adjust titles and caption
#' @param title Plot or axes title.
#' @param caption Plot caption.
#' @param ... Arguments passed on to `ggplot2::element_text()`.
#' @inherit common_arguments
#' @inheritParams ggplot2::element_text
#'
#' @details
#' Adjust the plot title, axis titles and caption
#'
#' * All functions support [plotmath expressions](https://www.rdocumentation.org/packages/grDevices/versions/3.6.2/topics/plotmath) to include special characters.
#' Put them between two `$`, alone or within plain text, e.g. `"TNF$alpha$ level"`.
#' See examples and [Advanced plotting](https://jbengler.github.io/tidyplots/articles/Advanced-plotting.html#special-characters).
#'
#' @examples
#' # Plot without adjustments
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar()
#'
#' # Adjust description
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   adjust_title("This is my fantastic plot title") |>
#'   adjust_x_axis_title("Treatment group") |>
#'   adjust_y_axis_title("Disease score") |>
#'   adjust_legend_title("Legend title") |>
#'   adjust_caption("Here goes the caption")
#'
#' # Plotmath expressions
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   adjust_title("Response to TNF$alpha$") |>
#'   adjust_x_axis_title("Treatment in $H[2]*O$") |>
#'   adjust_y_axis_title("Cells per $mm^2$") |>
#'   adjust_legend_title("$H[2]*O$") |>
#'   adjust_caption("$CD4^'+'$ T cells")
#'
#' @export
adjust_title <- function(
  plot,
  title = ggplot2::waiver(),
  fontsize = NULL,
  family = NULL,
  face = NULL,
  color = NULL,
  ...
) {
  plot |>
    adjust_description(title = title) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        size = fontsize,
        family = family,
        face = face,
        colour = color,
        ...
      )
    )
}
#' @rdname adjust_title
#' @export
adjust_x_axis_title <- function(
  plot,
  title = ggplot2::waiver(),
  fontsize = NULL,
  family = NULL,
  face = NULL,
  color = NULL,
  ...
) {
  plot |>
    adjust_description(x_axis_title = title) +
    ggplot2::theme(
      axis.title.x = ggplot2::element_text(
        size = fontsize,
        family = family,
        face = face,
        colour = color
      )
    )
}
#' @rdname adjust_title
#' @export
adjust_y_axis_title <- function(
  plot,
  title = ggplot2::waiver(),
  fontsize = NULL,
  family = NULL,
  face = NULL,
  color = NULL,
  ...
) {
  plot |>
    adjust_description(y_axis_title = title) +
    ggplot2::theme(
      axis.title.y = ggplot2::element_text(
        size = fontsize,
        family = family,
        face = face,
        colour = color
      )
    )
}
#' @rdname adjust_title
#' @export
adjust_caption <- function(
  plot,
  caption = ggplot2::waiver(),
  fontsize = NULL,
  family = NULL,
  face = NULL,
  color = NULL,
  ...
) {
  plot |>
    adjust_description(caption = caption) +
    ggplot2::theme(
      plot.caption = ggplot2::element_text(
        size = fontsize,
        family = family,
        face = face,
        colour = color
      )
    )
}


# not exported
adjust_description <- function(
  plot,
  title = ggplot2::waiver(),
  x_axis_title = ggplot2::waiver(),
  y_axis_title = ggplot2::waiver(),
  legend_title = ggplot2::waiver(),
  caption = ggplot2::waiver(),
  ...
) {
  plot <- check_tidyplot(plot)
  if (!is_waiver(title)) {
    title <- tidyplot_parser(as.character(title))
  }
  if (!is_waiver(x_axis_title)) {
    x_axis_title <- tidyplot_parser(as.character(x_axis_title))
  }
  if (!is_waiver(y_axis_title)) {
    y_axis_title <- tidyplot_parser(as.character(y_axis_title))
  }
  if (!is_waiver(legend_title)) {
    legend_title <- tidyplot_parser(as.character(legend_title))
  }
  if (!is_waiver(caption)) {
    caption <- tidyplot_parser(as.character(caption))
  }

  colour <- fill <- legend_title
  plot +
    ggplot2::labs(
      x = x_axis_title,
      y = y_axis_title,
      colour = colour,
      fill = fill,
      title = title,
      caption = caption,
      ...
    )
}
