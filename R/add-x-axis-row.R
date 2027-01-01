#' Add rows below the x axis
#'
#' Adds a row with additional information below the x axis, such as `+` and `-`
#' for a treatment, or its dose. Use it several times to stack rows.
#'
#' @param variable Variable to show in the row, or a condition such as
#'  `group == "treatment"`. It must have one value for each position on the x axis.
#'  `TRUE` and `FALSE` are shown as `+` and `-`, missing values are left empty.
#' @param title Title on the left of the row. Defaults to `NULL`, the name of the
#'  variable or the text of the condition.
#' @param labels Named character vector in the format `c("old" = "new")` to change
#'  the text in the row. Values that are not included stay the same. Alternatively,
#'  a function that takes the values and returns the text. In contrast to
#'  `rename_x_axis_levels()`, this does not change the data or the legend.
#' @inherit common_arguments
#'
#' @details
#' * The rows follow later changes of the x axis, e.g. by `reorder_x_axis_levels()`.
#' * To show the rows instead of the labels of the x axis, use
#' `remove_x_axis_labels()`.
#' * `add_x_axis_row()` requires a discrete x axis and does not support
#' `flip_plot()`.
#' * The title and the text in the row support [plotmath expressions](https://www.rdocumentation.org/packages/grDevices/versions/3.6.2/topics/plotmath) to include special characters.
#' Put them between two `$`, alone or within plain text, e.g. `"TNF$alpha$ level"`.
#' See examples and [Advanced plotting](https://jbengler.github.io/tidyplots/articles/Advanced-plotting.html#special-characters).
#'
#' @examples
#' study |>
#'   tidyplot(x = treatment, y = score) |>
#'   add_mean_bar() |>
#'   add_x_axis_row(group) |>
#'   add_x_axis_row(dose, title = "Dose")
#'
#' # Change the text and remove the labels of the x axis
#' study |>
#'   tidyplot(x = treatment, y = score) |>
#'   add_mean_bar() |>
#'   add_x_axis_row(group,
#'                  title = "Treatment",
#'                  labels = c("placebo" = "-", "treatment" = "+")) |>
#'   add_x_axis_row(dose,
#'                  title = "Dose (mg)",
#'                  labels = c("high" = "2.5", "low" = "0.5")) |>
#'   remove_x_axis_labels() |>
#'   remove_x_axis_title()
#'
#' # Show + and - depending on a condition
#' study |>
#'   tidyplot(x = treatment, y = score) |>
#'   add_mean_bar() |>
#'   add_x_axis_row(group == "treatment", title = "Treated") |>
#'   add_x_axis_row(treatment %in% c("B", "D"), title = "Stimulation")
#'
#' # Change the text with a function
#' study |>
#'   tidyplot(x = treatment, y = score) |>
#'   add_mean_bar() |>
#'   add_x_axis_row(dose, title = "Dose", labels = toupper)
#'
#' # Title with a plotmath expression
#' study |>
#'   tidyplot(x = treatment, y = score) |>
#'   add_mean_bar() |>
#'   add_x_axis_row(treatment %in% c("B", "D"), title = "TNF$alpha$")
#'
#' @export
add_x_axis_row <- function(plot, variable, title = NULL, labels = NULL) {
  plot <- check_tidyplot(plot)
  if (!is_discrete(plot, "x")) {
    cli::cli_abort("{.fn add_x_axis_row} requires a discrete x axis.")
  }
  variable <- rlang::enquo(variable)
  if (
    rlang::quo_is_symbol(variable) ||
      rlang::is_string(rlang::quo_get_expr(variable))
  ) {
    variable <- rlang::as_name(variable)
    name <- variable
    if (!variable %in% names(plot$data)) {
      cli::cli_abort("The data has no variable {.val {variable}}.")
    }
  } else {
    name <- rlang::as_label(variable)
    value <- x_axis_row_condition(plot, variable)
    # The result is stored in the data, as the condition would no longer be true
    # after renaming the values, e.g. by `rename_x_axis_levels()`
    variable <- paste0(".x_axis_row_", length(plot$tidyplot$x_axis_rows) + 1)
    new_data <- plot$data
    new_data[[variable]] <- value
    plot <- update_data(plot, new_data)
  }
  if (!is.null(title) && !rlang::is_string(title)) {
    cli::cli_abort("{.arg title} must be a single text.")
  }
  if (
    !is.null(labels) &&
      !is_label_function(labels) &&
      (!is.character(labels) || !rlang::is_named(labels))
  ) {
    cli::cli_abort(
      "{.arg labels} must be a function or a named character vector in the format {.code c(\"old\" = \"new\")}."
    )
  }
  row <- list(
    variable = variable,
    name = name,
    # a `$` in a condition does not start an expression
    title = title %||%
      if (name == variable) name else gsub("$", "\\$", name, fixed = TRUE),
    labels = labels
  )

  unknown <- if (!is_label_function(labels)) {
    setdiff(names(labels), as.character(plot$data[[variable]]))
  }
  if (length(unknown) > 0) {
    cli::cli_warn(
      "{.val {name}} has no value {.val {unknown}}, used in {.arg labels}."
    )
  }
  # shows errors now instead of when the plot is drawn
  tidyplot_parser(unname(x_axis_row_values(plot, row)))
  tidyplot_parser(row$title)

  plot$tidyplot$x_axis_rows <- c(plot$tidyplot$x_axis_rows, list(row))
  plot
}

# Values of a condition such as `group == "treatment"`, one for each row of the data
x_axis_row_condition <- function(
  plot,
  condition,
  call = rlang::caller_env()
) {
  if (rlang::quo_is_missing(condition)) {
    cli::cli_abort("{.arg variable} is missing.", call = call)
  }
  expr <- rlang::quo_squash(condition)
  if (is.function(expr) || rlang::is_call(expr, c("function", "~"))) {
    cli::cli_abort(
      c(
        "{.arg variable} must be a variable or a condition, not a function.",
        "i" = "Write the condition directly, e.g. {.code group == \"treatment\"}."
      ),
      call = call
    )
  }
  if (!any(all.vars(expr) %in% c(names(plot$data), ".data"))) {
    cli::cli_abort(
      "{.arg variable} must use at least one variable of the data.",
      call = call
    )
  }
  value <- rlang::try_fetch(
    rlang::eval_tidy(condition, plot$data),
    error = function(cnd) {
      cli::cli_abort(
        "Cannot compute {.code {rlang::as_label(condition)}}.",
        parent = cnd,
        call = call
      )
    }
  )
  if (!is.atomic(value) || length(value) != nrow(plot$data)) {
    cli::cli_abort(
      "{.code {rlang::as_label(condition)}} must give one value for each row of the data.",
      call = call
    )
  }
  value
}

# Text of a row, named by the levels of the x axis
x_axis_row_values <- function(plot, row, call = rlang::caller_env()) {
  value <- plot$data[[row$variable]]
  values <- unique(data.frame(
    x = as.character(rlang::eval_tidy(plot$mapping$x, plot$data)),
    value = as.character(value)
  ))
  values <- values[!is.na(values$x), ]

  several <- unique(values$x[duplicated(values$x)])
  if (length(several) > 0) {
    found <- values$value[values$x == several[1]]
    cli::cli_abort(
      c(
        "{.val {row$name}} must have one value for each position on the x axis.",
        "x" = "{.val {several[1]}} has the values {.val {found}}."
      ),
      call = call
    )
  }

  labels <- if (is.logical(value)) c("TRUE" = "+", "FALSE" = "-")
  new <- row$labels
  if (is_label_function(new)) {
    # numbers stay numbers, so that functions can format them
    old <- unique(value[!is.na(value)])
    if (is.factor(old)) {
      old <- as.character(old)
    }
    new <- apply_label_function(new, old, call = call)
  }
  labels[names(new)] <- new
  text <- values$value
  change <- text %in% names(labels)
  text[change] <- labels[text[change]]
  text[is.na(text)] <- ""
  stats::setNames(text, values$x)
}

# The rows are added when the plot is built, as the data, the order of the x axis
# and the theme can change after `add_x_axis_row()`.
#' @importFrom ggplot2 ggplot_build
#' @export
ggplot_build.tidyplot <- function(plot, ...) {
  rows <- plot$tidyplot$x_axis_rows
  if (length(rows) > 0 && inherits(plot$coordinates, "CoordFlip")) {
    cli::cli_warn(
      "The rows of {.fn add_x_axis_row} are not shown after {.fn flip_plot}."
    )
    rows <- NULL
  }
  if (length(rows) == 0) {
    return(NextMethod())
  }

  font <- x_axis_row_font(plot)
  blank <- ggplot2::element_blank()
  no_length <- ggplot2::unit(0, "pt")
  # a text element is needed, also after `remove_x_axis_labels()`
  text <- ggplot2::element_text(
    size = font$size,
    angle = 0,
    margin = ggplot2::margin()
  )
  theme <- ggplot2::theme(
    axis.text.x = text,
    axis.text.x.bottom = text,
    axis.line.x = blank,
    axis.line.x.bottom = blank,
    axis.ticks.x = blank,
    axis.ticks.x.bottom = blank,
    axis.ticks.length.x = no_length,
    axis.ticks.length.x.bottom = no_length
  )
  guides <- lapply(seq_along(rows), function(i) {
    row <- rows[[i]]
    ggplot2::new_guide(
      values = x_axis_row_values(plot, row),
      space = if (i == 1) x_axis_row_space(plot, font) else 0,
      row_title = row$title,
      font = font,
      theme = theme,
      name = "x_axis_row",
      available_aes = c("x", "y"),
      super = GuideAxisRow
    )
  })
  plot <- plot +
    ggplot2::guides(
      x = rlang::inject(ggplot2::guide_axis_stack(
        "axis",
        !!!guides,
        spacing = no_length
      ))
    )

  class(plot) <- setdiff(class(plot), "tidyplot")
  built <- ggplot2::ggplot_build(plot)
  attr(built, "x_axis_rows") <- list(
    titles = vapply(rows, function(row) row$title, character(1)),
    font = font
  )
  class(built) <- c("tidyplot_built", class(built))
  built
}

# The axis can neither make space for long titles, nor does it know the panel it
# belongs to. Therefore, this is done in the finished layout.
#' @importFrom ggplot2 ggplot_gtable
#' @export
ggplot_gtable.tidyplot_built <- function(data) {
  rows <- attr(data, "x_axis_rows")
  class(data) <- setdiff(class(data), "tidyplot_built")
  gtable <- ggplot2::ggplot_gtable(data)

  is_axis <- grepl("^axis-b", gtable$layout$name)
  has_rows <- is_axis
  has_rows[is_axis] <- vapply(
    gtable$grobs[is_axis],
    has_x_axis_row,
    logical(1)
  )
  if (!any(has_rows)) {
    cli::cli_warn(c(
      "Cannot find the rows of {.fn add_x_axis_row} in the plot.",
      "i" = "Their titles may be cut off or repeated. Please report this at {.url https://github.com/jbengler/tidyplots/issues}."
    ))
    return(gtable)
  }

  # make space on the left, without changing the size of the panels
  first <- min(gtable$layout$l[has_rows])
  width <- function(x) grid::convertWidth(x, "mm", valueOnly = TRUE)
  needed <- x_axis_row_gap +
    max(vapply(
      rows$titles,
      function(title) {
        title <- tidyplot_parser(title)
        width(grid::grobWidth(grid::textGrob(title, gp = rows$font)))
      },
      numeric(1)
    ))
  # the first column is the margin of the plot
  available <- sum(width(gtable$widths[setdiff(seq_len(first - 1), 1)]))
  if (needed > available) {
    gtable$widths[1] <- gtable$widths[1] +
      grid::unit(needed - available, "mm")
  }

  # titles only on the left of the first panel
  other <- has_rows & gtable$layout$l > first
  gtable$grobs[other] <- lapply(gtable$grobs[other], remove_x_axis_row_title)
  gtable
}

GuideAxisRow <- ggplot2::ggproto(
  "GuideAxisRow",
  ggplot2::GuideAxis,

  params = c(
    ggplot2::GuideAxis$params,
    list(values = NULL, row_title = NULL, font = NULL, space = 0)
  ),

  extract_key = function(scale, aesthetic, values, ...) {
    key <- ggplot2::Guide$extract_key(scale, aesthetic, ...)
    if (is.null(key)) {
      return(key)
    }
    text <- unname(values[as.character(key$.value)])
    key$.label <- ifelse(is.na(text), "", text)
    key
  },

  build_labels = function(key, elements, params) {
    list(x_axis_row_grob(
      key$x,
      key$.label,
      params$row_title,
      params$font,
      params$space
    ))
  }
)

# Distance between titles and panel in mm
x_axis_row_gap <- 1.5

# Same font as the labels of the axes, which can be removed
x_axis_row_font <- function(plot) {
  theme <- ggplot2::theme_get() + plot$theme
  for (element in c("axis.text.x.bottom", "axis.text.y.left", "text")) {
    text <- ggplot2::calc_element(element, theme)
    if (!inherits(text, "element_blank")) break
  }
  grid::gpar(
    fontsize = text$size,
    fontfamily = text$family,
    fontface = text$face,
    col = text$colour
  )
}

# Space in mm above the first row. Without ticks and labels of the x axis, the
# title of the row would touch the lowest label of the y axis.
x_axis_row_space <- function(plot, font) {
  theme <- ggplot2::theme_get() + plot$theme
  removed <- vapply(
    c("axis.text.x.bottom", "axis.ticks.x.bottom"),
    function(element) {
      inherits(ggplot2::calc_element(element, theme), "element_blank")
    },
    logical(1)
  )
  if (all(removed)) 0.15 * font$fontsize else 0
}

# A row with the title on the left of the panel and one text for each `x`. Signs
# are drawn as lines, as `pdf()` does not support all types of dashes.
x_axis_row_grob <- function(x, labels, title, font, space = 0) {
  mm <- function(x) grid::unit(x, "mm")
  height <- function(x) grid::convertHeight(x, "mm", valueOnly = TRUE)
  letters <- grid::textGrob("Ag", gp = font)
  ascent <- height(grid::grobAscent(letters))
  descent <- height(grid::grobDescent(letters))

  is_plus <- labels == "+"
  is_sign <- is_plus | labels %in% c("-", "\u2013", "\u2212")
  title <- tidyplot_parser(title)
  text <- tidyplot_parser(labels[!is_sign])

  # Expressions are aligned at their lowest point instead of the baseline, and
  # can be higher than letters
  depth <- function(text) {
    if (!is.expression(text)) {
      return(0)
    }
    vapply(
      seq_along(text),
      function(i) {
        height(grid::grobDescent(grid::textGrob(text[i], gp = font)))
      },
      numeric(1)
    )
  }
  for (expr in Filter(is.expression, list(title, text))) {
    for (i in seq_along(expr)) {
      grob <- grid::textGrob(expr[i], gp = font)
      ascent <- max(ascent, height(grid::grobAscent(grob)))
      descent <- max(descent, height(grid::grobDescent(grob)))
    }
  }
  baseline <- descent + 0.15

  size <- font$fontsize * 25.4 / 72
  arm <- 0.24 * size
  middle <- baseline + 0.35 * size
  lines <- grid::gpar(
    col = font$col,
    lwd = 0.1 * font$fontsize,
    lineend = "butt"
  )
  x <- grid::unit(x, "npc")

  grobs <- list(grid::textGrob(
    title,
    x = mm(-x_axis_row_gap),
    y = mm(baseline - depth(title)),
    hjust = 1,
    vjust = 0,
    gp = font,
    name = "title"
  ))
  if (any(!is_sign)) {
    grobs$text <- grid::textGrob(
      text,
      x = x[!is_sign],
      y = mm(baseline - depth(text)),
      vjust = 0,
      gp = font,
      name = "text"
    )
  }
  if (any(is_sign)) {
    grobs$horizontal <- grid::segmentsGrob(
      x0 = x[is_sign] - mm(arm),
      x1 = x[is_sign] + mm(arm),
      y0 = mm(middle),
      y1 = mm(middle),
      gp = lines,
      name = "horizontal"
    )
  }
  if (any(is_plus)) {
    grobs$vertical <- grid::segmentsGrob(
      x0 = x[is_plus],
      x1 = x[is_plus],
      y0 = mm(middle - arm),
      y1 = mm(middle + arm),
      gp = lines,
      name = "vertical"
    )
  }
  grid::gTree(
    children = rlang::inject(grid::gList(!!!unname(grobs))),
    height = mm(ascent + descent + 0.7 + space),
    cl = "tidyplots_x_axis_row"
  )
}

#' @importFrom grid heightDetails
#' @export
heightDetails.tidyplots_x_axis_row <- function(x) {
  x$height
}

has_x_axis_row <- function(grob) {
  inherits(grob, "tidyplots_x_axis_row") ||
    any(vapply(c(grob$grobs, grob$children), has_x_axis_row, logical(1)))
}

remove_x_axis_row_title <- function(grob) {
  if (inherits(grob, "tidyplots_x_axis_row")) {
    return(grid::removeGrob(grob, "title"))
  }
  for (part in intersect(c("grobs", "children"), names(grob))) {
    grob[[part]][] <- lapply(grob[[part]], remove_x_axis_row_title)
  }
  grob
}
