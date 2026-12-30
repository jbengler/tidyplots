`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

is_waiver <- function(x) inherits(x, "waiver")

#' The pipe
#' @param lhs A value.
#' @param rhs A function call.
#' @return The result of the calling the function `rhs` with the parameter `lhs`.
#' @keywords internal
#' @export
`%>%` <- dplyr::`%>%`

#' Flip x and y-axis
#' @param ... Arguments passed on to `ggplot2::coord_flip()`.
#' @inherit common_arguments
#' @description
#' `r lifecycle::badge("superseded")`
#'
#' This function is superseded because in many cases, `flip_plot()` can easily
#' be replaced by swapping the `x` and `y` axis. Some plot components additionally
#' require to set the `orientation` argument to `"y"`.
#'
#' @examples
#' study |>
#'   tidyplot(x = treatment, y = score, color = treatment) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar() |>
#'   flip_plot()
#'
#' energy |>
#'   tidyplot(x = year, y = energy, color = energy_type) |>
#'   add_barstack_absolute() |>
#'   flip_plot()
#'
#' # Better solutions without `flip_plot()`
#' study |>
#'   tidyplot(x = score, y = treatment, color = treatment) |>
#'   add_data_points() |>
#'   add_mean_bar(alpha = 0.4) |>
#'   add_sem_errorbar()
#'
#' energy |>
#'   tidyplot(x = energy, y = year, color = energy_type) |>
#'   add_barstack_absolute(orientation = "y")
#'
#' @export
flip_plot <- function(plot, ...) {
  plot <- check_tidyplot(plot)
  plot + ggplot2::coord_flip(...)
}

#' Subset data rows
#' @return A `function` to achieve the desired data subsetting.
#' @export
all_rows <- function() {
  function(x) {
    x
  }
}
#' @rdname all_rows
#' @inheritParams dplyr::filter
#' @export
filter_rows <- function(..., .by = NULL) {
  function(x) {
    x |> dplyr::filter(..., .by = {{ .by }}, .preserve = FALSE)
  }
}
#' @rdname all_rows
#' @param n The number of rows to select. If not are supplied, `n = 1` will be
#'   used. If `n` is greater than the number of rows in the group,
#'   the result will be silently truncated to the group size.
#'
#'   A negative value of `n` will be subtracted from the group
#'   size. For example, `n = -2` with a group of 5 rows will select 5 - 2 = 3
#'   rows.
#' @param na_rm Should missing values in `order_by` be removed from the result?
#'   If `FALSE`, `NA` values are sorted to the end (like in [dplyr::arrange()]), so
#'   they will only be included if there are insufficient non-missing values to
#'   reach `n`.
#' @inheritParams dplyr::slice_max
#'
#' @examples
#' # Highlight all animals
#' animals |>
#'  tidyplot(x = weight, y = size) |>
#'  add_data_points() |>
#'  add_data_points(data = all_rows(),
#'   color = "red", shape = 1, size = 3)
#'
#' # Highlight 3 animals with the highest weight
#' animals |>
#'  tidyplot(x = weight, y = size) |>
#'  add_data_points() |>
#'  add_data_points(data = max_rows(weight, n = 3),
#'   color = "red", shape = 1, size = 3)
#'
#' # Highlight 3 animals with the lowest weight
#' animals |>
#'  tidyplot(x = weight, y = size) |>
#'  add_data_points() |>
#'  add_data_points(data = min_rows(weight, n = 3),
#'   color = "red", shape = 1, size = 3)
#'
#' # Highlight the first 3 animals in the dataset
#' animals |>
#'  tidyplot(x = weight, y = size) |>
#'  add_data_points() |>
#'  add_data_points(data = first_rows(n = 3),
#'   color = "red", shape = 1, size = 3)
#'
#' # Highlight the last 3 animals in the dataset
#' animals |>
#'  tidyplot(x = weight, y = size) |>
#'  add_data_points() |>
#'  add_data_points(data = last_rows(n = 3),
#'   color = "red", shape = 1, size = 3)
#'
#' # Highlight 3 random animals
#' animals |>
#'  tidyplot(x = weight, y = size) |>
#'  add_data_points() |>
#'  add_data_points(data = sample_rows(n = 3),
#'   color = "red", shape = 1, size = 3)
#'
#' @export
max_rows <- function(order_by, n, by = NULL, with_ties = TRUE, na_rm = FALSE) {
  function(x) {
    x |>
      dplyr::slice_max(
        order_by = {{ order_by }},
        n = n,
        by = {{ by }},
        with_ties = with_ties,
        na_rm = na_rm
      )
  }
}
#' @rdname all_rows
#' @inheritParams dplyr::slice_min
#' @export
min_rows <- function(order_by, n, by = NULL, with_ties = TRUE, na_rm = FALSE) {
  function(x) {
    x |>
      dplyr::slice_min(
        order_by = {{ order_by }},
        n = n,
        by = {{ by }},
        with_ties = with_ties,
        na_rm = na_rm
      )
  }
}
#' @rdname all_rows
#' @inheritParams dplyr::slice_head
#' @export
first_rows <- function(n, by = NULL) {
  function(x) {
    x |> dplyr::slice_head(n = n, by = {{ by }})
  }
}
#' @rdname all_rows
#' @inheritParams dplyr::slice_tail
#' @export
last_rows <- function(n, by = NULL) {
  function(x) {
    x |> dplyr::slice_tail(n = n, by = {{ by }})
  }
}
#' @rdname all_rows
#' @inheritParams dplyr::slice_sample
#' @export
sample_rows <- function(n, by = NULL) {
  function(x) {
    x |> dplyr::slice_sample(n = n, by = {{ by }})
  }
}


#' Format p values
#' @param x A `number` to format.
#' @param accuracy A number to round to. For example, use `0.01` to show 2 decimal
#' places of precision. Defaults to `0.0001`, corresponding to 4 decimal
#' places of precision.
#' @return Formatted number as `character` string.
#'
#' @examples
#' format_p_value(0.03445553)
#' format_p_value(0.0003445553)
#' format_p_value(0.00003445553)
#'
#' @export
format_p_value <- function(x, accuracy = 0.0001) {
  ifelse(
    x >= accuracy,
    format_number(x, accuracy),
    glue::glue("< { format_number(accuracy, accuracy) }")
  )
}


# internal helpers

var_is_null <- function(var) {
  quo_var <- rlang::enquo(var)
  rlang::quo_is_null(quo_var)
}

var_as_name <- function(var) {
  quo_var <- rlang::enquo(var)
  rlang::as_name(quo_var)
}

# <ggplot> %+% x was deprecated in ggplot2 4.0.0.
update_data <- function(plot, new_data) {
  if (utils::packageVersion("ggplot2") > "3.5.2.9000") {
    plot + new_data
  } else {
    ggplot2::`%+%`(plot, new_data)
  }
}

format_number <- function(
  x,
  accuracy = 0.1,
  big.mark = ",",
  scale_cut = NULL,
  ...
) {
  scales::number(
    x = x,
    accuracy = accuracy,
    big.mark = big.mark,
    scale_cut = scale_cut,
    ...
  )
}

mean_se <- ggplot2::mean_se

min_max <- function(x) {
  x <- stats::na.omit(x)
  data.frame(ymin = min(x), ymax = max(x))
}

mean_sd <- function(x) {
  x <- stats::na.omit(x)
  mean_x <- mean(x)
  sd_x <- stats::sd(x)

  data.frame(y = mean_x, ymin = mean_x - sd_x, ymax = mean_x + sd_x)
}

# Mean with its 95% confidence interval, from the means of 1000 bootstrap
# samples. Same results as `Hmisc::smean.cl.boot()` with the same seed.
mean_cl_boot <- function(x) {
  x <- x[!is.na(x)]
  n <- length(x)
  if (n < 2) {
    return(data.frame(y = mean(x), ymin = NA_real_, ymax = NA_real_))
  }
  means <- vapply(
    seq_len(1000),
    function(i) mean(x[sample.int(n, replace = TRUE)]),
    numeric(1)
  )
  ci <- stats::quantile(means, c(0.025, 0.975), names = FALSE)
  data.frame(y = mean(x), ymin = ci[1], ymax = ci[2])
}

# Functions to change labels, also as a formula such as `~ paste0(.x, " mg")`
is_label_function <- function(x) {
  is.function(x) || rlang::is_formula(x)
}

# New labels for `values`, named by the old ones
apply_label_function <- function(fun, values, call = rlang::caller_env()) {
  new <- rlang::as_function(fun)(values)
  if (!rlang::is_atomic(new) || length(new) != length(values)) {
    cli::cli_abort(
      c(
        "The function must return one label for each of the {length(values)} value{?s}.",
        "x" = "It returned {.obj_type_friendly {new}} of length {length(new)}."
      ),
      call = call
    )
  }
  stats::setNames(as.character(new), as.character(values))
}

# Turns text between two "$" into plotmath expressions. Text around them stays
# plain. As in Pandoc, "$5 to $10" is plain text: There is no space after the
# opening and before the closing "$", and no digit after the closing "$". This
# does not apply if the whole text is one expression. "\$" is always a plain "$".
tidyplot_parser <- function(text) {
  whole <- "^\\$(\\\\\\$|[^$])+(?<!\\\\)\\$$"
  within <- "(?<!\\\\)\\$(?!\\s)(\\\\\\$|[^$])+?(?<![\\s\\\\])\\$(?!\\d)"

  is_expression <- !is.na(text) &
    (stringr::str_detect(text, whole) | stringr::str_detect(text, within))

  if (!any(is_expression)) {
    escaped <- grepl("\\$", text, fixed = TRUE)
    text[escaped] <- unescape_dollar(text[escaped])
    return(text)
  }

  out <- vector("expression", length(text))
  for (i in seq_along(text)) {
    out[[i]] <- if (!is_expression[[i]]) {
      unescape_dollar(text[[i]])
    } else if (stringr::str_detect(text[[i]], whole)) {
      parse_plotmath(text[[i]])
    } else {
      parse_mixed_text(text[[i]], within)
    }
  }
  out
}

unescape_dollar <- function(text) {
  gsub("\\$", "$", text, fixed = TRUE)
}

# Joins plain text and expressions, e.g. "TNF$alpha$" to `paste("TNF", alpha)`
parse_mixed_text <- function(text, pattern) {
  if (grepl("\n", text, fixed = TRUE)) {
    cli::cli_abort(
      c(
        "Text with plotmath expressions cannot contain line breaks.",
        "x" = "Problem with {.val {text}}.",
        "i" = "Use {.code \\\\$} for a plain dollar sign."
      ),
      call = NULL
    )
  }
  plain <- stringr::str_split(text, pattern)[[1]]
  expressions <- lapply(
    stringr::str_extract_all(text, pattern)[[1]],
    parse_plotmath
  )

  parts <- list()
  for (i in seq_along(plain)) {
    # SVG files drop a space at the start of a text. As a separate part, it still
    # moves the text that follows.
    pieces <- stringr::str_match(plain[[i]], "^(\\s*)((?s).*)$")[-1]
    parts <- c(parts, unescape_dollar(pieces[nzchar(pieces)]))
    if (i <= length(expressions)) {
      parts <- c(parts, expressions[i])
    }
  }
  as.call(c(quote(paste), parts))
}

# Parses a single expression, including the leading and trailing "$"
parse_plotmath <- function(text) {
  expr <- tryCatch(
    parse(
      text = unescape_dollar(stringr::str_sub(text, 2, -2)),
      keep.source = FALSE
    ),
    error = function(e) {
      cli::cli_abort(
        c(
          "Invalid plotmath expression",
          "x" = "{conditionMessage(e)}",
          "i" = "Run `?plotmath` in the console for help.",
          "i" = "Use {.code \\\\$} for a plain dollar sign."
        ),
        call = NULL
      )
    }
  )
  if (length(expr) > 1) {
    cli::cli_abort(
      c(
        "Invalid plotmath expression",
        "x" = "{.val {text}} contains {length(expr)} expressions instead of one.",
        "i" = "Use {.code *} or {.code ~} to combine them."
      ),
      call = NULL
    )
  }
  if (length(expr) == 0) "" else expr[[1]]
}

# Labeller for the titles of the subplots in `split_plot()`
label_tidyplot <- structure(
  function(labels) {
    lapply(ggplot2::label_value(labels), function(text) {
      parsed <- tidyplot_parser(text)
      # ggplot2 needs a list of expressions, see `ggplot2::label_parsed()`
      if (is.expression(parsed)) {
        parsed <- lapply(seq_along(parsed), function(i) parsed[i])
      }
      parsed
    })
  },
  class = c("labeller", "function")
)

tidyplot_parse_labels <- function() {
  function(text) {
    tidyplot_parser(as.character(text))
  }
}

check_input <- function(input) {
  if (any(inherits(input, "tidyplot"))) {
    return("tp")
  }
  if (any(inherits(input, "gg"))) {
    return("gg")
  }

  if (is.list(input)) {
    if (any(purrr::map_lgl(input, inherits, "tidyplot"))) {
      return("tp_list")
    }
    if (any(purrr::map_lgl(input, inherits, "gg"))) return("gg_list")
  }

  "none"
}

extract_mapping <- function(plot) {
  my_variable <- function(inp) {
    purrr::map_chr(inp, function(x) {
      if (is.null(plot$mapping[[x]])) {
        return("!!MISSING")
      }
      if (is.na(rlang::quo_name(plot$mapping[[x]]))) {
        return("!!NA")
      }
      rlang::quo_name(plot$mapping[[x]])
    })
  }

  my_scale_type <- function(inp) {
    purrr::map_chr(inp, function(x) {
      if (x == "!!MISSING") {
        return("!!MISSING")
      }
      if (x == "!!NA") {
        return("!!NA")
      }
      if (!x %in% colnames(plot$data)) {
        cli::cli_abort("Variable '{x}' not found in supplied dataset")
      }
      if (stringr::str_detect(x, "after_stat|after_scale|stage\\(")) {
        return("continuous")
      }
      out <- plot$data[[x]] |> ggplot2::scale_type()
      out[[1]]
    })
  }

  aesthetic <- c("x", "y", "colour", "fill", "group")
  variable <- my_variable(aesthetic)

  tibble::new_tibble(
    list(
      aesthetic = aesthetic,
      variable = variable,
      scale_type = my_scale_type(variable)
    ),
    nrow = length(aesthetic)
  )
}

get_scale_type <- function(plot, aesthetic) {
  m <- plot$tidyplot$mapping
  m$scale_type[m$aesthetic == aesthetic]
}

get_variable <- function(plot, aesthetic) {
  m <- plot$tidyplot$mapping
  m$variable[m$aesthetic == aesthetic]
}

is_discrete <- function(plot, aesthetic) {
  get_scale_type(plot, aesthetic) %in% c("ordinal", "discrete")
}
is_continuous <- function(plot, aesthetic) {
  get_scale_type(plot, aesthetic) == "continuous"
}
is_date <- function(plot, aesthetic) {
  get_scale_type(plot, aesthetic) == "date"
}
is_time <- function(plot, aesthetic) {
  get_scale_type(plot, aesthetic) == "time"
}
is_datetime <- function(plot, aesthetic) {
  get_scale_type(plot, aesthetic) == "datetime"
}
is_missing <- function(plot, aesthetic) {
  get_scale_type(plot, aesthetic) == "!!MISSING"
}
is_na <- function(plot, aesthetic) {
  get_scale_type(plot, aesthetic) == "!!NA"
}

is_flipped <- function(plot) {
  # this will only inspect the last geom
  tail(ggplot2::ggplot_build(plot)$data, n = 1)[[1]]$flipped_aes[1]
}

# Remove padding only on the side anchored at 0; preserve padding when data spans both signs
remove_baseline_padding <- function(plot) {
  built <- ggplot2::ggplot_build(plot)
  flipped <- isTRUE(tail(built$data, n = 1)[[1]]$flipped_aes[1])
  cols <- if (flipped) c("x", "xmin", "xmax") else c("y", "ymin", "ymax")

  vals <- unlist(
    lapply(built$data, function(d) {
      cols_present <- d[intersect(cols, names(d))]
      cols_present <- cols_present[vapply(cols_present, is.numeric, logical(1))]
      unlist(cols_present, use.names = FALSE)
    }),
    use.names = FALSE
  )
  vals <- vals[is.finite(vals)]

  if (length(vals) == 0 || all(vals >= 0)) {
    padding <- c(0, NA)
  } else if (all(vals <= 0)) {
    padding <- c(NA, 0)
    # keep the space for brackets, letters, and labels of tests added before
    if (!is.null(plot$tidyplot$test_padding)) {
      plot <- test_set_padding(plot, flipped, "base", 0)
      padding <- c(NA, NA)
    }
  } else {
    padding <- c(NA, NA)
  }

  if (flipped) {
    plot |> adjust_x_axis(padding = padding, force_continuous = TRUE)
  } else {
    plot |> adjust_y_axis(padding = padding, force_continuous = TRUE)
  }
}

# Calling this function assumes that the scale type is not "!!MISSING"
get_scale_acronym <- function(scale_type) {
  switch(
    scale_type,
    "continuous" = "c",
    "ordinal" = "d",
    "discrete" = "d",
    "time" = "t",
    "date" = "t",
    "datetime" = "t",
    cli::cli_abort("Internal error: invalid scale type \"{scale_type}\".")
  )
}

get_plottype <- function(plot) {
  scale_type_x <- get_scale_type(plot, "x")
  scale_type_y <- get_scale_type(plot, "y")

  missing_x <- scale_type_x == "!!MISSING"
  missing_y <- scale_type_y == "!!MISSING"

  if (missing_x && missing_y) {
    return("__")
  }

  # "y" can't be missing at this point if "x" is, so the following is safe
  if (missing_x) {
    pt <- paste0("_", get_scale_acronym(scale_type_y))
    return(pt)
  }

  # This is safe by the same logic as above, and will be needed in any case
  acronym_x <- get_scale_acronym(scale_type_x)

  if (missing_y) {
    pt <- paste0(acronym_x, "_")
    return(pt)
  }

  # Fallthrough if there is no early return
  paste0(acronym_x, get_scale_acronym(scale_type_y))
}

check_tidyplot <- function(
  plot,
  arg = rlang::caller_arg(plot),
  call = rlang::caller_env()
) {
  if (!inherits(plot, "tidyplot")) {
    msg <- c("{.arg {arg}} must be a tidyplot.")
    if (inherits(plot, "list")) {
      msg <- c(
        msg,
        "i" = "After splitting a plot across multiple pages with `split_plot()`, only `save_plot()` is allowed."
      )
    } else {
      msg <- c(msg, "i" = "Use `tidyplot()` to create a tidyplot.")
    }
    cli::cli_abort(msg, call = call)
  }

  plot
}

# check_tidyplot(c(22,22))

is_hex_vector <- function(x) {
  # allow NA values
  x <- x[!is.na(x)]
  all(
    is.character(x),
    stringr::str_detect(x, "[#]"),
    !stringr::str_detect(x, "[^#0-9a-fA-F]"),
    stringr::str_length(x) %in% c(4, 7, 9)
  )
}

burst_filename <- function(filename, n) {
  digits <- ceiling(log10(n + 1))
  paste0(
    tools::file_path_sans_ext(filename),
    "_",
    sprintf(paste0("%0", digits, "d"), 1:n),
    ".",
    tools::file_ext(filename)
  )
}

get_layout_size <- function(plot, units = c("mm", "cm", "in")) {
  if (ggplot2::is_ggplot(plot)) {
    plot <- list(plot)
  }
  units <- match.arg(units)

  # Measure on a temporary null device to avoid opening a stray device
  old_dev <- grDevices::dev.cur()
  grDevices::pdf(NULL)
  on.exit({
    grDevices::dev.off()
    if (old_dev > 1) grDevices::dev.set(old_dev)
  }, add = TRUE)

  pages <-
    purrr::map(plot, function(x) {
      if (!ggplot2::is_ggplot(x)) {
        cli::cli_abort(
          "Argument {.arg plot} must be a {.pkg ggplot} or list of {.pkg ggplots}"
        )
      }

      gtab <- ggplot2::ggplotGrob(x)

      width <- NA
      height <- NA
      if (all(as.character(gtab$widths) != "1null")) {
        width <- grid::convertWidth(
          sum(gtab$widths) + ggplot2::unit(1, "mm"),
          unitTo = units,
          valueOnly = TRUE
        )
      }
      if (all(as.character(gtab$heights) != "1null")) {
        height <- grid::convertHeight(
          sum(gtab$heights) + ggplot2::unit(1, "mm"),
          unitTo = units,
          valueOnly = TRUE
        )
      }

      tibble::tibble(width = width, height = height)
    }) |>
    dplyr::bind_rows()

  overall_width <- NA
  overall_height <- NA
  if (!anyNA(pages$width)) {
    overall_width <- max(pages$width, na.rm = TRUE)
  }
  if (!anyNA(pages$height)) {
    overall_height <- max(pages$height, na.rm = TRUE)
  }

  list(
    units = units,
    pages = pages,
    max = c(width = overall_width, height = overall_height)
  )
}
