# Areas with a color gradient, used by `add_mean_area()` and other areas with
# `gradient_alpha`. The first value is the opacity at the value furthest from the
# baseline, the second the opacity at the baseline (default `0`).
#
# Not documented for users, but intended: a negative second value lifts the
# gradient off the axis. The opacity then reaches 0 above the baseline, at
# `-axis / (top - axis)` of the height, e.g. 20% for `c(0.5, -0.125)`.
GeomAreaGradient <- ggplot2::ggproto(
  "GeomAreaGradient",
  ggplot2::GeomArea,

  draw_group = function(
    self,
    data,
    panel_params,
    coord,
    lineend = "butt",
    linejoin = "round",
    linemitre = 10,
    na.rm = FALSE,
    flipped_aes = FALSE,
    outline.type = "upper",
    gradient_alpha = 0.5
  ) {
    draw_area <- function(...) {
      changes <- list(...)
      data[names(changes)] <- changes
      ggplot2::GeomArea$draw_group(
        data,
        panel_params,
        coord,
        lineend = lineend,
        linejoin = linejoin,
        linemitre = linemitre,
        na.rm = na.rm,
        flipped_aes = flipped_aes,
        outline.type = outline.type
      )
    }
    color <- data$fill[1]
    if (is.na(color)) {
      return(draw_area(fill = NA))
    }
    top <- gradient_alpha[1]
    axis <- if (length(gradient_alpha) > 1) gradient_alpha[2] else 0
    plain <- (top + max(axis, 0)) / 2

    fill <- NULL
    if (coord$is_linear()) {
      position <- coord$transform(data, panel_params)
      position <- ggplot2::flip_data(position, flipped_aes)
      stops <- area_gradient_stops(position$ymin, position$ymax, top, axis)
      if (!is.null(stops)) {
        # the gradient spans the bounding box of the area
        ends <- if (flipped_aes) {
          list(x1 = 0, x2 = 1, y1 = 0.5, y2 = 0.5)
        } else {
          list(x1 = 0.5, x2 = 0.5, y1 = 0, y2 = 1)
        }
        fill <- rlang::inject(grid::linearGradient(
          colours = ggplot2::alpha(color, stops$alpha),
          stops = stops$stop,
          !!!ends
        ))
      }
    }
    grid::gTree(
      # a function, as ggplot2 warns about gradients on devices without support
      gradient = if (!is.null(fill)) {
        function() {
          draw_area(fill = rep(list(fill), nrow(data)), alpha = NA, colour = NA)
        }
      },
      plain = draw_area(fill = color, alpha = plain, colour = NA),
      # for devices without transparency
      opaque = draw_area(
        fill = grDevices::colorRampPalette(c("white", color))(101)[
          round(plain * 100) + 1
        ],
        alpha = NA,
        colour = NA
      ),
      outline = draw_area(fill = NA, alpha = NA),
      cl = "tidyplots_gradient_area"
    )
  }
)

# What can be drawn depends on the graphics device, e.g. EPS supports neither
# gradients nor transparency.
#' @export
makeContent.tidyplots_gradient_area <- function(x) {
  fill <- if (
    !is.null(x$gradient) && ggplot2::check_device("gradients", action = "test")
  ) {
    x$gradient()
  } else if (isFALSE(grDevices::dev.capabilities()$semiTransparency)) {
    x$opaque
  } else {
    x$plain
  }
  # `pdf()` applies the transparency of a gradient to everything drawn after it,
  # until the clipping region is set. This empty grob sets it, so that the
  # outline and the following layers are not faded.
  reset <- grid::nullGrob(vp = grid::viewport(clip = "on"))
  grid::setChildren(x, grid::gList(fill, reset, x$outline))
}

# Position and opacity of the gradient colors along the extent of an area, from
# `0` (lowest) to `1` (highest). The opacity changes linearly with the distance
# from the baseline, in the same way above and below. Returns `NULL` for areas
# without height.
area_gradient_stops <- function(base, end, top, axis) {
  base <- base[is.finite(base)][1]
  range <- range(base, end[is.finite(end)])
  height <- max(abs(range - base))
  if (is.na(height) || height == 0) {
    return(NULL)
  }
  # where the opacity reaches 0, for negative `axis`
  zero <- if (axis < 0) height * -axis / (top - axis) else 0
  at <- c(range, base, base - zero, base + zero)
  at <- sort(unique(at[at >= range[1] & at <= range[2]]))
  alpha <- axis + (top - axis) * abs(at - base) / height
  data.frame(
    stop = (at - range[1]) / diff(range),
    alpha = pmin(pmax(alpha, 0), 1)
  )
}

check_gradient_alpha <- function(gradient_alpha, call = rlang::caller_env()) {
  valid <- is.numeric(gradient_alpha) &&
    length(gradient_alpha) %in% 1:2 &&
    all(is.finite(gradient_alpha)) &&
    all(abs(gradient_alpha) <= 1) &&
    gradient_alpha[1] >= 0
  if (!valid) {
    cli::cli_abort(
      "{.arg gradient_alpha} must be one or two numbers between 0 and 1.",
      call = call
    )
  }
}
