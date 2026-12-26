# Bars with a rounded outer end, used by `add_mean_bar()` and other bars with
# `radius`. The end at the baseline stays flat. The corners are circular and
# `radius` is in mm, so the shape depends on the size of the panel and is
# computed when the plot is drawn, see `makeContent.tidyplots_rounded_bars()`.
GeomBarRounded <- ggplot2::ggproto(
  "GeomBarRounded",
  ggplot2::GeomBar,

  draw_panel = function(
    self,
    data,
    panel_params,
    coord,
    lineend = "butt",
    linejoin = "mitre",
    width = NULL,
    flipped_aes = FALSE,
    radius = 0
  ) {
    # corners are only defined along straight axes
    if (!coord$is_linear()) {
      return(ggplot2::GeomBar$draw_panel(
        data, panel_params, coord,
        lineend = lineend, linejoin = linejoin
      ))
    }
    # bars below the baseline are rounded at the bottom
    below <- ggplot2::flip_data(data, flipped_aes)$y < 0
    data <- coord$transform(data, panel_params)
    data <- ggplot2::flip_data(data, flipped_aes)
    bars <- data.frame(
      xmin = data$xmin,
      xmax = data$xmax,
      base = ifelse(below, data$ymax, data$ymin),
      end = ifelse(below, data$ymin, data$ymax)
    )
    keep <- stats::complete.cases(bars)
    grid::gTree(
      bars = bars[keep, , drop = FALSE],
      fill = ggplot2::fill_alpha(data$fill, data$alpha)[keep],
      radius = radius,
      flipped_aes = flipped_aes,
      cl = "tidyplots_rounded_bars"
    )
  }
)

#' @importFrom grid makeContent
#' @export
makeContent.tidyplots_rounded_bars <- function(x) {
  if (nrow(x$bars) == 0) {
    return(x)
  }
  size <- c(
    grid::convertWidth(grid::unit(1, "npc"), "mm", valueOnly = TRUE),
    grid::convertHeight(grid::unit(1, "npc"), "mm", valueOnly = TRUE)
  )
  if (x$flipped_aes) size <- rev(size)
  outline <- rounded_bar_outline(
    xmin = x$bars$xmin * size[1],
    xmax = x$bars$xmax * size[1],
    base = x$bars$base * size[2],
    end = x$bars$end * size[2],
    radius = x$radius
  )
  polygons <- grid::polygonGrob(
    x = if (x$flipped_aes) outline$y else outline$x,
    y = if (x$flipped_aes) outline$x else outline$y,
    id = outline$id,
    default.units = "mm",
    gp = grid::gpar(col = NA, fill = x$fill)
  )
  grid::setChildren(x, grid::gList(polygons))
}

# Outlines of bars from `base` to `end`, with rounded corners at `end`. All
# arguments are in the same unit. The radius is limited to the length and to half
# of the width of each bar.
rounded_bar_outline <- function(xmin, xmax, base, end, radius, n = 16) {
  angle <- seq(0, pi / 2, length.out = n)
  outlines <- lapply(seq_along(xmin), function(i) {
    length <- end[i] - base[i]
    r <- min(radius, abs(length), abs(xmax[i] - xmin[i]) / 2)
    # center line of the corners along the bar
    center <- end[i] - sign(length) * r
    data.frame(
      x = c(
        xmin[i],
        xmin[i] + r * (1 - cos(angle)),
        xmax[i] - r * (1 - sin(angle)),
        xmax[i]
      ),
      y = c(
        base[i],
        center + sign(length) * r * sin(angle),
        center + sign(length) * r * cos(angle),
        base[i]
      ),
      id = i
    )
  })
  do.call(rbind, outlines)
}
