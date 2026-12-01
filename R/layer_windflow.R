layer_windflow <- function(
  mapping = NULL,
  data = NULL,
  stat = "windflow",
  position = "identity",
  ...,
  arrow = grid::arrow(
    angle = 15,
    length = grid::unit(0.5, "lines"),
    ends = "last",
    type = "closed"
  ),
  lineend = "butt",
  limits = c(NA, NA),
  range = c(0.1, 1),
  legend = FALSE,
  legend.title = ggplot2::waiver(),
  na.rm = FALSE,
  inherit.aes = TRUE
) {
  range <- range %||% c(0.1, 1)

  # anchor the scale at 0 m/s (unless the user says otherwise) so that arrow
  # length is proportional to wind speed, not to its distance from the minimum
  limits <- limits %||% c(NA, NA)
  if (is.na(limits[1])) {
    limits[1] <- 0
  }

  guide <- if (legend) {
    ggplot2::guide_legend(
      theme = ggplot2::theme(
        legend.key = ggplot2::element_blank(),
        legend.key.width = grid::unit(0, "cm"),
        legend.key.height = grid::unit(1, "lines"),
        legend.key.spacing.x = grid::unit(0.5, "lines"),
        legend.key.spacing.y = grid::unit(0.2, "lines")
      )
    )
  } else {
    ggplot2::guide_none()
  }

  list(
    ggplot2::layer(
      geom = GeomWindflow,
      mapping = mapping,
      data = data,
      stat = stat,
      position = position,
      # NA, not TRUE, so arrows only appear in the `ws` legend
      show.legend = if (legend) NA else FALSE,
      inherit.aes = inherit.aes,
      params = rlang::list2(
        arrow = arrow,
        lineend = lineend,
        max_length = max(range),
        na.rm = na.rm,
        ...
      )
    ),
    ggplot2::continuous_scale(
      "ws",
      name = legend.title,
      guide = guide,
      limits = limits,
      # a 0 m/s key would just be a stub, so leave it out
      breaks = \(x) {
        breaks <- scales::breaks_extended()(x)
        breaks[breaks > 0]
      },
      oob = scales::oob_squish,
      # linear, so arrow length is proportional to wind speed
      palette = scales::pal_rescale(range = range)
    )
  )
}

# legend key: a horizontal arrow drawn at the same length (in cm) as in the
# panel, so the key shows the actual wind speeds
draw_key_windflow <- function(data, params, size) {
  len <- data$ws
  colour <- data$colour %||% "black"
  alpha <- data$alpha %||% NA

  arrow <- params$arrow
  if (!is.null(arrow)) {
    arrow$length <- arrow$length * len / (params$max_length %||% 1)
  }

  grob <- grid::segmentsGrob(
    x0 = grid::unit(0.5, "npc") - grid::unit(len / 2, "cm"),
    x1 = grid::unit(0.5, "npc") + grid::unit(len / 2, "cm"),
    y0 = 0.5,
    y1 = 0.5,
    arrow = arrow,
    gp = grid::gpar(
      col = colour,
      fill = scales::alpha(colour, alpha),
      alpha = ifelse(is.na(alpha), 1, alpha),
      lwd = (data$linewidth %||% 0.5) * ggplot2::.pt,
      lty = data$linetype %||% 1,
      lineend = params$lineend %||% "butt"
    )
  )

  # key width in cm, with a little padding
  attr(grob, "width") <- len + 0.2
  grob
}

GeomWindflow <- ggplot2::ggproto(
  "GeomWindflow",
  ggplot2::Geom,
  required_aes = c("x", "y", "ws", "wd"),
  default_aes = ggplot2::aes(
    colour = "black",
    linewidth = 0.5,
    linetype = 1,
    alpha = NA
  ),
  draw_key = draw_key_windflow,
  draw_panel = function(
    data,
    panel_scales,
    coord,
    arrow,
    lineend,
    max_length = 1
  ) {
    # transform coords
    coords <- coord$transform(data, panel_scales)

    # scale arrow head with arrow length (matches the legend key)
    arrow$length <- coords$ws / max_length * arrow$length

    # create windflow grob
    grid::grob(
      x = grid::unit(coords$x, "npc"),
      y = grid::unit(coords$y, "npc"),
      wd = coords$wd,
      length = ggplot2::unit(coords$ws, "cm"),
      pivot = 0.5,
      default.units = "native",
      arrow = arrow,
      gp = grid::gpar(
        col = coords$colour,
        fill = scales::alpha(coords$colour, coords$alpha),
        alpha = ifelse(is.na(coords$alpha), 1, coords$alpha),
        lwd = coords$linewidth * ggplot2::.pt,
        lty = coords$linetype,
        lineend = lineend
      ),
      cl = "windflow"
    )
  }
)

StatWindflow <- ggplot2::ggproto(
  "StatWindflow",
  ggplot2::Stat,
  required_aes = c("x", "y", "ws", "wd"),
  compute_group = function(data, scales) {
    data
  },
  setup_data = function(data, params) {
    data |>
      dplyr::filter(
        .data$ws > 0
      ) |>
      dplyr::mutate(
        # convert met angle to math angle
        wd = -.data$wd - 90,
        # calculate vector components
        dx = .data$ws * cos(.data$wd * pi / 180),
        dy = .data$ws * sin(.data$wd * pi / 180)
      )
  }
)

#' @exportS3Method grid::makeContent
makeContent.windflow <- function(x) {
  # Convert to mm units for calculations
  x_mm <- grid::convertX(grid::unit(x$x, "npc"), "mm", valueOnly = TRUE)
  y_mm <- grid::convertY(grid::unit(x$y, "npc"), "mm", valueOnly = TRUE)
  len_mm <- grid::convertUnit(
    grid::unit(x$length, "cm"),
    "mm",
    valueOnly = TRUE
  )

  # Calculate vector components
  dx <- len_mm * cos(x$wd * pi / 180)
  dy <- len_mm * sin(x$wd * pi / 180)

  # Create start and end points
  n <- length(x_mm)
  x_coords <- c(x_mm - dx * 0.5, x_mm + dx * (1 - 0.5))
  y_coords <- c(y_mm - dy * 0.5, y_mm + dy * (1 - 0.5))

  # Create polyline grob
  grid::polylineGrob(
    x = grid::unit(x_coords, "mm"),
    y = grid::unit(y_coords, "mm"),
    id = rep(seq_len(n), 2),
    arrow = x$arrow,
    gp = x$gp
  )
}
