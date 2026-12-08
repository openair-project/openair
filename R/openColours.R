# ColorBrewer palette names; colours themselves come from {RColorBrewer}
.brewer_div_schemes <- c(
  "BrBG",
  "PiYG",
  "PRGn",
  "PuOr",
  "RdBu",
  "RdGy",
  "RdYlBu",
  "RdYlGn",
  "Spectral"
)

.brewer_qual_schemes <- c(
  "Accent",
  "Dark2",
  "Paired",
  "Pastel1",
  "Pastel2",
  "Set1",
  "Set2",
  "Set3"
)

.brewer_seq_schemes <- c(
  "Blues",
  "BuGn",
  "BuPu",
  "GnBu",
  "Greens",
  "Greys",
  "Oranges",
  "OrRd",
  "PuBu",
  "PuBuGn",
  "PuRd",
  "Purples",
  "RdPu",
  "Reds",
  "YlGn",
  "YlGnBu",
  "YlOrBr",
  "YlOrRd"
)

names(.brewer_div_schemes) <- .brewer_div_schemes
names(.brewer_qual_schemes) <- .brewer_qual_schemes
names(.brewer_seq_schemes) <- .brewer_seq_schemes

.brewer_schemes <- c(
  .brewer_div_schemes,
  .brewer_qual_schemes,
  .brewer_seq_schemes
)

# maximum number of colours in each ColorBrewer palette
qualnum <- stats::setNames(
  c(8L, 8L, 12L, 9L, 8L, 9L, 8L, 12L),
  .brewer_qual_schemes
)
maxcolors <- c(
  stats::setNames(rep(11L, length(.brewer_div_schemes)), .brewer_div_schemes),
  qualnum,
  stats::setNames(rep(9L, length(.brewer_seq_schemes)), .brewer_seq_schemes)
)

# Qualitative palette definitions and their maximum lengths
.qual_schemes <- c(
  "okabeito" = 9,
  "cbPalette" = 9,
  "daqi" = 10,
  "daqi.bands" = 4,
  "gaf.cat" = 6,
  "gaf.focus" = 2,
  "tableau" = 10,
  "observable" = 10,
  "tol" = 7,
  "tol.bright" = 7,
  "tol.highcontrast" = 3,
  "tol.vibrant" = 7,
  "tol.muted" = 10,
  "tol.mediumcontrast" = 6,
  "tol.pale" = 6,
  "tol.dark" = 6,
  "tol.light" = 9
)

# Diverging palette names (excluding brewer)
.div_schemes <- c(
  "broc",
  "cork",
  "vik",
  "lisbon",
  "tofino",
  "berlin",
  "roma",
  "bam",
  "vanimo",
  "managua",
  "delphi",
  "ston"
)

# Multi-sequential palette names
.multiseq_schemes <- c(
  "bukavu",
  "fes",
  "oleron"
)

# Cyclic palette names
.cyclic_schemes <- c(
  "bamO",
  "batlowO",
  "brocO",
  "corkO",
  "romaO",
  "vikO"
)

# Sequential palette names (excluding brewer)
.seq_schemes <- c(
  "default",
  "hue",
  "greyscale",
  "increment",
  "heat",
  "jet",
  "turbo",
  "viridis",
  "magma",
  "inferno",
  "plasma",
  "cividis",
  "rocket",
  "mako",
  "gaf.seq",
  "acton",
  "bamako",
  "batlow",
  "batlowK",
  "batlowW",
  "bilbao",
  "buda",
  "davos",
  "devon",
  "glasgow",
  "grayC",
  "hawaii",
  "imola",
  "lajolla",
  "lapaz",
  "lipari",
  "navia",
  "naviaW",
  "nuuk",
  "oslo",
  "tokyo",
  "turku"
)

# All known scheme names
.all_schemes <- unname(c(
  .seq_schemes,
  .multiseq_schemes,
  .cyclic_schemes,
  .brewer_seq_schemes,
  .div_schemes,
  .brewer_div_schemes,
  names(.qual_schemes),
  .brewer_qual_schemes,
  "brewer1"
))


#' Pre-defined openair colours and definition of user-defined colours
#'
#' This in primarily an internal openair function to make it easy for users to
#' select particular colour schemes, or define their own range of colours of a
#' user-defined length. `openColours()` and `openColors()` are synonyms.
#'
#' @section Schemes:
#'
#'   The following schemes are made available by `openColours()`. This list is
#'   also available as a table by using `openSchemes()`.
#'
#'   **Sequential Colours:**
#'
#'   * "default", "increment", "heat", "jet", "turbo", "hue", "greyscale".
#'
#'   * Simplified versions of the `viridis` colours: "viridis", "plasma",
#'   "magma", "inferno", "cividis", "turbo", "rocket" and "mako".
#'
#'   * Simplified versions of the `RColorBrewer` sequential palettes: "Blues", "BuGn",
#'   "BuPu", "GnBu", "Greens", "Greys", "Oranges", "OrRd", "PuBu", "PuBuGn",
#'   "PuRd", "Purples", "RdPu", "Reds", "YlGn", "YlGnBu", "YlOrBr", "YlOrRd".
#'
#'   * Simplified versions of Fabio Crameri's sequential palettes: "acton",
#'   "bamO", "bamako", "batlow", "batlowK", "batlowW", "bilbao", "brocO",
#'   "buda", "corkO", "davos", "devon", "glasgow", "grayC", "hawaii", "imola",
#'   "lajolla", "lapaz", "lipari", "navia", "naviaW", "nuuk", "oslo", "romaO",
#'   "tokyo", "turku", "vikO".
#'
#'   **Diverging Palettes:**
#'
#'   * Simplified versions of the `RColorBrewer` diverging palettes: "BrBG",
#'   "PiYG", "PRGn", "PuOr", "RdBu", "RdGy", "RdYlBu", "RdYlGn", "Spectral".
#'
#'   * Simplified versions of Fabio Crameri's diverging palettes: "bam",
#'   "berlin", "broc", "cork", "lisbon", "managua", "roma", "tofino", "vanimo",
#'   "vik"
#'
#'   **Qualitative Palettes:**
#'
#'   * Simplified versions of the `RColorBrewer` qualitative palettes:
#'   "Accent", "Dark2", "Paired", "Pastel1", "Pastel2", "Set1", "Set2", "Set3".
#'
#'   * "okabeito" (or "cbPalette"), a colour-blind safe palette based on
#'   the work of Masataka Okabe and Kei Ito (<https://jfly.uni-koeln.de/color/>)
#'
#'   * "tol.bright" (or "tol"), "tol.highcontrast", "tol.vibrant", "tol.muted",
#'   "tol.mediumcontrast", "tol.pale", "tol.dark", and "tol.light"; colour-blind
#'   safe palettes based on the work of Paul Tol.
#'
#'   * "tableau" and "observable", aliases for the
#'   "Tableau10"
#'   (<https://www.tableau.com/blog/colors-upgrade-tableau-10-56782>) and
#'   "Observable10" (<https://observablehq.com/blog/crafting-data-colors>)
#'   colour palettes. These could be useful for consistency between openair
#'   plots and with figures made in Tableau or Observable Plot.
#'
#'   **UK Government Palettes:**
#'
#'   * "daqi" and "daqi.bands", the colours associated with the UK daily air
#'   quality index; "daqi" (a palette of 10 colours, corresponding to each index
#'   value) or "daqi.bands" (4 colours, corresponding to each band - Low,
#'   Moderate, High, and Very High). These colours were taken directly from
#'   <https://check-air-quality.service.gov.uk/> and may be useful in figures
#'   like [calendarPlot()].
#'
#'   * "gaf.cat", "gaf.focus" and "gaf.seq", colours recommended by the UK Government Analysis function
#'   (<https://analysisfunction.civilservice.gov.uk/policy-store/data-visualisation-colours-in-charts/>).
#'   "gaf.cat" will return the 'categorical' palette (max 6 colours),
#'   "gaf.focus" the 'focus' palette (max 2 colours), and "gaf.seq" the
#'   'sequential' palette.
#'
#' @section Details:
#'
#'   Because of the way many of the schemes have been developed they only exist
#'   over certain number of colour gradations (typically 3--10). If less than or
#'   more than the required number of colours is supplied then `openair` will
#'   interpolate the colours.
#'
#'   Each of the pre-defined schemes have merits and their use will depend on a
#'   particular situation. For showing incrementing concentrations, e.g., high
#'   concentrations emphasised, then "default", "heat", "jet", "turbo", and
#'   "increment" are very useful. See also the description of `RColorBrewer`
#'   schemes for the option `scheme`.
#'
#'   To colour-code categorical-type problems, e.g., colours for different
#'   pollutants, "hue" and "brewer1" are useful.
#'
#'   When publishing in black and white, "greyscale" is often convenient.  With
#'   most openair functions, as well as generating a greyscale colour gradient,
#'   it also resets strip background and other coloured text and lines to
#'   greyscale values.
#'
#'   Failing that, the user can define their own schemes based on R colour
#'   names. To see the full list of names, type [colors()] into R.
#'
#' @param scheme Any one of the pre-defined `openair` schemes (e.g.,
#'   `"increment"`) or a user-defined palette (e.g., `c("red", "orange",
#'   "gold")`). Use [openSchemes()] for a full list of available schemes.
#'
#' @param n The whole number of colours required. If not provided, sequential
#'   palettes will return `100` colours and qualitative palettes will return the
#'   maximum number of colours available for that scheme.
#'
#' @param alpha The alpha transparency level (between `0` and `1`) for the
#'   colours. `0` is fully transparent, and `1` is fully opaque.
#'
#' @param begin,end For sequential schemes, the fraction (between `0` and `1`)
#'   of the colour scheme to use. For example, if `begin = 0.2` and `end = 0.8`,
#'   only the middle 60% of the colour scheme will be used. This can be useful
#'   for avoiding very light or dark colours at the ends of schemes.
#'
#' @param direction The order of the colours. `1` is the default and gives the
#'   normal order. `-1` will reverse the order of the colours.
#'
#' @param lightness The lightness of the colours, between `0` (completely black)
#'   and `1` (completely white). The default is `0.5`, which gives the original
#'   lightness of the colours. Values less than `0.5` will make the colours
#'   darker, and values greater than `0.5` will make the colours brighter.
#'
#' @param saturation The saturation of the colours, between `0` (completely
#'   desaturated, i.e., grey) and `1` (completely saturated). The default is
#'   `0.5`, which gives the original saturation of the colours. Values less than
#'   `0.5` will make the colours more desaturated (greyer), and values greater
#'   than `0.5` will make the colours more saturated (vibrant).
#'
#' @export
#'
#' @return A character vector of hex codes
#'
#' @family colour functions
#' @author David Carslaw
#' @author Jack Davison
#'
#' @references Color Brewer: <https://colorbrewer2.org/>
#'
#'   DAQI Colours: <https://check-air-quality.service.gov.uk/>
#'
#'   UK Government Analysis Function:
#'   <https://analysisfunction.civilservice.gov.uk/policy-store/data-visualisation-colours-in-charts/>
#'
#'   Fabio Crameri's Color Schemes: Crameri, F. 2023. Scientific Colour Maps.
#'   Zenodo. DOI: \doi{doi:10.5281/zenodo.1243862}.
#'
#'
#' @examples
#' # to return 5 colours from the "jet" scheme:
#' cols <- openColours("jet", 5)
#' cols
#'
#' # to interpolate between named colours e.g. 10 colours from yellow to
#' #  green to red:
#' cols <- openColours(c("yellow", "green", "red"), 10)
#' cols
#'
openColours <- function(
  scheme = "default",
  n = NULL,
  alpha = 1,
  begin = 0,
  end = 1,
  direction = 1,
  saturation = 0.5,
  lightness = 0.5
) {
  # standardise inputs
  fix_01 <- function(x) {
    x[x < 0] <- 0
    x[x > 1] <- 1
    x
  }
  alpha <- fix_01(alpha)
  begin <- fix_01(begin)
  end <- fix_01(end)
  lightness <- fix_01(lightness)
  saturation <- fix_01(saturation)
  direction <- sign(direction)
  direction[direction == 0] <- 1

  # user-supplied colour vectors
  # NB: WSP palette not for wider use so remains undocumented
  if (length(scheme) > 1L || !scheme %in% c(.all_schemes, "wsp", "wsp2")) {
    if (length(scheme) > 1L && any(scheme %in% .all_schemes)) {
      cli::cli_abort(
        c(
          "x" = "Please provide {.strong either} 1 {.fun openair::openColours} palette {.emph or} a vector of valid R colours.",
          "i" = "See {.code ?openColours} for a list of palettes."
        ),
        call = NULL
      )
    }
    check <- .are_colors(scheme)
    if (!all(check)) {
      cli::cli_abort(
        c(
          "x" = "The following are {.emph neither} valid R colours {.emph nor} {.fun openair::openColours} palettes: {.val {names(check[!check])}}"
        ),
        call = NULL
      )
    }

    cols <- scheme
    idx <- round(1 + (length(cols) - 1) * c(begin, end))
    cols <- cols[idx[1]:idx[2]]
    cols <- grDevices::colorRampPalette(cols)(n %||% 100L)
    return(.finalise(cols, direction, alpha, lightness, saturation))
  }

  # single named scheme
  n_out <- n %||%
    if (scheme %in% names(.qual_schemes)) .qual_schemes[[scheme]] else 100L

  # brewer1 is an alias for Set1
  if (scheme == "brewer1") {
    scheme <- "Set1"
  }

  cols <- if (scheme %in% .brewer_schemes) {
    .brewer_palette(
      n_out,
      scheme,
      direction,
      begin,
      end,
      alpha,
      lightness,
      saturation
    )
  } else if (scheme == "hue") {
    .hue_palette(n_out, direction, begin, end, alpha, lightness, saturation)
  } else if (scheme == "greyscale") {
    .grey_palette(n_out, direction, begin, end, alpha, lightness, saturation)
  } else if (
    scheme %in%
      c(.div_schemes, .seq_schemes, .multiseq_schemes, .cyclic_schemes)
  ) {
    .seq_palette(
      n_out,
      scheme,
      direction,
      begin,
      end,
      alpha,
      lightness,
      saturation
    )
  } else if (scheme %in% c(names(.qual_schemes), "wsp", "wsp2")) {
    .qual_palette(n_out, scheme, direction, alpha, lightness, saturation)
  }

  cols
}

#' @rdname openColours
#' @export
openColors <- openColours

#' List available colour schemes in `openair`
#'
#' This function returns a table of the available colour schemes in `openair`,
#' along with their type (sequential, diverging, or qualitative) and the maximum
#' number of colours available for that scheme (where applicable). This can be
#' useful for users to explore the available schemes and to check which schemes
#' can provide a certain number of colours.
#'
#' @param palette_type A character vector specifying which types of palettes to
#'   include in the output. Options are `"seq"` for sequential, `"multiseq"` for
#'   multi-sequential, `"div"` for diverging, `"cyclic"` for cyclic, and
#'   `"qual"` for qualitative. Multiple options can be selected (e.g.,
#'   `c("seq", "div")`). All are returned by default.
#'
#' @param n An optional whole number to filter the schemes by their maximum
#'   number of colours. Only schemes that can provide at least `n` colours will
#'   be included in the output. This only applies to qualitative schemes, as
#'   sequential and diverging schemes can be interpolated to any number of
#'   colours.
#'
#' @return A `tibble` with one row per colour scheme and columns `palette`
#'   (the scheme name), `type` (`"sequential"`, `"multi-sequential"`,
#'   `"diverging"`, `"cyclic"` or `"qualitative"`) and `max_n` (the maximum
#'   number of colours a qualitative scheme supports; `NA` otherwise).
#'
#' @family colour functions
#' @author Jack Davison
#'
#' @export
openSchemes <- function(
  palette_type = c("seq", "multiseq", "div", "cyclic", "qual"),
  n = NULL
) {
  palette_type <- rlang::arg_match(
    palette_type,
    c("seq", "multiseq", "div", "cyclic", "qual"),
    multiple = TRUE
  )

  out <- dplyr::tibble(
    palette = character(0),
    type = character(0),
    max_n = numeric(0)
  )

  if (any(palette_type == "seq")) {
    out <- dplyr::bind_rows(
      out,
      dplyr::tibble(
        palette = unique(unname(c(.seq_schemes, .brewer_seq_schemes))),
        type = "sequential",
        max_n = NA
      )
    )
  }

  if (any(palette_type == "multiseq")) {
    out <- dplyr::bind_rows(
      out,
      dplyr::tibble(
        palette = .multiseq_schemes,
        type = "multi-sequential",
        max_n = NA
      )
    )
  }

  if (any(palette_type == "div")) {
    out <- dplyr::bind_rows(
      out,
      dplyr::tibble(
        palette = unique(unname(c(.div_schemes, .brewer_div_schemes))),
        type = "diverging",
        max_n = NA
      )
    )
  }

  if (any(palette_type == "cyclic")) {
    out <- dplyr::bind_rows(
      out,
      dplyr::tibble(
        palette = .cyclic_schemes,
        type = "cyclic",
        max_n = NA
      )
    )
  }

  if (any(palette_type == "qual")) {
    out <- dplyr::bind_rows(
      out,
      dplyr::tibble(
        palette = unique(unname(c(names(.qual_schemes), .brewer_qual_schemes))),
        type = "qualitative",
        max_n = as.numeric(c(
          unname(.qual_schemes),
          qualnum[.brewer_qual_schemes]
        ))
      )
    )
  }

  if (!is.null(n)) {
    out <- dplyr::filter_out(out, .data$max_n < n)
  }

  return(out)
}

#' Apply direction and alpha to a colour vector
#' @noRd
.finalise <- function(cols, direction, alpha, lightness, saturation) {
  if (direction == -1) {
    cols <- rev(cols)
  }
  cols <- substr(cols, 1, 7)
  cols <- paste0(cols, sprintf("%02X", round(alpha * 255)))
  cols <- .adjust_lightness(cols, lightness)
  cols <- .adjust_saturation(cols, saturation)
  cols
}

#' Adjust the lightness of a colour vector
#' @noRd
.adjust_lightness <- function(color, lightness = 0.5) {
  if (lightness == 0.5) {
    return(color)
  }

  # standardise to -1 to 1
  factor <- (lightness - 0.5) * 2

  rgba_vals <- grDevices::col2rgb(color, alpha = TRUE) / 255
  rgb_vals <- rgba_vals[1:3, , drop = FALSE]
  alpha <- rgba_vals[4, ]

  if (factor > 0) {
    new_rgb <- rgb_vals + (1 - rgb_vals) * factor
  } else if (factor < 0) {
    new_rgb <- rgb_vals * (1 + factor)
  } else {
    new_rgb <- rgb_vals
  }

  grDevices::rgb(new_rgb[1, ], new_rgb[2, ], new_rgb[3, ], alpha = alpha)
}

#' Adjust the saturation of a colour vector
#' @noRd
.adjust_saturation <- function(color, saturation = 0.5) {
  if (saturation == 0.5) {
    return(color)
  }

  factor <- (saturation - 0.5) * 2

  rgba_vals <- grDevices::col2rgb(color, alpha = TRUE) / 255
  rgb_vals <- rgba_vals[1:3, , drop = FALSE]
  alpha <- rgba_vals[4, ]

  # Greyscale luminance of the colour (the target for desaturation)
  luminance <- unname(
    0.2126 *
      rgb_vals[1, ] +
      0.7152 * rgb_vals[2, ] +
      0.0722 * rgb_vals[3, ]
  )

  grey <- matrix(luminance, nrow = 3, ncol = length(luminance), byrow = TRUE)

  if (factor > 0) {
    # Blend away from greyscale toward original (or beyond)
    new_rgb <- rgb_vals + (rgb_vals - grey) * factor
  } else if (factor < 0) {
    # Blend toward greyscale
    new_rgb <- rgb_vals + (rgb_vals - grey) * factor
  } else {
    new_rgb <- rgb_vals
  }

  # Clamp — unlike lightness, saturation can push values out of range
  new_rgb[] <- pmax(0, pmin(1, new_rgb))

  grDevices::rgb(new_rgb[1, ], new_rgb[2, ], new_rgb[3, ], alpha = alpha)
}

#' Check whether strings are valid R colours
#' @noRd
.are_colors <- function(x) {
  sapply(x, function(col) {
    tryCatch(is.matrix(grDevices::col2rgb(col)), error = function(e) FALSE)
  })
}

#' Get a ColorBrewer palette from {RColorBrewer}, applying begin/end (sequential
#' palettes only)
#' @noRd
.brewer_pal <- function(n, name, begin = 0, end = 1) {
  rlang::check_installed(
    "RColorBrewer",
    reason = "to use ColorBrewer palettes."
  )

  # ColorBrewer palettes have between 3 and `maxcolors` colours
  n <- min(max(n, 3L), maxcolors[[name]])
  cols <- RColorBrewer::brewer.pal(n, name)

  # begin/end: subset the input colours then interpolate back to n
  if (name %in% .brewer_seq_schemes && (begin != 0 || end != 1)) {
    indices <- round(1 + (length(cols) - 1) * c(begin, end))
    cols <- cols[indices[1]:indices[2]]
    cols <- grDevices::colorRampPalette(cols)(n)
  }

  cols
}

#' Brewer palette dispatcher
#' @noRd
.brewer_palette <- function(
  n,
  scheme,
  direction,
  begin,
  end,
  alpha,
  lightness,
  saturation
) {
  max_n <- maxcolors[[scheme]]

  cols <- if (n < 3L && scheme %in% .brewer_qual_schemes) {
    # qualitative palettes use their first n colours, as in {scales}, rather
    # than interpolating between the ends of the palette
    .brewer_pal(3L, scheme)[seq_len(n)]
  } else if (n >= 3L && n <= max_n) {
    .brewer_pal(n, scheme, begin = begin, end = end)
  } else {
    # otherwise interpolate across the full palette, reversing it first so
    # that, e.g., n = 1 is taken from the correct end
    base_cols <- .brewer_pal(max_n, scheme, begin = begin, end = end)
    if (direction == -1) {
      base_cols <- rev(base_cols)
      direction <- 1
    }
    grDevices::colorRampPalette(base_cols, interpolate = "spline")(n)
  }

  .finalise(cols, direction, alpha, lightness, saturation)
}

#' Hue palette
#' @noRd
.hue_palette <- function(
  n,
  direction,
  begin,
  end,
  alpha,
  lightness,
  saturation
) {
  h <- c(0, 360) + 15
  if ((diff(h) %% 360) < 1) {
    h[2] <- h[2] - 360 / n
  }
  h <- h[1] + (h[2] - h[1]) * c(begin, end)
  cols <- grDevices::hcl(
    h = seq(h[1], h[2], length.out = n),
    c = 100,
    l = 65
  )
  .finalise(cols, direction, alpha, lightness, saturation)
}

#' Greyscale palette
#' @noRd
.grey_palette <- function(
  n,
  direction,
  begin,
  end,
  alpha,
  lightness,
  saturation
) {
  # default begin/end for greyscale avoids pure black/white
  if (begin == 0) {
    begin <- 0.1
  }
  if (end == 1) {
    end <- 0.9
  }

  # if only one colour needed, give grey50
  if (n == 1) {
    begin <- 0.5
    end <- 0.5
  }

  cols <- grDevices::grey(seq(end, begin, length.out = n))
  .finalise(cols, direction, alpha, lightness, saturation)
}

#' Sequential palettes
#' @noRd
.seq_palette <- function(
  n,
  scheme,
  direction,
  begin,
  end,
  alpha,
  lightness,
  saturation
) {
  interpolate <- "linear"

  cols <- switch(
    scheme,
    # reversed ColorBrewer "Spectral", inlined so defaults need no Suggests
    default = {
      interpolate <- "spline"
      c(
        "#5E4FA2",
        "#3288BD",
        "#66C2A5",
        "#ABDDA4",
        "#E6F598",
        "#FFFFBF",
        "#FEE08B",
        "#FDAE61",
        "#F46D43",
        "#D53E4F",
        "#9E0142"
      )
    },
    # ColorBrewer "YlOrRd"
    heat = {
      interpolate <- "spline"
      c(
        "#FFFFCC",
        "#FFEDA0",
        "#FED976",
        "#FEB24C",
        "#FD8D3C",
        "#FC4E2A",
        "#E31A1C",
        "#BD0026",
        "#800026"
      )
    },
    increment = c(
      "#B0FFF1",
      "#9CFFC7",
      "#87FF8E",
      "#A0FF73",
      "#B4FF69",
      "#CCFF60",
      "#E7FF56",
      "#FFF84D",
      "#FFCB46",
      "#FF9C40",
      "#FF6939",
      "#FF3333",
      "#CC1B62",
      "#990A7C",
      "#520066"
    ),
    viridis = c(
      "#440154FF",
      "#482878FF",
      "#3E4A89FF",
      "#31688EFF",
      "#26828EFF",
      "#1F9E89FF",
      "#35B779FF",
      "#6DCD59FF",
      "#B4DE2CFF",
      "#FDE725FF"
    ),
    inferno = c(
      "#000004FF",
      "#1B0C42FF",
      "#4B0C6BFF",
      "#781C6DFF",
      "#A52C60FF",
      "#CF4446FF",
      "#ED6925FF",
      "#FB9A06FF",
      "#F7D03CFF",
      "#FCFFA4FF"
    ),
    magma = c(
      "#000004FF",
      "#180F3EFF",
      "#451077FF",
      "#721F81FF",
      "#9F2F7FFF",
      "#CD4071FF",
      "#F1605DFF",
      "#FD9567FF",
      "#FEC98DFF",
      "#FCFDBFFF"
    ),
    plasma = c(
      "#0D0887FF",
      "#47039FFF",
      "#7301A8FF",
      "#9C179EFF",
      "#BD3786FF",
      "#D8576BFF",
      "#ED7953FF",
      "#FA9E3BFF",
      "#FDC926FF",
      "#F0F921FF"
    ),
    cividis = c(
      "#00204DFF",
      "#00336FFF",
      "#39486BFF",
      "#575C6DFF",
      "#707173FF",
      "#8A8779FF",
      "#A69D75FF",
      "#C4B56CFF",
      "#E4CF5BFF",
      "#FFEA46FF"
    ),
    jet = c(
      "#00007F",
      "#0000FF",
      "#007FFF",
      "#00FFFF",
      "#7FFF7F",
      "#FFFF00",
      "#FF7F00",
      "#FF0000",
      "#7F0000"
    ),
    turbo = c(
      "#30123BFF",
      "#4662D7FF",
      "#36AAF9FF",
      "#1AE4B6FF",
      "#72FE5EFF",
      "#C7EF34FF",
      "#FABA39FF",
      "#F66B19FF",
      "#CB2A04FF",
      "#7A0403FF"
    ),
    rocket = c(
      "#03051AFF",
      "#2A1636FF",
      "#551E4FFF",
      "#841E5AFF",
      "#B41658FF",
      "#DD2C45FF",
      "#F06043FF",
      "#F5936AFF",
      "#F6C09EFF",
      "#FAEBDDFF"
    ),
    mako = c(
      "#0B0405FF",
      "#28192FFF",
      "#3B2F5EFF",
      "#40498EFF",
      "#366A9FFF",
      "#348AA6FF",
      "#38AAACFF",
      "#54C9ADFF",
      "#A0DFB9FF",
      "#DEF5E5FF"
    ),
    gaf.seq = c("#092135", "#12436D", "#2073BC", "#6BACE6", "#ADD1F1"),
    bam = c(
      '#2B420E',
      '#616C2A',
      '#949345',
      '#C5C28E',
      '#EEEDDF',
      '#F3E0E2',
      '#DDA8AD',
      '#B9737D',
      '#8A4B5E',
      '#541E3C'
    ),
    berlin = c(
      '#D5DDFA',
      '#85A5CE',
      '#4276A8',
      '#254868',
      '#0C1721',
      '#1F110C',
      '#5E3226',
      '#926056',
      '#BD908C',
      '#F7D0D5'
    ),
    broc = c(
      '#402911',
      '#6A562A',
      '#928242',
      '#BFB47C',
      '#E9E5D2',
      '#DDF3F4',
      '#7DD0D6',
      '#319AA5',
      '#1B6C7A',
      '#033C4D'
    ),
    cork = c(
      '#002133',
      '#0B586B',
      '#158EA1',
      '#51CEDD',
      '#D8F4F8',
      '#ECF2D9',
      '#B8D06F',
      '#739713',
      '#44640A',
      '#132E00'
    ),
    lisbon = c(
      '#AA9C51',
      '#85743B',
      '#634F26',
      '#3E2911',
      '#160E06',
      '#01151B',
      '#043E4E',
      '#186775',
      '#2B8D99',
      '#42BBC4'
    ),
    managua = c(
      '#FFCF67',
      '#DC9955',
      '#B96C46',
      '#92463B',
      '#662A3C',
      '#4E315D',
      '#4E5593',
      '#5B80BC',
      '#6DB0DD',
      '#81E7FF'
    ),
    roma = c(
      '#7E1700',
      '#995215',
      '#B07F2A',
      '#C8B455',
      '#D0E3A3',
      '#A4E5D2',
      '#5DC1D3',
      '#3191C1',
      '#2064AE',
      '#033198'
    ),
    tofino = c(
      '#CDEEFF',
      '#45C8DB',
      '#0E8998',
      '#09545D',
      '#051B1E',
      '#161B03',
      '#3C4D09',
      '#65810F',
      '#95BD31',
      '#D0FFB1'
    ),
    vanimo = c(
      '#9E9947',
      '#6C762A',
      '#3A520E',
      '#172B01',
      '#081000',
      '#12060D',
      '#371427',
      '#71304A',
      '#A55263',
      '#D8737D'
    ),
    vik = c(
      '#020A27',
      '#274261',
      '#487493',
      '#80A6BD',
      '#D3DFE8',
      '#E9D8D1',
      '#C59A84',
      '#9C654D',
      '#63362C',
      '#270408'
    ),
    acton = c(
      '#260D40',
      '#3E2E5E',
      '#534C7A',
      '#71618C',
      '#93658F',
      '#BC6992',
      '#D586AA',
      '#DFABC9',
      '#E8CDE4',
      '#F0EAFA'
    ),
    bamako = c(
      '#003B47',
      '#0E433F',
      '#1F4E34',
      '#365E26',
      '#527014',
      '#728302',
      '#988D03',
      '#BEA82E',
      '#E1C76D',
      '#FFE5AD'
    ),
    bamO = c(
      '#382512',
      '#554B1E',
      '#807938',
      '#AFAA70',
      '#D8D4C1',
      '#E5C6C8',
      '#D78D93',
      '#A95B5E',
      '#6A3933',
      '#382513'
    ),
    batlow = c(
      '#011959',
      '#103F60',
      '#1B5962',
      '#3C6D56',
      '#687B3D',
      '#9C892B',
      '#D29343',
      '#F8A17B',
      '#FDB6BB',
      '#FACCFA'
    ),
    batlowK = c(
      '#04050A',
      '#1A2C41',
      '#35525F',
      '#4F6657',
      '#6F7845',
      '#A08D38',
      '#D89E50',
      '#F6A986',
      '#FDB8BE',
      '#FACCFA'
    ),
    batlowW = c(
      '#011959',
      '#103F60',
      '#1A5862',
      '#396E59',
      '#647E42',
      '#999032',
      '#D0A35A',
      '#EEAF91',
      '#FED7D5',
      '#FFFEFE'
    ),
    bilbao = c(
      '#4C0001',
      '#732529',
      '#93454B',
      '#A06257',
      '#A6775C',
      '#AC8C60',
      '#B5A772',
      '#C2BCA3',
      '#D1D1CD',
      '#FFFFFF'
    ),
    brocO = c(
      '#343530',
      '#594522',
      '#86753B',
      '#B7AB6F',
      '#E6E2CD',
      '#C9EAED',
      '#59BAC3',
      '#26828F',
      '#194F5D',
      '#343531'
    ),
    buda = c(
      '#B302B3',
      '#BB3B90',
      '#CE507D',
      '#DF616D',
      '#ED725F',
      '#ED8C5E',
      '#EBA560',
      '#E9BC62',
      '#E7D565',
      '#FFFF66'
    ),
    corkO = c(
      '#162D20',
      '#0B4453',
      '#117A8D',
      '#3EB1C2',
      '#B7DCDF',
      '#D0D9B6',
      '#9CB84C',
      '#608210',
      '#324F0A',
      '#162E1F'
    ),
    davos = c(
      '#070717',
      '#1A2341',
      '#34436F',
      '#55648A',
      '#6F7C8F',
      '#808B8A',
      '#959C84',
      '#BBBB90',
      '#E8E4C3',
      '#FDFCF5'
    ),
    devon = c(
      '#121E19',
      '#21333C',
      '#324A63',
      '#4B5C94',
      '#736EB5',
      '#9D7CBB',
      '#C595C7',
      '#DBBCDB',
      '#EFE0EF',
      '#FFFFFF'
    ),
    glasgow = c(
      '#310136',
      '#451121',
      '#562213',
      '#654010',
      '#6D6022',
      '#747F4E',
      '#7A9A85',
      '#90B4B8',
      '#B8C7DD',
      '#E9DAFF'
    ),
    grayC = c(
      '#000000',
      '#232323',
      '#3C3C3C',
      '#565656',
      '#6C6C6C',
      '#818181',
      '#9A9A9A',
      '#B6B6B6',
      '#D7D7D7',
      '#FFFFFF'
    ),
    hawaii = c(
      '#8A0079',
      '#993659',
      '#A05047',
      '#A76839',
      '#AD842E',
      '#B1A832',
      '#A6D060',
      '#8DE7A9',
      '#90EADE',
      '#AEE6FC'
    ),
    imola = c(
      '#1A33B3',
      '#2B54A2',
      '#306E99',
      '#2A8197',
      '#239496',
      '#1DAB94',
      '#41C389',
      '#81D675',
      '#C0EA67',
      '#FFFF66'
    ),
    lajolla = c(
      '#191900',
      '#33220F',
      '#5A2F22',
      '#8F403D',
      '#C7504B',
      '#E0714F',
      '#E79452',
      '#EEB555',
      '#F8DE7B',
      '#FFFECB'
    ),
    lapaz = c(
      '#1F0B57',
      '#25377C',
      '#285B95',
      '#2F7BA1',
      '#4194A1',
      '#69A696',
      '#97AD85',
      '#C5B885',
      '#F0D6B8',
      '#FFF1F0'
    ),
    lipari = c(
      '#031326',
      '#13385A',
      '#46587A',
      '#6B5F76',
      '#8E616C',
      '#BB6461',
      '#E57B62',
      '#E7A279',
      '#E8C89E',
      '#FDF5DA'
    ),
    navia = c(
      '#031327',
      '#07345E',
      '#14578A',
      '#28728F',
      '#388285',
      '#4A937A',
      '#65AB6C',
      '#98CB6F',
      '#D7E5A7',
      '#FCF4D9'
    ),
    naviaW = c(
      '#041427',
      '#093660',
      '#1A5C89',
      '#2E778D',
      '#3F8884',
      '#559C79',
      '#7BBA71',
      '#BEDF95',
      '#EBF5D4',
      '#FEFEFD'
    ),
    nuuk = c(
      '#1A495F',
      '#385E71',
      '#55707E',
      '#707B81',
      '#858583',
      '#959486',
      '#A8A78B',
      '#BFBD90',
      '#DAD798',
      '#F9F8BE'
    ),
    oslo = c(
      '#010203',
      '#0F1E2E',
      '#143D61',
      '#1C5D99',
      '#3B7AC5',
      '#7694CC',
      '#A1A3C4',
      '#C5B2C2',
      '#ECD7DA',
      '#FFFEFE'
    ),
    romaO = c(
      '#6C2B50',
      '#842F1F',
      '#A2641E',
      '#C0A239',
      '#DBE89E',
      '#A1EDDE',
      '#3CB3D0',
      '#2177B5',
      '#3D408E',
      '#6B2B52'
    ),
    tokyo = c(
      '#1C0E34',
      '#4B2044',
      '#683F4E',
      '#705751',
      '#726753',
      '#757A54',
      '#7C9859',
      '#8DC16E',
      '#C0ECAA',
      '#EFFCDD'
    ),
    turku = c(
      '#040407',
      '#212231',
      '#3F434F',
      '#535A57',
      '#67705B',
      '#838A62',
      '#ADA270',
      '#D1AD84',
      '#EDBEAB',
      '#FEE2E0'
    ),
    vikO = c(
      '#3D2330',
      '#283650',
      '#2C6484',
      '#5696B4',
      '#ABCAD7',
      '#DFD3CB',
      '#D8A187',
      '#AC674A',
      '#72392E',
      '#3E232F'
    ),
    batlowO = c(
      '#918AB3',
      '#51608A',
      '#1D4757',
      '#1E4B38',
      '#4A671F',
      '#8C8618',
      '#D29F45',
      '#F4B596',
      '#D5B4C3',
      '#938CB4'
    ),
    bukavu = c(
      '#1C152B',
      '#2F2EA2',
      '#0F76E2',
      '#24B8EA',
      '#77F0E2',
      '#02301A',
      '#2D6407',
      '#898021',
      '#D5AF7F',
      '#F2E8E7'
    ),
    delphi = c(
      '#1E272E',
      '#46555D',
      '#6A7D87',
      '#9AA9B0',
      '#DADFE1',
      '#E0DCC7',
      '#B7AD7B',
      '#8E813E',
      '#645A23',
      '#352F06'
    ),
    fes = c(
      '#021F2D',
      '#1F5078',
      '#3B83AF',
      '#70B6C6',
      '#AEE6D2',
      '#302E29',
      '#5A5B54',
      '#7E827C',
      '#ABB1AE',
      '#EAECEE'
    ),
    oleron = c(
      '#121B3F',
      '#3E4A7C',
      '#6975A8',
      '#98A5D8',
      '#CFDCF9',
      '#2B3D01',
      '#6B670C',
      '#A88E4E',
      '#EEC698',
      '#FCFCE4'
    ),
    ston = c(
      '#CED5D9',
      '#949DA4',
      '#68737D',
      '#3E4A56',
      '#171C21',
      '#191604',
      '#423B13',
      '#6F6635',
      '#9A8E55',
      '#D1C17E'
    )
  )

  # strip any embedded alpha before subsetting/interpolating
  cols <- substr(cols, 1, 7)

  # apply begin/end
  idx <- round(1 + (length(cols) - 1) * c(begin, end))
  cols <- cols[idx[1]:idx[2]]

  cols <- grDevices::colorRampPalette(cols, interpolate = interpolate)(n)
  .finalise(cols, direction, alpha, lightness, saturation)
}

#' Qualitative palettes
#' @noRd
.qual_palette <- function(n, scheme, direction, alpha, lightness, saturation) {
  cols <- switch(
    scheme,
    cbPalette = c(
      "#E69F00",
      "#56B4E9",
      "#009E73",
      "#F0E442",
      "#0072B2",
      "#D55E00",
      "#CC79A7",
      "#999999",
      "#000000"
    ),
    okabeito = c(
      "#E69F00",
      "#56B4E9",
      "#009E73",
      "#F0E442",
      "#0072B2",
      "#D55E00",
      "#CC79A7",
      "#999999",
      "#000000"
    ),
    daqi = c(
      "#9CFF9C",
      "#31FF00",
      "#31CF00",
      "#FFFF00",
      "#FFCF00",
      "#FF9A00",
      "#FF6464",
      "#FF0000",
      "#990000",
      "#CE30FF"
    ),
    daqi.bands = c("#009900", "#ff9900", "#ff0000", "#990099"),
    gaf.cat = c(
      "#12436D",
      "#28A197",
      "#801650",
      "#F46A25",
      "#3D3D3D",
      "#A285D1"
    ),
    gaf.focus = c("#BFBFBF", "#12436D"),
    tol = c(
      "#4477AA",
      "#EE6677",
      "#228833",
      "#CCBB44",
      "#66CCEE",
      "#AA3377",
      "#BBBBBB"
    ),
    tol.bright = c(
      "#4477AA",
      "#EE6677",
      "#228833",
      "#CCBB44",
      "#66CCEE",
      "#AA3377",
      "#BBBBBB"
    ),
    tol.highcontrast = c(
      "#004488",
      "#DDAA33",
      "#BB5566"
    ),
    tol.vibrant = c(
      "#EE7733",
      "#0077BB",
      "#33BBEE",
      "#EE3377",
      "#CC3311",
      "#009988",
      "#BBBBBB"
    ),
    tol.muted = c(
      "#CC6677",
      "#332288",
      "#DDCC77",
      "#117733",
      "#88CCEE",
      "#882255",
      "#44AA99",
      "#999933",
      "#AA4499",
      "#DDDDDD"
    ),
    tol.mediumcontrast = c(
      "#EECC66",
      "#EE99AA",
      "#6699CC",
      "#997700",
      "#994455",
      "#004488"
    ),
    tol.pale = c(
      "#BBCCEE",
      "#CCEEFF",
      "#CCDDAA",
      "#EEEEBB",
      "#FFCCCC",
      "#DDDDDD"
    ),
    tol.dark = c(
      "#222255",
      "#225555",
      "#225522",
      "#666633",
      "#663333",
      "#555555"
    ),
    tol.light = c(
      "#77AADD",
      "#EE8866",
      "#EEDD88",
      "#FFAABB",
      "#99DDFF",
      "#44BB99",
      "#BBCC33",
      "#AAAA00",
      "#DDDDDD"
    ),
    tableau = c(
      "#5778a4",
      "#e49444",
      "#d1615d",
      "#85b6b2",
      "#6a9f58",
      "#e7ca60",
      "#a87c9f",
      "#f1a2a9",
      "#967662",
      "#b8b0ac"
    ),
    observable = c(
      "#4269D0",
      "#EFB118",
      "#FF725C",
      "#6CC5B0",
      "#3CA951",
      "#FF8AB7",
      "#A463F2",
      "#97BBF5",
      "#9C6B4E",
      "#9498A0"
    ),
    wsp = c(
      "#1594FD",
      "#F35B05",
      "#FFD10A",
      "#496C1A",
      "#B16F4F",
      "#162E76",
      "#C33900",
      "#FEA513",
      "#224807",
      "#4C2C00"
    ),
    wsp2 = c(
      "#1594FD",
      "#162E76",
      "#F35B05",
      "#C33900",
      "#FFD10A",
      "#FEA513",
      "#496C1A",
      "#224807",
      "#B16F4F",
      "#4C2C00"
    )
  )

  max_n <- length(cols)
  if (n < 1L || n > max_n) {
    cli::cli_abort(
      c(
        "!" = "Too many colours selected for {.code {scheme}}.",
        "i" = "{.arg n} should be between {.val {1}} and {.val {max_n}}."
      ),
      call = NULL
    )
  }

  # reverse direction before subsampling for qualitative pals
  if (direction == -1) {
    cols <- rev(cols)
  }

  # finalise with direction = 1 as already handled above
  .finalise(cols[1:n], direction = 1, alpha, lightness, saturation)
}
