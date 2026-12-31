#' Automatic text formatting for openair
#'
#' Formats common pollutant names, units and symbols in plot labels, e.g.,
#' subscripting the "2" in `"no2"` and showing `"ug/m3"` as micrograms per cubic
#' metre.
#'
#' openair's plotting functions use `quickText()` to format their titles, axis
#' labels, legend titles and strip labels when `auto.text = TRUE`. It can also
#' be used directly to label other plots (see examples).
#'
#' @section Recognised text:
#'
#'   Text is only formatted where it appears as a whole word, so `"no2
#'   (ug/m3)"` and `"no2_roadside"` are formatted, but `"no3"` and `"pm100"` are
#'   not. Case is ignored, so `"NOx"`, `"nox"` and `"NOX"` are all formatted the
#'   same. Where recognised text overlaps, the longest is used, e.g., `"pm10"`
#'   rather than `"pm1"`.
#'
#'   The text recognised is: `r quicktext_doc_list()`.
#'
#'   A line break (`"\n"`) starts a new line in the label.
#'
#' @param text A character vector of labels. Other vectors (e.g., numbers) are
#'   shown as text.
#' @param auto.text If `TRUE` (the default), `text` is formatted. If `FALSE`,
#'   `text` is returned unchanged. openair's plotting functions pass their own
#'   `auto.text` here, so formatting can be turned off for a whole plot.
#' @param ... Not used.
#' @export
#' @return An expression vector (see [grDevices::plotmath]), with one element
#'   for each string in `text`. If `auto.text = FALSE`, or `text` is already an
#'   expression, `text` is returned unchanged.
#' @author Karl Ropkins
#' @author David Carslaw
#' @author Jack Davison
#' @examples
#' # formatted axis labels in an openair plot
#' scatterPlot(mydata, x = "no2", y = "pm10")
#'
#' # ... and without formatting
#' scatterPlot(mydata, x = "no2", y = "pm10", auto.text = FALSE)
#'
#' # labels for other plots
#' plot(
#'   mydata$no2,
#'   mydata$pm10,
#'   xlab = quickText("no2 (ug/m3)"),
#'   ylab = quickText("pm10 (ug/m3)")
#' )
#'
#' # several labels at once, e.g., for the labels of a ggplot2 scale, and a
#' # label over two lines
#' quickText(c("nox", "pm2.5", "o3\nugm-3"))
quickText <- function(text, auto.text = TRUE, ...) {
  check_flags(auto.text)

  if (!auto.text || is.expression(text)) {
    return(text)
  }
  quicktext_format(text)
}

# The work behind `quickText()`: an expression vector, one element per string
# in `text`. With `parse = FALSE`, the plotmath is returned as a character
# vector instead, for labellers which parse it themselves (e.g., facet strips).
quicktext_format <- function(text, parse = TRUE) {
  # numbers, `NA` etc. are shown as text
  text <- paste0(text)

  # unparsed labels can't stack lines, so newlines become spaces
  if (!parse) {
    text <- gsub("\n", " ", text)
  }

  out <- purrr::map_chr(text, quicktext_plotmath)
  if (!parse) {
    return(out)
  }
  as.expression(purrr::map(out, str2lang))
}

# The plotmath for one string, `paste(...)`: each line is formatted separately,
# then they are stacked
quicktext_plotmath <- function(text) {
  lines <- unlist(strsplit(text, "\n", fixed = TRUE))
  if (length(lines) == 0L) {
    lines <- ""
  }
  body <- quicktext_stack(purrr::map_chr(lines, quicktext_line))
  paste0("paste(", body, ")")
}

# The plotmath for one line of text: the line as a single-quoted string, with
# any recognised text spliced in, e.g., 'mean ' * "NO"[2] * ''. Backslashes and
# single quotes are escaped so they are kept as typed. Empty strings left at the
# ends, or between two recognised pieces, are then dropped.
quicktext_line <- function(line) {
  line <- gsub("([\\\\'])", "\\\\\\1", line)
  out <- paste0("'", quicktext_substitute(line), "'")
  out <- gsub("^'' \\* ", "", out)
  out <- gsub(" \\* ''$", "", out)
  gsub(" \\* '' \\* ", " * ", out)
}

# Replace any text in `quicktext_lookup` with its plotmath, spliced into a
# single-quoted string (i.e., closing the string before it and opening a new
# one after it)
quicktext_substitute <- function(text) {
  lookup <- quicktext_lookup
  names(lookup) <- tolower(names(lookup))

  # longest first, so that e.g. `pm10` is matched rather than `pm1`. `\Q...\E`
  # matches each literally, and the look-arounds only match whole "words": they
  # are left off an end that isn't a letter or number, so e.g. `delta ` can run
  # straight into the next word
  patterns <- names(lookup)[order(nchar(names(lookup)), decreasing = TRUE)]
  regex <- paste0(
    dplyr::if_else(grepl("^[[:alpha:]]", patterns), "(?<![[:alpha:]])", ""),
    "\\Q",
    patterns,
    "\\E",
    dplyr::if_else(grepl("[[:alnum:]]$", patterns), "(?![[:alnum:]])", ""),
    collapse = "|"
  )

  matches <- gregexpr(regex, text, perl = TRUE, ignore.case = TRUE)
  regmatches(text, matches) <- purrr::map(
    regmatches(text, matches),
    \(x) paste0("' * ", lookup[tolower(x)], " * '")
  )
  text
}

# Stack the plotmath for several lines with nested `atop()`s. `atop()` draws its
# arguments smaller, so each is wrapped in `displaystyle()` to keep every line
# full size.
quicktext_stack <- function(lines) {
  if (length(lines) == 1L) {
    return(lines)
  }
  paste0(
    "atop(displaystyle(",
    lines[[1]],
    "), displaystyle(",
    quicktext_stack(lines[-1]),
    "))"
  )
}

# Format several labels with `quickText()`, e.g., for a legend, named after `x`
# (as ggplot2 matches named labels to discrete breaks by name)
quicktext_labels <- function(x, auto_text = TRUE, parse = TRUE) {
  if (!auto_text) {
    return(x)
  }
  out <- quicktext_format(x, parse = parse)
  names(out) <- names(x) %||% if (is.character(x)) x
  out
}

# A labelling function for the `labels` of a scale, like those in {scales}
label_openair <- function(auto_text = TRUE, parse = TRUE) {
  force(auto_text)
  force(parse)
  \(x) quicktext_labels(x, auto_text = auto_text, parse = parse)
}

# A labeller for facet strips
labeller_openair <- function(auto_text = TRUE) {
  if (!auto_text) {
    return(ggplot2::label_value)
  }
  ggplot2::as_labeller(
    label_openair(parse = FALSE),
    default = ggplot2::label_parsed
  )
}

# The text `quickText()` recognises, as a list for its documentation
quicktext_doc_list <- function() {
  text <- unique(trimws(names(quicktext_lookup)))
  paste0("`", text, "`", collapse = ", ")
}

# The text `quickText()` recognises, and the plotmath each is formatted as. To
# add a new entry, add a line to this vector:
#
# * The name is the text to look for. It is matched ignoring case, and only as
#   a whole "word": e.g., `no3` doesn't contain `o3`, but `no2_roadside`
#   contains `no2`. Write it once, in whichever case is clearest.
#
# * The value is the plotmath to show instead, e.g., `"NO"[2]` for a subscript
#   or `"m s"^-1` for a superscript (see `?plotmath`). Quote text with double
#   quotes, join pieces with `*`, and use `Delta`, `mu` etc. for Greek letters.
#
# Where entries overlap (e.g., `pm1` and `pm10`), the longest is used.
quicktext_lookup <- c(
  # pollutants
  "no" = '"NO"',
  "no2" = '"NO"[2]',
  "nox" = '"NO"[x]',
  "nh3" = '"NH"[3]',
  "co" = '"CO"',
  "co2" = '"CO"[2]',
  "so2" = '"SO"[2]',
  "h2s" = '"H"[2] * "S"',
  "ch4" = '"CH"[4]',
  "o3" = '"O"[3]',
  "ozone" = '"O"[3]',
  "nmhc" = '"NMHC"',
  "pm1" = '"PM"[1]',
  "pm2.5" = '"PM"[2.5]',
  "pm25" = '"PM"[2.5]',
  "pm4" = '"PM"[4]',
  "pm10" = '"PM"[10]',
  "pmc" = '"PM"[coarse]',
  "pmcoarse" = '"PM"[coarse]',
  "pmf" = '"PM"[fine]',
  "pmfine" = '"PM"[fine]',
  "pmtot" = '"PM"[total]',

  # meteorology
  "ws" = '"wind spd."',
  "wd" = '"wind dir."',
  "air_temp" = '"temperature"',
  "rh" = '"relative humidity"',

  # units: concentrations
  "ug/m3" = 'mu * "g m"^-3',
  "ug.m-3" = 'mu * "g m"^-3',
  "ug m-3" = 'mu * "g m"^-3',
  "ugm-3" = 'mu * "g m"^-3',
  "mg/m3" = '"mg m"^-3',
  "mg.m-3" = '"mg m"^-3',
  "mg m-3" = '"mg m"^-3',
  "mgm-3" = '"mg m"^-3',
  "ng/m3" = '"ng m"^-3',
  "ng.m-3" = '"ng m"^-3',
  "ng m-3" = '"ng m"^-3',
  "ngm-3" = '"ng m"^-3',
  "g/m3" = '"g m"^-3',
  "g/kg" = '"g kg"^-1',
  "cm-3" = '"cm"^-3',
  "umol/m2" = 'mu * "mol m"^-2',
  "umol/m2/s" = 'mu * "mol m"^-2 * " s"^-1',

  # units: speeds, rates and areas
  "m/s" = '"m s"^-1',
  "m.s-1" = '"m s"^-1',
  "m s-1" = '"m s"^-1',
  "m/s2" = '"m s"^-2',
  "km/h" = '"km hr"^-1',
  "km/hr" = '"km hr"^-1',
  "km/hour" = '"km hr"^-1',
  "km/h/s" = '"km hr"^-1 * " s"^-1',
  "km/hr/s" = '"km hr"^-1 * " s"^-1',
  "km/hour/s" = '"km hr"^-1 * " s"^-1',
  "km2" = '"km"^2',
  "g/km" = '"g km"^-1',
  "g/s" = '"g s"^-1',
  "g/hr" = '"g hour"^-1',
  "g/hour" = '"g hour"^-1',
  "kW/t" = '"kW t"^-1',

  # temperatures
  "degrees" = "degree",
  "degreesC" = 'degree * "C"',
  "degreeC" = 'degree * "C"',
  "deg. C" = 'degree * "C"',
  "dgrC" = 'degree * "C"',

  # statistics and symbols
  "r2" = '"R"^2',
  "delta" = "Delta",
  "delta " = "Delta", # absorbs the space, so `delta NOx` has no gap
  "tau" = "tau"
)
