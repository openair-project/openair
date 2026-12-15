# Vectorised `quickText()`
label_openair <- function(x, parse = TRUE, auto_text = TRUE) {
  if (!auto_text) {
    return(x)
  }

  sapply(
    x,
    \(txt) quickText(txt, auto.text = auto_text, parse = parse)
  )
}

# Return a labeller for facets
labeller_openair <- function(auto_text = TRUE) {
  if (auto_text) {
    ggplot2::as_labeller(
      \(x) label_openair(x, parse = FALSE, auto_text = TRUE),
      default = ggplot2::label_parsed
    )
  } else {
    ggplot2::label_value
  }
}

#' Automatic text formatting for openair
#'
#' Workhorse function that automatically applies routine text formatting to
#' common expressions and data names used in openair.
#'
#' [quickText()] is routine formatting lookup table. It screens the supplied
#' character vector `text` and automatically applies formatting to any
#' recognised character sub-series. The function is used in a number of
#' `openair` functions and can also be used directly by users to format text
#' components of their own graphs (see below).
#'
#' @param text A character vector.
#' @param auto.text A logical option. The default, `TRUE`, applies [quickText()]
#'   to `text` and returns the result. The alternative, `FALSE`, returns `text`
#'   unchanged. (A number of `openair` functions enable/disable [quickText()]
#'   using this option).
#' @param ... Not used.
#' @export
#' @return The function returns an expression for graphical evaluation.
#' @author Karl Ropkins
#' @author David Carslaw
#' @author Jack Davison
#' @examples
#'
#' # see axis formatting in an openair plot, e.g.:
#' scatterPlot(
#'   mydata,
#'   x = "no2",
#'   y = "pm10"
#' )
#'
#' # using quickText in other plots
#' plot(
#'   mydata$no2,
#'   mydata$pm10,
#'   xlab = quickText("my no2 label"),
#'   ylab = quickText("pm10 [ ug.m-3 ]")
#' )
quickText <- function(text, auto.text = TRUE, ...) {
  ## the lookup table version

  ## #return if auto.text false
  if (!auto.text) {
    ans <- text
    return(ans)
  }

  # are we going to actually parse this?
  extra_args <- capture_dots(...)
  parse <- extra_args$parse %||% TRUE

  ## #return if already expression
  if (is.expression(text)) {
    ans <- text
    return(ans)
  }

  # unparsed labels (e.g., facet strips) can't stack lines, so newlines become
  # spaces
  if (!parse) {
    text <- gsub("\n", " ", text)
  }

  # anything else (e.g., a number or `NA`) is shown as text
  text <- paste0(text)
  if (length(text) > 1L) {
    cli::cli_abort("{.arg text} must be a single string, not {length(text)}.")
  }

  # format each line separately, then stack them
  lines <- unlist(strsplit(text, "\n", fixed = TRUE))
  if (length(lines) == 0L) {
    lines <- ""
  }
  body <- stack_quicktext_lines(purrr::map_chr(lines, quicktext_line))

  ans <- paste0("paste(", body, ")")
  if (parse) {
    ans <- paste0("expression(", ans, ")")
  }

  if (parse) {
    if (!inherits(try(eval(parse(text = ans)), TRUE), "try-error")) {
      ans <- eval(parse(text = ans))
    } else {
      ans <- text
    }
  }

  return(ans)
}

# The plotmath for one line of text: the line as a single-quoted string, with
# any recognised text spliced in, e.g., 'mean ' * "NO"[2] * ''. Empty strings
# left at the ends, or between two recognised pieces, are then dropped.
quicktext_line <- function(line) {
  body <- paste0("'", substitute_quicktext(gsub("'", "\\\\'", line)), "'")
  body <- gsub("^'' \\* ", "", body)
  body <- gsub(" \\* ''$", "", body)
  gsub(" \\* '' \\* ", " * ", body)
}

# Stack the plotmath for several lines with nested `atop()`s. `atop()` draws its
# arguments smaller, so each is wrapped in `displaystyle()` to keep every line
# full size.
stack_quicktext_lines <- function(lines) {
  if (length(lines) == 1L) {
    return(lines)
  }
  paste0(
    "atop(displaystyle(",
    lines[[1]],
    "), displaystyle(",
    stack_quicktext_lines(lines[-1]),
    "))"
  )
}

# Lookup table ------------------------------------------------------------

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

# Replace any text in `quicktext_lookup` with its plotmath, spliced into the
# single-quoted string that `quickText()` builds
substitute_quicktext <- function(text, lookup = quicktext_lookup) {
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
