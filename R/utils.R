#' Parse a date range string into start and end dates
#'
#' Supports formats like \code{"2025-01-01:2025-12-31"} or
#' \code{"2025-01-01 to 2025-12-31"}.
#'
#' @param range_str Character. Date range string.
#' @return A named list with \code{start} and \code{end} as Date objects.
#' @export
parse_date_range <- function(range_str) {
  parts <- strsplit(range_str, "\\s*(?:to|:|-)\\s*(?=\\d{4})", perl = TRUE)[[1]]
  if (length(parts) != 2) {
    stop("Cannot parse date range: '", range_str,
         "'. Expected format: 'YYYY-MM-DD to YYYY-MM-DD' or 'YYYY-MM-DD:YYYY-MM-DD'.",
         call. = FALSE)
  }
  list(
    start = as.Date(trimws(parts[1])),
    end   = as.Date(trimws(parts[2]))
  )
}


#' Format an HS code for display
#'
#' Inserts dots to produce the standard HS notation, e.g. \code{"8471.30.00"}.
#'
#' @param hs_code Character or numeric. Raw HS code (4, 6, or 8 digits).
#' @return Character. Formatted HS code string.
#' @export
format_hs_code <- function(hs_code) {
  code <- gsub("[^0-9]", "", as.character(hs_code))
  n <- nchar(code)

  if (n <= 4) {
    # Chapter.heading: 8471 -> 84.71
    if (n < 4) code <- formatC(as.integer(code), width = 4, flag = "0")
    return(paste0(substr(code, 1, 2), ".", substr(code, 3, 4)))
  }

  if (n <= 6) {
    if (n < 6) code <- formatC(as.integer(code), width = 6, flag = "0")
    return(paste0(substr(code, 1, 4), ".", substr(code, 5, 6)))
  }

  # 8 digits: 8471.30.00
  if (n < 8) code <- formatC(as.integer(code), width = 8, flag = "0")
  paste0(substr(code, 1, 4), ".", substr(code, 5, 6), ".", substr(code, 7, 8))
}


#' Format a currency value for display
#'
#' @param value Numeric. Amount.
#' @param currency Character. ISO 4217 currency code. Defaults to \code{"USD"}.
#' @param decimals Integer. Number of decimal places. Defaults to 2.
#' @return Character. Formatted currency string (e.g. "USD 1,234.56").
#' @export
format_currency <- function(value, currency = "USD", decimals = 2) {
  formatted <- formatC(
    value,
    format   = "f",
    digits   = decimals,
    big.mark = ","
  )
  paste(currency, formatted)
}


#' Map a severity level to a display colour
#'
#' @param severity Character. One of \code{"low"}, \code{"medium"},
#'   \code{"high"}, or \code{"critical"}.
#' @return Character. Hex colour code.
#' @export
severity_color <- function(severity) {
  colors <- c(
    low      = "#4daf4a",
    medium   = "#ff7f00",
    high     = "#e41a1c",
    critical = "#984ea3"
  )
  severity <- tolower(severity)
  ifelse(severity %in% names(colors), colors[severity], "#999999")
}


#' Map a numeric risk score to a severity label
#'
#' @param score Numeric. Risk score between 0 and 1.
#' @return Character. Severity label.
#' @export
score_to_severity <- function(score) {
  dplyr::case_when(
    score >= 0.9  ~ "critical",
    score >= 0.7  ~ "high",
    score >= 0.4  ~ "medium",
    TRUE          ~ "low"
  )
}


#' Generate a colour palette for risk severity categories
#'
#' @return Named character vector of hex colours.
#' @export
severity_palette <- function() {
  c(
    low      = "#4daf4a",
    medium   = "#ff7f00",
    high     = "#e41a1c",
    critical = "#984ea3"
  )
}


#' Format a percentage for display
#'
#' @param value Numeric. Proportion (0--1) or percentage.
#' @param is_proportion Logical. If TRUE, multiplies by 100. Defaults to TRUE.
#' @param decimals Integer. Decimal places. Defaults to 1.
#' @return Character. Formatted percentage string.
#' @export
format_pct <- function(value, is_proportion = TRUE, decimals = 1) {
  if (is_proportion) value <- value * 100
  paste0(formatC(value, format = "f", digits = decimals), "%")
}
