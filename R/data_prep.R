#' Load risk scoring results from CSV
#'
#' @param path Character. Path to the CSV file containing risk scores.
#' @return A data.frame with standardised column names and types.
#' @export
load_risk_scores <- function(path) {
  if (!file.exists(path)) {
    stop("Risk score file not found: ", path, call. = FALSE)
  }

  df <- utils::read.csv(path, stringsAsFactors = FALSE)

  # Standardise column names to snake_case

  names(df) <- tolower(gsub("[^A-Za-z0-9]+", "_", names(df)))
  names(df) <- gsub("^_|_$", "", names(df))

  # Coerce date column
  if ("date" %in% names(df)) {
    df$date <- as.Date(df$date)
  }
  if ("declaration_date" %in% names(df)) {
    df$declaration_date <- as.Date(df$declaration_date)
  }

  # Coerce risk_score to numeric

if ("risk_score" %in% names(df)) {
    df$risk_score <- as.numeric(df$risk_score)
  }

  df
}


#' Aggregate risk scores by entity
#'
#' @param df Data.frame of risk scores (output of \code{load_risk_scores}).
#' @param entity_col Character. Column name identifying the entity.
#'   Defaults to \code{"entity_id"}.
#' @return A summarised data.frame with columns: entity, n_declarations,
#'   mean_score, max_score, high_risk_count.
#' @export
aggregate_by_entity <- function(df, entity_col = "entity_id") {
  if (!entity_col %in% names(df)) {
    stop("Column '", entity_col, "' not found in data.", call. = FALSE)
  }

  entities <- split(df, df[[entity_col]])

  result <- do.call(rbind, lapply(names(entities), function(eid) {
    sub <- entities[[eid]]
    data.frame(
      entity           = eid,
      n_declarations   = nrow(sub),
      mean_score       = mean(sub$risk_score, na.rm = TRUE),
      max_score        = max(sub$risk_score, na.rm = TRUE),
      high_risk_count  = sum(sub$risk_score >= 0.7, na.rm = TRUE),
      stringsAsFactors = FALSE
    )
  }))

  result[order(-result$mean_score), ]
}


#' Aggregate risk scores by time period
#'
#' @param df Data.frame of risk scores.
#' @param date_col Character. Name of the date column. Defaults to \code{"date"}.
#' @param period Character. Aggregation period: \code{"day"}, \code{"week"},
#'   \code{"month"}, or \code{"quarter"}. Defaults to \code{"month"}.
#' @return A summarised data.frame with columns: period, n_declarations,
#'   mean_score, median_score, high_risk_pct.
#' @export
aggregate_by_period <- function(df,
                                date_col = "date",
                                period   = c("day", "week", "month", "quarter")) {
  period <- match.arg(period)

  if (!date_col %in% names(df)) {
    stop("Column '", date_col, "' not found in data.", call. = FALSE)
  }

  df[[date_col]] <- as.Date(df[[date_col]])

  df$period_key <- switch(
    period,
    day     = format(df[[date_col]], "%Y-%m-%d"),
    week    = format(df[[date_col]], "%Y-W%V"),
    month   = format(df[[date_col]], "%Y-%m"),
    quarter = paste0(format(df[[date_col]], "%Y"), "-Q",
                     ceiling(as.numeric(format(df[[date_col]], "%m")) / 3))
  )

  periods <- split(df, df$period_key)

  result <- do.call(rbind, lapply(names(periods), function(pk) {
    sub <- periods[[pk]]
    data.frame(
      period          = pk,
      n_declarations  = nrow(sub),
      mean_score      = mean(sub$risk_score, na.rm = TRUE),
      median_score    = stats::median(sub$risk_score, na.rm = TRUE),
      high_risk_pct   = mean(sub$risk_score >= 0.7, na.rm = TRUE) * 100,
      stringsAsFactors = FALSE
    )
  }))

  result[order(result$period), ]
}


#' Aggregate risk scores by risk type
#'
#' @param df Data.frame of risk scores.
#' @param risk_col Character. Column containing the risk type/category.
#'   Defaults to \code{"risk_type"}.
#' @return A summarised data.frame with columns: risk_type, n_hits,
#'   mean_score, max_score.
#' @export
aggregate_by_risk_type <- function(df, risk_col = "risk_type") {
  if (!risk_col %in% names(df)) {
    stop("Column '", risk_col, "' not found in data.", call. = FALSE)
  }

  types <- split(df, df[[risk_col]])

  result <- do.call(rbind, lapply(names(types), function(rt) {
    sub <- types[[rt]]
    data.frame(
      risk_type  = rt,
      n_hits     = nrow(sub),
      mean_score = mean(sub$risk_score, na.rm = TRUE),
      max_score  = max(sub$risk_score, na.rm = TRUE),
      stringsAsFactors = FALSE
    )
  }))

  result[order(-result$n_hits), ]
}


#' Compute summary statistics for risk scores
#'
#' @param scores Numeric vector of risk scores.
#' @return A named list with mean, median, sd, min, max, q25, q75,
#'   high_risk_pct, and n.
#' @export
compute_summary_stats <- function(scores) {
  scores <- scores[!is.na(scores)]
  list(
    n             = length(scores),
    mean          = mean(scores),
    median        = stats::median(scores),
    sd            = stats::sd(scores),
    min           = min(scores),
    max           = max(scores),
    q25           = stats::quantile(scores, 0.25, names = FALSE),
    q75           = stats::quantile(scores, 0.75, names = FALSE),
    high_risk_pct = mean(scores >= 0.7) * 100
  )
}


#' Filter risk scores for a single entity
#'
#' @param df Data.frame of risk scores.
#' @param entity_id Character. The entity identifier to filter on.
#' @param entity_col Character. Column name. Defaults to \code{"entity_id"}.
#' @return Subset data.frame.
#' @export
filter_entity <- function(df, entity_id, entity_col = "entity_id") {
  if (!entity_col %in% names(df)) {
    stop("Column '", entity_col, "' not found in data.", call. = FALSE)
  }
  df[df[[entity_col]] == entity_id, ]
}


#' Filter risk scores by date range
#'
#' @param df Data.frame of risk scores.
#' @param start_date Character or Date. Start of range (inclusive).
#' @param end_date Character or Date. End of range (inclusive).
#' @param date_col Character. Date column name. Defaults to \code{"date"}.
#' @return Subset data.frame.
#' @export
filter_date_range <- function(df, start_date, end_date, date_col = "date") {
  if (!date_col %in% names(df)) {
    stop("Column '", date_col, "' not found in data.", call. = FALSE)
  }
  df[[date_col]] <- as.Date(df[[date_col]])
  start_date     <- as.Date(start_date)
  end_date       <- as.Date(end_date)

  df[df[[date_col]] >= start_date & df[[date_col]] <= end_date, ]
}
