#' Format a top-risk entities table
#'
#' @param entity_df Data.frame from \code{aggregate_by_entity}.
#' @param n Integer. Number of top entities to display. Defaults to 10.
#' @param format Character. Output format: \code{"html"} or \code{"latex"}.
#' @return A kableExtra-styled table object.
#' @export
table_top_risk_entities <- function(entity_df, n = 10, format = "html") {
  requireNamespace("kableExtra", quietly = TRUE)

  top <- utils::head(entity_df, n)

  top$mean_score <- sprintf("%.1f%%", top$mean_score * 100)
  top$max_score  <- sprintf("%.1f%%", top$max_score * 100)

  kbl <- kableExtra::kbl(
    top,
    col.names = c("Entity", "Declarations", "Mean Score",
                   "Max Score", "High-Risk Count"),
    caption   = paste("Top", n, "High-Risk Entities"),
    format    = format
  )

  kableExtra::kable_styling(
    kbl,
    bootstrap_options = c("striped", "hover", "condensed"),
    full_width        = FALSE,
    position          = "left"
  )
}


#' Format a rule hit-rate table
#'
#' @param risk_type_df Data.frame from \code{aggregate_by_risk_type}.
#' @param total_declarations Integer. Total declarations to compute hit rate.
#' @param format Character. Output format: \code{"html"} or \code{"latex"}.
#' @return A kableExtra-styled table object.
#' @export
table_rule_hit_rates <- function(risk_type_df, total_declarations, format = "html") {
  requireNamespace("kableExtra", quietly = TRUE)

  risk_type_df$hit_rate   <- sprintf("%.2f%%",
                                      risk_type_df$n_hits / total_declarations * 100)
  risk_type_df$mean_score <- sprintf("%.1f%%", risk_type_df$mean_score * 100)
  risk_type_df$max_score  <- sprintf("%.1f%%", risk_type_df$max_score * 100)

  kbl <- kableExtra::kbl(
    risk_type_df,
    col.names = c("Risk Type", "Hits", "Mean Score", "Max Score", "Hit Rate"),
    caption   = "Rule Hit Rates",
    format    = format
  )

  kableExtra::kable_styling(
    kbl,
    bootstrap_options = c("striped", "hover", "condensed"),
    full_width        = FALSE,
    position          = "left"
  )
}


#' Format a period comparison table
#'
#' @param period_df Data.frame from \code{aggregate_by_period}.
#' @param format Character. Output format: \code{"html"} or \code{"latex"}.
#' @return A kableExtra-styled table object.
#' @export
table_period_comparison <- function(period_df, format = "html") {
  requireNamespace("kableExtra", quietly = TRUE)

  display <- period_df
  display$mean_score    <- sprintf("%.1f%%", display$mean_score * 100)
  display$median_score  <- sprintf("%.1f%%", display$median_score * 100)
  display$high_risk_pct <- sprintf("%.1f%%", display$high_risk_pct)

  kbl <- kableExtra::kbl(
    display,
    col.names = c("Period", "Declarations", "Mean Score",
                   "Median Score", "High-Risk %"),
    caption   = "Period-over-Period Comparison",
    format    = format
  )

  kableExtra::kable_styling(
    kbl,
    bootstrap_options = c("striped", "hover", "condensed"),
    full_width        = FALSE,
    position          = "left"
  )
}


#' Format an entity declaration history table
#'
#' @param entity_df Data.frame filtered to a single entity.
#' @param format Character. Output format: \code{"html"} or \code{"latex"}.
#' @return A kableExtra-styled table object.
#' @export
table_entity_history <- function(entity_df, format = "html") {
  requireNamespace("kableExtra", quietly = TRUE)

  cols_to_show <- intersect(
    c("date", "declaration_id", "hs_code", "risk_type",
      "risk_score", "origin_country"),
    names(entity_df)
  )

  display <- entity_df[, cols_to_show, drop = FALSE]

  if ("risk_score" %in% names(display)) {
    display$risk_score <- sprintf("%.1f%%", display$risk_score * 100)
  }

  kbl <- kableExtra::kbl(
    display,
    caption = "Declaration History",
    format  = format
  )

  kableExtra::kable_styling(
    kbl,
    bootstrap_options = c("striped", "hover", "condensed"),
    full_width        = FALSE,
    position          = "left"
  )
}
