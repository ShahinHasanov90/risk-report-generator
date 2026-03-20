#' Plot risk score distribution histogram
#'
#' @param df Data.frame containing a \code{risk_score} column.
#' @param bins Integer. Number of histogram bins. Defaults to 30.
#' @param threshold Numeric. Risk threshold line. Defaults to 0.7.
#' @return A ggplot object.
#' @export
plot_risk_distribution <- function(df, bins = 30, threshold = 0.7) {
  requireNamespace("ggplot2", quietly = TRUE)

  ggplot2::ggplot(df, ggplot2::aes(x = .data$risk_score)) +
    ggplot2::geom_histogram(
      bins  = bins,
      fill  = "#2c7fb8",
      color = "white",
      alpha = 0.85
    ) +
    ggplot2::geom_vline(
      xintercept = threshold,
      linetype   = "dashed",
      color      = "#d7301f",
      linewidth  = 0.8
    ) +
    ggplot2::annotate(
      "text",
      x     = threshold + 0.02,
      y     = Inf,
      label = paste("Threshold:", threshold),
      hjust = 0, vjust = 2,
      color = "#d7301f",
      size  = 3.5
    ) +
    ggplot2::scale_x_continuous(
      limits = c(0, 1),
      labels = scales::percent_format(accuracy = 1)
    ) +
    ggplot2::labs(
      title = "Risk Score Distribution",
      x     = "Risk Score",
      y     = "Number of Declarations"
    ) +
    ggplot2::theme_minimal(base_size = 12)
}


#' Plot risk score trend over time
#'
#' @param period_df Data.frame produced by \code{aggregate_by_period}
#'   with columns \code{period} and \code{mean_score}.
#' @return A ggplot object.
#' @export
plot_risk_trend <- function(period_df) {
  requireNamespace("ggplot2", quietly = TRUE)

  ggplot2::ggplot(period_df, ggplot2::aes(
    x     = .data$period,
    y     = .data$mean_score,
    group = 1
  )) +
    ggplot2::geom_line(color = "#2c7fb8", linewidth = 1) +
    ggplot2::geom_point(color = "#2c7fb8", size = 2.5) +
    ggplot2::scale_y_continuous(
      limits = c(0, 1),
      labels = scales::percent_format(accuracy = 1)
    ) +
    ggplot2::labs(
      title = "Risk Score Trend",
      x     = "Period",
      y     = "Mean Risk Score"
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
    )
}


#' Plot risk heatmap by HS chapter and risk type
#'
#' @param df Data.frame with columns \code{hs_chapter}, \code{risk_type},
#'   and \code{risk_score}.
#' @return A ggplot object.
#' @export
plot_risk_heatmap <- function(df) {
  requireNamespace("ggplot2", quietly = TRUE)
  requireNamespace("dplyr", quietly = TRUE)

  heat_data <- dplyr::summarise(
    dplyr::group_by(df, .data$hs_chapter, .data$risk_type),
    mean_score = mean(.data$risk_score, na.rm = TRUE),
    .groups = "drop"
  )

  ggplot2::ggplot(heat_data, ggplot2::aes(
    x    = .data$risk_type,
    y    = factor(.data$hs_chapter),
    fill = .data$mean_score
  )) +
    ggplot2::geom_tile(color = "white", linewidth = 0.3) +
    ggplot2::scale_fill_gradient2(
      low      = "#eff3ff",
      mid      = "#6baed6",
      high     = "#d7301f",
      midpoint = 0.5,
      limits   = c(0, 1),
      name     = "Mean Score"
    ) +
    ggplot2::labs(
      title = "Risk Heatmap by HS Chapter",
      x     = "Risk Type",
      y     = "HS Chapter"
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      axis.text.x = ggplot2::element_text(angle = 45, hjust = 1)
    )
}


#' Plot entity risk profile radar chart
#'
#' Produces a radar (spider) chart showing an entity's risk scores across
#' multiple risk dimensions. Implemented as a polar-coordinate bar chart
#' using ggplot2.
#'
#' @param entity_scores Named numeric vector where names are risk dimensions
#'   and values are scores (0--1).
#' @param entity_label Character. Label for the chart title.
#' @return A ggplot object.
#' @export
plot_entity_radar <- function(entity_scores, entity_label = "Entity") {
  requireNamespace("ggplot2", quietly = TRUE)

  radar_df <- data.frame(
    dimension = factor(names(entity_scores), levels = names(entity_scores)),
    score     = as.numeric(entity_scores),
    stringsAsFactors = FALSE
  )

  ggplot2::ggplot(radar_df, ggplot2::aes(
    x    = .data$dimension,
    y    = .data$score,
    fill = .data$score
  )) +
    ggplot2::geom_bar(stat = "identity", width = 0.8, alpha = 0.8) +
    ggplot2::coord_polar(start = 0) +
    ggplot2::scale_y_continuous(limits = c(0, 1)) +
    ggplot2::scale_fill_gradient(
      low  = "#2c7fb8",
      high = "#d7301f",
      name = "Score"
    ) +
    ggplot2::labs(
      title = paste("Risk Profile:", entity_label),
      x     = NULL,
      y     = NULL
    ) +
    ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(
      axis.text.y = ggplot2::element_blank(),
      axis.ticks  = ggplot2::element_blank()
    )
}
