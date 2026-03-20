test_that("plot_risk_distribution returns a ggplot", {
  skip_if_not_installed("ggplot2")
  df <- data.frame(risk_score = runif(100))
  p  <- plot_risk_distribution(df)
  expect_s3_class(p, "ggplot")
})

test_that("plot_risk_trend returns a ggplot", {
  skip_if_not_installed("ggplot2")
  period_df <- data.frame(
    period     = c("2025-01", "2025-02", "2025-03"),
    mean_score = c(0.45, 0.52, 0.48),
    stringsAsFactors = FALSE
  )
  p <- plot_risk_trend(period_df)
  expect_s3_class(p, "ggplot")
})

test_that("plot_risk_heatmap returns a ggplot", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("dplyr")
  df <- data.frame(
    hs_chapter = rep(c("01", "02", "03"), each = 3),
    risk_type  = rep(c("valuation", "origin", "classification"), 3),
    risk_score = runif(9),
    stringsAsFactors = FALSE
  )
  p <- plot_risk_heatmap(df)
  expect_s3_class(p, "ggplot")
})

test_that("plot_entity_radar returns a ggplot", {
  skip_if_not_installed("ggplot2")
  scores <- c(valuation = 0.8, origin = 0.3, classification = 0.6,
              quantity = 0.5, documentation = 0.9)
  p <- plot_entity_radar(scores, entity_label = "TEST-001")
  expect_s3_class(p, "ggplot")
})

test_that("plot_risk_distribution accepts custom threshold", {
  skip_if_not_installed("ggplot2")
  df <- data.frame(risk_score = runif(50))
  p  <- plot_risk_distribution(df, threshold = 0.5, bins = 15)
  expect_s3_class(p, "ggplot")
})
