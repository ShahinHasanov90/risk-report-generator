test_that("load_risk_scores reads CSV and returns data.frame", {
  path <- system.file("extdata", "sample_risk_scores.csv", package = "riskreport")
  if (!nzchar(path)) {
    path <- file.path("data", "sample_risk_scores.csv")
  }
  skip_if_not(file.exists(path), "Sample data not found")

  df <- load_risk_scores(path)
  expect_s3_class(df, "data.frame")
  expect_true(nrow(df) > 0)
  expect_true("risk_score" %in% names(df))
})

test_that("load_risk_scores stops on missing file", {
  expect_error(load_risk_scores("no_such_file.csv"), "not found")
})

test_that("aggregate_by_entity returns expected columns", {
  df <- data.frame(
    entity_id  = c("A", "A", "B"),
    risk_score = c(0.8, 0.5, 0.9),
    stringsAsFactors = FALSE
  )
  result <- aggregate_by_entity(df)
  expect_true(all(c("entity", "n_declarations", "mean_score",
                      "max_score", "high_risk_count") %in% names(result)))
  expect_equal(nrow(result), 2)
})

test_that("aggregate_by_period groups correctly", {
  df <- data.frame(
    date       = as.Date(c("2025-01-15", "2025-01-20", "2025-02-10")),
    risk_score = c(0.3, 0.8, 0.6),
    stringsAsFactors = FALSE
  )
  result <- aggregate_by_period(df, period = "month")
  expect_equal(nrow(result), 2)
  expect_true("mean_score" %in% names(result))
})

test_that("aggregate_by_risk_type stops on missing column", {
  df <- data.frame(x = 1:3)
  expect_error(aggregate_by_risk_type(df), "not found")
})

test_that("compute_summary_stats returns correct structure", {
  scores <- c(0.1, 0.3, 0.5, 0.7, 0.9)
  stats  <- compute_summary_stats(scores)
  expect_type(stats, "list")
  expect_equal(stats$n, 5)
  expect_equal(stats$min, 0.1)
  expect_equal(stats$max, 0.9)
  expect_true(stats$high_risk_pct > 0)
})

test_that("filter_entity returns only matching rows", {
  df <- data.frame(
    entity_id  = c("A", "B", "A", "C"),
    risk_score = c(0.5, 0.6, 0.7, 0.8),
    stringsAsFactors = FALSE
  )
  result <- filter_entity(df, "A")
  expect_equal(nrow(result), 2)
  expect_true(all(result$entity_id == "A"))
})

test_that("filter_date_range filters correctly", {
  df <- data.frame(
    date       = as.Date(c("2025-01-01", "2025-06-15", "2025-12-31")),
    risk_score = c(0.3, 0.6, 0.9),
    stringsAsFactors = FALSE
  )
  result <- filter_date_range(df, "2025-01-01", "2025-06-30")
  expect_equal(nrow(result), 2)
})
