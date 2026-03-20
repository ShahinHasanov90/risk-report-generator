test_that("resolve_template returns path for known templates", {
  # When running from the source tree, inst/templates should exist
  path <- resolve_template("daily_summary")
  expect_true(grepl("daily_summary\\.Rmd$", path))
})

test_that("resolve_template returns expected path for unknown template", {
  path <- resolve_template("nonexistent_template")
  expect_true(grepl("nonexistent_template\\.Rmd$", path))
})

test_that("list_templates returns character vector", {
  templates <- list_templates()
  expect_type(templates, "character")
})

test_that("validate_params stops on missing required params", {
  expect_error(
    validate_params("daily_summary", list(date = "2025-01-01")),
    "Missing required parameters"
  )
})

test_that("validate_params passes with complete params", {
  result <- validate_params("daily_summary",
                            list(date = "2025-01-01", risk_threshold = 0.7))
  expect_true(result)
})

test_that("validate_params stops when params is not a list", {
  expect_error(
    validate_params("daily_summary", "not_a_list"),
    "must be a named list"
  )
})

test_that("template_required_params returns correct params for each template", {
  expect_equal(template_required_params("daily_summary"),
               c("date", "risk_threshold"))
  expect_equal(template_required_params("entity_profile"),
               c("entity_id"))
  expect_equal(template_required_params("trend_analysis"),
               c("start_date", "end_date"))
  expect_equal(template_required_params("audit_report"),
               c("entity_id", "audit_date"))
  expect_equal(template_required_params("unknown"), character(0))
})
