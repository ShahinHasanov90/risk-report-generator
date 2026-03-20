# Risk Report Generator

![R Version](https://img.shields.io/badge/R-4.3%2B-blue.svg)
![License](https://img.shields.io/badge/license-MIT-green.svg)

## Overview

Automated customs risk assessment report generator. Produces PDF/HTML regulatory compliance reports from risk scoring data. Parameterized R Markdown templates for daily summaries, entity profiles, risk trend analysis, and audit documentation. Designed for customs administrations and compliance teams.

## Report Types

| Report | Template | Description |
|--------|----------|-------------|
| **Daily Summary** | `daily_summary.Rmd` | Aggregated risk scores, top flagged entities, rule hit rates for a given date |
| **Entity Profile** | `entity_profile.Rmd` | Deep-dive on a single importer/exporter: history, risk trajectory, triggered rules |
| **Trend Analysis** | `trend_analysis.Rmd` | Monthly or quarterly risk trends by HS chapter, origin country, and entity segment |
| **Audit Report** | `audit_report.Rmd` | Formal audit documentation with findings, evidence summaries, and recommendations |

## Output Formats

- **PDF** -- print-ready regulatory documents with styled tables and charts
- **HTML** -- interactive reports for internal dashboards and web distribution

## Installation

```r
# Install dependencies
install.packages(c("rmarkdown", "knitr", "kableExtra", "ggplot2", "dplyr", "scales", "flextable"))

# Or install the package directly
devtools::install()
```

## Usage

### Generate a daily summary report

```r
library(riskreport)

generate_report(

  template = "daily_summary",
  params   = list(date = "2025-12-01", risk_threshold = 0.7),
  format   = "pdf",
  output_dir = "output/"
)
```

### Generate an entity profile

```r
generate_report(

  template = "entity_profile",
  params   = list(entity_id = "IMP-2024-00412"),
  format   = "html",
  output_dir = "output/"
)
```

### Generate a trend analysis

```r
generate_report(
  template = "trend_analysis",
  params   = list(
    start_date = "2025-01-01",
    end_date   = "2025-12-31",
    granularity = "monthly"
  ),
  format   = "pdf",
  output_dir = "output/"
)
```

### Generate an audit report

```r
generate_report(
  template = "audit_report",
  params   = list(
    entity_id  = "IMP-2024-00412",
    audit_date = "2025-12-15",
    auditor    = "Compliance Unit A"
  ),
  format   = "pdf",
  output_dir = "output/"
)
```

### Using the Makefile

```bash
# Generate all default reports
make generate

# Run tests
make test

# R CMD check
make check

# Build source package
make build
```

## Project Structure

```
.
├── R/
│   ├── generate.R        # Main report generation logic
│   ├── data_prep.R       # Data loading and aggregation
│   ├── charts.R          # ggplot2 chart generators
│   ├── tables.R          # kableExtra / flextable formatters
│   └── utils.R           # Shared helpers
├── inst/templates/
│   ├── daily_summary.Rmd
│   ├── entity_profile.Rmd
│   ├── trend_analysis.Rmd
│   └── audit_report.Rmd
├── tests/testthat/
│   ├── test-generate.R
│   ├── test-data_prep.R
│   └── test-charts.R
├── data/
│   └── sample_risk_scores.csv
├── DESCRIPTION
├── NAMESPACE
├── Makefile
├── LICENSE
└── README.md
```

## License

MIT License -- see [LICENSE](LICENSE) for details.
