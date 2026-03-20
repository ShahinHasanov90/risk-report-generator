.PHONY: generate test check build clean

PACKAGE := riskreport
VERSION := $(shell grep '^Version' DESCRIPTION | sed 's/Version: //')

## Generate all default reports (daily summary for today)
generate:
	@mkdir -p output
	Rscript -e " \
	  source('R/utils.R'); \
	  source('R/data_prep.R'); \
	  source('R/charts.R'); \
	  source('R/tables.R'); \
	  source('R/generate.R'); \
	  generate_report('daily_summary', \
	    params = list(date = Sys.Date(), risk_threshold = 0.7, \
	                  data_path = 'data/sample_risk_scores.csv'), \
	    format = 'html', output_dir = 'output/')"

## Run testthat tests
test:
	Rscript -e "testthat::test_dir('tests/testthat')"

## Run R CMD check
check:
	R CMD build . && R CMD check $(PACKAGE)_$(VERSION).tar.gz

## Build source package
build:
	R CMD build .

## Remove generated artefacts
clean:
	rm -rf output/
	rm -f $(PACKAGE)_*.tar.gz
	rm -rf $(PACKAGE).Rcheck
