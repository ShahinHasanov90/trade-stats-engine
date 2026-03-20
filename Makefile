.PHONY: all check test build install document clean lint coverage help

PKGNAME := tradestats
VERSION := $(shell grep '^Version' DESCRIPTION | sed 's/Version: //')
TARBALL := $(PKGNAME)_$(VERSION).tar.gz

all: document check  ## Build docs and run full check

document:  ## Generate documentation with roxygen2
	Rscript -e "roxygen2::roxygenise()"

check: build  ## Run R CMD check on the package
	R CMD check $(TARBALL) --as-cran --no-manual

test:  ## Run testthat tests
	Rscript -e "testthat::test_local()"

build: document  ## Build the package tarball
	R CMD build .

install: build  ## Install the package locally
	R CMD INSTALL $(TARBALL)

clean:  ## Remove build artifacts
	rm -rf $(PKGNAME).Rcheck
	rm -f $(TARBALL)
	rm -rf man/*.Rd~
	rm -rf doc/
	rm -rf Meta/

lint:  ## Run lintr on all R files
	Rscript -e "lintr::lint_package()"

coverage:  ## Generate test coverage report
	Rscript -e "covr::report()"

help:  ## Show this help message
	@grep -E '^[a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) | \
		awk 'BEGIN {FS = ":.*?## "}; {printf "\033[36m%-15s\033[0m %s\n", $$1, $$2}'
