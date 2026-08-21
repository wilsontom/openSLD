# openSLD

[![Lifecycle: experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://www.tidyverse.org/lifecycle/#experimental) [![R-CMD-check](https://github.com/wilsontom/openSLD/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/wilsontom/openSLD/actions/workflows/R-CMD-check.yaml) [![Test coverage](https://github.com/wilsontom/openSLD/actions/workflows/test-coverage.yaml/badge.svg)](https://github.com/wilsontom/openSLD/actions/workflows/test-coverage.yaml) [![Test coverage](https://raw.githubusercontent.com/wilsontom/openSLD/coverage/badges/coverage.svg)](https://github.com/wilsontom/openSLD/actions/workflows/test-coverage.yaml) ![License](https://img.shields.io/badge/license-MIT-blue.svg "MIT")

`openSLD` parses Thermo Scientific Xcalibur sequence list (`.sld`) files into
R data frames. It supports legacy and JSON-based layouts and extracts common
sequence metadata together with optional user-defined fields.

## Installation

Install the package from GitHub with:

```r
# install.packages("pak")
pak::pak("wilsontom/openSLD")
```

## Usage

```r
library(openSLD)

path <- system.file(
  "extdata",
  "example-sequence.sld",
  package = "openSLD"
)

sequence <- parse_thermo_sld(path)
head(sequence)
```

The result contains one row per sequence entry. When present, the
user-defined fields `batch`, `block`, `class`, `injOrder`, and `sampleOrder`
are included. Missing user-defined fields are returned as `NA`.

## Development

Run the test suite with:

```r
testthat::test_local()
```

Require 100% test coverage with:

```sh
Rscript -e 'coverage <- covr::package_coverage(type = "tests"); print(coverage); stopifnot(covr::percent_coverage(coverage) == 100)'
```

