
# iamLite

A lightweight IAM model package.

## Installation

``` r
# install.packages("pak")
pak::pak("jobednar/iamLite")
# remotes::install_github("jobednar/iamLite")
```

## Example

``` r
library(iamLite)
parameters_ls <- iam_parameters_all_daccs()
# res <- iam_run(parameters_ls)
```

## Data source

This package uses the ENGAGE Scenario Explorer data for model
calibration.

**Dataset license:** <https://data.ene.iiasa.ac.at/engage/#/license>
**Access the dataset:** <https://data.ece.iiasa.ac.at/engage>

Data is not included. Only derived analysis is included; no substantial
portion is reproduced.

## Working paper accompanying this package

**Title:** A Reduced-Complexity Model of Process-Based IAMs  
**Authors:** Johannes Bednar and Artem Baklanov  
**URL:** <https://pure.iiasa.ac.at/id/eprint/20834/1/WP%2025-001.pdf>
**License:** CC BY-NC 4.0

## License

**Package code:** GPL-3 (see LICENSE)  
**Data:** Not redistributed; licensed separately by IIASA.  
**Paper:** CC BY-NC 4.0
