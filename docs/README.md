# [`backcalc`](https://github.com/cwendorf/backcalc)

## Reconstruct Missing Inferential Statistics

### Overview

`backcalc` is an R package designed to help researchers and students reconstruct key inferential statistics — such as standard errors, confidence intervals, test statistics, and p-values — from partial or incomplete summary data commonly found in scientific literature. Supporting various data types and designs, including single- and two-sample (independent or paired) tests with z or t distributions, it offers tailored functions for means, medians, correlations, regression coefficients, proportions, and ratio measures.

### Installation

This package is not currently available on CRAN. It can be installed directly from GitHub:

``` r
if (!requireNamespace("remotes", quietly = TRUE)) install.packages("remotes")
remotes::install_github("cwendorf/backcalc")
library(backcalc)
```

If you prefer not to install the package, you can load the current functions directly:

```r
source("https://raw.githubusercontent.com/cwendorf/backcalc/main/source-backcalc.R")
```

### Citation

Wendorf, C.A. (2025). *backcalc: Reconstruct missing inferential statistics* [R Package]. [https://github.com/cwendorf/backcalc](https://github.com/cwendorf/backcalc)
