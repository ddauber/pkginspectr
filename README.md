
<!-- README.md is generated from README.Rmd. Please edit that file -->

# pkginspectr <a href="https://ddauber.github.io/pkginspectr/"><img src="man/figures/logo.png" align="right" height="139" alt="pkginspectr website" /></a>

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![Codecov test
coverage](https://codecov.io/gh/ddauber/pkginspectr/graph/badge.svg)](https://app.codecov.io/gh/ddauber/pkginspectr)
[![R-CMD-check](https://github.com/ddauber/pkginspectr/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/ddauber/pkginspectr/actions/workflows/R-CMD-check.yaml)
[![R-universe
version](https://ddauber.r-universe.dev/pkginspectr/badges/version)](https://ddauber.r-universe.dev/pkginspectr)
<!-- badges: end -->

Ever wondered what is actually inside an R package? pkginspectr lets you
peek inside any package, whether it is a local folder, a GitHub
repository or on CRAN, and even travel back through its CRAN releases.
It counts files, lines and functions, and hands everything back as tidy
tibbles, ready for dplyr, tidyr and ggplot2.

## What can you do with it?

- **Size up a package before you depend on it.** How big is it, how much
  of it is tested, and how much is documented?
- **See how your package stacks up.** Put it next to the packages you
  admire and compare them metric by metric.
- **Watch a package grow up.** Follow a CRAN package from its first
  release to today.
- **Find the heavyweights.** Which functions are the longest, and how
  much of a package is exported?
- **Check what you ship.** Counts follow `.Rbuildignore`, so you see
  your package the way `R CMD build` does.
- **Show students around.** Real packages make a great tour of what
  lives in `R/`, `tests/` and `man/`.

## Installation

Install pkginspectr from CRAN:

``` r
install.packages("pkginspectr")
```

Or install the latest version from R-universe, which provides pre-built
binaries for Windows and macOS:

``` r
install.packages(
  "pkginspectr",
  repos = c("https://ddauber.r-universe.dev", "https://cloud.r-project.org")
)
```

Or install the development version from GitHub:

``` r
# install.packages("pak")
pak::pak("ddauber/pkginspectr")
```

## A quick tour

pkginspectr is designed with the tidyverse in mind and plays well with
it. Its results are ordinary tibbles, so dplyr, tidyr, purrr and ggplot2
extend what you can do with the data; the vignettes show how. The tour
below uses pkginspectr alone:

``` r
library(pkginspectr)
```

### Inspect and compare packages

`pkg_inspect()` returns one row per package: files, tests, help pages
and data, plus lines of code, comments and roxygen documentation. Give
it CRAN names, GitHub repositories (`"r-lib/cli"`) or local folders
(`"."`):

``` r
pkg_inspect(c("dplyr", "fs", "cli"))
#> # pkginspectr: Package summary, 3 packages
#> # A tibble:    3 × 20
#>   package version n_files n_dirs n_r_files n_function_r_files
#>   <chr>   <chr>     <int>  <int>     <int>              <int>
#> 1 dplyr   1.2.1       451     13       106                 97
#> 2 fs      2.1.0       127     15        22                 21
#> 3 cli     3.6.6       474     36        74                 70
#> # ℹ 14 more variables: n_non_function_r_files <int>, n_test_files <int>,
#> #   n_vignettes <int>, n_docs <int>, n_data_files <int>, total_lines <int>,
#> #   code_lines <int>, comment_lines <int>, roxygen_lines <int>,
#> #   blank_lines <int>, r_lines <int>, test_lines <int>, other_lines <int>,
#> #   function_lines <int>
```

You get the raw counts; what you make of them is up to you.

### Look at individual functions

`pkg_functions()` goes one level deeper, with one row per function:

``` r
pkg_functions("fs")
#> # pkginspectr: Functions, 175 functions in 1 package
#> # A tibble:    175 × 9
#>    package version file       location name      line code_lines n_args exported
#>    <chr>   <chr>   <chr>      <chr>    <chr>    <int>      <int>  <int> <lgl>   
#>  1 fs      2.1.0   R/access.R R        file_ac…    25          7      2 TRUE    
#>  2 fs      2.1.0   R/access.R R        file_ex…    37          4      1 TRUE    
#>  3 fs      2.1.0   R/access.R R        dir_exi…    44          6      1 TRUE    
#>  4 fs      2.1.0   R/access.R R        link_ex…    55          4      1 TRUE    
#>  5 fs      2.1.0   R/copy.R   R        file_co…    47         17      3 TRUE    
#>  6 fs      2.1.0   R/copy.R   R        dir_copy    74         42      3 TRUE    
#>  7 fs      2.1.0   R/copy.R   R        link_co…   124         12      3 TRUE    
#>  8 fs      2.1.0   R/create.R R        file_cr…    37          8      3 TRUE    
#>  9 fs      2.1.0   R/create.R R        dir_cre…    50         37      5 TRUE    
#> 10 fs      2.1.0   R/create.R R        link_cr…    98         16      3 TRUE    
#> # ℹ 165 more rows
```

### Travel back in time

`pkg_versions()` lists every CRAN release of a package, so you can see
how many there are before you download anything:

``` r
pkg_versions("desc")
#> # A tibble: 10 × 4
#>    package version date       current
#>    <chr>   <chr>   <date>     <lgl>  
#>  1 desc    1.0.0   2016-05-13 FALSE  
#>  2 desc    1.0.1   2016-09-22 FALSE  
#>  3 desc    1.1.0   2017-01-27 FALSE  
#>  4 desc    1.1.1   2017-08-03 FALSE  
#>  5 desc    1.2.0   2018-05-01 FALSE  
#>  6 desc    1.3.0   2021-03-05 FALSE  
#>  7 desc    1.4.0   2021-09-28 FALSE  
#>  8 desc    1.4.1   2022-03-06 FALSE  
#>  9 desc    1.4.2   2022-09-08 FALSE  
#> 10 desc    1.4.3   2023-12-10 TRUE
```

`pkg_history()` then inspects the package across its releases, five
spread over its life by default:

``` r
history <- pkg_history("desc")
history
#> # pkginspectr: Package history of desc, 5 releases
#> # A tibble:    5 × 21
#>   package version date       n_files n_dirs n_r_files n_function_r_files
#>   <chr>   <chr>   <date>       <int>  <int>     <int>              <int>
#> 1 desc    1.0.0   2016-05-13      83      7        15                 14
#> 2 desc    1.1.0   2017-01-27     119      8        19                 18
#> 3 desc    1.3.0   2021-03-05     134      8        20                 19
#> 4 desc    1.4.1   2022-03-06     141      9        21                 19
#> 5 desc    1.4.3   2023-12-10     142      9        22                 20
#> # ℹ 14 more variables: n_non_function_r_files <int>, n_test_files <int>,
#> #   n_vignettes <int>, n_docs <int>, n_data_files <int>, total_lines <int>,
#> #   code_lines <int>, comment_lines <int>, roxygen_lines <int>,
#> #   blank_lines <int>, r_lines <int>, test_lines <int>, other_lines <int>,
#> #   function_lines <int>
```

### Plot it

`plot()` draws Unicode bar charts right in your console, no graphics
device or extra packages needed. Here are code and test lines of desc
across its releases, one chart per metric:

``` r
plot(history[c("package", "version", "code_lines", "test_lines")], type = "metric")
#> ── pkginspectr: Lines of code ──────────────────────────────────────────────────
#> 
#> code_lines
#> desc 1.0.0  ▏██████████████▕ 2,172
#> desc 1.1.0  ▏███████████████████▕ 2,935
#> desc 1.3.0  ▏███████████████████████▕ 3,628
#> desc 1.4.1  ▏████████████████████████▕ 3,857
#> desc 1.4.3  ▏█████████████████████████▕ 3,945
#> 
#> test_lines
#> desc 1.0.0  ▏█████████████▕ 1,243
#> desc 1.1.0  ▏█████████████████▕ 1,635
#> desc 1.3.0  ▏███████████████████████▕ 2,214
#> desc 1.4.1  ▏████████████████████████▕ 2,334
#> desc 1.4.3  ▏█████████████████████████▕ 2,382
```

Or break one package down by line type:

``` r
result <- pkg_inspect(pkginspectr_example(), quiet = TRUE)
plot(result[c(
  "package", "version", "code_lines", "comment_lines",
  "roxygen_lines", "blank_lines", "total_lines"
)])
#> ── pkginspectr: Lines of code ──────────────────────────────────────────────────
#> 
#> ── examplepkg 1.2.3 ────────────────────────────────────────────────────────────
#> Lines (share of total_lines)
#> code_lines     21   65.6%  ▏██████████████████████████▕
#> comment_lines   2    6.2%  ▏██▕
#> roxygen_lines   4   12.5%  ▏█████▕
#> blank_lines     5   15.6%  ▏██████▕
#> total_lines    32  100.0%  ▏████████████████████████████████████████▕
```

For publication-ready figures, `autoplot()` draws the same results with
ggplot2; the vignettes below show how.

## Learn more

- [Get
  started](https://ddauber.github.io/pkginspectr/articles/pkginspectr.html):
  a guided tour of every function and both kinds of plots.
- [Following packages across CRAN
  releases](https://ddauber.github.io/pkginspectr/articles/history.html):
  plan and run a history analysis of one package or many.
- [Comparing packages of different
  sizes](https://ddauber.github.io/pkginspectr/articles/ratios.html):
  turn raw counts into ratios, such as tests per line of code.
- [Function
  reference](https://ddauber.github.io/pkginspectr/reference/index.html).

pkginspectr is a small, playful package. Have fun poking around your own
packages, and everyone else’s!
