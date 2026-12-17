# List the CRAN releases of packages

Return every version of one or more packages published on CRAN, with its
release date, sorted by package and version number (oldest first).
Nothing is downloaded except CRAN's index pages, so this is quick even
for many packages: use it to see how many releases
[`pkg_history()`](https://ddauber.github.io/pkginspectr/reference/pkg_history.md)
would analyse before running it, or to choose versions for
`"cran::pkg@version"` specifications.

## Usage

``` r
pkg_versions(package)
```

## Arguments

- package:

  A character vector of CRAN package names, such as `"dplyr"` or
  `c("dplyr", "tidyr")`. A `"cran::"` prefix is accepted.

## Value

A tibble with one row per release and columns `package`, `version`,
`date` (a `Date`) and `current` (`TRUE` for the release currently on
CRAN). Archived packages have no current release.

## Details

Dates are those recorded by CRAN: the file date in CRAN's archive for
older releases, and the `Date/Publication` field for the current one. A
date is `NA` if CRAN does not report it.

With several packages, one that is not on CRAN (or cannot be looked up)
does not stop the others: it is reported in a warning and left out. A
single package that fails, or all packages failing, is an error.

## See also

[`pkg_history()`](https://ddauber.github.io/pkginspectr/reference/pkg_history.md)
to analyse several releases, and
[`vignette("history")`](https://ddauber.github.io/pkginspectr/articles/history.md)
for a worked example.

## Examples

``` r
# \donttest{
if (requireNamespace("curl", quietly = TRUE) && curl::has_internet()) {
  pkg_versions("desc")
}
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
# }

if (FALSE) { # interactive()
# How many releases would a full history of each package download?
releases <- pkg_versions(c("desc", "fs", "cli"))
table(releases$package)
}
```
