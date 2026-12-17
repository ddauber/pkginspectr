# Reshape package statistics to long format

Turn a result of
[`pkg_inspect()`](https://ddauber.github.io/pkginspectr/reference/pkg_inspect.md)
or
[`pkg_history()`](https://ddauber.github.io/pkginspectr/reference/pkg_history.md)
into one row per package and statistic. This is the shape ggplot2 and
most other plotting and summary tools expect, and it is what
[autoplot()](https://ddauber.github.io/pkginspectr/reference/autoplot.pkginspectr_tbl.md)
uses internally.

## Usage

``` r
pkg_long(x, metrics = NULL)
```

## Arguments

- x:

  A result of
  [`pkg_inspect()`](https://ddauber.github.io/pkginspectr/reference/pkg_inspect.md)
  or
  [`pkg_history()`](https://ddauber.github.io/pkginspectr/reference/pkg_history.md),
  or a subset of its columns. Any data frame with a `package` column and
  numeric columns also works.

- metrics:

  Names of the numeric columns to keep, in the order wanted. `NULL` (the
  default) keeps all of them.

## Value

A tibble with the identifying columns of `x` (`package`, and `version`
and `date` when present), then `metric` (the column name, a character)
and `value` (a double). Rows follow the rows of `x`, with metrics in
column order (or the order of `metrics`).

## Examples

``` r
result <- pkg_inspect(pkginspectr_example(), quiet = TRUE)
pkg_long(result)
#> # A tibble: 18 × 4
#>    package    version metric                 value
#>    <chr>      <chr>   <chr>                  <dbl>
#>  1 examplepkg 1.2.3   n_files                    9
#>  2 examplepkg 1.2.3   n_dirs                     6
#>  3 examplepkg 1.2.3   n_r_files                  2
#>  4 examplepkg 1.2.3   n_function_r_files         1
#>  5 examplepkg 1.2.3   n_non_function_r_files     1
#>  6 examplepkg 1.2.3   n_test_files               2
#>  7 examplepkg 1.2.3   n_vignettes                1
#>  8 examplepkg 1.2.3   n_docs                     1
#>  9 examplepkg 1.2.3   n_data_files               1
#> 10 examplepkg 1.2.3   total_lines               32
#> 11 examplepkg 1.2.3   code_lines                21
#> 12 examplepkg 1.2.3   comment_lines              2
#> 13 examplepkg 1.2.3   roxygen_lines              4
#> 14 examplepkg 1.2.3   blank_lines                5
#> 15 examplepkg 1.2.3   r_lines                   25
#> 16 examplepkg 1.2.3   test_lines                 7
#> 17 examplepkg 1.2.3   other_lines                0
#> 18 examplepkg 1.2.3   function_lines             7
pkg_long(result, metrics = c("code_lines", "comment_lines"))
#> # A tibble: 2 × 4
#>   package    version metric        value
#>   <chr>      <chr>   <chr>         <dbl>
#> 1 examplepkg 1.2.3   code_lines       21
#> 2 examplepkg 1.2.3   comment_lines     2
```
