# Path to the example package bundled with pkginspectr

pkginspectr ships a tiny package, `examplepkg`, with known contents. It
lets examples run offline and makes results easy to check by hand: its R
files use `<-`, `=` and `\(x)` function definitions, a lower-case `.r`
test file, and strings containing `#` and unbalanced braces.

## Usage

``` r
pkginspectr_example()
```

## Value

Path to the root directory of the example package.

## Examples

``` r
pkginspectr_example()
#> [1] "/home/runner/work/_temp/Library/pkginspectr/extdata/examplepkg"

pkg_inspect(pkginspectr_example())
#> ℹ Inspecting examplepkg 1.2.3
#> ✔ Inspected examplepkg 1.2.3 [22ms]
#> 
#> # pkginspectr: Package summary, 1 package
#> # A tibble:    1 × 20
#>   package    version n_files n_dirs n_r_files n_function_r_files
#>   <chr>      <chr>     <int>  <int>     <int>              <int>
#> 1 examplepkg 1.2.3         9      6         2                  1
#> # ℹ 14 more variables: n_non_function_r_files <int>, n_test_files <int>,
#> #   n_vignettes <int>, n_docs <int>, n_data_files <int>, total_lines <int>,
#> #   code_lines <int>, comment_lines <int>, roxygen_lines <int>,
#> #   blank_lines <int>, r_lines <int>, test_lines <int>, other_lines <int>,
#> #   function_lines <int>
```
