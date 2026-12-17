# Get started with pkginspectr

pkginspectr answers simple questions about R packages: how many files,
tests and help pages does a package have, and how many of its lines are
code, comments or documentation? It works on local folders, GitHub
repositories and CRAN packages.

pkginspectr is designed with the tidyverse in mind and plays well with
it. Its results are ordinary tibbles, so dplyr, tidyr, purrr and ggplot2
extend what you can do with the data. This vignette uses dplyr and
ggplot2:

``` r

library(pkginspectr)
library(dplyr)
library(ggplot2)
```

## A package to play with

pkginspectr ships a tiny example package so you can try everything
offline.
[`pkginspectr_example()`](https://ddauber.github.io/pkginspectr/reference/pkginspectr_example.md)
returns its path:

``` r

example <- pkginspectr_example()
```

Every function below takes a `path`. It can be:

- a local folder, such as `"."` for the package you are working on,
- a GitHub repository, such as `"r-lib/cli"`, or
- the name of a CRAN package, such as `"desc"`.

Remote packages can be pinned to a version, and prefixes make the source
explicit:

| `path`                     | Meaning                                  |
|----------------------------|------------------------------------------|
| `"r-lib/cli@v3.6.0"`       | GitHub tag, branch or commit             |
| `"github::apache/arrow/r"` | A package in a subfolder of a repository |
| `"cran::desc@1.4.0"`       | An older CRAN release                    |
| `"local::pkgs/mypkg"`      | A local folder, never looked up online   |

GitHub and CRAN packages are downloaded once and cached for the rest of
the R session. With `cache = "persistent"`, fixed versions (CRAN
releases, GitHub tags and commits) are kept across sessions too.
[`pkg_cache_clear()`](https://ddauber.github.io/pkginspectr/reference/pkg_cache_clear.md)
empties the cache.

## Files and lines: `pkg_inspect()`

[`pkg_inspect()`](https://ddauber.github.io/pkginspectr/reference/pkg_inspect.md)
returns one row per package with everything pkginspectr counts. For
GitHub or CRAN packages it downloads each package only once.

``` r

result <- pkg_inspect(example)
#> ℹ Inspecting examplepkg 1.2.3
#> ✔ Inspected examplepkg 1.2.3 [35ms]
#> 
result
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

The `n_*` columns count files. `n_r_files` counts the scripts in `R/`,
split into files that define at least one function and files that do
not. `n_test_files` counts R files under `tests/`.

The `*_lines` columns break `total_lines` down in two ways, and each
adds up to the total:

- **by type**: `code_lines`, `comment_lines`, `roxygen_lines` and
  `blank_lines`;
- **by location**: `r_lines` (in `R/`), `test_lines` (in `tests/`) and
  `other_lines` (e.g. `data-raw/`).

``` r

result |>
  transmute(
    package,
    total_lines,
    by_type = code_lines + comment_lines + roxygen_lines + blank_lines,
    by_location = r_lines + test_lines + other_lines
  )
#> # pkginspectr: Lines of code, 1 package
#> # A tibble:    1 × 4
#>   package    total_lines by_type by_location
#>   <chr>            <int>   <int>       <int>
#> 1 examplepkg          32      32          32
```

`function_lines` counts the code lines inside function definitions, so
it is part of `code_lines`.

Lines are classified with R’s own parser rather than pattern matching. A
`#` inside a string is not a comment, a `{` inside a string does not
open a block, and functions are found however they are written: with
`<-`, with `=`, as `\(x)` lambdas, or as anonymous functions passed to
other calls.

The table is wide on purpose: pick the columns you need with
[`select()`](https://dplyr.tidyverse.org/reference/select.html) and its
helpers.

``` r

lines <- result |>
  select(package, version, ends_with("_lines"))
lines
#> # pkginspectr: Lines of code, 1 package
#> # A tibble:    1 × 11
#>   package version total_lines code_lines comment_lines roxygen_lines blank_lines
#>   <chr>   <chr>         <int>      <int>         <int>         <int>       <int>
#> 1 exampl… 1.2.3            32         21             2             4           5
#> # ℹ 4 more variables: r_lines <int>, test_lines <int>, other_lines <int>,
#> #   function_lines <int>
```

## Individual functions: `pkg_functions()`

[`pkg_functions()`](https://ddauber.github.io/pkginspectr/reference/pkg_functions.md)
goes one level deeper and returns one row per named function, with its
size, number of arguments and whether the package exports it:

``` r

fns <- pkg_functions(example)
#> ℹ Listing functions in examplepkg 1.2.3
#> ✔ Listed functions in examplepkg 1.2.3 [31ms]
#> 
fns
#> # pkginspectr: Functions, 3 functions in 1 package
#> # A tibble:    3 × 9
#>   package    version file     location name     line code_lines n_args exported
#>   <chr>      <chr>   <chr>    <chr>    <chr>   <int>      <int>  <int> <lgl>   
#> 1 examplepkg 1.2.3   R/funs.R R        add_one     5          3      1 TRUE    
#> 2 examplepkg 1.2.3   R/funs.R R        square     10          1      1 FALSE   
#> 3 examplepkg 1.2.3   R/funs.R R        compose    12          3      2 FALSE
```

That makes questions such as “which functions are longest?” or “how much
of the package is internal?” one-liners:

``` r

fns |>
  arrange(desc(code_lines)) |>
  select(name, code_lines, exported)
#> # A tibble: 3 × 3
#>   name    code_lines exported
#>   <chr>        <int> <lgl>   
#> 1 add_one          3 TRUE    
#> 2 compose          3 FALSE   
#> 3 square           1 FALSE

fns |>
  count(exported)
#> # A tibble: 2 × 2
#>   exported     n
#>   <lgl>    <int>
#> 1 FALSE        2
#> 2 TRUE         1
```

`exported` is `NA` for functions outside `R/`, such as helpers in
`tests/`.

## Following a package over time

[`pkg_versions()`](https://ddauber.github.io/pkginspectr/reference/pkg_versions.md)
lists every CRAN release of one or more packages, and
[`pkg_history()`](https://ddauber.github.io/pkginspectr/reference/pkg_history.md)
runs
[`pkg_inspect()`](https://ddauber.github.io/pkginspectr/reference/pkg_inspect.md)
on several releases of a package, five spread across its history by
default:

``` r

pkg_versions("dplyr") |>
  count(package)

pkg_history("dplyr") |>
  autoplot(metrics = c("code_lines", "test_lines"))
```

Each release is a separate download, so check how many there are before
analysing many.
[`vignette("history")`](https://ddauber.github.io/pkginspectr/articles/history.md)
walks through a full analysis.

## Raw data, your analysis

pkginspectr returns raw counts on purpose: they are unambiguous, they
add up, and they carry no opinion about what makes a package good.
Everything else is ordinary data work with dplyr.
[`vignette("ratios")`](https://ddauber.github.io/pkginspectr/articles/ratios.md)
shows how to turn counts into ratios, such as tests per line of code, to
compare packages of very different sizes.

## What gets counted

pkginspectr counts the files that `R CMD build` would put into the
package tarball. It skips version-control folders such as `.git/`, R’s
standard exclusions such as `.Rproj.user/` and `.Rhistory`, and anything
listed in the package’s `.Rbuildignore`, which often includes `docs/`
and `data-raw/`.

This matters when comparing packages: a local checkout and the CRAN
release of the same package give comparable numbers. To count
`.Rbuildignore`d files as well, use `include_ignored = TRUE`:

``` r

pkg_inspect(".", include_ignored = TRUE)
```

## Plotting

### With ggplot2

[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
turns any result into a ggplot. `type = "metric"` (the default) compares
packages, one panel per metric; `type = "package"` shows each metric’s
share of the package total:

``` r

autoplot(lines, type = "package")
```

![Bar chart of each line-count column of examplepkg as a share of its
total lines](pkginspectr_files/figure-html/unnamed-chunk-10-1.png)

Pick the columns with `metrics`, and add to the result like any other
ggplot:

``` r

pkg_inspect(c("r-lib/cli", "r-lib/fs", "desc")) |>
  autoplot(metrics = c("code_lines", "test_lines", "n_r_files")) +
  theme_bw()
```

For a chart of your own design,
[`pkg_long()`](https://ddauber.github.io/pkginspectr/reference/pkg_long.md)
reshapes the results to one row per package and metric, the shape
ggplot2 expects. It is a shortcut for `tidyr::pivot_longer()` on the
numeric columns:

``` r

lines |>
  pkg_long(metrics = c("code_lines", "comment_lines", "roxygen_lines", "blank_lines")) |>
  ggplot(aes(x = value, y = reorder(metric, value))) +
  geom_col(fill = "#4670D4") +
  labs(x = "Lines", y = NULL, title = "What examplepkg is made of")
```

![Horizontal bar chart of code, comment, roxygen and blank lines in
examplepkg](pkginspectr_files/figure-html/unnamed-chunk-12-1.png)

### In the console

No graphics device at hand?
[`pkg_plot()`](https://ddauber.github.io/pkginspectr/reference/pkg_plot.md),
or simply [`plot()`](https://rdrr.io/r/graphics/plot.default.html),
draws bar charts right in the console. The default view shows one panel
per package, with each metric as a share of its total:

``` r

plot(lines)
#> ── pkginspectr: Lines of code ──────────────────────────────────────────────────
#> 
#> ── examplepkg 1.2.3 ────────────────────────────────────────────────────────────
#> Lines (share of total_lines)
#> total_lines     32  100.0%  ▏████████████████████████████████████████▕
#> code_lines      21   65.6%  ▏██████████████████████████▕
#> comment_lines    2    6.2%  ▏██▕
#> roxygen_lines    4   12.5%  ▏█████▕
#> blank_lines      5   15.6%  ▏██████▕
#> r_lines         25   78.1%  ▏███████████████████████████████▕
#> test_lines       7   21.9%  ▏█████████▕
#> other_lines      0    0.0%  ▏▕
#> function_lines   7   21.9%  ▏█████████▕
```

With several packages, `type = "metric"` shows one panel per metric
instead, with bars scaled to the largest value:

``` r

pkg_inspect(c("r-lib/cli", "r-lib/fs", "desc")) |>
  select(package, starts_with("n_")) |>
  pkg_plot(type = "metric")
```

Bars are plain characters, so you can restyle them:

``` r

pkg_plot(
  lines,
  bar_col = "darkorange",
  glyph = "=",
  start = "[",
  end = "]",
  max_bars = 20,
  title = "examplepkg at a glance"
)
#> ── examplepkg at a glance ──────────────────────────────────────────────────────
#> 
#> ── examplepkg 1.2.3 ────────────────────────────────────────────────────────────
#> Lines (share of total_lines)
#> total_lines     32  100.0%  [====================]
#> code_lines      21   65.6%  [=============]
#> comment_lines    2    6.2%  [=]
#> roxygen_lines    4   12.5%  [==]
#> blank_lines      5   15.6%  [===]
#> r_lines         25   78.1%  [================]
#> test_lines       7   21.9%  [====]
#> other_lines      0    0.0%  []
#> function_lines   7   21.9%  [====]
```

## Quiet mode

All functions report progress as they go. Use `quiet = TRUE` to turn the
messages off, for example in scripts or reports:

``` r

pkg_inspect(example, quiet = TRUE)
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
