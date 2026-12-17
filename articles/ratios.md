# Comparing packages of different sizes

pkginspectr gives you raw data: counts of files, lines and functions.
Raw counts are unambiguous, they add up, and they carry no opinion about
what makes a package good. What you do with them is up to you.

Raw counts have one weakness, though: comparing a package of 4,000 lines
with one of 36,000 mostly tells you which one is bigger. To compare
packages of different sizes, turn counts into ratios. This vignette
shows a starter set, each a single line of dplyr. Copy the ones you
need, change them, and invent your own.

The code needs an internet connection, so it is not run when the
vignette is built. The output shown was captured in December 2026.

pkginspectr is designed with the tidyverse in mind and plays well with
it. Its results are ordinary tibbles, so dplyr, tidyr, purrr and ggplot2
extend what you can do with the data. This vignette uses dplyr and
ggplot2:

``` r

library(pkginspectr)
library(dplyr)
library(ggplot2)
```

## Start from the raw counts

Inspect a few packages of very different sizes:

``` r

packages <- pkg_inspect(
  c("desc", "fs", "cli", "dplyr", "ggplot2"),
  cache = "persistent"
)

packages |>
  select(package, version, n_r_files, total_lines, code_lines, test_lines)
#> # pkginspectr: Package summary, 5 packages
#> # A tibble:    5 × 6
#>   package version n_r_files total_lines code_lines test_lines
#>   <chr>   <chr>       <int>       <int>      <int>      <int>
#> 1 desc    1.4.3          22        6329       3945       2382
#> 2 fs      2.1.0          22        5786       4186       2951
#> 3 cli     3.6.6          74       26862      17319       8751
#> 4 dplyr   1.2.1         106       38975      25140      18031
#> 5 ggplot2 4.0.5         206       63213      36183      15154
```

ggplot2 has five times as many test lines as fs, yet that says little
about how well tested it is compared with fs. A ratio does.

## Package-level ratios

``` r

ratios <- packages |>
  mutate(
    # Lines in tests/ for every line in R/
    test_to_code = test_lines / r_lines,
    # Share of all lines that are comments or roxygen documentation
    comment_density = (comment_lines + roxygen_lines) / total_lines,
    # Share of code that sits inside function definitions
    function_share = function_lines / code_lines,
    # Average size of a script in R/
    lines_per_r_file = r_lines / n_r_files
  ) |>
  select(package, test_to_code, comment_density, function_share, lines_per_r_file)

ratios
#> # pkginspectr: Package statistics, 5 packages
#> # A tibble:    5 × 5
#>   package test_to_code comment_density function_share lines_per_r_file
#>   <chr>          <dbl>           <dbl>          <dbl>            <dbl>
#> 1 desc           0.603           0.197          0.477             179.
#> 2 fs             1.04            0.174          0.371             129.
#> 3 cli            0.483           0.252          0.586             245.
#> 4 dplyr          0.861           0.221          0.451             198.
#> 5 ggplot2        0.315           0.316          0.646             233.
```

Now the picture changes: fs has more lines in `tests/` than in `R/`,
while ggplot2, the biggest package here, has the lowest test-to-code
ratio and the highest share of comments and documentation.

Two things to keep in mind:

- `r_lines` includes the roxygen comments in `R/`, so `test_to_code` is
  a conservative measure: heavily documented packages score a little
  lower.
- `function_lines` is part of `code_lines`, so `function_share` is
  always between 0 and 1. Code outside functions is top-level set-up,
  such as constants, or calls that create functions for you.

[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
gives each ratio its own panel and scale, because ratios on different
scales do not belong on one axis:

``` r

autoplot(ratios)
```

![Bar charts of four ratios for desc, fs, cli, dplyr and
ggplot2](ratios-autoplot.png)

Bar charts of four ratios for desc, fs, cli, dplyr and ggplot2

## Function-level summaries

[`pkg_functions()`](https://ddauber.github.io/pkginspectr/reference/pkg_functions.md)
lends itself to per-package summaries of function size and API surface.
Keep the functions in `R/`, then summarise:

``` r

functions <- pkg_functions(
  c("desc", "fs", "cli", "dplyr", "ggplot2"),
  cache = "persistent"
) |>
  filter(location == "R") |>
  group_by(package) |>
  summarise(
    n_functions = n(),
    n_exported = sum(exported, na.rm = TRUE),
    share_internal = mean(!exported, na.rm = TRUE),
    median_lines = median(code_lines),
    longest = max(code_lines),
    .groups = "drop"
  )

functions
#> # A tibble: 5 × 6
#>   package n_functions n_exported share_internal median_lines longest
#>   <chr>         <int>      <int>          <dbl>        <dbl>   <int>
#> 1 cli             511        158          0.691            8     168
#> 2 desc            191          2          0.990            7      42
#> 3 dplyr           818        237          0.710            8     127
#> 4 fs              168         66          0.607            4      43
#> 5 ggplot2         887        356          0.599           10     162
```

Medians are better than means here: most packages have many tiny helpers
and a few long functions.

desc looks odd: only 2 of its 191 functions are exported. That is not an
error but a lesson in what is being counted. Most of desc’s exported
functions, such as `desc_get()`, are generated by other functions rather
than written out as `function()` definitions, so
[`pkg_functions()`](https://ddauber.github.io/pkginspectr/reference/pkg_functions.md)
does not see them. Always look at the raw rows before trusting a ratio.

## Combining tables

Joining the two tables gives ratios that need both, such as help pages
per exported function:

``` r

packages |>
  select(package, n_docs) |>
  left_join(functions, by = "package") |>
  mutate(docs_per_export = n_docs / n_exported) |>
  select(package, n_docs, n_exported, docs_per_export)
#> # pkginspectr: Package structure, 5 packages
#> # A tibble:    5 × 4
#>   package n_docs n_exported docs_per_export
#>   <chr>    <int>      <int>           <dbl>
#> 1 desc        58          2          29
#> 2 fs          31         66           0.470
#> 3 cli        121        158           0.766
#> 4 dplyr      112        237           0.473
#> 5 ggplot2    226        356           0.635
```

`n_docs` counts every `.Rd` file, including package-level and internal
topics, and several functions often share one help page, so treat this
as a rough indicator. desc shows again why: 58 help pages for 2 exported
functions.

## Your own ratios

These are only examples. A few more ideas to try:

- `n_test_files / n_r_files`: is there a test file for every script?
- `roxygen_lines / function_lines`: documentation per line of function
  code.
- `blank_lines / total_lines`: how airy is the code?
- `longest / median_lines`: does the package have a few giant functions?

Every count is described in the help page of
[`pkg_inspect()`](https://ddauber.github.io/pkginspectr/reference/pkg_inspect.md)
and
[`pkg_functions()`](https://ddauber.github.io/pkginspectr/reference/pkg_functions.md).
Combine them with
[`pkg_history()`](https://ddauber.github.io/pkginspectr/reference/pkg_history.md)
to see how a ratio changed across releases; see
[`vignette("history")`](https://ddauber.github.io/pkginspectr/articles/history.md).
