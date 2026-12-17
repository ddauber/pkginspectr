# Plot package statistics with ggplot2

Draw results of
[`pkg_inspect()`](https://ddauber.github.io/pkginspectr/reference/pkg_inspect.md)
or
[`pkg_history()`](https://ddauber.github.io/pkginspectr/reference/pkg_history.md)
as a ggplot. This needs the ggplot2 package; load it with
[`library(ggplot2)`](https://ggplot2.tidyverse.org) first. For charts in
the console without ggplot2, use
[`pkg_plot()`](https://ddauber.github.io/pkginspectr/reference/pkg_plot.md)
or [`plot()`](https://rdrr.io/r/graphics/plot.default.html) instead.

## Usage

``` r
# S3 method for class 'pkginspectr_tbl'
autoplot(object, type = NULL, metrics = NULL, ...)
```

## Arguments

- object:

  A result of
  [`pkg_inspect()`](https://ddauber.github.io/pkginspectr/reference/pkg_inspect.md)
  or
  [`pkg_history()`](https://ddauber.github.io/pkginspectr/reference/pkg_history.md),
  or a subset of its columns.

- type:

  `"metric"`, `"package"` or `"time"`; see Details. `NULL` (the default)
  uses `"time"` when `object` has a `date` column and `"metric"`
  otherwise.

- metrics:

  Names of the numeric columns to plot. `NULL` (the default) plots all
  of them.

- ...:

  Not used; must be empty.

## Value

A ggplot object.

## Details

There are three views:

- `type = "metric"` draws one panel per statistic, with a bar for each
  package, for comparing packages. This is the default for
  [`pkg_inspect()`](https://ddauber.github.io/pkginspectr/reference/pkg_inspect.md)
  results.

- `type = "package"` draws one panel per package. Bars show each
  statistic's share of the package total: `n_files` for file counts and
  `total_lines` for line counts. Other columns, and `n_dirs`, have no
  total and are left out.

- `type = "time"` draws one panel per statistic, with the release date
  on the x axis and a line for each package. This is the default for
  [`pkg_history()`](https://ddauber.github.io/pkginspectr/reference/pkg_history.md)
  results. Releases without a date are left out.

The result is an ordinary ggplot object, so you can add themes, labels
and scales to it, or save it with
[`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html).
For a fully custom chart, start from
[`pkg_long()`](https://ddauber.github.io/pkginspectr/reference/pkg_long.md)
instead.

## Examples

``` r
if (requireNamespace("ggplot2", quietly = TRUE)) {
  library(ggplot2)
  result <- pkg_inspect(pkginspectr_example(), quiet = TRUE)

  # One panel per statistic
  autoplot(result, metrics = c("code_lines", "comment_lines", "n_r_files"))

  # Shares of the package totals
  autoplot(result, type = "package")
}
```
