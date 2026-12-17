# Following packages across CRAN releases

How did a package grow? When did its test suite catch up with its code?
Did it stop growing after version 1.0? pkginspectr answers questions
like these with two functions:

- [`pkg_versions()`](https://ddauber.github.io/pkginspectr/reference/pkg_versions.md)
  lists the CRAN releases of one or more packages. It only reads CRAN’s
  index pages, so it is quick.
- [`pkg_history()`](https://ddauber.github.io/pkginspectr/reference/pkg_history.md)
  downloads releases of a package and runs
  [`pkg_inspect()`](https://ddauber.github.io/pkginspectr/reference/pkg_inspect.md)
  on each of them. Every release is a separate download, so it can be
  slow.

Use them in that order: look first, then decide how much to download.

The code in this vignette needs an internet connection, so it is not run
when the vignette is built. The output shown was captured in December
2026; release counts and current versions will have moved on since.

pkginspectr is designed with the tidyverse in mind and plays well with
it. Its results are ordinary tibbles, so dplyr, tidyr, purrr and ggplot2
extend what you can do with the data. This vignette uses dplyr, purrr
and ggplot2:

``` r

library(pkginspectr)
library(dplyr)
library(purrr)
library(ggplot2)
```

## Look before you download

[`pkg_versions()`](https://ddauber.github.io/pkginspectr/reference/pkg_versions.md)
returns one row per release, with its date and whether it is the version
currently on CRAN. Pass several packages to plan a larger study:

``` r

releases <- pkg_versions(c("desc", "fs", "cli"))
releases
#> # A tibble: 68 × 4
#>   package version date       current
#>   <chr>   <chr>   <date>     <lgl>
#> 1 desc    1.0.0   2016-05-13 FALSE
#> 2 desc    1.0.1   2016-09-22 FALSE
#> 3 desc    1.1.0   2017-01-27 FALSE
#> 4 desc    1.1.1   2017-08-03 FALSE
#> 5 desc    1.2.0   2018-05-01 FALSE
#> # ℹ 63 more rows
```

Count the releases per package with
[`count()`](https://dplyr.tidyverse.org/reference/count.html), and in
total. The total is the number of downloads that analysing every release
of every package would take:

``` r

count(releases, package)
#> # A tibble: 3 × 2
#>   package     n
#>   <chr>   <int>
#> 1 cli        28
#> 2 desc       10
#> 3 fs         30

nrow(releases)
#> [1] 68
```

As a rough guide, a small package such as desc takes about a second per
release; large packages with many files take longer. Three packages with
68 releases are a coffee break. Fifty packages with a hundred releases
each are 5,000 downloads, which is an afternoon at best: pick fewer
releases, or let it run overnight with the persistent cache described
below.

A package that is not on CRAN is left out with a warning, so a typo does
not stop the rest of the list.

## Choose how many releases

[`pkg_history()`](https://ddauber.github.io/pkginspectr/reference/pkg_history.md)
takes one package. By default it analyses five releases spread evenly
across the package’s history, always including the first and the latest,
and says how many it picked:

``` r

history <- pkg_history("desc", cache = "persistent")
#> Analysing 5 of 10 releases of desc.
#> ✔ Inspected desc 1.0.0 [678ms]
#> ✔ Inspected desc 1.1.0 [562ms]
#> ✔ Inspected desc 1.3.0 [707ms]
#> ✔ Inspected desc 1.4.1 [548ms]
#> ✔ Inspected desc 1.4.3 [381ms]
#> ✔ Inspected 5 releases of desc [2.9s]
```

Choose the releases like this:

| Call | Analyses |
|----|----|
| `pkg_history("desc")` | 5 releases, spread evenly |
| `pkg_history("desc", n = 10)` | 10 releases, spread evenly |
| `pkg_history("desc", versions = c("1.2.0", "1.4.0"))` | exactly these releases |
| `pkg_history("desc", n = Inf)` | every release |

Use the versions listed by
[`pkg_versions()`](https://ddauber.github.io/pkginspectr/reference/pkg_versions.md)
for `versions`. Spreading releases evenly is usually enough to see how a
package developed; check the count before reaching for `n = Inf`.

## Run it efficiently

A few habits make long runs painless:

- **Use `cache = "persistent"`.** Old releases never change, so they are
  kept across R sessions and downloaded only once, ever. Rerunning an
  analysis, or extending it with more releases later, only downloads
  what is new. The cache lives in
  `tools::R_user_dir("pkginspectr", "cache")`; empty it with
  `pkg_cache_clear("persistent")`.
- **Big runs ask first.** In an interactive session, a run that would
  download more than 50 releases that are not already cached asks for
  confirmation, with a rough estimate of how long it will take. Answer
  no, and nothing is downloaded. Scripts and reports are never
  interrupted; to turn the question off everywhere, set
  `options(pkginspectr.ask = FALSE)`.
- **Watch the progress bar.** In the console, runs of several releases
  show a progress bar with the time remaining and the release being
  worked on. Each finished release is ticked off, and a final line says
  when the whole run is done.
- **Use `quiet = TRUE`** in scripts, to drop the progress messages and
  bar.
- **Failures do not stop the run.** If a release cannot be downloaded or
  read, it is reported in a warning and kept as a row of `NA`s, so the
  other releases are still analysed.

## Explore the results

The result has one row per release, with a `date` column and all the
columns of
[`pkg_inspect()`](https://ddauber.github.io/pkginspectr/reference/pkg_inspect.md):

``` r

history |>
  select(package, version, date, n_r_files, n_test_files, code_lines, test_lines)
#> # pkginspectr: Package history of desc, 5 releases
#> # A tibble:    5 × 7
#>   package version date       n_r_files n_test_files code_lines test_lines
#>   <chr>   <chr>   <date>         <int>        <int>      <int>      <int>
#> 1 desc    1.0.0   2016-05-13        15           17       2172       1243
#> 2 desc    1.1.0   2017-01-27        19           24       2935       1635
#> 3 desc    1.3.0   2021-03-05        20           27       3628       2214
#> 4 desc    1.4.1   2022-03-06        21           27       3857       2334
#> 5 desc    1.4.3   2023-12-10        22           28       3945       2382
```

Rows are sorted by version, so
[`lag()`](https://dplyr.tidyverse.org/reference/lead-lag.html) gives the
change from one analysed release to the next:

``` r

history |>
  mutate(code_growth = code_lines - lag(code_lines)) |>
  select(package, version, date, code_lines, code_growth)
#> # pkginspectr: Package history of desc, 5 releases
#> # A tibble:    5 × 5
#>   package version date       code_lines code_growth
#>   <chr>   <chr>   <date>          <int>       <int>
#> 1 desc    1.0.0   2016-05-13       2172          NA
#> 2 desc    1.1.0   2017-01-27       2935         763
#> 3 desc    1.3.0   2021-03-05       3628         693
#> 4 desc    1.4.1   2022-03-06       3857         229
#> 5 desc    1.4.3   2023-12-10       3945          88
```

For a chart over time, call
[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html).
It puts the release date on the x axis, with one panel per metric:

``` r

autoplot(history, metrics = c("code_lines", "test_lines"))
```

![Code and test lines of desc across five
releases](history-autoplot.png)

Code and test lines of desc across five releases

desc grew quickly in its first releases and has changed little since,
while its tests kept pace with its code.

The result is an ordinary ggplot, so `+ theme_bw()`, `+ labs()` and
[`ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html) work
as usual. For a chart of your own design,
[`pkg_long()`](https://ddauber.github.io/pkginspectr/reference/pkg_long.md)
reshapes the results to one row per release and metric.

Prefer the console?
[`pkg_plot()`](https://ddauber.github.io/pkginspectr/reference/pkg_plot.md)
with `type = "metric"` shows each metric release by release, with rows
labelled by version:

``` r

history |>
  select(package, version, code_lines, test_lines) |>
  pkg_plot(type = "metric")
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

## Many packages

[`pkg_history()`](https://ddauber.github.io/pkginspectr/reference/pkg_history.md)
follows one package at a time. To study several, map over them with
purrr and stack the results. Check the total with
[`pkg_versions()`](https://ddauber.github.io/pkginspectr/reference/pkg_versions.md)
first, and keep `n` modest:

``` r

histories <- c("desc", "fs") |>
  map(\(p) pkg_history(p, n = 3, cache = "persistent", quiet = TRUE)) |>
  list_rbind()

histories |>
  select(package, version, date, n_r_files, code_lines, test_lines)
#> # pkginspectr: Package history of 2 packages, 6 releases
#> # A tibble:    6 × 6
#>   package version date       n_r_files code_lines test_lines
#>   <chr>   <chr>   <date>         <int>      <int>      <int>
#> 1 desc    1.0.0   2016-05-13        15       2172       1243
#> 2 desc    1.3.0   2021-03-05        20       3628       2214
#> 3 desc    1.4.3   2023-12-10        22       3945       2382
#> 4 fs      1.0.0   2018-01-19        20       1935       1306
#> 5 fs      1.4.2   2020-06-30        21       2919       2123
#> 6 fs      2.1.0   2026-04-18        22       4186       2951
```

Group by package before
[`lag()`](https://dplyr.tidyverse.org/reference/lead-lag.html) to get
the growth of each package:

``` r

histories |>
  group_by(package) |>
  mutate(code_growth = code_lines - lag(code_lines)) |>
  ungroup() |>
  select(package, version, date, code_lines, code_growth)
#> # A tibble: 6 × 5
#>   package version date       code_lines code_growth
#>   <chr>   <chr>   <date>          <int>       <int>
#> 1 desc    1.0.0   2016-05-13       2172          NA
#> 2 desc    1.3.0   2021-03-05       3628        1456
#> 3 desc    1.4.3   2023-12-10       3945         317
#> 4 fs      1.0.0   2018-01-19       1935          NA
#> 5 fs      1.4.2   2020-06-30       2919         984
#> 6 fs      2.1.0   2026-04-18       4186        1267
```

The `date` column lets you compare packages by age rather than by
version number.

[`autoplot()`](https://ggplot2.tidyverse.org/reference/autoplot.html)
draws one line per package:

``` r

autoplot(histories, metrics = c("code_lines", "test_lines"))
```

![Code and test lines of desc and fs across three releases
each](history-autoplot-many.png)

Code and test lines of desc and fs across three releases each

## Only CRAN

Release history comes from CRAN’s archive, so these functions only work
for CRAN packages. For a package on GitHub, inspect tagged versions
directly, one row each:

``` r

pkg_inspect(c("r-lib/cli@v3.0.0", "r-lib/cli@v3.6.0"))
```
