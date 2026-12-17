# Follow a package across its CRAN releases

Run
[`pkg_inspect()`](https://ddauber.github.io/pkginspectr/reference/pkg_inspect.md)
on several CRAN releases of one package to see how it grew over time. By
default `n` releases are picked evenly across the package's history,
always including the first and the latest; or name the versions you
want.

## Usage

``` r
pkg_history(
  package,
  versions = NULL,
  n = 5,
  include_ignored = FALSE,
  quiet = FALSE,
  cache = c("session", "persistent", "none"),
  ask = getOption("pkginspectr.ask", TRUE)
)
```

## Arguments

- package:

  Name of a CRAN package, such as `"dplyr"`.

- versions:

  Optional character vector of versions to analyse, e.g.
  `c("0.8.0", "1.0.0")`. See
  [`pkg_versions()`](https://ddauber.github.io/pkginspectr/reference/pkg_versions.md)
  for what is available. If given, `n` is ignored.

- n:

  Number of releases to pick when `versions` is not given, spread evenly
  across the history. Use `n = Inf` to analyse every release. If the
  package has `n` releases or fewer, all are used.

- include_ignored:

  If `TRUE`, also analyse files matched by the package's
  `.Rbuildignore`. Version-control folders and R's built-in build
  exclusions are always skipped.

- quiet:

  If `TRUE`, suppress progress messages.

- cache:

  Where to keep downloaded GitHub and CRAN packages:

  - `"session"` (default): a temporary folder, removed when R closes.

  - `"persistent"`: a user cache folder kept across R sessions. Only
    fixed versions are stored there: CRAN releases and GitHub refs that
    look like a commit SHA or a version tag (`"owner/repo@v1.2.0"`).
    Requests that can change over time (no ref, or a branch) always
    fetch the latest code and use the session cache instead.

  - `"none"`: always download afresh.

  Use
  [`pkg_cache_clear()`](https://ddauber.github.io/pkginspectr/reference/pkg_cache_clear.md)
  to empty a cache.

- ask:

  If `TRUE` (the default), ask for confirmation in interactive sessions
  before downloading more than 50 packages that are not already cached.
  Never asks in scripts or reports. Set
  `options(pkginspectr.ask = FALSE)` to turn the question off
  everywhere, or `options(pkginspectr.ask_threshold = )` to change the
  limit.

## Value

A `pkginspectr_tbl` like
[`pkg_inspect()`](https://ddauber.github.io/pkginspectr/reference/pkg_inspect.md),
with one row per release, sorted by version number (oldest first), and
an extra `date` column after `version`. Plot it with
`pkg_plot(type = "metric")` to compare releases side by side.

## Details

Each release is a separate download, so a long history takes a while:
check how many releases there are with
[`pkg_versions()`](https://ddauber.github.io/pkginspectr/reference/pkg_versions.md)
first, especially before using `n = Inf` or analysing many packages. Old
releases never change, so `cache = "persistent"` downloads each of them
only once, ever. In interactive sessions, a run of more than 50 releases
that are not already cached asks for confirmation first (see `ask`). See
[`vignette("history")`](https://ddauber.github.io/pkginspectr/articles/history.md)
for a worked example.

## See also

[`pkg_versions()`](https://ddauber.github.io/pkginspectr/reference/pkg_versions.md)
to list the releases.

## Examples

``` r
# \donttest{
if (requireNamespace("curl", quietly = TRUE) && curl::has_internet()) {
  # Two specific releases, cached for this session only
  pkg_history("desc", versions = c("1.2.0", "1.4.0"), quiet = TRUE)
}
#> # pkginspectr: Package history of desc, 2 releases
#> # A tibble:    2 × 21
#>   package version date       n_files n_dirs n_r_files n_function_r_files
#>   <chr>   <chr>   <date>       <int>  <int>     <int>              <int>
#> 1 desc    1.2.0   2018-05-01     128      8        20                 19
#> 2 desc    1.4.0   2021-09-28     137      9        20                 19
#> # ℹ 14 more variables: n_non_function_r_files <int>, n_test_files <int>,
#> #   n_vignettes <int>, n_docs <int>, n_data_files <int>, total_lines <int>,
#> #   code_lines <int>, comment_lines <int>, roxygen_lines <int>,
#> #   blank_lines <int>, r_lines <int>, test_lines <int>, other_lines <int>,
#> #   function_lines <int>
# }

if (FALSE) { # interactive()
# Five releases spread across desc's history
history <- pkg_history("desc")
history
pkg_plot(history, type = "metric")

# Specific releases, kept across R sessions
pkg_history("desc", versions = c("1.2.0", "1.4.0"), cache = "persistent")

# Every release
pkg_history("desc", n = Inf, cache = "persistent")
}
```
