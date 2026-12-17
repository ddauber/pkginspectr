# Inspect the files and lines of code of packages

Count the files, folders, R scripts, tests, vignettes, help pages and
data files of one or more packages, and the lines of R code they
contain, broken down two ways: by *type* (code, comment, roxygen, blank)
and by *location* (`R/`, `tests/`, elsewhere). The result has one row
per package; select the columns you need.

## Usage

``` r
pkg_inspect(
  path = ".",
  include_ignored = FALSE,
  quiet = FALSE,
  cache = c("session", "persistent", "none"),
  ask = getOption("pkginspectr.ask", TRUE)
)
```

## Arguments

- path:

  A character vector of packages. Each element is one of:

  - A local folder, such as `"."` or `"~/code/mypkg"`. Use
    `"local::path"` to be explicit.

  - A GitHub repository, such as `"r-lib/cli"` or a `github.com` URL.
    Add `@ref` for a branch, tag or commit (`"r-lib/cli@v3.6.0"`). For a
    package in a subfolder, use the `github::` prefix:
    `"github::owner/repo/subdir"`. For private repositories, set the
    `GITHUB_PAT` (or `GITHUB_TOKEN`) environment variable to a GitHub
    token.

  - A CRAN package, such as `"desc"`. Add `@version` for an older
    release (`"cran::desc@1.4.0"`). Archived packages are supported.

  Without a prefix, existing local folders take precedence, then
  `"owner/repo"` is treated as GitHub and a bare name as CRAN. A path
  that does not exist (e.g. `"./mypkg"`) is an error, not a GitHub
  request.

  With several packages, one that cannot be analysed (a typo, a failed
  download) does not stop the others: it is reported in a warning and
  returned as a row of `NA`s whose `package` is the specification as
  given
  ([`pkg_functions()`](https://ddauber.github.io/pkginspectr/reference/pkg_functions.md)
  leaves it out instead). A single package that fails, or all packages
  failing, is an error.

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

A `pkginspectr_tbl` with one row per package and columns:

- `package`, `version`

Files:

- `n_files`, `n_dirs`: files and folders in the package.

- `n_r_files`: R source files (`.R` or `.r`) in `R/`.

- `n_function_r_files`, `n_non_function_r_files`: files in `R/` that do
  / do not define at least one function. These two add up to
  `n_r_files`.

- `n_test_files`: R files under `tests/`.

- `n_vignettes`: `.Rmd`, `.qmd` or `.Rnw` files under `vignettes/`.

- `n_docs`: `.Rd` help files under `man/`.

- `n_data_files`: data files under `data/` (`.rda`, `.RData`, `.rds`,
  `.csv`, `.tsv`, `.tab`, `.txt`, optionally compressed).

Lines:

- `total_lines`: all lines in the analysed R files.

- By type, adding up to `total_lines`: `code_lines` (lines containing
  code, including code followed by a comment and lines inside multi-line
  strings), `comment_lines` (only a `#` comment), `roxygen_lines` (only
  a `#'` comment) and `blank_lines`.

- By location, adding up to `total_lines`: `r_lines` (in `R/`),
  `test_lines` (in `tests/`) and `other_lines` (e.g. `data-raw/`).

- `function_lines`: code lines inside function definitions (a subset of
  `code_lines`). Nested functions are counted once.

## Details

Only files that `R CMD build` would ship are counted: version-control
folders (e.g. `.git/`), R's built-in build exclusions (e.g.
`.Rproj.user/`, `.Rhistory`) and, unless `include_ignored = TRUE`,
anything listed in `.Rbuildignore` (often `docs/` and `data-raw/`). This
makes results for a local folder comparable with results for a CRAN
tarball.

Lines are counted in the R source files (`.R` and `.r`) in `R/`,
`tests/` and `data-raw/`. They are classified with R's own parser
([`utils::getParseData()`](https://rdrr.io/r/utils/getParseData.html)),
so strings that contain `#` or unbalanced braces are counted correctly,
and functions are detected however they are written (`<-`, `=`, `\(x)`
lambdas, or anonymous functions inside calls). Files that fail to parse
fall back to a line-based heuristic and their function lines are not
counted; a warning names each such file.

## See also

[`pkg_functions()`](https://ddauber.github.io/pkginspectr/reference/pkg_functions.md)
for one row per function,
[`pkg_history()`](https://ddauber.github.io/pkginspectr/reference/pkg_history.md)
to follow a package across releases, and
[`pkg_plot()`](https://ddauber.github.io/pkginspectr/reference/pkg_plot.md)
to visualise the result.

## Examples

``` r
pkg_inspect(pkginspectr_example())
#> ℹ Inspecting examplepkg 1.2.3
#> ✔ Inspected examplepkg 1.2.3 [38ms]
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

if (FALSE) { # interactive()
# GitHub repositories and CRAN packages are downloaded and cached
pkg_inspect(c("r-lib/cli", "desc")) |>
  pkg_plot(type = "metric")

# Specific versions, kept across sessions
pkg_inspect(c("r-lib/cli@v3.6.0", "cran::desc@1.4.0"), cache = "persistent")
}
```
