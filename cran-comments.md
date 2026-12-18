## Test environments

* local: macOS 27.3, R 4.6.1
* GitHub Actions: macOS (release), Windows (release), Ubuntu (devel,
  release, oldrel-1)
* win-builder: R-devel

## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.
* Possibly misspelled words in DESCRIPTION: 'tibbles' is the name of the
  data frame class from the 'tibble' package, not a misspelling.

## Method references

There are no published references describing the methods in this package.
It counts files, folders, lines and functions of R packages, classifying
lines with R's own parser (`utils::getParseData()`).

## Examples that need internet access

Examples for `pkg_versions()` and `pkg_history()` download data from CRAN.
They are wrapped in `\donttest{}`, run only when `curl::has_internet()` is
`TRUE`, and report a message instead of an error if CRAN cannot be reached.

The examples wrapped in `if (interactive())` either download many packages
(e.g. every release of a package) or write to the persistent cache in
`tools::R_user_dir()`, which is used only when the user asks for it with
`cache = "persistent"`. Every exported function also has an example that
runs non-interactively.

## Vignettes

The vignettes "history" and "ratios" download packages from CRAN and
GitHub, so their code is not evaluated when the vignettes are built; their
output was captured from a real run. The "Get started" vignette uses only
the example package shipped with pkginspectr and runs its code when the
suggested packages 'dplyr' and 'ggplot2' are installed.

## Reverse dependencies

There are currently no downstream dependencies for this package.
