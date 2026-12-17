## R CMD check results

0 errors | 0 warnings | 1 note

* This is a new submission.

## Method references

There are no published references describing the methods in this package.
It counts files, folders, lines and functions of R packages, classifying
lines with R's own parser (`utils::getParseData()`).

## Examples that need internet access

Examples for `pkg_versions()` and `pkg_history()` download data from CRAN.
They are wrapped in `\donttest{}` and only run when `curl::has_internet()`
is `TRUE`. Examples that write to the persistent user cache run only in
interactive sessions.
